(* Exact source reconstruction after analytic master evaluation. *)

(* Connect the exact reductions of all projection subfamilies to exact analytic
   evaluations of the actual masters. This layer does not select a master basis
   and does not infer an integral normalization. It consumes the normalization
   convention recorded by the exact MathematicalIntegral -> IBPFamilyProjection
   transformation. *)

ClearAll[
  ibpSourceEvaluationIntegral,
  ibpSourceAnalyticCondition,
  ibpSourceAnalyticExpression,
  ibpSourceComponentsExpression,
  ibpSourceEvaluationData,
  ibpAssembleNetSourceEvaluation,
  ibpSourceEvaluationContextAdditions,
  ibpFinishSourceEvaluation
];

(* The mathematical result stays in native arithmetic. Invariant and vector
   component substitutions are ordinary, binding-aware mathematical maps. *)
ibpSourceAnalyticExpression[expression_,rules_List] := scalarSubstituteCoordinates[expression,rules];
ibpSourceAnalyticCondition[expression_,rules_List] := scalarSubstituteCoordinates[expression,rules];

(* Combine small coefficients at each complete parameter binding before
   inserting the master values. Independent loop blocks can contribute products
   of masters, so the grouping key is the whole master monomial. *)
ibpSourceComponentsExpression[components_List,masterRules_List,outerRules_List] := Module[
  {masters=First/@masterRules,values=Last/@masterRules,parts,failure},
  parts=Map[Function[component,Module[{terms,binding,factors,inside,outside},
    terms=If[masters==={},{{}->component["IntegralCombination"]},
      CoefficientRules[component["IntegralCombination"],masters]];
    terms=(First[#]->ibpSourceAnalyticExpression[Last[#],outerRules]&)/@terms;
    failure=FirstCase[terms,_Failure,None,Infinity];
    If[FailureQ[failure],Return[failure,Module]];
    binding=component["ParameterIntegral"];
    factors=If[Head[component["ExternalFactor"]]===Times,
      List@@component["ExternalFactor"],{component["ExternalFactor"]}];
    inside=If[AssociationQ[binding],Select[factors,!FreeQ[#,Alternatives@@binding["Variables"]]&],{}];
    outside=Fold[scalarRemoveFactorOnce,factors,inside];
    <|"Binding"->binding,"Outside"->outside,"Inside"->inside,"Terms"->terms|>]],components];
  failure=SelectFirst[parts,FailureQ,None];If[FailureQ[failure],Return[failure]];
  Total[Map[Function[group,Module[{binding=First[group]["Binding"],common,terms,body},
    common=Fold[Intersection,Lookup[group,"Outside"]];
    terms=Flatten[Map[Function[part,Map[Function[term,
      First[term]->Apply[Times,Join[
        Fold[scalarRemoveFactorOnce,part["Outside"],common],
        part["Inside"],{Last[term]}]]],part["Terms"]]],group],1];
    body=Total[Map[Function[monomial,
      Apply[Times,{Total[Last/@monomial],
        Apply[Times,MapThread[Power[#1,#2]&,
          {values,First[First[monomial]]}]]}]],GatherBy[terms,First]]];
    Apply[Times,Append[common,If[AssociationQ[binding],
      ScalarIntegral[binding["Variables"],binding["Domains"],body,binding["Properties"]],body]]]]],
    GatherBy[parts,#["Binding"]&]]]
 ];

ibpSourceEvaluationIntegral[
  FamilyIntegralEvaluation[_, data_Association]
] := Lookup[data, "Integral", Missing["NotSpecified"]];

ibpSourceEvaluationData[
    projection:IntegralFamilyProjection[_,data_Association],
    components_List,evaluations_List] := Module[
  {used,evaluationIndex,selected,
   outerRules=data["ExternalKinematics"],masterRules,sourceExpression,domains,failure},
  used=DeleteDuplicates@Cases[Lookup[components,"IntegralCombination",{}],_FamilyIntegral,{0,Infinity}];
  evaluationIndex=AssociationThread[ibpSourceEvaluationIntegral/@evaluations,evaluations];
  selected=Lookup[evaluationIndex,used];
  (* Master values already belong to the mapped source basis. Carry their
     actual conditions into the outer integral. *)
  masterRules=(#[[2,"Integral"]]->ibpSourceAnalyticExpression[
      ConditionalExpression[#[[2,"Expression"]],And@@#[[2,"KinematicConditions"]]],outerRules]&)/@selected;
  failure=FirstCase[masterRules,_Failure,None,Infinity];If[FailureQ[failure],Return[failure]];
  sourceExpression=ibpSourceComponentsExpression[components,masterRules,outerRules];
  If[FailureQ[sourceExpression],Return[sourceExpression]];
  domains=Map[Function[value,<|
    "ConvergenceDomain"->ibpSourceAnalyticCondition[value[[2,"ConvergenceDomain"]],outerRules],
    "KinematicConditions"->ibpSourceAnalyticCondition[value[[2,"KinematicConditions"]],outerRules],
    "AnalyticContinuation"->value[[2,"AnalyticContinuation"]]|>],selected];
  failure=FirstCase[domains,_Failure,None,Infinity];If[FailureQ[failure],Return[failure]];
  <|"SourceIntegratedExpression"->sourceExpression,"AnalyticDomain"->DeleteDuplicates[domains]|>
];

ibpAssembleNetSourceEvaluation[
  projection_IntegralFamilyProjection,
  evaluations_List
] := Module[{data},
  data = ibpSourceEvaluationData[projection, projection[[2,"Components"]], evaluations];
  If[
    FailureQ[data],
    data,
    SourceIntegralEvaluation[
      {projection[[1,1]], "IBPSourceEvaluation"},
      data
    ]
  ]
];

ibpSourceEvaluationContextAdditions[
  source_SourceIntegralEvaluation
] := Module[{domains, conditions, branches, bound},
  domains = source[[2, "AnalyticDomain"]];
  conditions = DeleteDuplicates@Flatten[
    analyticConditionList /@
      Lookup[domains, "KinematicConditions", {}],
    1
  ];
  (* Bound validity conditions have already been attached to the corresponding
     master expression INSIDE each parameter integral by source assembly.
     They also remain in the outer remainder's AnalyticDomain. Only genuinely
     free conditions enter the final parameter context here. *)
  bound = Flatten@Cases[
    source[[2, "SourceIntegratedExpression"]], ScalarIntegral[v_, _, _, _] :> v,
    {0, Infinity}];
  conditions = Select[conditions, FreeQ[#, Alternatives @@ bound] &];
  branches = DeleteDuplicates@Lookup[domains, "AnalyticContinuation", {}];
  <|
    "Conditions" -> conditions,
    "BranchConventions" -> branches
  |>
];

ibpFinishSourceEvaluation[projection_IntegralFamilyProjection,masterResults_List,remainingData_Association] :=
 Module[{source,expression,additions,remaining},
  source=ibpAssembleNetSourceEvaluation[projection,Flatten[masterResults,1]];
  If[FailureQ[source],Return[source]];
  expression=source[[2,"SourceIntegratedExpression"]];
  additions=ibpSourceEvaluationContextAdditions[source];
  remaining=sourceSupportNormalize[Join[remainingData,<|
    "Expression"->expression,"AnalyticDomain"->source[[2,"AnalyticDomain"]]|>]];
  If[FailureQ[remaining],Return[remaining]];
  expression=remaining["Expression"];
  If[FreeQ[expression,_ScalarIntegral]&&remaining["Integration"]["Variables"]==={}&&remaining["Constraints"]==={},IntegralReductionValue[expression,additions],
    IntegralReductionRemainder[remaining,additions]]
];
