(* Assembly from completed master values and mapping of already-known evaluations. *)

(* Source coefficient contraction and mathematical remainders *)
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
  {masters=First/@masterRules,values=Last/@masterRules,parts},
  parts=Map[Function[component,Module[{terms,binding,factors,inside,outside},
    terms=If[masters==={},{{}->component["IntegralCombination"]},
      CoefficientRules[component["IntegralCombination"],masters]];
    terms=(First[#]->ibpSourceAnalyticExpression[Last[#],outerRules]&)/@terms;
    binding=component["ParameterIntegral"];
    factors=If[Head[component["ExternalFactor"]]===Times,
      List@@component["ExternalFactor"],{component["ExternalFactor"]}];
    inside=If[AssociationQ[binding],Select[factors,!FreeQ[#,Alternatives@@binding["Variables"]]&],{}];
    outside=Fold[scalarRemoveFactorOnce,factors,inside];
    <|"Binding"->binding,"Outside"->outside,"Inside"->inside,"Terms"->terms|>]],components];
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
  (KeyValuePattern[{"Evaluation"->data_Association}]?(RecordQ["FamilyIntegralEvaluation"]))
] := Lookup[data, "Integral", Missing["NotSpecified"]];

ibpSourceEvaluationData[
    projection:(KeyValuePattern[{"Projection"->data_Association}]?(RecordQ["IntegralFamilyProjection"])),
    components_List,evaluations_List] := Module[
  {used,evaluationIndex,selected,
   outerRules=data["ExternalKinematics"],masterRules,sourceExpression,domains},
  used=DeleteDuplicates@Cases[Lookup[components,"IntegralCombination",{}],Inactive[Integrate][_?(RecordQ["FamilyIntegral"])],{0,Infinity}];
  evaluationIndex=AssociationThread[ibpSourceEvaluationIntegral/@evaluations,evaluations];
  selected=Lookup[evaluationIndex,used];
  (* Master values already belong to the mapped source basis. Carry their
     actual conditions into the outer integral. *)
  masterRules=(#[[2,"Integral"]]->ibpSourceAnalyticExpression[
      ConditionalExpression[#[[2,"Expression"]],And@@#[[2,"KinematicConditions"]]],outerRules]&)/@selected;
  sourceExpression=ibpSourceComponentsExpression[components,masterRules,outerRules];
  domains=Map[Function[value,<|
    "ConvergenceDomain"->ibpSourceAnalyticCondition[value[[2,"ConvergenceDomain"]],outerRules],
    "KinematicConditions"->ibpSourceAnalyticCondition[value[[2,"KinematicConditions"]],outerRules],
    "AnalyticContinuation"->value[[2,"AnalyticContinuation"]]|>],selected];
  <|"SourceIntegratedExpression"->sourceExpression,"AnalyticDomain"->DeleteDuplicates[domains]|>
];

ibpSourceEvaluationContextAdditions[
  source_Association
] := Module[{domains, conditions, branches, bound},
  domains = source["AnalyticDomain"];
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
    source["SourceIntegratedExpression"], ScalarIntegral[v_, _, _, _] :> v,
    {0, Infinity}];
  conditions = Select[conditions, FreeQ[#, Alternatives @@ bound] &];
  branches = DeleteDuplicates@Lookup[domains, "AnalyticContinuation", {}];
  <|
    "Conditions" -> conditions,
    "BranchConventions" -> branches
  |>
];

ibpFinishSourceEvaluation[projection_?(RecordQ["IntegralFamilyProjection"]),masterResults_List,remainingData_Association] :=
 Module[{source,expression,additions,remaining},
  source=ibpSourceEvaluationData[projection,projection[[2,"Components"]],Flatten[masterResults,1]];
  expression=source["SourceIntegratedExpression"];
  additions=ibpSourceEvaluationContextAdditions[source];
  remaining=integralSupportNormalize[Join[remainingData,<|
    "Expression"->expression,"AnalyticDomain"->source["AnalyticDomain"]|>]];
  expression=remaining["Expression"];
  If[FreeQ[expression,_ScalarIntegral]&&remaining["Integration"]["Variables"]==={}&&remaining["Constraints"]==={},IntegralReductionValue[expression,additions],
    IntegralReductionRemainder[remaining,additions]]
];

(* Mapping completed values into the master basis *)
ClearAll[ibpMapKnownEvaluations];

(* Existing completed functions are values, not new integration jobs. Only
   basis members already determined by these equations become new values. *)
ibpMapKnownEvaluations[problem_?(RecordQ["IBPProblem"]),reduction_?(RecordQ["IBPReductionResult"]),
    evaluations_List,requirements_Association] := Module[
  {masters=reduction[[2,"Masters"]],known,index,eqs,vars,solution,values={},expr,conditions,domain,master,value},
  If[evaluations==={},Return[{}]];
  known=DeleteDuplicatesBy[evaluations,#[[2,"Integral"]]&];
  If[ContainsAll[reduction[[2,"Masters"]],ibpMasterEvaluationIntegral/@known],
    Return[Map[Function[value,<|"EvaluationID"->{problem[[1]],value[[2,"Integral"]]},"Evaluation"->Join[value[[2]],<|"ProblemID"->problem[[1]]|>]|>],
      Select[known,MemberQ[masters,#[[2,"Integral"]]]&]]]];
  index=Association@Join[Thread[reduction[[2,"Masters"]]->reduction[[2,"Masters"]]],reduction[[2,"Results"]]];
  vars=Table[executionSymbol["knownMaster"],Length[reduction[[2,"Masters"]]]];
  eqs=Table[(Lookup[index,value[[2,"Integral"]],value[[2,"Integral"]]]/.
    Thread[reduction[[2,"Masters"]]->vars])==value[[2,"Expression"]],{value,known}];
  solution=Quiet@Solve[eqs,vars];If[!MatchQ[solution,{{___Rule}}],Return[{}]];
  conditions=DeleteDuplicates@Flatten[#[[2,"KinematicConditions"]]&/@known,1];
  domain=And@@(#[[2,"ConvergenceDomain"]]&/@known);
  Do[expr=(master/.Thread[reduction[[2,"Masters"]]->vars])/.First[solution];
    If[!FreeQ[expr,Alternatives@@vars] || !completedFamilyIntegralExpressionQ[expr],Continue[]];
    AppendTo[values,<|"EvaluationID"->{problem[[1]],master},"Evaluation"-><|
      "ProblemID"->problem[[1]],"Integral"->master,
      "Expression"->expr,
      "KinematicConditions"->DeleteDuplicates@Join[requirements["KinematicConditions"],conditions],
      "ConvergenceDomain"->domain,"AnalyticContinuation"->
        "ExactLinearCombinationOfTheDeclaredAnalyticFamilies"|>|>],{master,masters}];values
];
