(* Assembly from completed master values and mapping of already-known evaluations. *)

(* Source coefficient contraction and mathematical remainders *)
(* Exact source reconstruction after analytic master evaluation. *)

(* Connect the exact reductions of all projection subfamilies to exact analytic
   evaluations of the actual masters. This layer does not select a master basis
   and does not infer an integral normalization. It consumes the normalization
   convention recorded by the exact MathematicalIntegral -> IBPFamilyProjection
   transformation. *)

ClearAll[
  ibpMasterMonomialTerms,
  ibpSourceEvaluationIntegral,
  ibpSourceComponentsExpression,
  ibpSourceEvaluationData,
  ibpSourceEvaluationContextAdditions,
  ibpFinishSourceEvaluation
];

(* The terms of a combination as master monomial -> coefficient, the
   monomial a sorted list of master position -> exponent. Only the products
   with masters are expanded; the coefficients stay as they are
   (CoefficientRules would expand the rational coefficients themselves).
   Each factor is read once against an index of the masters. *)
ibpMasterMonomialTerms[combination_,masters_List] := Module[
  {pattern=Alternatives@@masters,index=First/@PositionIndex[masters],expanded,exponents},
  expanded=Expand[combination,pattern];
  exponents[factor_] := Which[
    KeyExistsQ[index,factor],{{index[factor],1}},
    MatchQ[factor,Power[m_,_Integer]/;KeyExistsQ[index,m]],{{index[factor[[1]]],factor[[2]]}},
    True,{index[#],Exponent[factor,#]}&/@Select[masters,!FreeQ[factor,#]&]];
  Normal@GroupBy[Map[Function[term,With[{factors=If[Head[term]===Times,List@@term,{term}]},
      Sort@DeleteCases[Normal@GroupBy[Join@@(exponents/@Select[factors,!FreeQ[#,pattern]&]),First->Last,Total],_->0]->
        Times@@Select[factors,FreeQ[#,pattern]&]]],
    If[Head[expanded]===Plus,List@@expanded,{expanded}]],First->Last,Total]];

(* Combine small coefficients at each complete parameter binding before
   inserting the master values. Independent loop blocks can contribute products
   of masters, so the grouping key is the whole master monomial. *)
ibpSourceComponentsExpression[components_List,masterRules_List,outerRules_List] := Module[
  {masters=First/@masterRules,values=Last/@masterRules,parts},
  parts=Map[Function[component,Module[{terms,binding,factors,inside,outside},
    terms=If[masters==={},{{}->component["IntegralCombination"]},
      ibpMasterMonomialTerms[component["IntegralCombination"],masters]];
    terms=(First[#]->scalarSubstituteCoordinates[Last[#],outerRules]&)/@terms;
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
        Apply[Times,Power[values[[#[[1]]]],#[[2]]]&/@First[First[monomial]]]}]],GatherBy[terms,First]]];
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
   outerRules=data["ExternalKinematics"],masterRules,sourceExpression,domains,functions,identities},
  used=DeleteDuplicates@Cases[Lookup[components,"IntegralCombination",{}],Inactive[Integrate][_?(RecordQ["FamilyIntegral"])],{0,Infinity}];
  evaluationIndex=AssociationThread[ibpSourceEvaluationIntegral/@evaluations,evaluations];
  selected=Lookup[evaluationIndex,used];
  (* Master values already belong to the mapped source basis. Carry their
     actual conditions into the outer integral; their master functions are
     declared once beside it. *)
  masterRules=(#[[2,"Integral"]]->scalarSubstituteCoordinates[
      ConditionalExpression[#[[2,"Expression"]],And@@#[[2,"KinematicConditions"]]],outerRules]&)/@selected;
  sourceExpression=ibpSourceComponentsExpression[components,masterRules,outerRules];
  domains=Map[Function[value,<|
    "ConvergenceDomain"->scalarSubstituteCoordinates[value[[2,"ConvergenceDomain"]],outerRules],
    "KinematicConditions"->scalarSubstituteCoordinates[value[[2,"KinematicConditions"]],outerRules],
    "AnalyticContinuation"->value[[2,"AnalyticContinuation"]]|>],selected];
  functions=Association@DeleteDuplicatesBy[Flatten[Lookup[#[[2]],"Definitions",{}]&/@selected],First];
  identities=Association@DeleteDuplicatesBy[Flatten[Lookup[#[[2]],"Identities",{}]&/@selected],First];
  <|"SourceIntegratedExpression"->sourceExpression,"AnalyticDomain"->DeleteDuplicates[domains],
    "Functions"->functions,"FunctionIdentities"->identities|>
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

(* A source with an integral left, in its expression or in a master
   function it refers to, is an integral whose master functions are declared
   in its field Functions and their identities in FunctionIdentities; otherwise
   it is a value with the functions substituted. *)
ibpFinishSourceEvaluation[projection_?(RecordQ["IntegralFamilyProjection"]),masterResults_List,remainingData_Association] :=
 Module[{source,expression,additions,remaining,functions},
  source=ibpSourceEvaluationData[projection,projection[[2,"Components"]],Flatten[masterResults,1]];
  expression=source["SourceIntegratedExpression"];
  additions=ibpSourceEvaluationContextAdditions[source];
  remaining=integralSupportNormalize[Join[remainingData,<|
    "Expression"->expression,"AnalyticDomain"->source["AnalyticDomain"]|>]];
  expression=remaining["Expression"];
  functions=integralReferencedFunctions[expression,source["Functions"]];
  If[FreeQ[{expression,Values[functions]},_ScalarIntegral]&&remaining["Integration"]["Variables"]==={}&&remaining["Constraints"]==={},
    IntegralReductionValue[integralExpandFunctions[expression,functions],additions],
    IntegralReductionRemainder[If[functions===<||>,remaining,Join[remaining,<|"Functions"->functions,
      "FunctionIdentities"->KeyTake[source["FunctionIdentities"],Keys[functions]]|>]],additions]]
];

(* Mapping completed values into the master basis *)
ClearAll[ibpMapKnownEvaluations];

(* Existing completed functions are values, not new integration jobs. Only
   basis members already determined by these equations become new values. *)
ibpMapKnownEvaluations[problem_?(RecordQ["IBPProblem"]),reduction_?(RecordQ["IBPReductionResult"]),
    evaluations_List,requirements_Association] := Module[
  {masters=reduction[[2,"Masters"]],known,index,eqs,vars,solution,values={},expr,conditions,definitions,identities,domain,
   dependencies},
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
  definitions=DeleteDuplicatesBy[Flatten[Lookup[#[[2]],"Definitions",{}]&/@known],First];
  identities=DeleteDuplicatesBy[Flatten[Lookup[#[[2]],"Identities",{}]&/@known],First];
  domain=And@@(#[[2,"ConvergenceDomain"]]&/@known);
  dependencies=integralFunctionDependencies[Association[definitions]];
  Do[expr=(master/.Thread[reduction[[2,"Masters"]]->vars])/.First[solution];
    If[!FreeQ[expr,Alternatives@@vars] || !completedFamilyIntegralExpressionQ[expr],Continue[]];
    AppendTo[values,<|"EvaluationID"->{problem[[1]],master},"Evaluation"-><|
      "ProblemID"->problem[[1]],"Integral"->master,
      "Expression"->expr,
      Sequence@@With[{used=integralReferencedFunctions[expr,Association[definitions],dependencies]},
        {"Definitions"->Select[definitions,KeyExistsQ[used,First[#]]&],
          "Identities"->Select[identities,KeyExistsQ[used,First[#]]&]}],
      "KinematicConditions"->DeleteDuplicates@Join[requirements["KinematicConditions"],conditions],
      "ConvergenceDomain"->domain,"AnalyticContinuation"->
        "ExactLinearCombinationOfTheDeclaredAnalyticFamilies"|>|>],{master,masters}];values
];
