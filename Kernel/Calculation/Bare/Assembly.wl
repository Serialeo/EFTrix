(* Arithmetic at the integrated Bare boundary: sum the exact integrated source
   contributions and merge their analytic contexts. *)
ClearAll[bareSourceCollectionData,bareMatrixElementFromEvaluations];

bareSourceCollectionData[tasks_List] := <|"SourceBindings"->(bareEvaluationSourceBinding/@tasks)|>;

bareMatrixElementFromEvaluations[evaluations_List] := Module[{analyticContext},
  analyticContext=If[evaluations==={},scalarAnalyticContext[],
    mergeAnalyticContexts[#[[2,"AnalyticContext"]]&/@evaluations]];
  If[FailureQ[analyticContext],Return[analyticContext]];
  BareMatrixElement["IntegratedBareMatrixElement",<|
    "Expression"->Total[#[[2,"Expression"]]&/@evaluations],
    "AnalyticContext"->analyticContext|>]
];
