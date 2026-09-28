(* This boundary assembles already obtained values. It never selects a method
   or evaluates a remainder, including when a report is requested afterwards. *)
ClearAll[AssembleBareMatrixElementResult];
AssembleBareMatrixElementResult[reduction_BareIntegralReductionResult] := Module[
  {data=reduction[[1]],bare,context},
  If[!AllTrue[data["Outcomes"],#[[2,"Kind"]]==="Value"&],
    Return[Failure["CompletedIntegralValuesRequired",<||>]]];
  bare=bareMatrixElementFromValidatedData[bareReductionSourceData[data],
    bareEvaluationData[integralReductionOutcomeEvaluation/@data["Outcomes"]]];If[FailureQ[bare],Return[bare]];
  context=Join[KeyTake[data["Request"],{"LoopOrder","EFTPower"}],<|
    "Presentation"->KeyTake[data["Presentation"],{"Model","Source","Parameters","Symbols"}],
    "IntegralCount"->Length[data["SourceBindings"]]|>];
  BareMatrixElementResult[<|"MatrixElement"->bare,"ReportContext"->context|>]
];
AssembleBareMatrixElementResult[___] := Failure["BareIntegralReductionResultRequired",<||>];
