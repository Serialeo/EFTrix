(* This boundary assembles already obtained values. It never selects a method
   or evaluates a remainder, including when a report is requested afterwards. *)
ClearAll[AssembleBareMatrixElementResult];
AssembleBareMatrixElementResult[reduction_BareIntegralReductionResult] := Module[
  {check,data=reduction[[1]],sourceData,evaluationData,bare,context,result},
  check=ValidateBareIntegralReductionResult[reduction];If[FailureQ[check],Return[check]];
  If[!AllTrue[data["Outcomes"],#[[2,"Kind"]]==="Value"&],
    Return[Failure["CompletedIntegralValuesRequired",<||>]]];
  sourceData=bareReductionSourceData[data];
  evaluationData=bareEvaluationValidationData[integralReductionOutcomeEvaluation/@data["Outcomes"]];
  If[FailureQ[evaluationData],Return[evaluationData]];
  check=bareCheckEvaluationSourceCoverage[sourceData,evaluationData];If[FailureQ[check],Return[check]];
  bare=bareMatrixElementFromValidatedData[sourceData,evaluationData];If[FailureQ[bare],Return[bare]];
  context=Join[KeyTake[data["Request"],{"LoopOrder","EFTPower"}],<|
    "Presentation"->KeyTake[data["Presentation"],{"Model","Source","Parameters","Symbols"}],
    "IntegralCount"->Length[data["SourceBindings"]]|>];
  result=BareMatrixElementResult[<|"SourceSignature"->data["SourceSignature"],
    "MatrixElement"->bare,"ReportContext"->context|>];
  ValidateBareMatrixElementResult[result]
];
AssembleBareMatrixElementResult[___] := Failure["BareIntegralReductionResultRequired",<||>];
