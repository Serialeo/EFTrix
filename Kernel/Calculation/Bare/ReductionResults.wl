(* A stage consumes the assembled collection or the actual mathematical
   remainders of an explicit previous reduction request. Completed values are
   carried forward verbatim; source matching is done before the tasks expire. *)
ClearAll[ReduceBareIntegralCollection,bareReduceAssembly,bareContinueReductions,
  bareReductionResult,bareEvaluateReductions];
Options[ReduceBareIntegralCollection]={"ParallelWorkers"->1};

bareReductionResult[metadata_Association,sourceData_Association,outcomes_List] := Module[{check,result},
  check=bareReductionCoverage[sourceData,outcomes];If[FailureQ[check],Return[check]];
  result=BareIntegralReductionResult[Join[metadata,<|"SourceBindings"->sourceData["SourceBindings"],
    "CalculationTarget"->sourceData["CalculationTarget"],"Outcomes"->outcomes|>]];
  ValidateBareIntegralReductionResult[result]
];

bareReduceAssembly[assembly_BareIntegralAssemblyResult,workers_Integer] := Module[
  {check,data=assembly[[1]],sourceData,inputs,outcomes,metadata},
  check=bareAssemblyResultCheck[assembly,False];If[FailureQ[check],Return[check]];
  sourceData=bareSourceCollectionData[data["IntegralTasks"]];If[FailureQ[sourceData],Return[sourceData]];
  inputs=MapThread[integralTaskMathematicalInput,{data["IntegralTasks"],sourceData["SourceBindings"]}];
  outcomes=integralExecuteCollection[inputs,data["IntegrationContext"],workers,IntegralReductionOutcome];
  If[FailureQ[outcomes],Return[outcomes]];
  metadata=KeyTake[data,{"SourceSignature","ProblemSignature","Request","IntegrationContext","Presentation"}];
  bareReductionResult[metadata,sourceData,outcomes]
];

bareContinueReductions[reduction_BareIntegralReductionResult,workers_Integer,target_Symbol] := Module[
  {check,data=reduction[[1]],complete,remaining,inputs,outcomes,sourceData,evaluationData},
  check=ValidateBareIntegralReductionResult[reduction];If[FailureQ[check],Return[check]];
  complete=Select[data["Outcomes"],#[[2,"Kind"]]==="Value"&];
  remaining=Select[data["Outcomes"],#[[2,"Kind"]]==="Remainder"&];
  inputs=IntegralReductionInput[#[[2,"Integral"]],KeyTake[#[[2]],
    {"Sources","CalculationTarget","AnalyticContext"}]]&/@remaining;
  outcomes=If[inputs==={}, {},integralExecuteCollection[inputs,data["IntegrationContext"],workers,target]];
  If[FailureQ[outcomes],Return[outcomes]];
  sourceData=bareReductionSourceData[data];
  If[target===IntegralReductionOutcome,
    Return[bareReductionResult[KeyDrop[data,{"SourceBindings","CalculationTarget","Outcomes"}],
      sourceData,Join[complete,outcomes]]]];
  evaluationData=bareEvaluationValidationData[Join[integralReductionOutcomeEvaluation/@complete,outcomes]];
  If[FailureQ[evaluationData],Return[evaluationData]];
  check=bareCheckEvaluationSourceCoverage[sourceData,evaluationData];If[FailureQ[check],Return[check]];
  bareMatrixElementFromValidatedData[sourceData,evaluationData]
];

ReduceBareIntegralCollection[input:(_BareIntegralAssemblyResult|_BareIntegralReductionResult),OptionsPattern[]] := Module[{workers},
  workers=executionWorkerCount[OptionValue["ParallelWorkers"]];If[FailureQ[workers],Return[workers]];
  If[Head[input]===BareIntegralAssemblyResult,bareReduceAssembly[input,workers],
    bareContinueReductions[input,workers,IntegralReductionOutcome]]
];
ReduceBareIntegralCollection[___] := Failure["BareAssemblyOrReductionResultRequired",<||>];

EvaluateBareIntegralCollection[result_BareIntegralReductionResult,OptionsPattern[]] := Module[{workers},
  workers=executionWorkerCount[OptionValue["ParallelWorkers"]];If[FailureQ[workers],Return[workers]];
  bareContinueReductions[result,workers,BareIntegralEvaluationIR]
];
