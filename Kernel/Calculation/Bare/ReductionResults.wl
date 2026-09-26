(* A stage consumes the assembled collection or the actual mathematical
   remainders of an explicit previous reduction request. Completed values are
   carried forward verbatim; source matching is done before the tasks expire. *)
ClearAll[ReduceBareIntegralCollection,bareReduceAssembly,bareContinueReductions,
  bareReductionResult,bareEvaluateReductions];
Options[ReduceBareIntegralCollection]={"ParallelWorkers"->1,"Execution"-><||>};

bareReductionResult[metadata_Association,sourceData_Association,outcomes_List] := Module[{check,result},
  check=bareReductionCoverage[sourceData,outcomes];If[FailureQ[check],Return[check]];
  result=BareIntegralReductionResult[Join[metadata,<|"SourceBindings"->sourceData["SourceBindings"],
    "CalculationTarget"->sourceData["CalculationTarget"],"Outcomes"->outcomes|>]];
  ValidateBareIntegralReductionResult[result]
];

bareReduceAssembly[assembly_BareIntegralAssemblyResult,workers_Integer,context_Association] := Module[
  {data=assembly[[1]],sourceData,inputs,outcomes,metadata},
  sourceData=bareSourceCollectionData[data["IntegralTasks"]];If[FailureQ[sourceData],Return[sourceData]];
  inputs=MapThread[integralTaskMathematicalInput,{data["IntegralTasks"],sourceData["SourceBindings"]}];
  outcomes=integralExecuteCollection[inputs,context,workers,IntegralReductionOutcome];
  If[FailureQ[outcomes],Return[outcomes]];
  metadata=KeyTake[data,{"ProblemSignature","Request","IntegrationContext","Presentation"}];
  bareReductionResult[metadata,sourceData,outcomes]
];

bareContinueReductions[reduction_BareIntegralReductionResult,workers_Integer,target_Symbol,context_Association] := Module[
  {check,data=reduction[[1]],complete,remaining,inputs,outcomes,sourceData,evaluationData},
  complete=Select[data["Outcomes"],#[[2,"Kind"]]==="Value"&];
  remaining=Select[data["Outcomes"],#[[2,"Kind"]]==="Remainder"&];
  inputs=IntegralReductionInput[#[[2,"Integral"]],KeyTake[#[[2]],
    {"Sources","CalculationTarget","AnalyticContext"}]]&/@remaining;
  outcomes=If[inputs==={}, {},integralExecuteCollection[inputs,context,workers,target]];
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

ReduceBareIntegralCollection[input:(_BareIntegralAssemblyResult|_BareIntegralReductionResult),OptionsPattern[]] := Module[{workers,context},
  workers=executionWorkerCount[OptionValue["ParallelWorkers"]];If[FailureQ[workers],Return[workers]];
  context=bareExecutionContext[input[[1,"IntegrationContext"]],OptionValue["Execution"]];
  If[FailureQ[context],Return[context]];
  If[Head[input]===BareIntegralAssemblyResult,bareReduceAssembly[input,workers,context],
    bareContinueReductions[input,workers,IntegralReductionOutcome,context]]
];
ReduceBareIntegralCollection[___] := Failure["BareAssemblyOrReductionResultRequired",<||>];

EvaluateBareIntegralCollection[result_BareIntegralReductionResult,OptionsPattern[]] := Module[{workers,context},
  workers=executionWorkerCount[OptionValue["ParallelWorkers"]];If[FailureQ[workers],Return[workers]];
  context=bareExecutionContext[result[[1,"IntegrationContext"]],OptionValue["Execution"]];
  If[FailureQ[context],Return[context]];
  bareContinueReductions[result,workers,BareIntegralEvaluationIR,context]
];
