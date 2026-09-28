(* The family stage follows source transformations until a shared collection,
   a completed value or an integral no method accepts. Shared collections
   stop after classification; their items are executed by the reduction stage
   that consumes this inventory. Completed values are carried forward verbatim. *)
ClearAll[ProjectBareIntegralFamilies,ReduceBareIntegralCollection,bareContinueReductions,
  bareReductionResult,bareReduceFamilies];
Options[ProjectBareIntegralFamilies]={"ParallelWorkers"->1,"Execution"-><||>};
Options[ReduceBareIntegralCollection]={"ParallelWorkers"->1,"Execution"-><||>};

bareReductionResult[metadata_Association,sourceData_Association,outcomes_List] :=
  BareIntegralReductionResult[Join[metadata,<|"SourceBindings"->sourceData["SourceBindings"],
    "CalculationTarget"->sourceData["CalculationTarget"],"Outcomes"->outcomes|>]];

ProjectBareIntegralFamilies[assembly_BareIntegralAssemblyResult,OptionsPattern[]] := Module[
  {data=assembly[[1]],workers,context,sourceData,inputs,paused},
  workers=executionWorkerCount[OptionValue["ParallelWorkers"]];If[FailureQ[workers],Return[workers]];
  context=bareExecutionContext[data["IntegrationContext"],OptionValue["Execution"]];
  If[FailureQ[context],Return[context]];
  sourceData=bareSourceCollectionData[data["IntegralTasks"]];
  inputs=MapThread[integralTaskMathematicalInput,{data["IntegralTasks"],sourceData["SourceBindings"]}];
  paused=integralExecuteCollection[inputs,context,workers,IntegralReductionOutcome,True];
  If[FailureQ[paused],Return[paused]];
  BareIntegralFamilyInventoryResult[Join[
    KeyTake[data,{"Request","IntegrationContext","Presentation"}],
    <|"SourceBindings"->sourceData["SourceBindings"],"CalculationTarget"->sourceData["CalculationTarget"],
      "Bindings"->paused["Bindings"],"Outcomes"->paused["Evaluations"],"Collections"->paused["Collections"]|>]]
];
ProjectBareIntegralFamilies[___] := Failure["BareIntegralAssemblyResultRequired",<||>];

bareReduceFamilies[inventory_BareIntegralFamilyInventoryResult,workers_Integer,context_Association] := Module[
  {data=inventory[[1]],outcomes},
  outcomes=integralResumeCollections[<|"Bindings"->data["Bindings"],"Evaluations"->data["Outcomes"],
    "Collections"->data["Collections"]|>,context,workers,IntegralReductionOutcome];
  If[FailureQ[outcomes],Return[outcomes]];
  bareReductionResult[KeyTake[data,{"Request","IntegrationContext","Presentation"}],
    bareReductionSourceData[data],outcomes]
];

bareContinueReductions[reduction_BareIntegralReductionResult,workers_Integer,target_Symbol,context_Association] := Module[
  {data=reduction[[1]],complete,remaining,inputs,outcomes,sourceData},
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
  bareMatrixElementFromValidatedData[sourceData,
    bareEvaluationData[Join[integralReductionOutcomeEvaluation/@complete,outcomes]]]
];

ReduceBareIntegralCollection[input:(_BareIntegralFamilyInventoryResult|_BareIntegralReductionResult),OptionsPattern[]] := Module[{workers,context},
  workers=executionWorkerCount[OptionValue["ParallelWorkers"]];If[FailureQ[workers],Return[workers]];
  context=bareExecutionContext[input[[1,"IntegrationContext"]],OptionValue["Execution"]];
  If[FailureQ[context],Return[context]];
  If[Head[input]===BareIntegralFamilyInventoryResult,bareReduceFamilies[input,workers,context],
    bareContinueReductions[input,workers,IntegralReductionOutcome,context]]
];
ReduceBareIntegralCollection[___] := Failure["BareFamilyInventoryOrReductionResultRequired",<||>];

EvaluateBareIntegralCollection[result_BareIntegralReductionResult,OptionsPattern[]] := Module[{workers,context},
  workers=executionWorkerCount[OptionValue["ParallelWorkers"]];If[FailureQ[workers],Return[workers]];
  context=bareExecutionContext[result[[1,"IntegrationContext"]],OptionValue["Execution"]];
  If[FailureQ[context],Return[context]];
  bareContinueReductions[result,workers,BareIntegralEvaluationIR,context]
];
