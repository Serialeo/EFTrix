(* The family stage follows source transformations until a shared collection,
   a completed value or an integral no method accepts. Shared collections
   stop after classification; their items are executed by the reduction stage
   that consumes this inventory. Completed values are carried forward verbatim. *)
ClearAll[ProjectBareIntegralFamilies,ReduceBareIntegralCollection,bareContinueReductions,
  bareReductionResult,bareReduceFamilies,bareMasterCombinationOutcome,
  bareMasterCombinationConstantQ,bareMasterCombinationValue,bareCompleteMasterReduction];
Options[ProjectBareIntegralFamilies]={"ParallelWorkers"->1,"Execution"-><||>};
Options[ReduceBareIntegralCollection]={"ParallelWorkers"->1,"Execution"-><||>};

bareMasterCombinationOutcome[outcome_IntegralReductionOutcome] := If[outcome[[2,"Kind"]]==="Value",
  IntegralReductionOutcome[outcome[[1]],Join[KeyDrop[outcome[[2]],{"Kind","Expression","Expansion"}],
    <|"Kind"->"MasterCombination","Combination"->IBPMasterCombinationIR[
      {Lookup[outcome[[2,"Sources"]],"ID"],"MasterCombination"},
      KeyTake[outcome[[2]],{"Expression","Expansion"}]]|>]],outcome];

bareMasterCombinationConstantQ[outcome_IntegralReductionOutcome] :=
  outcome[[2,"Kind"]]==="MasterCombination" && KeyExistsQ[outcome[[2,"Combination",2]],"Expression"];
bareMasterCombinationValue[outcome_IntegralReductionOutcome] :=
  IntegralReductionOutcome[outcome[[1]],Join[KeyDrop[outcome[[2]],{"Kind","Combination"}],
    outcome[[2,"Combination",2]],<|"Kind"->"Value"|>]];

bareReductionResult[metadata_Association,sourceData_Association,outcomes_List] :=
  BareIntegralReductionResult[Join[metadata,<|"SourceBindings"->sourceData["SourceBindings"],
    "RegulatorExpansion"->sourceData["RegulatorExpansion"],"Outcomes"->
      If[metadata["Request"]["Goal"]==="IBPMasterCombination",bareMasterCombinationOutcome/@outcomes,outcomes]|>]];

(* Every target in these net projections is an ACTUAL returned master. The
   inventory classifies that basis once; no native reduction is repeated. *)
bareCompleteMasterReduction[result_BareIntegralReductionResult] := Module[
  {data=result[[1]],indices,projections,invariants,inventory},
  If[KeyExistsQ[data,"MasterCatalog"],Return[result]];
  indices=Select[Range[Length[data["Outcomes"]]],
    KeyExistsQ[data["Outcomes"][[#,2,"Combination",2]],"Projection"]&];
  projections=data["Outcomes"][[#,2,"Combination",2,"Projection"]]&/@indices;
  invariants=ibpCommonFamilyInvariants[projections];
  inventory=BuildIBPFamilyInventory[invariants["Projections"]];
  BareIntegralReductionResult[Append[data,"MasterCatalog"-><|
    "Families"->Map[Function[class,<|"Problem"->class["MergedProblem"],
      "Masters"->class["MergedProblem"][[2,"Targets"]],
      "RepresentativeCore"->class["RepresentativeCore"],"Members"->class["Members"]|>],
      inventory[[2,"Classes"]]],
    "SourceOutcomeIndices"->indices,"InverseInvariantRules"->invariants["InverseRules"]|>]]
];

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
    <|"SourceBindings"->sourceData["SourceBindings"],"RegulatorExpansion"->sourceData["RegulatorExpansion"],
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
  {data=reduction[[1]],complete,remaining,inputs,outcomes,sourceData,analytic},
  analytic=target===BareIntegralEvaluationIR || data["Request"]["Goal"]==="AnalyticValue";
  complete=Select[data["Outcomes"],#[[2,"Kind"]]==="Value" ||
    (#[[2,"Kind"]]==="MasterCombination" && (!analytic || bareMasterCombinationConstantQ[#]))&];
  If[analytic,complete=If[bareMasterCombinationConstantQ[#],bareMasterCombinationValue[#],#]&/@complete];
  remaining=Select[data["Outcomes"],#[[2,"Kind"]]==="Remainder" ||
    (analytic && #[[2,"Kind"]]==="MasterCombination" && !bareMasterCombinationConstantQ[#])&];
  inputs=IntegralReductionInput[If[#[[2,"Kind"]]==="MasterCombination",#[[2,"Combination"]],#[[2,"Integral"]]],KeyTake[#[[2]],
    {"Sources","RegulatorExpansion","AnalyticContext"}]]&/@remaining;
  outcomes=If[inputs==={}, {},integralExecuteCollection[inputs,context,workers,target]];
  If[FailureQ[outcomes],Return[outcomes]];
  sourceData=bareReductionSourceData[data];
  If[target===IntegralReductionOutcome,
    Return[bareReductionResult[KeyDrop[data,{"SourceBindings","RegulatorExpansion","Outcomes"}],
      sourceData,Join[complete,outcomes]]]];
  bareMatrixElementFromValidatedData[sourceData,
    Join[integralReductionOutcomeEvaluation/@complete,outcomes]]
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
