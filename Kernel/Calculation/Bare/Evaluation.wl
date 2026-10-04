(* Bare collection evaluation, assembly and optional same-invocation
   diagnostics. Integration derives the internal operation plan from
   mathematical structure; Execution owns worker scheduling. *)
ClearAll[bareIntegralCollectionData,EvaluateBareIntegralCollection,
  EvaluateBareIntegralCollectionWithLedger, bareExecutionContext,bareMathematicalContext,
  $bareRuntimeContextFields];
$bareRuntimeContextFields={"IBPBackend","AnalyticBackend"};
bareMathematicalContext[context_Association] := KeyDrop[context,$bareRuntimeContextFields];

bareIntegralCollectionData[
  tasks_List,
  context_Association,
  retainSourceDataQ_:False,
  requestedWorkers_:1
] := Module[
  {
    sourceData,
    evaluations,bare,workers,inputs
  },
  workers=executionWorkerCount[requestedWorkers];
  If[FailureQ[workers],Return[workers]];
  sourceData=bareSourceCollectionData[tasks,retainSourceDataQ];

  inputs=MapThread[integralTaskMathematicalInput,{tasks,sourceData["SourceBindings"]}];
  evaluations=integralExecuteCollection[inputs,context,workers];
  If[FailureQ[evaluations],Return[evaluations]];
  inputs=.;

  bare=bareMatrixElementFromValidatedData[sourceData,evaluations];
  evaluations=.;
  If[FailureQ[bare],Return[bare]];

  If[
    TrueQ[retainSourceDataQ],
    <|
      "BareMatrixElement"->bare,
      "SourceData"->sourceData
    |>,
    bare
  ]
];

(* Runtime capabilities supplied for this invocation do not enter a saved
   mathematical remainder or replace its mathematical context. *)
bareExecutionContext[context_Association, execution_] :=
  If[! AssociationQ[execution] ||
      Complement[Keys[execution], $bareRuntimeContextFields] =!= {},
    Failure["InvalidBareExecution", <||>], Join[bareMathematicalContext[context], execution]];

Options[EvaluateBareIntegralCollection] = {
  "ParallelWorkers" -> 1, "Execution" -> <||>
};

EvaluateBareIntegralCollection[result_BareIntegralAssemblyResult,OptionsPattern[]] := Module[{context},
  context=bareExecutionContext[result[[1,"IntegrationContext"]],OptionValue["Execution"]];
  If[FailureQ[context],Return[context]];
  bareIntegralCollectionData[result[[1,"IntegralTasks"]],context,
    False,OptionValue["ParallelWorkers"]]
];

EvaluateBareIntegralCollection[
  tasks_List,
  context_Association,
  OptionsPattern[]
] := Module[{runtime=bareExecutionContext[context,OptionValue["Execution"]]},
  If[FailureQ[runtime],runtime,
    bareIntegralCollectionData[tasks,runtime,False,OptionValue["ParallelWorkers"]]]
];

Options[EvaluateBareIntegralCollectionWithLedger] =
  Options[EvaluateBareIntegralCollection];

EvaluateBareIntegralCollectionWithLedger[
  tasks_List, graphs_GraphGenerationResult, context_Association, OptionsPattern[]
] := Module[{data,ledger,runtime=bareExecutionContext[context,OptionValue["Execution"]]},
  If[FailureQ[runtime],Return[runtime]];
  data=bareIntegralCollectionData[tasks,runtime,True,OptionValue["ParallelWorkers"]];
  If[FailureQ[data],Return[data,Module]];
  ledger=bareContributionLedgerFromSourceData[
    data["SourceData"],graphs];
  <|"BareMatrixElement"->data["BareMatrixElement"],"ContributionLedger"->ledger|>
];

EvaluateBareIntegralCollection[___] :=
  Failure["IntegralSourcesAndMathematicalContextRequired",<||>];
EvaluateBareIntegralCollectionWithLedger[___] :=
  Failure["IntegralSourcesGraphResultAndMathematicalContextRequired",<||>];

(* Controller registration retains bindings, not task bodies. Each completed
   cut projects its tasks before Admission dispatch. Final assembly reuses the
   registered bindings. *)
ClearAll[bareStreamState,bareStreamRegister,
  bareStreamFinish];
SetAttributes[bareStreamRegister,HoldFirst];
bareStreamState[] := <|"SourceBatches"-><||>,"RegulatorExpansion"->None,
  "Execution"->integralExecutionState[]|>;

bareStreamRegister[state_,tasks_List,cut_Integer] := Module[{data,packets},
  data=bareSourceCollectionData[tasks];
  state[["RegulatorExpansion"]]=data["RegulatorExpansion"];
  state[["SourceBatches"]]=Append[state["SourceBatches"],cut->data["SourceBindings"]];
  packets=integralExecutionSourcePackets[state[["Execution"]],
    MapThread[integralTaskMathematicalInput,{tasks,data["SourceBindings"]}]];
  If[FailureQ[packets],Return[packets]];
  Join[#,<|"Stage"->"Admission","CutIndex"->cut|>]&/@packets
];

bareStreamFinish[state_Association] := Module[{batches,sourceData,evaluations},
  evaluations=integralExecutionFinish[state["Execution"]];If[FailureQ[evaluations],Return[evaluations]];
  batches=Values[KeySort[state["SourceBatches"]]];
  sourceData=<|"SourceBindings"->Flatten[batches,1],
    "RegulatorExpansion"->state["RegulatorExpansion"]|>;
  bareMatrixElementFromValidatedData[sourceData,evaluations]
];
