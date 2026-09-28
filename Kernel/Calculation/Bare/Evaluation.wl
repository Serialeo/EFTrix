(* Bare collection evaluation, assembly and optional same-invocation
   diagnostics. Integration derives the internal operation plan from
   mathematical structure; Execution owns worker scheduling. *)
ClearAll[bareIntegralCollectionData,EvaluateBareIntegralCollection,
  EvaluateBareIntegralCollectionWithLedger, bareExecutionContext];

bareIntegralCollectionData[
  tasks_List,
  context_Association,
  retainSourceDataQ_:False,
  requestedWorkers_:1
] := Catch[Module[
  {
    check,sourceData,evaluationData,
    evaluations,bare,workers,inputs
  },

  check[value_,stage_] := If[
    !FreeQ[value,_Failure|$Failed|$Aborted],
    Throw[
      Failure[
        "BareIntegralCollectionReductionFailed",
        <|"Stage"->stage,"Cause"->value|>
      ],
      bareIntegralCollectionReductionTag
    ],
    value
  ];

  sourceData=bareSourceCollectionData[tasks,retainSourceDataQ];
  workers=check[
    executionWorkerCount[requestedWorkers],
    "ParallelWorkerCount"
  ];

  inputs=MapThread[integralTaskMathematicalInput,{tasks,sourceData["SourceBindings"]}];
  evaluations=check[integralExecuteCollection[inputs,context,workers],"IntegralPlanExecution"];
  inputs=.;

  evaluationData=bareEvaluationData[evaluations];
  evaluations=.;

  bare=check[
    bareMatrixElementFromValidatedData[
      sourceData,
      evaluationData
    ],
    "CompleteIntegratedBareMatrixElement"
  ];

  If[
    TrueQ[retainSourceDataQ],
    <|
      "BareMatrixElement"->bare,
      "SourceValidationData"->sourceData
    |>,
    bare
  ]
],bareIntegralCollectionReductionTag];

(* Runtime capabilities supplied for this invocation do not enter a saved
   mathematical remainder or replace its mathematical context. *)
bareExecutionContext[context_Association, execution_] :=
  If[! AssociationQ[execution] ||
      Complement[Keys[execution], {"IBPBackend", "AnalyticBackend"}] =!= {},
    Failure["InvalidBareExecution", <||>], Join[context, execution]];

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
  ledger=bareContributionLedgerFromValidatedData[
    data["SourceValidationData"],graphs];
  If[FailureQ[ledger],Return[ledger,Module]];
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
bareStreamState[] := <|"SourceBatches"-><||>,"CalculationTarget"->None,
  "Execution"->integralExecutionState[]|>;

bareStreamRegister[state_,tasks_List,cut_Integer] := Module[{data,packets},
  data=bareSourceCollectionData[tasks];
  state[["CalculationTarget"]]=data["CalculationTarget"];
  state[["SourceBatches"]]=Append[state["SourceBatches"],cut->data];
  packets=integralExecutionSourcePackets[state[["Execution"]],
    MapThread[integralTaskMathematicalInput,{tasks,data["SourceBindings"]}]];
  If[FailureQ[packets],Return[packets]];
  Join[#,<|"Stage"->"Admission","CutIndex"->cut|>]&/@packets
];

bareStreamFinish[state_Association] := Module[{batches,sourceData,evaluations},
  evaluations=integralExecutionFinish[state["Execution"]];If[FailureQ[evaluations],Return[evaluations]];
  batches=Values[KeySort[state["SourceBatches"]]];
  sourceData=Join[AssociationMap[Flatten[Lookup[batches,#],1]&,
    {"InputIDs","SourceTargets","SourceBindings"}],
    <|"CalculationTarget"->state["CalculationTarget"]|>];
  bareMatrixElementFromValidatedData[sourceData,bareEvaluationData[evaluations]]
];
