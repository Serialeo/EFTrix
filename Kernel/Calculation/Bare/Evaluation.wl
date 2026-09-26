(* Bare target validation, complete-source coverage, assembly and optional
   same-invocation diagnostics. Integration derives the internal operation plan
   from mathematical structure; Execution owns worker scheduling. *)
ClearAll[bareIntegralCollectionData,EvaluateBareIntegralCollection,
  EvaluateBareIntegralCollectionWithLedger, bareExecutionContext];

bareIntegralCollectionData[
  tasks_List,
  context_Association,
  retainSourceDataQ_:False,
  requestedWorkers_:1
] := Catch[Module[
  {
    check,sourceData,evaluationData,coverageCheck,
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

  sourceData=check[
    bareSourceCollectionData[tasks,retainSourceDataQ],
    "SourceValidation"
  ];
  workers=check[
    executionWorkerCount[requestedWorkers],
    "ParallelWorkerCount"
  ];

  inputs=MapThread[integralTaskMathematicalInput,{tasks,sourceData["SourceBindings"]}];
  evaluations=check[integralExecuteCollection[inputs,context,workers],"IntegralPlanExecution"];
  inputs=.;

  evaluationData=check[
    bareEvaluationValidationData[evaluations],
    "EvaluationValidation"
  ];
  evaluations=.;
  coverageCheck=check[
    bareCheckEvaluationSourceCoverage[sourceData,evaluationData],
    "SourceCoverage"
  ];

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

EvaluateBareIntegralCollection[result_BareIntegralAssemblyResult,OptionsPattern[]] := Module[{check,context},
  check=bareAssemblyResultCheck[result,False];If[FailureQ[check],Return[check]];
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
   cut projects its validated tasks before Admission dispatch. Final assembly
   reuses the registered bindings. *)
ClearAll[bareStreamState,bareStreamRegister,
  bareStreamFinish];
SetAttributes[bareStreamRegister,HoldFirst];
bareStreamState[] := <|"SourceBatches"-><||>,"SourceIDs"-><||>,"Boundary"->None,
  "Execution"->integralExecutionState[]|>;

bareStreamRegister[state_,tasks_List,cut_Integer] := Module[{data,boundary,packets},
  data=bareProducedSourceCollectionData[tasks];If[FailureQ[data],Return[data]];
  boundary=bareSourceBoundary[First[tasks]];
  If[state["Boundary"]=!=None && state["Boundary"]=!=boundary,
    Return[bareEvaluationFailure["CommonBareSourceBoundaryRequired"]]];
  If[AnyTrue[data["InputIDs"],KeyExistsQ[state["SourceIDs"],#]&],
    Return[bareEvaluationFailure["DuplicateCollectionInputIdentity"]]];
  state[["Boundary"]]=boundary;
  state[["SourceIDs"]]=Join[state["SourceIDs"],AssociationThread[data["InputIDs"],ConstantArray[True,Length[tasks]]]];
  state[["SourceBatches"]]=Append[state["SourceBatches"],cut->data];
  packets=integralExecutionSourcePackets[state[["Execution"]],
    MapThread[integralTaskMathematicalInput,{tasks,data["SourceBindings"]}]];
  If[FailureQ[packets],Return[packets]];
  Join[#,<|"Stage"->"Admission","CutIndex"->cut|>]&/@packets
];

bareStreamFinish[state_Association] := Module[{batches,sourceData,evaluations,evaluationData,coverage},
  If[!TrueQ[state["Execution"]["SourceComplete"]] || state["Execution"]["PendingAdmissions"]=!=<||> || state["SourceBatches"]===<||>,
    Return[Failure["BareStreamSourceCoverageIncomplete",<||>]]];
  evaluations=integralExecutionFinish[state["Execution"]];If[FailureQ[evaluations],Return[evaluations]];
  batches=Values[KeySort[state["SourceBatches"]]];
  sourceData=Join[AssociationMap[Flatten[Lookup[batches,#],1]&,
    {"InputIDs","SourceTargets","SourceBindings"}],
    <|"CalculationTarget"->state["Boundary"]["CalculationTarget"]|>];
  evaluationData=bareEvaluationValidationData[evaluations];If[FailureQ[evaluationData],Return[evaluationData]];
  coverage=bareCheckEvaluationSourceCoverage[sourceData,evaluationData];If[FailureQ[coverage],Return[coverage]];
  bareMatrixElementFromValidatedData[sourceData,evaluationData]
];
