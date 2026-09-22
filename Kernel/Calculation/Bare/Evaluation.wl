(* Bare target validation, complete-source coverage, assembly and optional
   same-invocation diagnostics. Integration derives the internal operation plan
   and its mathematical grouping; Execution owns worker scheduling. *)
ClearAll[bareIntegralCollectionData,EvaluateBareIntegralCollection,
  EvaluateBareIntegralCollectionWithLedger];

bareIntegralCollectionData[
  tasks_List,
  context_Association,
  retainEvaluationDataQ_:False,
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
    bareSourceCollectionData[tasks,retainEvaluationDataQ],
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
    TrueQ[retainEvaluationDataQ],
    <|
      "BareMatrixElement"->bare,
      "SourceValidationData"->sourceData,
      "EvaluationValidationData"->evaluationData
    |>,
    bare
  ]
],bareIntegralCollectionReductionTag];

Options[EvaluateBareIntegralCollection] = {
  "ParallelWorkers" -> 1
};

EvaluateBareIntegralCollection[result_BareIntegralAssemblyResult,OptionsPattern[]] := Module[{check},
  check=bareAssemblyResultCheck[result,False];If[FailureQ[check],Return[check]];
  bareIntegralCollectionData[result[[1,"IntegralTasks"]],result[[1,"IntegrationContext"]],
    False,OptionValue["ParallelWorkers"]]
];

EvaluateBareIntegralCollection[
  tasks_List,
  context_Association,
  OptionsPattern[]
] := bareIntegralCollectionData[
  tasks,
  context,
  False,
  OptionValue["ParallelWorkers"]
];

Options[EvaluateBareIntegralCollectionWithLedger] =
  Options[EvaluateBareIntegralCollection];

EvaluateBareIntegralCollectionWithLedger[
  tasks_List,
  cuts_List,
  bornCuts_,
  context_Association,
  OptionsPattern[]
] := Module[{data,ledger},
  data=bareIntegralCollectionData[
    tasks,
    context,
    True,
    OptionValue["ParallelWorkers"]
  ];
  If[FailureQ[data],Return[data,Module]];

  ledger=bareContributionLedgerFromValidatedData[
    data["SourceValidationData"],
    data["EvaluationValidationData"],
    cuts,
    bornCuts
  ];
  (* The ledger owns grouped results separately from per-cut topology. A
     diagnostic failure still cannot discard a completed compact Bare. *)

  <|
    "BareMatrixElement"->data["BareMatrixElement"],
    "ContributionLedger"->ledger
  |>
];

EvaluateBareIntegralCollectionWithLedger[
  tasks_List,
  cuts_List,
  context_Association,
  OptionsPattern[]
] := EvaluateBareIntegralCollectionWithLedger[
  tasks,
  cuts,
  None,
  context,
  "ParallelWorkers" -> OptionValue["ParallelWorkers"]
];

EvaluateBareIntegralCollection[___] :=
  Failure["IntegralSourcesAndMathematicalContextRequired",<||>];
EvaluateBareIntegralCollectionWithLedger[___] :=
  Failure["IntegralSourcesCutsOptionalBornAndMathematicalContextRequired",<||>];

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
