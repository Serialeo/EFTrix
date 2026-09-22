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
    evaluations,bare,workers,inputs,preparation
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
  preparation=check[integralCollectionPreparation[tasks,inputs,context],"IntegrationPreparation"];
  inputs=.;
  evaluations=check[integralExecuteCollection[preparation,sourceData["SourceBindings"],workers],
    "IntegralPlanExecution"];
  preparation=.;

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
   cut still sends its tasks in Admission packets; workers consume them into
   mathematical inputs. Final assembly reuses the registered bindings. *)
ClearAll[bareStreamState,bareStreamRegister,bareStreamAdmit,bareStreamClose,
  bareStreamFinish,CalculateBareMatrixElement];
SetAttributes[{bareStreamRegister,bareStreamAdmit,bareStreamClose},HoldFirst];
bareStreamState[] := <|"SourceBatches"-><||>,"SourceIDs"-><||>,"Boundary"->None,
  "NextSource"->0,"PendingAdmissions"->0,"SourceComplete"->False,
  "Execution"->integralExecutionState[]|>;

bareStreamRegister[state_,tasks_List,cut_Integer] := Module[{data,boundary,indices,packets},
  data=bareSourceCollectionData[tasks];If[FailureQ[data],Return[data]];
  boundary=bareSourceBoundary[First[tasks]];
  If[state["Boundary"]=!=None && state["Boundary"]=!=boundary,
    Return[bareEvaluationFailure["CommonBareSourceBoundaryRequired"]]];
  If[AnyTrue[data["InputIDs"],KeyExistsQ[state["SourceIDs"],#]&],
    Return[bareEvaluationFailure["DuplicateCollectionInputIdentity"]]];
  state[["Boundary"]]=boundary;
  state[["SourceIDs"]]=Join[state["SourceIDs"],AssociationThread[data["InputIDs"],ConstantArray[True,Length[tasks]]]];
  indices=Range[state["NextSource"]+1,state["NextSource"]+Length[tasks]];
  state[["NextSource"]]+=Length[tasks];state[["PendingAdmissions"]]+=Length[tasks];
  state[["SourceBatches"]]=Append[state["SourceBatches"],cut->data];
  MapThread[Function[{i,task,binding},<|"Stage"->"Admission","CutIndex"->cut,
    "SourceIndices"->{i},"Input"->task,"SourceBinding"->binding|>],
    {indices,tasks,data["SourceBindings"]}]
];

bareStreamAdmit[state_,index_Integer,binding_Association,entry_Association] := Module[{ready},
  ready=integralExecutionRegister[state[["Execution"]],entry,index,binding];
  If[FailureQ[ready],Return[ready]];
  state[["PendingAdmissions"]]--;ready
];

bareStreamClose[state_] := If[TrueQ[state["SourceComplete"]] && state["PendingAdmissions"]===0 &&
    !TrueQ[state["Execution"]["Closed"]],integralExecutionClose[state[["Execution"]]],{}];

bareStreamFinish[state_Association] := Module[{batches,sourceData,evaluations,evaluationData,coverage},
  If[!TrueQ[state["SourceComplete"]] || state["PendingAdmissions"]=!=0 || state["SourceBatches"]===<||>,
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

Options[CalculateBareMatrixElement]={"ParallelWorkers"->1,"CliffordBackend"->None};
CalculateBareMatrixElement[declaration_Association,qgraf_QGRAFBackend,context_Association,OptionsPattern[]] :=
  If[Complement[Keys[context],{"LightConeFrame","SquaredDistance"}]=!={},
    Failure["UnsupportedIntegrationContext",<|"Fields"->Keys[context]|>],
    bareRunRequest[declaration,qgraf,OptionValue["ParallelWorkers"],OptionValue["CliffordBackend"],False,context]];
CalculateBareMatrixElement[___] := Failure["PhysicalDeclarationGraphBackendAndIntegrationContextRequired",<||>];
