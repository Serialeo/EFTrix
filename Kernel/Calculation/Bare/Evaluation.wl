(* Exact integrated-Bare evaluation of a supplied source collection.

   This collection layer is named by its physical/mathematical target, not by
   any one integration algorithm. It dispatches only on explicit mathematical
   structure already present in IntegralTaskIR. Current real-emission support
   happens to use lower-level light-cone and Laplace/Fourier evaluators; those
   algorithm names remain below this orchestration boundary.

   Optional contribution records are built from evaluations produced in the
   same invocation. No evaluator is rerun for reporting. *)

ClearAll[
  bareIntegralEvaluationContext,
  bareIntegralTaskEvaluationUnit,
  bareIntegralEvaluatePreparedCutGroup,
  bareIntegralTwoCutCandidateQ,
  bareIntegralCollectionWork,
  bareIntegralSchedule,
  bareIntegralCollectionData,
  EvaluateBareIntegralCollection,
  EvaluateBareIntegralCollectionWithContributionRecords
];

(* The collection accepts explicit mathematical inputs but resolves only those
   used by the present source domains. No integration context is required for
   zero-variable tasks. A pure virtual dilation needs no light-cone frame. *)
bareIntegralEvaluationContext[context_Association,tasks_List] := Module[
  {allowed={"LightConeFrame","SquaredDistance"},realQ,virtualQ,frame,basis,shared=<||>,actions},
  If[Complement[Keys[context],allowed]=!={},
    Return[Failure["UnknownBareIntegralEvaluationContext",<|"Fields"->Complement[Keys[context],allowed]|>]]];
  realQ=AnyTrue[tasks,#[[2,"Integration","Variables"]]=!={} && #[[2,"Cut","Particles"]]=!={}&];
  virtualQ=AnyTrue[tasks,#[[2,"Integration","Variables"]]=!={} && #[[2,"Cut","Particles"]]==={}&];
  If[realQ || (virtualQ && KeyExistsQ[context,"LightConeFrame"]),
    If[!KeyExistsQ[context,"LightConeFrame"] || !AssociationQ[context["LightConeFrame"]],
      Return[Failure["BareScalarCoordinatesRequireLightConeFrame",<||>]]];
    frame=context["LightConeFrame"];
    basis=phaseSpaceLightConeBasisData[frame];
    If[FailureQ[basis],Return[basis]];
    AssociateTo[shared,"LightConeFrame"->frame]
  ];
  If[realQ,
    (* The selected scalar evaluator checks the requirements it consumes. *)
    AssociateTo[shared,"ScalarRequirements"->KeyTake[context,{"SquaredDistance"}]]
  ];
  If[virtualQ,
    actions={<|"Kind"->"Dilation"|>};
    If[KeyExistsQ[shared,"LightConeFrame"],
      actions=Join[actions,{
        <|"Kind"->"NullAnisotropicScaling","Basis"->frame,"FixedDirection"->basis["ProjectionDirection"]|>,
        <|"Kind"->"NullAnisotropicScaling","Basis"->frame,"FixedDirection"->basis["ConjugateDirection"]|>}]];
    AssociateTo[shared,"ScalingActions"->actions]
  ];
  shared
];

bareIntegralTaskEvaluationUnit[
  task_IntegralTaskIR,
  shared_Association
] := Catch[Module[
  {check, scalar, integrated, evaluation},
  check[value_, stage_] := If[
    ! FreeQ[value, _Failure | $Failed | $Aborted],
    Throw[
      Failure[
        "BareIntegralTaskEvaluationFailed",
        <|
          "SourceTaskID" -> task[[1]],
          "Stage" -> stage,
          "Cause" -> value
        |>
      ],
      bareIntegralTaskEvaluationTag
    ],
    value
  ];
  Which[
    task[[2, "Integration", "Variables"]] === {},
      evaluation = check[
        EvaluateZeroVariableIntegral[task],
        "ZeroVariableIntegral"
      ];
      evaluation,

    task[[2, "Cut", "Particles"]] === {},
      evaluation = check[
        EvaluateDomainScalingIntegral[task, shared["ScalingActions"]],
        "FullVirtualHomogeneity"
      ];
      evaluation,

    True,
      scalar = check[
        BuildLightConeScalarKernel[task, shared["LightConeFrame"]],
        "ScalarCoordinates"
      ];
      Which[
        scalar[[2, "CutCount"]] === 1 &&
          MemberQ[{0, 1}, scalar[[2, "LoopCount"]]],
          If[
            scalar[[2, "LoopCount"]] === 1,
            scalar = check[
              IntegrateNullEikonalLoop[scalar],
              "VirtualLoopIntegration"
            ]
          ];
          integrated = check[
            EvaluateSingleCutLaplaceIntegral[
              scalar,
              shared["ScalarRequirements"]
            ],
            "ExactOneRealBareIntegration"
          ];
          integrated,

        True,
          Failure[
            "UnsupportedBareIntegralCollectionDomain",
            <|"SourceTask" -> task|>
          ]
      ]
  ]
],bareIntegralTaskEvaluationTag];

bareIntegralEvaluatePreparedCutGroup[
  group_Association
] := Module[{evaluation},
  evaluation = twoCutLaplaceEvaluationFromPrepared[group];
  If[
    FreeQ[evaluation, _Failure | $Failed | $Aborted],
    evaluation,
    Failure[
      "BareIntegralCutGroupEvaluationFailed",
      <|"Cause" -> evaluation|>
    ]
  ]
];

bareIntegralTwoCutCandidateQ[task_IntegralTaskIR] :=
  Length[task[[2,"Cut","Particles"]]]===2 && task[[2,"Integration","Variables"]]=!={} &&
    FreeQ[Lookup[task[[2,"Integration","Variables"]],"Role"],"Integration"];

bareIntegralCollectionWork[packet_Association,shared_Association] := Module[
  {value,scalar,group},
  value=Switch[packet["Kind"],
    "Task",bareIntegralTaskEvaluationUnit[packet["Task"],shared],
    "Admission",
      scalar=BuildLightConeScalarKernel[packet["Task"],shared["LightConeFrame"]];
      If[FailureQ[scalar],Return[scalar]];
      twoCutLaplaceSourceContext[scalar,shared["ScalarRequirements"]],
    "Group",
      group=twoCutLaplacePreparedGroup[packet["Entries"]];
      If[FailureQ[group],Return[group]];
      bareIntegralEvaluatePreparedCutGroup[group],
    _,Failure["UnknownBareIntegralWorkKind",<||>]];
  If[!FreeQ[value,_Failure|$Failed|$Aborted],
    Failure["BareIntegralWorkFailed",<|"Kind"->packet["Kind"],"Cause"->value|>],
    <|"Kind"->packet["Kind"],"Value"->value|>]
];

(* Light classification only. Independent admission and integration compete
   in one queue. Complete two-cut classes are enqueued after every candidate
   has been admitted, so no cancellation class is silently split. *)
bareIntegralSchedule[tasks_List,shared_Association,sourceData_Association,workers_Integer] := Module[
  {units,expected=<||>,prepared=<||>,evaluations=<||>,remaining,nextID=Length[tasks],nextItems={},
   prepare,accept,enqueue,worker,run,groups,records,ids,workBindings},
  units=AssociationThread[Range[Length[tasks]],MapIndexed[Function[{task,index},
    <|"Kind"->If[bareIntegralTwoCutCandidateQ[task],"Admission","Task"],
      "SourceIndices"->{First[index]},"Task"->task|>],tasks]];
  workBindings=Map[KeyTake[#,{"Kind","SourceIndices"}]&,units];
  remaining=Count[Lookup[Values[units],"Kind"],"Admission"];
  prepare=Function[{index,id},Module[{packet=units[id]},
    KeyDropFrom[units,id];AssociateTo[expected,index->KeyTake[packet,{"Kind","SourceIndices"}]];packet]];
  accept=Function[{index,response},Module[{binding=expected[index],indices,value,entryBinding},
    If[!AssociationQ[response] || !KeyExistsQ[response,"Value"] ||
        Lookup[response,"Kind",None]=!=binding["Kind"],
      Return[Failure["BareIntegralResponseBindingMismatch",<||>],Module]];
    indices=binding["SourceIndices"];value=response["Value"];
    If[binding["Kind"]==="Admission",
      If[!AssociationQ[value] || !AssociationQ[Lookup[value,"Context",None]] ||
          !AssociationQ[Lookup[value["Context"],"Data",None]] || !KeyExistsQ[value,"SummationKey"],
        Return[Failure["BareIntegralAdmissionResultRequired",<||>],Module]];
      entryBinding=Lookup[value["Context"]["Data"],"SourceBinding",None];
      If[entryBinding=!=sourceData["SourceBindings"][[First[indices]]],
        Return[Failure["BareIntegralAdmissionSourceMismatch",<||>],Module]];
      AssociateTo[prepared,First[indices]->value];remaining--;
      If[remaining===0,
        groups=GatherBy[Normal[KeySort[prepared]],Last[#]["SummationKey"]&];
        records=Map[Function[group,<|"Kind"->"Group","SourceIndices"->(First/@group),
          "Entries"->(Last/@group)|>],groups];
        ids=Range[nextID+1,nextID+Length[records]];
        AssociateTo[workBindings,AssociationThread[ids,
          KeyTake[#,{"Kind","SourceIndices"}]&/@records]];
        AssociateTo[units,AssociationThread[ids,records]];nextID+=Length[records];nextItems=ids;
        prepared=<||>;groups=.;records=.;ids=.],
      If[!MatchQ[value,BareIntegralEvaluationIR[_,_Association]] ||
          Lookup[value[[2]],"Sources",None]=!=sourceData["SourceBindings"][[indices]],
        Return[Failure["BareIntegralEvaluationSourceMismatch",<||>],Module]];
      AssociateTo[evaluations,index->value]
    ];
    KeyDropFrom[expected,index];Null]];
  enqueue=Function[{index,value},With[{ready=nextItems},nextItems={};ready]];
  worker=With[{sharedData=shared},Function[packet,bareIntegralCollectionWork[packet,sharedData]]];
  run=executionRunBoundedQueue[Range[Length[tasks]],worker,workers,prepare,accept,
    <|"UseWorkers"->(workers>1),"Enqueue"->enqueue|>];
  If[FailureQ[run],Return[Failure["BareIntegralSchedulingIncomplete",<|
    "Cause"->run,"WorkBindings"->workBindings,"SourceIDs"->sourceData["InputIDs"],
    "RemainingAdmissionCount"->remaining,
    "CompletedEvaluationWorkIndices"->Keys[evaluations]|>]]];
  If[remaining=!=0 || prepared=!=<||> || expected=!=<||> || units=!=<||>,
    Return[Failure["BareIntegralWorkCoverageIncomplete",<||>]]];
  Values[KeySort[evaluations]]
];

bareIntegralCollectionData[
  tasks_List,
  context_Association,
  retainEvaluationDataQ_:False,
  requestedWorkers_:1
] := Catch[Module[
  {
    check,sourceData,evaluationData,coverageCheck,
    evaluations,bare,workers,shared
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
    bareSourceCollectionData[tasks],
    "SourceValidation"
  ];
  workers=check[
    executionWorkerCount[requestedWorkers],
    "ParallelWorkerCount"
  ];

  shared=check[
    bareIntegralEvaluationContext[context,tasks],
    "EvaluationContext"
  ];
  evaluations=check[bareIntegralSchedule[tasks,shared,sourceData,workers],"IntegralScheduling"];
  shared=.;

  evaluationData=check[
    bareEvaluationValidationData[evaluations],
    "EvaluationValidation"
  ];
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

Options[EvaluateBareIntegralCollectionWithContributionRecords] =
  Options[EvaluateBareIntegralCollection];

EvaluateBareIntegralCollectionWithContributionRecords[
  tasks_List,
  cuts_List,
  bornCuts_,
  context_Association,
  OptionsPattern[]
] := Module[{data,records},
  data=bareIntegralCollectionData[
    tasks,
    context,
    True,
    OptionValue["ParallelWorkers"]
  ];
  If[FailureQ[data],Return[data,Module]];

  records=bareContributionRecordsFromValidatedData[
    data["SourceValidationData"],
    data["EvaluationValidationData"],
    cuts,
    bornCuts
  ];
  (* Diagnostic failure must not discard a completed compact Bare object.
     In particular a sum spanning graphs has no separate per-graph result. *)

  <|
    "BareMatrixElement"->data["BareMatrixElement"],
    "ContributionRecords"->records
  |>
];

EvaluateBareIntegralCollectionWithContributionRecords[
  tasks_List,
  cuts_List,
  context_Association,
  OptionsPattern[]
] := EvaluateBareIntegralCollectionWithContributionRecords[
  tasks,
  cuts,
  None,
  context,
  "ParallelWorkers" -> OptionValue["ParallelWorkers"]
];

EvaluateBareIntegralCollection[___] :=
  Failure[
    "IntegralSourcesAndExplicitEvaluationContextRequired",
    <|
      "AllowedContextKeys"->{"LightConeFrame","SquaredDistance"}
    |>
  ];

EvaluateBareIntegralCollectionWithContributionRecords[___] :=
  Failure[
    "IntegralSourcesCutsOptionalBornAndEvaluationContextRequired",
    <|
      "AllowedContextKeys"->{"LightConeFrame","SquaredDistance"}
    |>
  ];
