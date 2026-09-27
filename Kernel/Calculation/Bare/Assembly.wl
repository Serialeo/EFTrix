(* Exact source coverage and arithmetic at the integrated Bare boundary.
   This module selects no integration method and performs no regulator limit,
   asymptotic expansion, Laurent expansion, subtraction or renormalization.
   Completeness means that every supplied current Bare source task is covered
   exactly once by a fully integrated regulator-dependent contribution. *)

ClearAll[
  bareTaskCollectionValidationData, bareTaskCollectionData, bareProducedSourceCollectionData,
  bareSourceBoundary,
  bareSourceCollectionCheck,
  bareSourceCollectionData,
  bareEvaluationValidationData,
  bareCheckEvaluationSourceCoverage,
  bareMatrixElementData,
  bareMatrixElementFromValidatedData,
  AssembleBareMatrixElement
];

(* Validate the target before doing any integration. Completeness of graph
   enumeration remains the source builder's obligation, not a list heuristic. *)
bareSourceBoundary[task_IntegralTaskIR] := Module[
  {target=task[[2,"CalculationTarget"]],metadata=task[[2,"ContributionIdentity","ContributionMetadata"]],order},
  If[Lookup[target,"Stage",None]=!="Bare" || Lookup[target,"Renormalization",Missing["NotSpecified"]]=!=None,
    Return[bareEvaluationFailure["CommonBareCalculationTargetRequired"]]];
  If[task[[2,"RegionExpansion"]]=!=None || Lookup[metadata,"SubtractionRegion",None]=!="None",
    Return[bareEvaluationFailure["UnsubtractedBareSourcesRequired"]]];
  order=Lookup[metadata,"PerturbativeOrder",None];
  If[!AssociationQ[order],Return[bareEvaluationFailure["CommonBarePerturbativeOrderRequired"]]];
  <|"CalculationTarget"->target,"PerturbativeOrder"->KeySort[order],
    "ProblemSignature"->task[[2,"ContributionIdentity","ProblemSignature"]]|>
];

bareSourceCollectionCheck[tasks_List] := Module[{boundaries,failure},
  If[tasks==={},Return[bareEvaluationFailure["CommonBareCalculationTargetRequired"]]];
  boundaries=bareSourceBoundary/@tasks;failure=SelectFirst[boundaries,FailureQ,None];
  If[FailureQ[failure],Return[failure]];
  If[!SameQ@@boundaries,Return[bareEvaluationFailure["CommonBareSourceBoundaryRequired"]]];True
];

(* Structural validation is intentionally separated from the Bare target
   boundary.  The ledger also consumes current IntegralTaskIR objects, but it
   may need to report explicitly tagged subtraction regions.  A caller that
   already holds this transient validation data must not validate the same
   task collection again. *)
bareTaskCollectionValidationData[tasks_List,retainTasks_:True] := Module[
  {validated,failure},
  If[
    tasks==={} || !AllTrue[tasks,MatchQ[#,_IntegralTaskIR]&],
    Return[
      bareEvaluationFailure[
        "NonemptyExplicitIntegralTaskCollectionRequired"
      ],
      Module
    ]
  ];

  validated=ValidateIntegralTaskIR/@tasks;
  failure=SelectFirst[validated,FailureQ,None];
  If[FailureQ[failure],Return[failure,Module]];

  bareTaskCollectionData[tasks,retainTasks]
];

(* Same-invocation producers already validated each task. This extraction owns
   the one content binding; collection identity and target checks still run. *)
bareTaskCollectionData[tasks_List,retainTasks_] := Module[{inputIDs},
  inputIDs=First/@tasks;
  If[
    !DuplicateFreeQ[inputIDs],
    Return[
      bareEvaluationFailure[
        "DuplicateCollectionInputIdentity"
      ],
      Module
    ]
  ];

  Join[<|"InputIDs"->inputIDs,
    "SourceTargets"->(#[[2,"CalculationTarget"]]&/@tasks),
    "SourceBindings"->(bareEvaluationSourceBinding/@tasks)|>,
    If[TrueQ[retainTasks],<|"Tasks"->tasks|>,<||>]]
];

bareTaskCollectionValidationData[_] :=
  bareEvaluationFailure[
    "NonemptyExplicitIntegralTaskCollectionRequired"
  ];

bareSourceCollectionData[tasks_List,retainTasks_:False] := Module[
  {validated,boundary,targets},
  validated=bareTaskCollectionValidationData[tasks,retainTasks];
  If[FailureQ[validated],Return[validated,Module]];

  boundary=bareSourceCollectionCheck[tasks];
  If[FailureQ[boundary],Return[boundary,Module]];

  targets=#[[2,"CalculationTarget"]]&/@tasks;
  Join[
    validated,
    <|"CalculationTarget"->First[targets]|>
  ]
];

bareProducedSourceCollectionData[tasks_List] := Module[{data,boundary},
  data=bareTaskCollectionData[tasks,False];If[FailureQ[data],Return[data]];
  boundary=bareSourceCollectionCheck[tasks];If[FailureQ[boundary],Return[boundary]];
  Join[data,<|"CalculationTarget"->First[tasks][[2,"CalculationTarget"]]|>]
];

bareSourceCollectionData[_] :=
  bareEvaluationFailure[
    "NonemptyExplicitIntegralTaskCollectionRequired"
  ];

(* This terminal collection pass validates each evaluation and extracts its
   current bindings for assembly and optional ledger use. Pipeline contracts
   may already have validated these evaluations at their producing boundary. *)
bareEvaluationValidationData[evaluations_List] := Module[
  {validated,failure,sourceLists},
  If[
    evaluations==={} ||
      !AllTrue[evaluations,MatchQ[#,_BareIntegralEvaluationIR]&],
    Return[
      bareEvaluationFailure[
        "NonemptyExplicitAnalyticEvaluationCollectionRequired"
      ],
      Module
    ]
  ];

  validated=ValidateBareIntegralEvaluationIR/@evaluations;
  failure=SelectFirst[validated,FailureQ,None];
  If[FailureQ[failure],Return[failure,Module]];

  sourceLists=#[[2,"Sources"]]&/@evaluations;
  <|
    "Evaluations"->evaluations,
    "SourceBindings"->sourceLists
  |>
];

bareEvaluationValidationData[_] :=
  bareEvaluationFailure[
    "NonemptyExplicitAnalyticEvaluationCollectionRequired"
  ];

bareCheckEvaluationSourceCoverage[
  sourceData_Association,
  evaluationData_Association
] := Module[
  {
    inputIDs,sourceLists,sources,resultIDs,inputOrdering,resultOrdering,targets,targetByID
  },
  inputIDs=sourceData["InputIDs"];
  sourceLists=evaluationData["SourceBindings"];

  sources=Flatten[sourceLists,1];
  resultIDs=Lookup[sources,"ID"];
  inputOrdering=Ordering[inputIDs];
  resultOrdering=Ordering[resultIDs];
  If[
    !DuplicateFreeQ[resultIDs] ||
      Length[resultIDs]=!=Length[inputIDs] ||
      resultIDs[[resultOrdering]]=!=inputIDs[[inputOrdering]],
    Return[
      bareEvaluationFailure[
        "IntegralCollectionCoverageMismatch",
        <|
          "ExpectedIDs"->inputIDs,
          "EvaluatedIDs"->resultIDs
        |>
      ],
      Module
    ]
  ];

  targetByID=AssociationThread[inputIDs,sourceData["SourceTargets"]];
  targets=Map[Function[bindings,
    (targetByID[[Key[#["ID"]]]]&)/@bindings],sourceLists];
  If[!And@@MapThread[SameQ[##]&,
      {Lookup[#[[2]],"CalculationTarget"]&/@evaluationData["Evaluations"],First/@targets}] ||
      !AllTrue[targets,SameQ@@#&],
    Return[bareEvaluationFailure["IntegralCollectionTargetMismatch"],Module]];

  If[
    sources[[resultOrdering]]=!=sourceData["SourceBindings"][[inputOrdering]],
    Return[
      bareEvaluationFailure[
        "IntegralCollectionSourceContentMismatch"
      ],
      Module
    ]
  ];

  True
];

bareMatrixElementData[
  sourceData_Association,
  evaluationData_Association
] := Module[
  {evaluations,result,target,analyticContext},

  target=sourceData["CalculationTarget"];
  evaluations=evaluationData["Evaluations"];

  result=canonicalizeIR[
    IRSum[
      #[[2,"Expression"]]&/@evaluations
    ]
  ];

  If[
    !completedFamilyIntegralExpressionQ[result],
    Return[
      bareEvaluationFailure[
        "BareMatrixElementContainsUnevaluatedIntegral"
      ],
      Module
    ]
  ];

  analyticContext=bareMergeAnalyticContexts[#[[2,"AnalyticContext"]]&/@evaluations];
  If[FailureQ[analyticContext],Return[analyticContext]];
  <|
    "Expression"->result,
    "AnalyticContext"->analyticContext,
    "BareRegulatorStatus"->"Retained",
    "CalculationTarget"->target
  |>
];

bareMatrixElementFromValidatedData[
  sourceData_Association,
  evaluationData_Association
] := Module[{data},
  data=bareMatrixElementData[
    sourceData,
    evaluationData
  ];
  If[
    FailureQ[data],
    data,
    BareMatrixElementIR[
      "IntegratedBareMatrixElement",
      data
    ]
  ]
];

AssembleBareMatrixElement[
  tasks_List,
  evaluations_List
] := Module[{sourceData,evaluationData,coverageCheck},
  sourceData=bareSourceCollectionData[tasks];
  If[FailureQ[sourceData],Return[sourceData,Module]];
  evaluationData=bareEvaluationValidationData[evaluations];
  If[FailureQ[evaluationData],Return[evaluationData,Module]];
  coverageCheck=bareCheckEvaluationSourceCoverage[
    sourceData,
    evaluationData
  ];
  If[FailureQ[coverageCheck],Return[coverageCheck,Module]];
  bareMatrixElementFromValidatedData[
    sourceData,
    evaluationData
  ]
];

AssembleBareMatrixElement[___] :=
  bareEvaluationFailure[
    "TaskAndEvaluationListsRequired"
  ];
