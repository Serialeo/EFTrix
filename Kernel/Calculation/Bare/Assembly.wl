(* Exact source coverage and arithmetic at the integrated Bare boundary.
   This module selects no integration method and performs no regulator limit,
   asymptotic expansion, Laurent expansion, subtraction or renormalization.
   Completeness means that every supplied current Bare source task is covered
   exactly once by a fully integrated regulator-dependent contribution. *)

ClearAll[
  bareTaskCollectionValidationData,
  bareSourceCollectionCheck,
  bareSourceCollectionData,
  bareEvaluationValidationData,
  bareCheckEvaluationSourceCoverage,
  bareIntegralEvaluationQ,
  bareMatrixElementData,
  bareMatrixElementFromValidatedData,
  AssembleBareMatrixElement
];

(* Validate the target before doing any integration. Completeness of graph
   enumeration remains the source builder's obligation, not a list heuristic. *)
bareSourceCollectionCheck[tasks_List] := Module[
  {targets,problems,metadata,orders},
  targets=#[[2,"CalculationTarget"]]&/@tasks;
  If[
    tasks==={} ||
      !SameQ@@targets ||
      Lookup[First[targets],"Stage",None]=!="Bare" ||
      Lookup[
        First[targets],
        "Renormalization",
        Missing["NotSpecified"]
      ]=!=None,
    Return[
      bareEvaluationFailure[
        "CommonBareCalculationTargetRequired"
      ]
    ]
  ];

  metadata=
    #[[2,"ContributionIdentity","ContributionMetadata"]]&/@tasks;
  If[
    !AllTrue[tasks,#[[2,"RegionExpansion"]]===None&] ||
      !AllTrue[
        metadata,
        Lookup[#,"SubtractionRegion",None]==="None"&
      ],
    Return[
      bareEvaluationFailure[
        "UnsubtractedBareSourcesRequired"
      ]
    ]
  ];

  orders=Lookup[metadata,"PerturbativeOrder",None];
  If[
    !AllTrue[orders,AssociationQ] ||
      !SameQ@@(KeySort/@orders),
    Return[
      bareEvaluationFailure[
        "CommonBarePerturbativeOrderRequired"
      ]
    ]
  ];

  problems=#[[2,"ContributionIdentity","ProblemID"]]&/@tasks;
  If[
    !SameQ@@problems,
    Return[
      bareEvaluationFailure[
        "CommonBareSourceProblemRequired"
      ]
    ]
  ];

  True
];

(* Structural validation is intentionally separated from the Bare target
   boundary.  The ledger also consumes current IntegralTaskIR objects, but it
   may need to report explicitly tagged subtraction regions.  A caller that
   already holds this transient validation data must not validate the same
   task collection again. *)
bareTaskCollectionValidationData[tasks_List] := Module[
  {validated,failure,inputIDs},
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

  <|
    "Tasks"->tasks,
    "InputIDs"->inputIDs,
    "SourceBindings"->(bareEvaluationSourceBinding/@tasks)
  |>
];

bareTaskCollectionValidationData[_] :=
  bareEvaluationFailure[
    "NonemptyExplicitIntegralTaskCollectionRequired"
  ];

bareSourceCollectionData[tasks_List] := Module[
  {validated,boundary,targets},
  validated=bareTaskCollectionValidationData[tasks];
  If[FailureQ[validated],Return[validated,Module]];

  boundary=bareSourceCollectionCheck[tasks];
  If[FailureQ[boundary],Return[boundary,Module]];

  targets=#[[2,"CalculationTarget"]]&/@tasks;
  Join[
    validated,
    <|"CalculationTarget"->First[targets]|>
  ]
];

bareSourceCollectionData[_] :=
  bareEvaluationFailure[
    "NonemptyExplicitIntegralTaskCollectionRequired"
  ];

(* Evaluation validation and source-chain reconstruction are likewise done
   once.  The final Bare assembler and optional contribution ledger reuse the
   returned content bindings rather than transporting/rebuilding source trees. *)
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
  If[
    !FreeQ[sourceLists,_Failure] || !AllTrue[sourceLists,ListQ],
    Return[
      bareEvaluationFailure[
        "IntegralEvaluationSourcesUnresolved",
        <|"Sources"->sourceLists|>
      ],
      Module
    ]
  ];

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
    tasks,inputIDs,sourceLists,sources,resultIDs,inputOrdering,resultOrdering,targets,targetByID
  },
  tasks=sourceData["Tasks"];
  inputIDs=sourceData["InputIDs"];
  sourceLists=evaluationData["SourceBindings"];

  sources=Flatten[sourceLists,1];
  resultIDs=Lookup[sources,"ID"];
  If[
    !DuplicateFreeQ[resultIDs] ||
      Length[resultIDs]=!=Length[inputIDs] ||
      Sort[resultIDs]=!=Sort[inputIDs],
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

  targetByID=AssociationThread[inputIDs,(#[[2,"CalculationTarget"]]&/@tasks)];
  targets=Map[Function[bindings,
    (targetByID[[Key[#["ID"]]]]&)/@bindings],sourceLists];
  If[!And@@MapThread[SameQ[##]&,
      {Lookup[#[[2]],"CalculationTarget"]&/@evaluationData["Evaluations"],First/@targets}] ||
      !AllTrue[targets,SameQ@@#&],
    Return[bareEvaluationFailure["IntegralCollectionTargetMismatch"],Module]];

  inputOrdering=Ordering[inputIDs];
  resultOrdering=Ordering[resultIDs];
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

bareIntegralEvaluationQ[
  BareIntegralEvaluationIR[_,d_Association]
] :=
  Lookup[d,"BareRegulatorStatus",None]==="Retained" &&
  MatchQ[Lookup[d,"CalculationTarget",None],_Association] &&
  Lookup[d["CalculationTarget"],"Stage",None]==="Bare" &&
  Lookup[
    d["CalculationTarget"],
    "Renormalization",
    Missing["NotSpecified"]
  ]===None &&
  KeyExistsQ[d,"Expression"] &&
  completedAnalyticExpressionQ[d["Expression"]];

bareIntegralEvaluationQ[_] := False;

bareMatrixElementData[
  sourceData_Association,
  evaluationData_Association
] := Module[
  {evaluations,result,target},

  target=sourceData["CalculationTarget"];
  evaluations=evaluationData["Evaluations"];

  If[
    !AllTrue[evaluations,bareIntegralEvaluationQ],
    Return[
      bareEvaluationFailure[
        "IntegratedBareContributionRequired",
        <|
          "EvaluationKinds"->
            (Lookup[
              #[[2]],
              "EvaluationKind",
              None
            ]&/@evaluations)
        |>
      ],
      Module
    ]
  ];

  result=canonicalizeIR[
    IRSum[
      #[[2,"Expression"]]&/@evaluations
    ]
  ];

  If[
    !completedAnalyticExpressionQ[result],
    Return[
      bareEvaluationFailure[
        "BareMatrixElementContainsUnevaluatedIntegral"
      ],
      Module
    ]
  ];

  <|
    "Expression"->result,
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
