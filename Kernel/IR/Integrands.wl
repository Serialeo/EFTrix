(* Structural contract and validation for atomic momentum-space bare integrands.
   This layer validates declared IR structure only; it never infers physics from
   process names, graph numbers, EFT names, loop order, or stored results. *)

ClearAll[
  bareIntegrandRequiredKeys,
  bareIntegrandRemovedKeys,
  bareIntegrandFailure,
  bareIntegrandInvalidSentinelQ,
  bareIntegrandUnresolvedAssignmentQ,
  bareIntegrandMomentumQ,
  bareIntegrandMomentumBasisQ,
  bareIntegrandBasisMomenta,
  bareIntegrandExpectedIntegrationMomenta,
  bareIntegrandMomentumDimension,
  bareIntegrandValidateParameters,
  bareIntegrandRealizationKeyQ,
  bareIntegrandRealizationChoiceKeys,
  bareIntegrandSelectedRecordMatchesProvenanceQ,
  bareIntegrandValidateRealization,
  bareIntegrandCutParticleID,
  bareIntegrandCutFactorPair,
  bareIntegrandCutMeasure,
  bareIntegrandValidateCutMeasure,
  bareIntegrandValidateAuxiliaryContract,
  bareIntegrandValidation,
  ValidateBareIntegrandIR
];
Clear[CutMeasurePhaseSpaceFactors];

bareIntegrandRequiredKeys = {
  "Expression",
  "RawExpression",
  "AlgebraReducedExpression",
  "RawMatrixElementExpression",
  "AlgebraReducedMatrixElementExpression",
  "MatrixElementExpression",
  "CutStateMeasurementAppliedQ",
  "ReductionProvenance",
  "IntegrationMomenta",
  "Dimension",
  "CutMeasureData",
  "CutParticles",
  "CutMomentumBasis",
  "TLoopMomentumBasis",
  "AntiTLoopMomentumBasis",
  "Parameters",
  "KinematicRules",
  "LightConeBasis",
  "CutStateKinematics",
  "PerturbativeOrder",
  "EFTPower",
  "GraphVertexEFTPowers",
  "ContributionMetadata",
  "GraphWeight",
  "WeightFactors",
  "MeasurementExpression",
  "EdgeMomentumMap",
  "SourceMomentumMap",
  "OpenIndices",
  "OpenDiracProjection",
  "PolarizationSums",
  "GraphPerturbativeOrder",
  "CanonicalCutContent",
  "RealizationKey",
  "ActualRuleProvenance",
  "SelectedSlotData",
  "CutAttachmentRequests",
  "CutAttachmentFactors",
  "ProblemID",
  "MeasurementID",
  "ForwardGraphID",
  "CutGraphID",
  "MomentumRoutingID"
};

bareIntegrandRemovedKeys = {
  "Status",
  "Measure",
  "CutPhaseSpaceFactors",
  "RuleProvenance",
  "ZeroJustification",
  "SelectedRealizationFactors"
};

bareIntegrandFailure[tag_, data_Association] := Failure[tag, data];

bareIntegrandInvalidSentinelQ[expression_] :=
  ! FreeQ[expression, _Failure | $Failed | _Missing];

bareIntegrandUnresolvedAssignmentQ[expression_] := ! FreeQ[
  expression,
  _IRRayMomentum |
    _EmissionParameter |
    _EmissionIndex |
    _EmissionList |
    _EmissionProduct |
    _EmissionSum |
    _EmissionNCProduct
];

bareIntegrandMomentumQ[
  IRMomentum[
    _IRDummyMomentum,
    IRAlgebraSpace[_, data_Association]
  ]
] := ! MissingQ[Lookup[data, "Dimension", Missing["NotSpecified"]]];

bareIntegrandMomentumQ[_] := False;

bareIntegrandMomentumBasisQ[basis_] :=
  ListQ[basis] &&
    DuplicateFreeQ[basis] &&
    AllTrue[
      basis,
      MatchQ[#, MomentumBasisElement[_, _?bareIntegrandMomentumQ]] &
    ];

bareIntegrandBasisMomenta[data_Association] := Cases[
  Join[
    data["CutMomentumBasis"],
    data["TLoopMomentumBasis"],
    data["AntiTLoopMomentumBasis"]
  ],
  MomentumBasisElement[_, momentum_] :> momentum
];

bareIntegrandExpectedIntegrationMomenta[data_Association] :=
  DeleteDuplicates[bareIntegrandBasisMomenta[data]];

bareIntegrandMomentumDimension[
  IRMomentum[_, IRAlgebraSpace[_, spaceData_Association]]
] := Lookup[spaceData, "Dimension", Missing["NotSpecified"]];

bareIntegrandValidateParameters[parameters_Association] := Module[
  {values, invalid},
  values = Cases[parameters, value_ /; ! AssociationQ[value], Infinity];
  invalid = Select[
    values,
    Which[
      MatchQ[#, _IRScalarParameter], FailureQ[ValidateIRScalarParameter[#]],
      MatchQ[#, _IRExternalVector], FailureQ[ValidateIRExternalVector[#]],
      MatchQ[#, _Failure | $Failed | _Missing], True,
      True, False
    ] &
  ];
  If[
    invalid === {},
    True,
    bareIntegrandFailure[
      "InvalidBareIntegrandParameters",
      <|"Parameters" -> parameters, "InvalidValues" -> invalid|>
    ]
  ]
];

bareIntegrandValidateParameters[parameters_] := bareIntegrandFailure[
  "InvalidBareIntegrandParameters",
  <|"Parameters" -> parameters|>
];

bareIntegrandRealizationKeyQ[key_] :=
  MatchQ[
    key,
    {
      _,
      {"SourceChoices", _List},
      {"BulkVertexChoices", _List},
      {"VirtualEdgeChoices", _List}
    }
  ] &&
    FreeQ[key, _Failure | $Failed | _Missing];

bareIntegrandRealizationChoiceKeys[key_List] := Join[
  key[[2, 2]],
  key[[3, 2]],
  key[[4, 2]]
];

bareIntegrandSelectedRecordMatchesProvenanceQ[
  selected_Association,
  provenance_Association
] := Module[{kind},
  kind = Lookup[selected, "Kind", Missing["NotSpecified"]];
  Switch[
    kind,
    "SourceVertex",
      SameQ[
        {
          Lookup[provenance, "Kind", Missing[]],
          Lookup[provenance, "SourceVertexLabel", Missing[]],
          Lookup[provenance, "SourceVertexID", Missing[]],
          Lookup[provenance, "SourceKernelTermID", Missing[]],
          Lookup[provenance, "AssignmentPosition", Missing[]],
          SortBy[Lookup[provenance, "TermRuleIDs", {}], ToString[FullForm[#], InputForm] &]
        },
        {
          "SourceVertex",
          Lookup[selected, "ComponentLabel", Missing[]],
          Lookup[selected, "SourceVertexID", Missing[]],
          Lookup[selected, "SourceKernelTermID", Missing[]],
          Lookup[selected, "AssignmentPosition", Missing[]],
          SortBy[Lookup[selected, "RuleIDs", {}], ToString[FullForm[#], InputForm] &]
        }
      ],
    "BulkVertex",
      SameQ[
        {
          Lookup[provenance, "Kind", Missing[]],
          Lookup[provenance, "VertexLabel", Missing[]],
          Lookup[provenance, "RuleID", Missing[]],
          Lookup[provenance, "AssignmentPosition", Missing[]]
        },
        {
          "BulkVertex",
          Lookup[selected, "ComponentLabel", Missing[]],
          Lookup[selected, "RuleID", Missing[]],
          Lookup[selected, "AssignmentPosition", Missing[]]
        }
      ],
    "VirtualEdge",
      SameQ[
        {
          Lookup[provenance, "Kind", Missing[]],
          Lookup[provenance, "EdgeLabel", Missing[]],
          Lookup[provenance, "RuleID", Missing[]],
          Lookup[provenance, "AssignmentPosition", Missing[]]
        },
        {
          "VirtualEdge",
          Lookup[selected, "ComponentLabel", Missing[]],
          Lookup[selected, "RuleID", Missing[]],
          Lookup[selected, "AssignmentPosition", Missing[]]
        }
      ],
    _, False
  ]
];

bareIntegrandValidateRealization[data_Association] := Module[
  {
    key,
    selected,
    actual,
    expectedChoiceKeys,
    selectedChoiceKeys,
    provenanceByKind,
    allProvenance,
    unmatched
  },
  key = data["RealizationKey"];
  selected = data["SelectedSlotData"];
  actual = data["ActualRuleProvenance"];
  If[! bareIntegrandRealizationKeyQ[key],
    Return[bareIntegrandFailure[
      "InvalidBareIntegrandRealizationKey",
      <|"RealizationKey" -> key|>
    ]]
  ];
  If[! SameQ[First[key], data["CutGraphID"]],
    Return[bareIntegrandFailure[
      "BareIntegrandCutGraphRealizationMismatch",
      <|"CutGraphID" -> data["CutGraphID"], "RealizationKey" -> key|>
    ]]
  ];
  If[
    ! ListQ[selected] ||
      ! AllTrue[selected, AssociationQ] ||
      ! AssociationQ[actual] ||
      Sort[Keys[actual]] =!= Sort[{"SourceVertices", "BulkVertices", "VirtualEdges"}] ||
      ! AllTrue[Values[actual], ListQ],
    Return[bareIntegrandFailure[
      "InvalidBareIntegrandRealizationProvenance",
      <|"SelectedSlotData" -> selected, "ActualRuleProvenance" -> actual|>
    ]]
  ];
  expectedChoiceKeys = bareIntegrandRealizationChoiceKeys[key];
  selectedChoiceKeys = If[
    selected === {},
    {},
    Lookup[selected, "ChoiceKey", Missing["NotSpecified"]]
  ];
  If[
    MemberQ[selectedChoiceKeys, _Missing] ||
      ! DuplicateFreeQ[selectedChoiceKeys] ||
      ! SameQ[expectedChoiceKeys, selectedChoiceKeys],
    Return[bareIntegrandFailure[
      "BareIntegrandRealizationChoiceMismatch",
      <|
        "RealizationChoiceKeys" -> expectedChoiceKeys,
        "SelectedChoiceKeys" -> selectedChoiceKeys
      |>
    ]]
  ];
  provenanceByKind = <|
    "SourceVertex" -> actual["SourceVertices"],
    "BulkVertex" -> actual["BulkVertices"],
    "VirtualEdge" -> actual["VirtualEdges"]
  |>;
  allProvenance = Join @@ Values[provenanceByKind];
  If[selected === {} || allProvenance === {},
    Return[bareIntegrandFailure[
      "EmptyBareIntegrandActualProvenance",
      <|"SelectedSlotData" -> selected, "ActualRuleProvenance" -> actual|>
    ]]
  ];
  If[Length[allProvenance] =!= Length[selected],
    Return[bareIntegrandFailure[
      "BareIntegrandRealizationProvenanceCountMismatch",
      <|
        "SelectedCount" -> Length[selected],
        "ProvenanceCount" -> Length[allProvenance]
      |>
    ]]
  ];
  unmatched = Select[
    selected,
    Function[record,
      With[
        {
          candidates = Lookup[
            provenanceByKind,
            Lookup[record, "Kind", Missing["NotSpecified"]],
            {}
          ]
        },
        Count[
          candidates,
          provenance_Association /;
            bareIntegrandSelectedRecordMatchesProvenanceQ[record, provenance]
        ] =!= 1
      ]
    ]
  ];
  If[
    unmatched === {},
    True,
    bareIntegrandFailure[
      "BareIntegrandUnmatchedActualProvenance",
      <|"SelectedRecords" -> unmatched, "ActualRuleProvenance" -> actual|>
    ]
  ]
];

bareIntegrandCutParticleID[CutParticleIR[id_, _Association]] := id;
bareIntegrandCutParticleID[_] := Missing["InvalidCutParticle"];

bareIntegrandCutFactorPair[
  IRCutPhaseSpaceFactor[prescriptionID_, momentum_]
] := {prescriptionID, momentum};

bareIntegrandCutFactorPair[
  IRCutAttachmentFactor[prescriptionID_, momentum_]
] := {prescriptionID, momentum};

bareIntegrandCutFactorPair[_] := Missing["InvalidCutFactor"];

bareIntegrandCutMeasure[records_List] := IRProduct[
  Lookup[records, "Measure", {}]
];

bareIntegrandCutMeasure[records_] := bareIntegrandFailure[
  "InvalidBareIntegrandCutMeasureData",
  <|"CutMeasureData" -> records|>
];

CutMeasurePhaseSpaceFactors[records_List] := Module[{measures},
  If[! AllTrue[records, AssociationQ[#] && KeyExistsQ[#, "Measure"] &],
    Return[Failure["InvalidCutMeasureData", <|"CutMeasureData" -> records|>]]
  ];
  measures = Lookup[#, "Measure"] & /@ records;
  If[! FreeQ[measures, _Failure | _Missing | $Failed | Indeterminate | _DirectedInfinity],
    Return[Failure["InvalidCutMeasureData", <|"CutMeasureData" -> records|>]]
  ];
  Cases[measures, factor_IRCutPhaseSpaceFactor :> factor, Infinity]
];

CutMeasurePhaseSpaceFactors[records_] := Failure[
  "InvalidCutMeasureData",
  <|"CutMeasureData" -> records|>
];

bareIntegrandValidateCutMeasure[data_Association] := Module[
  {
    particles,
    cutMeasureData,
    particleIDs,
    measureIDs,
    phaseSpaceFactors,
    expressionPhaseSpaceFactors,
    attachmentFactors,
    phasePairs,
    attachmentPairs
  },
  particles = data["CutParticles"];
  cutMeasureData = data["CutMeasureData"];
  If[
    ! ListQ[particles] ||
      ! AllTrue[particles, MatchQ[#, CutParticleIR[_, _Association]] &] ||
      ! ListQ[cutMeasureData] ||
      ! AllTrue[
        cutMeasureData,
        AssociationQ[#] &&
          KeyExistsQ[#, "ParticleID"] &&
          KeyExistsQ[#, "CutRuleID"] &&
          KeyExistsQ[#, "Measure"] &
      ],
    Return[bareIntegrandFailure[
      "InvalidBareIntegrandCutMeasureData",
      <|"CutParticles" -> particles, "CutMeasureData" -> cutMeasureData|>
    ]]
  ];
  particleIDs = bareIntegrandCutParticleID /@ particles;
  measureIDs = If[
    cutMeasureData === {},
    {},
    Lookup[cutMeasureData, "ParticleID", Missing["NotSpecified"]]
  ];
  If[
    MemberQ[particleIDs, _Missing] ||
      MemberQ[measureIDs, _Missing] ||
      ! SameQ[particleIDs, measureIDs],
    Return[bareIntegrandFailure[
      "BareIntegrandCutMeasureParticleMismatch",
      <|"CutParticleIDs" -> particleIDs, "MeasureParticleIDs" -> measureIDs|>
    ]]
  ];
  phaseSpaceFactors = CutMeasurePhaseSpaceFactors[cutMeasureData];
  If[
    ! ListQ[phaseSpaceFactors] ||
      ! DuplicateFreeQ[phaseSpaceFactors] ||
      ! AllTrue[
        phaseSpaceFactors,
        MatchQ[#, IRCutPhaseSpaceFactor[_, _IRMomentum]] &
      ],
    Return[bareIntegrandFailure[
      "InvalidBareIntegrandCutPhaseSpaceFactors",
      <|"CutPhaseSpaceFactors" -> phaseSpaceFactors|>
    ]]
  ];
  (* A canonical sum contains one copy of the measure in each nonzero
     additive term. Count within terms, not across the entire expression;
     duplicates in a product and missing factors in any term still fail. *)
  expressionPhaseSpaceFactors = Map[
    Cases[{#}, factor_IRCutPhaseSpaceFactor :> factor, Infinity] &,
    DeleteCases[
      Replace[data["Expression"], {
        IRSum[terms_List] :> terms,
        expression_ :> {expression}
      }],
      IRScalar[0]
    ]
  ];
  If[
    ! AllTrue[
      expressionPhaseSpaceFactors,
      SameQ[Sort[HoldComplete /@ phaseSpaceFactors], Sort[HoldComplete /@ #]] &
    ],
    Return[bareIntegrandFailure[
      "BareIntegrandCutPhaseSpaceFactorPlacementMismatch",
      <|
        "CutMeasureFactors" -> phaseSpaceFactors,
        "ExpressionFactors" -> expressionPhaseSpaceFactors
      |>
    ]]
  ];
  attachmentFactors = data["CutAttachmentFactors"];
  If[
    ! ListQ[attachmentFactors] ||
      ! DuplicateFreeQ[attachmentFactors] ||
      ! AllTrue[
        attachmentFactors,
        MatchQ[#, IRCutAttachmentFactor[_, _?bareIntegrandMomentumQ]] &
      ],
    Return[bareIntegrandFailure[
      "InvalidBareIntegrandCutAttachmentFactors",
      <|"CutAttachmentFactors" -> attachmentFactors|>
    ]]
  ];
  phasePairs = bareIntegrandCutFactorPair /@ phaseSpaceFactors;
  attachmentPairs = DeleteCases[
    bareIntegrandCutFactorPair /@ attachmentFactors,
    _Missing
  ];
  If[Intersection[phasePairs, attachmentPairs] =!= {},
    Return[bareIntegrandFailure[
      "DuplicateBareIntegrandCutRegulatorAuthority",
      <|
        "CutPhaseSpaceFactors" -> phaseSpaceFactors,
        "CutAttachmentFactors" -> attachmentFactors
      |>
    ]]
  ];
  True
];

bareIntegrandValidateAuxiliaryContract[data_Association] := Module[
  {
    matrixElementExpression,
    measurementAppliedQ,
    lightConeBasis,
    openDiracProjection,
    weightFactors,
    statistics,
    statisticsData
  },
  matrixElementExpression = data["MatrixElementExpression"];
  measurementAppliedQ = data["CutStateMeasurementAppliedQ"];
  If[
    ! BooleanQ[measurementAppliedQ] ||
      ! SameQ[
        measurementAppliedQ,
        ! FreeQ[cutMeasurementExpand[data["MeasurementExpression"]], _IRCutStateOperator]
      ],
    Return[bareIntegrandFailure[
      "InvalidBareIntegrandMeasurementFlag",
      <|
        "CutStateMeasurementAppliedQ" -> measurementAppliedQ,
        "MeasurementExpression" -> data["MeasurementExpression"]
      |>
    ]]
  ];
  If[
    ! (
      (! MissingQ[matrixElementExpression] &&
        ! bareIntegrandInvalidSentinelQ[matrixElementExpression] &&
        ! bareIntegrandUnresolvedAssignmentQ[matrixElementExpression]) ||
      (measurementAppliedQ &&
        matrixElementExpression === Missing["NonFactorizingCutStateMeasurement"])
    ),
    Return[bareIntegrandFailure[
      "InvalidBareIntegrandMatrixElementExpression",
      <|
        "MatrixElementExpression" -> matrixElementExpression,
        "CutStateMeasurementAppliedQ" -> measurementAppliedQ
      |>
    ]]
  ];
  lightConeBasis = data["LightConeBasis"];
  If[
    ! AssociationQ[lightConeBasis] &&
      lightConeBasis =!= Missing["NotDeclared"],
    Return[bareIntegrandFailure[
      "InvalidBareIntegrandLightConeBasis",
      <|"LightConeBasis" -> lightConeBasis|>
    ]]
  ];
  openDiracProjection = data["OpenDiracProjection"];
  If[
    ! AssociationQ[openDiracProjection] &&
      openDiracProjection =!= Missing["NotDeclared"],
    Return[bareIntegrandFailure[
      "InvalidBareIntegrandDiracProjection",
      <|"OpenDiracProjection" -> openDiracProjection|>
    ]]
  ];
  If[
    ! ListQ[data["KinematicRules"]] ||
      ! AssociationQ[data["CutStateKinematics"]] ||
      ! contributionMetadataValidQ[data["ContributionMetadata"]] ||
      ! ListQ[data["GraphVertexEFTPowers"]] ||
      ! ListQ[data["OpenIndices"]] ||
      ! ListQ[data["PolarizationSums"]],
    Return[bareIntegrandFailure[
      "InvalidBareIntegrandStructuralMetadata",
      <|
        "KinematicRules" -> data["KinematicRules"],
        "CutStateKinematics" -> data["CutStateKinematics"],
        "ContributionMetadata" -> data["ContributionMetadata"],
        "GraphVertexEFTPowers" -> data["GraphVertexEFTPowers"],
        "OpenIndices" -> data["OpenIndices"],
        "PolarizationSums" -> data["PolarizationSums"]
      |>
    ]]
  ];
  weightFactors = data["WeightFactors"];
  If[
    ! AssociationQ[weightFactors] ||
      ! And @@ (KeyExistsQ[weightFactors, #] & /@ {
        "DiagramCombinatorialFactor",
        "CutOrbitMultiplicity",
        "StatisticsSign"
      }),
    Return[bareIntegrandFailure[
      "InvalidBareIntegrandWeightFactors",
      <|"WeightFactors" -> weightFactors|>
    ]]
  ];
  statistics = weightFactors["StatisticsSign"];
  If[! MatchQ[statistics, StatisticsSignIR[_, _Association]],
    Return[bareIntegrandFailure[
      "InvalidBareIntegrandStatisticsSign",
      <|"StatisticsSign" -> statistics|>
    ]]
  ];
  statisticsData = statistics[[2]];
  If[
    ! SameQ[
      Lookup[statisticsData, "AssemblyRealizationKey", Missing["NotSpecified"]],
      data["RealizationKey"]
    ],
    Return[bareIntegrandFailure[
      "BareIntegrandStatisticsRealizationMismatch",
      <|
        "StatisticsRealizationKey" -> Lookup[
          statisticsData,
          "AssemblyRealizationKey",
          Missing["NotSpecified"]
        ],
        "RealizationKey" -> data["RealizationKey"]
      |>
    ]]
  ];
  True
];

bareIntegrandValidation[data_Association] := Module[
  {
    missing,
    removed,
    requiredData,
    algebraObjects,
    algebraMomenta,
    integrationMomenta,
    expectedIntegrationMomenta,
    momentumBases,
    basisMomenta,
    dimensions,
    parameterValidation,
    realizationValidation,
    cutMeasureValidation,
    auxiliaryValidation
  },
  missing = Select[
    bareIntegrandRequiredKeys,
    ! KeyExistsQ[data, #] &
  ];
  If[missing =!= {},
    Return[bareIntegrandFailure[
      "IncompleteBareIntegrandIR",
      <|"MissingKeys" -> missing|>
    ]]
  ];
  removed = Intersection[Keys[data], bareIntegrandRemovedKeys];
  If[removed =!= {},
    Return[bareIntegrandFailure[
      "RemovedBareIntegrandFields",
      <|"Fields" -> removed|>
    ]]
  ];
  requiredData = KeyTake[data, bareIntegrandRequiredKeys];
  If[! FreeQ[requiredData, _Failure | $Failed],
    Return[bareIntegrandFailure[
      "FailedBareIntegrandIRData",
      <|"Data" -> requiredData|>
    ]]
  ];
  If[
    ! FreeQ[
      KeyDrop[
        requiredData,
        {
          "MatrixElementExpression",
          "LightConeBasis",
          "OpenDiracProjection"
        }
      ],
      _Missing
    ],
    Return[bareIntegrandFailure[
      "UnresolvedBareIntegrandIRData",
      <|"Data" -> requiredData|>
    ]]
  ];
  algebraObjects = {
    data["Expression"],
    data["RawExpression"],
    data["AlgebraReducedExpression"],
    data["RawMatrixElementExpression"],
    data["AlgebraReducedMatrixElementExpression"],
    bareIntegrandCutMeasure[data["CutMeasureData"]],
    Lookup[data, "MeasurementExpression", IRScalar[1]],
    CutMeasurePhaseSpaceFactors[data["CutMeasureData"]],
    data["CutAttachmentFactors"]
  };
  If[
    AnyTrue[algebraObjects, bareIntegrandUnresolvedAssignmentQ],
    Return[bareIntegrandFailure[
      "InvalidBareIntegrandAlgebraObject",
      <|"Objects" -> algebraObjects|>
    ]]
  ];
  If[! FreeQ[algebraObjects, _IRPhaseSpacePlus],
    Return[bareIntegrandFailure[
      "PhaseSpaceCoordinatesInBareIntegrand",
      <|"Objects" -> algebraObjects|>
    ]]
  ];
  integrationMomenta = data["IntegrationMomenta"];
  If[
    ! ListQ[integrationMomenta] ||
      ! DuplicateFreeQ[integrationMomenta] ||
      ! AllTrue[integrationMomenta, bareIntegrandMomentumQ],
    Return[bareIntegrandFailure[
      "InvalidBareIntegrandIntegrationMomenta",
      <|"IntegrationMomenta" -> integrationMomenta|>
    ]]
  ];
  momentumBases = <|
    "CutMomentumBasis" -> data["CutMomentumBasis"],
    "TLoopMomentumBasis" -> data["TLoopMomentumBasis"],
    "AntiTLoopMomentumBasis" -> data["AntiTLoopMomentumBasis"]
  |>;
  If[
    ! AllTrue[Values[momentumBases], bareIntegrandMomentumBasisQ],
    Return[bareIntegrandFailure[
      "InvalidBareIntegrandMomentumBasis",
      <|"MomentumBases" -> momentumBases|>
    ]]
  ];
  basisMomenta = bareIntegrandBasisMomenta[data];
  If[! DuplicateFreeQ[basisMomenta],
    Return[bareIntegrandFailure[
      "DuplicateBareIntegrandBasisMomentum",
      <|"MomentumBases" -> momentumBases, "BasisMomenta" -> basisMomenta|>
    ]]
  ];
  algebraMomenta = DeleteDuplicates@Cases[
    algebraObjects,
    momentum : IRMomentum[_IRDummyMomentum, _] :> momentum,
    Infinity
  ];
  If[! ContainsAll[basisMomenta, algebraMomenta],
    Return[bareIntegrandFailure[
      "BareIntegrandUndeclaredIntegrationMomentum",
      <|
        "BasisMomenta" -> basisMomenta,
        "UndeclaredMomenta" -> Complement[algebraMomenta, basisMomenta]
      |>
    ]]
  ];
  expectedIntegrationMomenta = bareIntegrandExpectedIntegrationMomenta[data];
  If[
    Sort[integrationMomenta] =!= Sort[expectedIntegrationMomenta],
    Return[bareIntegrandFailure[
      "BareIntegrandIntegrationBasisMismatch",
      <|
        "IntegrationMomenta" -> integrationMomenta,
        "ExpectedIntegrationMomenta" -> expectedIntegrationMomenta
      |>
    ]]
  ];
  dimensions = DeleteDuplicates[
    DeleteMissing[bareIntegrandMomentumDimension /@ basisMomenta]
  ];
  If[
    MissingQ[data["Dimension"]] ||
      data["Dimension"] === $Failed ||
      (dimensions =!= {} &&
        (Length[dimensions] =!= 1 || ! SameQ[First[dimensions], data["Dimension"]])),
    Return[bareIntegrandFailure[
      "BareIntegrandDimensionMismatch",
      <|"Dimension" -> data["Dimension"], "BasisDimensions" -> dimensions|>
    ]]
  ];
  parameterValidation = bareIntegrandValidateParameters[data["Parameters"]];
  If[FailureQ[parameterValidation], Return[parameterValidation]];
  realizationValidation = bareIntegrandValidateRealization[data];
  If[FailureQ[realizationValidation], Return[realizationValidation]];
  cutMeasureValidation = bareIntegrandValidateCutMeasure[data];
  If[FailureQ[cutMeasureValidation], Return[cutMeasureValidation]];
  auxiliaryValidation = bareIntegrandValidateAuxiliaryContract[data];
  If[FailureQ[auxiliaryValidation], Return[auxiliaryValidation]];
  True
];

ValidateBareIntegrandIR[
  bare : BareIntegrandIR[_, data_Association]
] := Module[{validation},
  validation = bareIntegrandValidation[data];
  If[FailureQ[validation], validation, bare]
];

ValidateBareIntegrandIR[bare_] := bareIntegrandFailure[
  "InvalidBareIntegrandIR",
  <|"BareIntegrand" -> HoldForm[bare]|>
];
