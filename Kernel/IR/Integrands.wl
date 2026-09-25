(* Structural contract and validation for atomic momentum-space bare integrands.
   This layer validates declared IR structure only; it never infers physics from
   process names, graph numbers, EFT names, loop order, or stored results. *)

ClearAll[
  bareIntegrandRequiredKeys,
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
  bareIntegrandValidateRealization,
  bareIntegrandCutParticleID,
  bareIntegrandCutMeasure,
  bareIntegrandValidateCutMeasure,
  bareIntegrandValidateAuxiliaryContract,
  bareIntegrandValidation,
  ValidateBareIntegrandIR
];
Clear[CutMeasurePhaseSpaceFactors];

bareIntegrandRequiredKeys = {
  "Expression",
  "IntegrationDomainExpression",
  "CutStateMeasurementAppliedQ",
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
  "ProblemID",
  "MeasurementID",
  "ForwardGraphID",
  "CutGraphID",
  "MomentumRoutingID"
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

bareIntegrandValidateRealization[data_Association] := Module[{key=data["RealizationKey"]},
  If[!bareIntegrandRealizationKeyQ[key],
    Return[bareIntegrandFailure["InvalidBareIntegrandRealizationKey",
      <|"RealizationKey"->key|>]]];
  If[First[key]=!=data["CutGraphID"],
    Return[bareIntegrandFailure["BareIntegrandCutGraphRealizationMismatch",
      <|"CutGraphID"->data["CutGraphID"],"RealizationKey"->key|>]]];
  True
];

bareIntegrandCutParticleID[CutParticleIR[id_, _Association]] := id;
bareIntegrandCutParticleID[_] := Missing["InvalidCutParticle"];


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
    expressionPhaseSpaceFactors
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
  True
];

bareIntegrandValidateAuxiliaryContract[data_Association] := Module[
  {
    measurementAppliedQ,
    lightConeBasis,
    openDiracProjection,
    weightFactors,
    statistics,
    statisticsData
  },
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
      ! contributionMetadataValidQ[data["ContributionMetadata"]] ||
      ! ListQ[data["GraphVertexEFTPowers"]] ||
      ! ListQ[data["OpenIndices"]] ||
      ! ListQ[data["PolarizationSums"]],
    Return[bareIntegrandFailure[
      "InvalidBareIntegrandStructuralMetadata",
      <|
        "KinematicRules" -> data["KinematicRules"],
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
    data["IntegrationDomainExpression"],
    bareIntegrandCutMeasure[data["CutMeasureData"]],
    data["MeasurementExpression"],
    CutMeasurePhaseSpaceFactors[data["CutMeasureData"]]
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
