(* Calculation-side phase-space materialization.
   Generic coordinate, constraint and Jacobian mathematics lives in
   Mathematics/PhaseSpace.wl. *)

ClearAll[
  calculationPhaseSpaceBasis,
  calculationPhaseSpaceUnreducedData,
  calculationPhaseSpaceBasisMomenta,
  calculationPhaseSpaceVariableData,
  calculationPhaseSpaceContainsAnyMomentumQ,
  calculationPhaseSpacePoleRecords,
  calculationPhaseSpaceBranchPolePrescriptions,
  calculationPhaseSpacePoleData,
  calculationPhaseSpaceAggregationVariableKeys,
  calculationPhaseSpaceAggregateCompatible,
  calculationPhaseSpaceCommonProvenance,
  calculationPhaseSpaceAggregateExpression,
  calculationPhaseSpaceAggregateMatrixElement,
  AggregateOnShellPhaseSpaceContributions,
  calculationPhaseSpaceProvenance,
  calculationPhaseSpaceMeasurementFactors,
  calculationPhaseSpaceRapidityFactors,
  calculationPhaseSpaceDiagnostics,
  calculationPhaseSpaceSourceData,
  calculationBuildOnShellPhaseSpaceIR,
  ReduceCutPhaseSpace,
  NormalizeOnShellPhaseSpace
];

calculationPhaseSpaceBasis[data_Association] := Lookup[
  data,
  "LightConeBasis",
  Missing["NotDeclared"]
];

calculationPhaseSpaceUnreducedData[
  data_Association,
  diagnostic_Association
] := Module[{constraints},
  constraints = Cases[
    data["Expression"],
    constraint_IRCutStateConstraintDelta :> constraint,
    Infinity
  ];
  Join[data, <|
    "OnShellPhaseSpaceReduction" -> <|
      "ReductionApplied" -> False,
      "Status" -> "Unreduced",
      "OriginalConstraints" -> constraints,
      "EliminatedConstraints" -> {},
      "ResidualConstraints" -> constraints,
      "Parameterizations" -> {},
      "JacobianFactors" -> {},
      "ConstraintJacobianFactors" -> {},
      "SupportFactors" -> (cutStateConstraintDeltaExpression /@ constraints),
      "ResidualConstraintFactors" ->
        (cutStateConstraintDeltaExpression /@ constraints),
      "CoordinateRules" -> {},
      "EliminatedCoordinates" -> {},
      "Systems" -> {},
      "TopLevelTermCount" -> Length[phaseSpaceAdditiveTerms[data["Expression"]]],
      "TermReductions" -> {},
      "Diagnostics" -> {diagnostic}
    |>
  |>]
];

(* Public bare-momentum input is editable. Validate that stage once before
   deriving its cut measure; the coordinate transform returns OnShellPhaseSpaceIR
   and must not be revalidated with the bare-momentum contract. *)
calculationPhaseSpaceSourceData[
  integrand : BareIntegrandIR[_, data_Association]
] := Module[{validation, measure},
  validation = ValidateBareIntegrandIR[integrand];
  If[FailureQ[validation], Return[validation]];
  measure = bareIntegrandCutMeasure[data["CutMeasureData"]];
  If[
    FailureQ[measure],
    measure,
    (* A bare full-momentum domain exists even when no on-shell cut is
       present. The phase-space map subsequently replaces only cut momenta;
       it must not manufacture the virtual measure as a side effect of a cut. *)
    Join[data, <|"Measure" -> measure,
      "IntegrationVariables" -> phaseSpaceVariablesForMomenta[data["IntegrationMomenta"], {}]|>]
  ]
];

ReduceCutPhaseSpace[
  BareIntegrandIR[integrandID_, data_Association],
  basis_Association
] := Module[{sourceData, reducedData},
  sourceData = calculationPhaseSpaceSourceData[BareIntegrandIR[integrandID, data]];
  If[FailureQ[sourceData], Return[sourceData]];
  reducedData = phaseSpaceReduceData[sourceData, basis];
  If[FailureQ[reducedData], Return[reducedData]];
  calculationBuildOnShellPhaseSpaceIR[integrandID, reducedData]
];

ReduceCutPhaseSpace[
  BareIntegrandIR[integrandID_, data_Association]
] := Module[{basis, records, sourceData, reducedData},
  sourceData = calculationPhaseSpaceSourceData[BareIntegrandIR[integrandID, data]];
  If[FailureQ[sourceData], Return[sourceData]];
  basis = calculationPhaseSpaceBasis[data];
  If[
    MissingQ[basis],
    records = phaseSpaceCutRecords[data["Expression"], sourceData];
    reducedData = If[
      records === {},
      sourceData,
      calculationPhaseSpaceUnreducedData[
        sourceData,
        phaseSpaceConstraintDiagnostic[
          "LightConeBasisUnavailable",
          "Positive-energy on-shell cut momenta are present, but no explicit LightConeBasis was materialized by Calculation."
        ]
      ]
    ];
    Return[calculationBuildOnShellPhaseSpaceIR[integrandID, reducedData]]
  ];
  If[
    ! AssociationQ[basis],
    Return[Failure[
      "InvalidMaterializedLightConeBasis",
      <|"LightConeBasis" -> basis|>
    ]]
  ];
  reducedData = phaseSpaceReduceData[sourceData, basis];
  If[FailureQ[reducedData], Return[reducedData]];
  calculationBuildOnShellPhaseSpaceIR[integrandID, reducedData]
];

ReduceCutPhaseSpace[reduced_OnShellPhaseSpaceIR] := reduced;

calculationPhaseSpaceBasisMomenta[data_Association] := DeleteDuplicates@Cases[
  Join[
    Lookup[data, "TLoopMomentumBasis", {}],
    Lookup[data, "AntiTLoopMomentumBasis", {}]
  ],
  MomentumBasisElement[_, momentum_] :> momentum,
  Infinity
];

calculationPhaseSpaceVariableData[
  variable_IRIntegrationVariable,
  parameterizations_List
] := Module[
  {coordinate, plusParameterization, transverseParameterization},
  coordinate = variable[[1]];
  plusParameterization = SelectFirst[
    parameterizations,
    SameQ[#1["PlusVariable"], coordinate] &,
    Missing["NotFound"]
  ];
  transverseParameterization = SelectFirst[
    parameterizations,
    SameQ[#1["TransverseVariable"], coordinate] &,
    Missing["NotFound"]
  ];
  Which[
    AssociationQ[plusParameterization],
      <|
        "Variable" -> coordinate,
        "Role" -> "Plus",
        "Dimension" -> variable[[2]],
        "Domain" -> variable[[3]],
        "SourceMomentum" -> plusParameterization["OriginalMomentum"]
      |>,
    AssociationQ[transverseParameterization],
      <|
        "Variable" -> coordinate,
        "Role" -> "Transverse",
        "Dimension" -> variable[[2]],
        "Domain" -> variable[[3]],
        "SourceMomentum" -> transverseParameterization["OriginalMomentum"]
      |>,
    True,
      Nothing
  ]
];

calculationPhaseSpaceContainsAnyMomentumQ[expression_, momenta_List] :=
  momenta =!= {} && AnyTrue[momenta, ! FreeQ[expression, #] &];

(* Collect each eligible source occurrence once. Branch queries below inspect
   only this flat list, so nested denominators are neither lost nor revisited
   through an enclosing record. The source search keeps its original levels. *)
calculationPhaseSpacePoleRecords[expression_] := Cases[
  expression,
  IRPropagatorDenominator[_, _, _, _IRPolePrescription] |
    IRScalarPropagatorDenominator[_, _, _IRPolePrescription] |
    IRTensor[
      "EikonalLinearDenominator" | "EikonalScalarDenominator",
      _,
      _List,
      _Association
    ],
  Infinity
];

calculationPhaseSpaceBranchPolePrescriptions[
  records_List,
  momenta_List
] := Module[{poles},
  If[momenta === {}, Return[{}]];
  poles = Join[
    Cases[
      records,
      IRPropagatorDenominator[
        momentumExpression_,
        _,
        _,
        pole_IRPolePrescription
      ] /; calculationPhaseSpaceContainsAnyMomentumQ[
        momentumExpression,
        momenta
      ] :> pole,
      {1}
    ],
    Cases[
      records,
      IRScalarPropagatorDenominator[
        denominator_,
        _,
        pole_IRPolePrescription
      ] /; calculationPhaseSpaceContainsAnyMomentumQ[
        denominator,
        momenta
      ] :> pole,
      {1}
    ],
    Flatten@Cases[
      records,
      tensor : IRTensor[
        "EikonalLinearDenominator" | "EikonalScalarDenominator",
        _,
        arguments_List,
        _Association
      ] /; calculationPhaseSpaceContainsAnyMomentumQ[
        arguments,
        momenta
      ] :> Cases[tensor, _IRPolePrescription, Infinity],
      {1}
    ]
  ];
  DeleteDuplicates[poles]
];

calculationPhaseSpacePoleData[data_Association] := Module[
  {expression, allPoles, branchMomenta, records},
  expression = Lookup[data, "Expression", IRScalar[1]];
  allPoles = DeleteDuplicates@Cases[
    {
      expression,
      Lookup[data, "Measure", IRScalar[1]]
    },
    _IRPolePrescription,
    Infinity
  ];
  branchMomenta = Cases[
      Lookup[data, #, {}],
      MomentumBasisElement[_, momentum_] :> momentum,
      Infinity
    ] & /@ {"TLoopMomentumBasis", "AntiTLoopMomentumBasis"};
  records = If[
    AllTrue[branchMomenta, # === {} &],
    {},
    calculationPhaseSpacePoleRecords[expression]
  ];
  <|
    "All" -> allPoles,
    "T" -> calculationPhaseSpaceBranchPolePrescriptions[records, branchMomenta[[1]]],
    "AntiT" -> calculationPhaseSpaceBranchPolePrescriptions[records, branchMomenta[[2]]]
  |>
];

calculationPhaseSpaceAggregationVariableKeys[] := {
  "Expression",
  "MatrixElementExpression",
  "PolePrescriptions",
  "Provenance",
  "Diagnostics"
};

calculationPhaseSpaceAggregateCompatible[
  sources : {OnShellPhaseSpaceIR[_, _Association] ...}
] := Module[{groups, aggregated, failure, variableKeys},
  If[sources === {}, Return[{}]];
  If[! DuplicateFreeQ[sources[[All, 1]]],
    Return[Failure["DuplicateOnShellAggregationSourceID",
      <|"SourceIDs" -> sources[[All, 1]]|>]]
  ];
  variableKeys = calculationPhaseSpaceAggregationVariableKeys[];
  groups = Gather[
    sources,
    Function[{left, right},
      SameQ[
        KeyDrop[left[[2]], variableKeys],
        KeyDrop[right[[2]], variableKeys]
      ]
    ]
  ];
  aggregated = Map[
    If[
      Length[#] === 1,
      First[#],
      AggregateOnShellPhaseSpaceContributions[#]
    ] &,
    groups
  ];
  failure = SelectFirst[aggregated, FailureQ, Missing["NotFound"]];
  If[
    FailureQ[failure],
    Failure[
      "CompatibleOnShellAggregationFailed",
      <|"Cause" -> failure, "Groups" -> groups|>
    ],
    aggregated
  ]
];

calculationPhaseSpaceCommonProvenance[records_List] := Module[
  {keys, commonKeys},
  If[records === {} || ! AllTrue[records, AssociationQ], Return[<||>]];
  keys = Apply[Intersection, Keys /@ records];
  commonKeys = Select[
    keys,
    Function[key, SameQ @@ Lookup[records, key]]
  ];
  AssociationThread[commonKeys, Lookup[First[records], commonKeys]]
];

calculationPhaseSpaceAggregateExpression[expressions_List] := Module[{sum, reduced},
  If[expressions === {},
    Return[Failure["OnShellAggregationExpressionRequired", <||>]]
  ];
  sum = canonicalizeIR[IRSum[expressions]];
  reduced = ReduceAlgebraIR[sum];
  If[
    FailureQ[reduced],
    Failure[
      "OnShellAggregationAlgebraReductionFailed",
      <|"Cause" -> reduced, "Expression" -> HoldForm[sum]|>
    ],
    reduced
  ]
];

calculationPhaseSpaceAggregateMatrixElement[values_List] := Module[
  {missing, explicit},
  missing = MissingQ /@ values;
  If[AllTrue[missing, TrueQ], Return[Missing["NotSpecified"]]];
  If[AnyTrue[missing, TrueQ],
    Return[Failure[
      "OnShellAggregationMatrixElementAvailabilityMismatch",
      <|"MatrixElementExpressions" -> values|>
    ]]
  ];
  explicit = calculationPhaseSpaceAggregateExpression[values];
  explicit
];

AggregateOnShellPhaseSpaceContributions[
  sources : {OnShellPhaseSpaceIR[_, _Association] ..}
] := Module[
  {
    ids,
    data,
    fixed,
    expressions,
    expression,
    matrixElements,
    matrixElement,
    provenances,
    commonProvenance,
    sourceRecords,
    realizationKeys,
    aggregateID,
    aggregateProvenance,
    diagnostics,
    newData
  },
  ids = sources[[All, 1]];
  If[! DuplicateFreeQ[ids],
    Return[Failure[
      "DuplicateOnShellAggregationSourceID",
      <|"SourceIDs" -> ids|>
    ]]
  ];
  data = sources[[All, 2]];
  If[
    AnyTrue[
      data,
      MemberQ[{"Rejected", "Failed", "Incomplete"},
        Lookup[#, "Status", "Normalized"]] &
    ],
    Return[Failure[
      "InvalidOnShellAggregationSourceStatus",
      <|"SourceStatuses" -> Lookup[data, "Status", "Normalized"]|>
    ]]
  ];
  fixed = KeyDrop[#, calculationPhaseSpaceAggregationVariableKeys[]] & /@ data;
  If[! SameQ @@ fixed,
    Return[Failure[
      "OnShellAggregationSemanticsMismatch",
      <|
        "SourceIDs" -> ids,
        "ComparedData" -> fixed,
        "VariableKeys" -> calculationPhaseSpaceAggregationVariableKeys[]
      |>
    ]]
  ];
  expressions = Lookup[data, "Expression", Missing["NotSpecified"]];
  If[AnyTrue[expressions, MissingQ],
    Return[Failure[
      "OnShellAggregationExpressionRequired",
      <|"SourceIDs" -> ids|>
    ]]
  ];
  expression = calculationPhaseSpaceAggregateExpression[expressions];
  If[FailureQ[expression], Return[expression]];
  matrixElements = Lookup[data, "MatrixElementExpression", Missing["NotSpecified"]];
  matrixElement = calculationPhaseSpaceAggregateMatrixElement[matrixElements];
  If[FailureQ[matrixElement], Return[matrixElement]];
  provenances = Lookup[data, "Provenance", <||>];
  If[! AllTrue[provenances, AssociationQ],
    Return[Failure[
      "OnShellAggregationProvenanceRequired",
      <|"SourceIDs" -> ids, "Provenance" -> provenances|>
    ]]
  ];
  commonProvenance = calculationPhaseSpaceCommonProvenance[provenances];
  realizationKeys = MapThread[
    Function[{id, provenance},
      Lookup[provenance, "RealizationKey", {"OnShellPhaseSpaceID", id}]
    ],
    {ids, provenances}
  ];
  sourceRecords = MapThread[
    Function[{id, provenance},
      Join[
        <|
          "OnShellPhaseSpaceID" -> id,
          "RealizationKey" -> Lookup[
            provenance,
            "RealizationKey",
            {"OnShellPhaseSpaceID", id}
          ]
        |>,
        KeyTake[
          provenance,
          {"ActualRuleProvenance", "SelectedSlotData", "ReductionProvenance"}
        ]
      ]
    ],
    {ids, provenances}
  ];
  aggregateID = {"OnShellAggregate", ids};
  aggregateProvenance = Join[
    commonProvenance,
    <|
      "RealizationKey" -> {"Aggregate", realizationKeys},
      "Aggregation" -> <|
        "Kind" -> "ExactOnShellContributionSum",
        "SourceCount" -> Length[sources],
        "SourceRecords" -> sourceRecords,
        "ExpressionSumReducedExactly" -> True
      |>
    |>
  ];
  diagnostics = DeleteDuplicates@Flatten[
    Lookup[data, "Diagnostics", {}],
    1
  ];
  newData = Join[
    First[data],
    <|
      "Expression" -> expression,
      "MatrixElementExpression" -> matrixElement,
      "Provenance" -> aggregateProvenance,
      "Diagnostics" -> diagnostics
    |>
  ];
  AssociateTo[
    newData,
    "PolePrescriptions" -> calculationPhaseSpacePoleData[newData]
  ];
  OnShellPhaseSpaceIR[aggregateID, newData]
];

AggregateOnShellPhaseSpaceContributions[source_OnShellPhaseSpaceIR] := source;
AggregateOnShellPhaseSpaceContributions[sources_] := Failure[
  "InvalidOnShellAggregationInput",
  <|"Sources" -> HoldForm[sources]|>
];

calculationPhaseSpaceProvenance[data_Association] := KeyTake[
  data,
  {
    "ForwardGraphID",
    "CutGraphID",
    "MeasurementID",
    "MomentumRoutingID",
    "QGRAFDiagramID",
    "QGRAFDiagramNumber",
    "QGRAFJobID",
    "CutStateKinematics",
    "RapidityRegulatorBinding",
    "RapidityRegulatorBindingSource",
    "RapidityRegulatorPrescription",
    "RealizationKey",
    "ActualRuleProvenance",
    "SelectedSlotData",
    "ReductionProvenance"
  }
];

calculationPhaseSpaceMeasurementFactors[data_Association] := If[
  KeyExistsQ[data, "MeasurementExpression"],
  {data["MeasurementExpression"]},
  {}
];

calculationPhaseSpaceRapidityFactors[data_Association] := DeleteCases[
  Lookup[data, "RapidityFactors", {}],
  IRScalar[1]
];

calculationPhaseSpaceDiagnostics[data_Association] := Join[
  If[
    KeyExistsQ[data, "OnShellPhaseSpaceReduction"],
    {},
    {<|
      "Code" -> "NoReducibleOnShellCutMomentum",
      "Message" ->
        "No independently reducible positive-energy on-shell cut momentum was found."
    |>}
  ],
  If[
    KeyExistsQ[data, "MeasurementExpression"],
    {},
    {<|
      "Code" -> "MeasurementExpressionUnavailable",
      "Message" ->
        "The source BareIntegrandIR has no explicit measurement-factor provenance."
    |>}
  ],
  Lookup[
    Lookup[data, "OnShellPhaseSpaceReduction", <||>],
    "Diagnostics",
    {}
  ]
];

calculationBuildOnShellPhaseSpaceIR[
  integrandID_,
  data_Association
] := Module[
  {
    reduction,
    parameterizations,
    integrationVariables,
    phaseSpaceVariables,
    virtualLoopMomenta,
    noVirtualLoopQ,
    constraintReductionStatus,
    constraintReductionData,
    openDiracData
  },
  reduction = Lookup[data, "OnShellPhaseSpaceReduction", <||>];
  parameterizations = Lookup[reduction, "Parameterizations", {}];
  integrationVariables = Lookup[data, "IntegrationVariables", {}];
  phaseSpaceVariables = DeleteCases[
    calculationPhaseSpaceVariableData[#, parameterizations] & /@
      integrationVariables,
    Nothing
  ];
  virtualLoopMomenta = Select[
    calculationPhaseSpaceBasisMomenta[data],
    MemberQ[Lookup[data, "IntegrationMomenta", {}], #] &
  ];
  noVirtualLoopQ = virtualLoopMomenta === {};
  constraintReductionStatus = Which[
    KeyExistsQ[reduction, "Status"],
      reduction["Status"],
    phaseSpaceCutBasisMomenta[data] =!= {},
      "Unreduced",
    True,
      "NotRequired"
  ];
  constraintReductionData = Join[
    <|
      "Status" -> constraintReductionStatus,
      "OriginalConstraints" -> {},
      "EliminatedConstraints" -> {},
      "ResidualConstraints" -> {},
      "ConstraintJacobianFactors" -> {},
      "CoordinateRules" -> {},
      "EliminatedCoordinates" -> {},
      "Systems" -> {},
      "TopLevelTermCount" -> 1,
      "TermReductions" -> {},
      "Diagnostics" -> {}
    |>,
    KeyTake[
      reduction,
      {
        "Status",
        "OriginalConstraints",
        "EliminatedConstraints",
        "ResidualConstraints",
        "ConstraintJacobianFactors",
        "CoordinateRules",
        "EliminatedCoordinates",
        "Systems",
        "TopLevelTermCount",
        "TermReductions",
        "Diagnostics"
      }
    ]
  ];
  openDiracData = KeyTake[
    data,
    {"OpenDiracProjection", "OpenIndexPairs"}
  ];
  OnShellPhaseSpaceIR[
    integrandID,
    Join[<|
      "Status" -> "Normalized",
      "Expression" -> data["Expression"],
      "MatrixElementExpression" -> Lookup[
        data,
        "MatrixElementExpression",
        Missing["NotSpecified"]
      ],
      "OpenIndices" -> Lookup[data, "OpenIndices", {}],
      "Measure" -> Lookup[data, "Measure", Missing["NotSpecified"]],
      "CutParticles" -> Lookup[data, "CutParticles", {}],
      "CutMeasureData" -> Lookup[data, "CutMeasureData", {}],
      "CutMomentumBasis" -> Lookup[data, "CutMomentumBasis", {}],
      "TLoopMomentumBasis" -> Lookup[data, "TLoopMomentumBasis", {}],
      "AntiTLoopMomentumBasis" -> Lookup[data, "AntiTLoopMomentumBasis", {}],
      "PolePrescriptions" -> calculationPhaseSpacePoleData[data],
      "EdgeMomentumMap" -> Lookup[data, "EdgeMomentumMap", {}],
      "SourceMomentumMap" -> Lookup[data, "SourceMomentumMap", None],
      "ProblemID" -> Lookup[data, "ProblemID", Missing["NotSpecified"]],
      "IntegrationMomenta" -> Lookup[data, "IntegrationMomenta", {}],
      "IntegrationVariables" -> integrationVariables,
      "PhaseSpaceVariables" -> phaseSpaceVariables,
      "VirtualLoopMomenta" -> virtualLoopMomenta,
      "OnShellParameterization" -> parameterizations,
      "LightConeBasis" -> Lookup[
        data,
        "LightConeBasis",
        Missing["NotDeclared"]
      ],
      "KinematicRules" -> Lookup[data, "KinematicRules", {}],
      "SupportFactors" -> Lookup[reduction, "SupportFactors", {}],
      "ConstraintReduction" -> constraintReductionData,
      "MeasurementFactors" -> calculationPhaseSpaceMeasurementFactors[data],
      "RapidityFactors" -> calculationPhaseSpaceRapidityFactors[data],
      "NoVirtualLoopQ" -> noVirtualLoopQ,
      "Dimension" -> data["Dimension"],
      "Parameters" -> Lookup[data, "Parameters", <||>],
      "PerturbativeOrder" -> Lookup[
        data,
        "PerturbativeOrder",
        Missing["NotSpecified"]
      ],
      "ContributionMetadata" -> Lookup[
        data,
        "ContributionMetadata",
        Missing["NotSpecified"]
      ],
      "Provenance" -> calculationPhaseSpaceProvenance[data],
      "Diagnostics" -> calculationPhaseSpaceDiagnostics[data]
    |>, openDiracData]
  ]
];

NormalizeOnShellPhaseSpace[
  integrand_BareIntegrandIR
] := ReduceCutPhaseSpace[integrand];

NormalizeOnShellPhaseSpace[
  normalized_OnShellPhaseSpaceIR
] := normalized;

ReduceCutPhaseSpace[integrand_, basis_] := Failure[
  "InvalidCutPhaseSpaceInput", <|"Integrand" -> HoldForm[integrand], "Basis" -> basis|>
];
ReduceCutPhaseSpace[integrand_] := Failure[
  "InvalidCutPhaseSpaceInput", <|"Integrand" -> HoldForm[integrand]|>
];
NormalizeOnShellPhaseSpace[integrand_] := Failure[
  "InvalidCutPhaseSpaceInput", <|"Integrand" -> HoldForm[integrand]|>
];
