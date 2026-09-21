(* Calculation-side phase-space materialization.
   Generic coordinate, constraint and Jacobian mathematics lives in
   Mathematics/Kinematics/PhaseSpace.wl. *)

ClearAll[
  calculationPhaseSpaceBasis,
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
  AggregateOnShellPhaseSpaceContributions,
  calculationPhaseSpaceProvenance,
  calculationPhaseSpaceMeasurementFactors,
  calculationPhaseSpaceRapidityFactors,
  calculationPhaseSpaceDiagnostics,
  calculationPhaseSpaceSourceData,
  calculationBuildOnShellPhaseSpaceIR,
  ReduceCutPhaseSpace
];

calculationPhaseSpaceBasis[data_Association] := data["LightConeBasis"];

(* Public bare-momentum input is editable. Validate that stage once before
   deriving its cut measure; the coordinate transform returns OnShellPhaseSpaceIR
   and must not be revalidated with the bare-momentum contract. *)
calculationPhaseSpaceSourceData[
  integrand : BareIntegrandIR[_, data_Association]
] := Module[{validation, measure, factors, declarations},
  validation = ValidateBareIntegrandIR[integrand];
  If[FailureQ[validation], Return[validation]];
  measure = bareIntegrandCutMeasure[data["CutMeasureData"]];
  If[FailureQ[measure], Return[measure]];
  declarations = CutMeasurePhaseSpaceFactors[data["CutMeasureData"]];
  If[FailureQ[declarations], Return[declarations]];
  If[! FreeQ[{measure, data["Expression"]}, _IRCutPhaseSpaceFactor],
    Return[Failure["UnmaterializedCutPhaseSpaceRegulator", <||>]]
  ];
  factors = If[KeyExistsQ[data, "RapidityFactors"], data["RapidityFactors"],
    If[declarations === {}, {},
      Return[Failure["UnmaterializedCutPhaseSpaceRegulator", <||>]]]];
  If[! ListQ[factors] || ! FreeQ[factors, _Failure | _Missing | $Failed],
    Return[Failure["InvalidMaterializedRapidityFactors", <||>]]];
  (* A bare full-momentum domain exists even when no on-shell cut is
       present. The phase-space map subsequently replaces only cut momenta;
       it must not manufacture the virtual measure as a side effect of a cut. *)
    Join[data, <|"Measure" -> measure, "RapidityFactors" -> factors,
      "IntegrationVariables" -> phaseSpaceVariablesForMomenta[data["IntegrationMomenta"], {}]|>]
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
      phaseSpaceUnparameterizedData[sourceData, {}],
      phaseSpaceUnparameterizedData[
        sourceData,
        {phaseSpaceConstraintDiagnostic[
          "LightConeBasisUnavailable",
          "Positive-energy on-shell cut momenta are present, but no explicit LightConeBasis was materialized by Calculation."
        ]}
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
    data["TLoopMomentumBasis"],
    data["AntiTLoopMomentumBasis"]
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
  expression = data["Expression"];
  allPoles = DeleteDuplicates@Cases[
    {
      expression,
      data["Measure"]
    },
    _IRPolePrescription,
    Infinity
  ];
  branchMomenta = Cases[
      data[#],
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

AggregateOnShellPhaseSpaceContributions[
  sources : {OnShellPhaseSpaceIR[_, _Association] ..}
] := Module[
  {
    ids,
    data,
    statuses,
    fixed,
    expressions,
    expression,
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
  statuses = Lookup[data, "Status", Missing["NotSpecified"]];
  If[
    ! AllTrue[statuses, SameQ[#, "Normalized"] &],
    Return[Failure[
      "InvalidOnShellAggregationSourceStatus",
      <|"SourceStatuses" -> statuses|>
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
      provenance["RealizationKey"]
    ],
    {ids, provenances}
  ];
  sourceRecords = MapThread[
    Function[{id, provenance},
      Join[
        <|
          "OnShellPhaseSpaceID" -> id,
          "RealizationKey" -> provenance["RealizationKey"]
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

calculationPhaseSpaceMeasurementFactors[data_Association] := {
  data["MeasurementExpression"]
};

calculationPhaseSpaceRapidityFactors[data_Association] := DeleteCases[
  data["RapidityFactors"],
  IRScalar[1]
];

calculationPhaseSpaceDiagnostics[data_Association] :=
  data["OnShellPhaseSpaceReduction"]["Diagnostics"];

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
    required, missing, reductionKeys,
    constraintReductionData,
    openDiracData
  },
  required = Join[bareIntegrandRequiredKeys,
    {"OnShellPhaseSpaceReduction", "Measure", "IntegrationVariables", "RapidityFactors"}];
  missing = Complement[required, Keys[data]];
  If[missing =!= {}, Return[Failure["IncompleteOnShellPhaseSpaceInput", <|
    "MissingKeys" -> missing|>]]];
  reduction = data["OnShellPhaseSpaceReduction"];
  reductionKeys = {
    "ReductionApplied", "Status", "OriginalConstraints", "EliminatedConstraints",
    "ResidualConstraints", "Parameterizations", "JacobianFactors",
    "ConstraintJacobianFactors", "SupportFactors", "ResidualConstraintFactors",
    "CoordinateRules", "EliminatedCoordinates", "Systems", "TopLevelTermCount",
    "TermReductions", "Diagnostics"
  };
  If[! AssociationQ[reduction] || ! ContainsAll[Keys[reduction], reductionKeys],
    Return[Failure["IncompleteOnShellPhaseSpaceReduction", <||>]]];
  If[! MemberQ[{"Accepted", "NotRequired", "Unreduced"}, reduction["Status"]],
    Return[Failure["InvalidOnShellConstraintReductionStatus", <|
      "Status" -> reduction["Status"]|>]]
  ];
  parameterizations = reduction["Parameterizations"];
  integrationVariables = data["IntegrationVariables"];
  phaseSpaceVariables = DeleteCases[
    calculationPhaseSpaceVariableData[#, parameterizations] & /@
      integrationVariables,
    Nothing
  ];
  virtualLoopMomenta = Select[
    calculationPhaseSpaceBasisMomenta[data],
    MemberQ[data["IntegrationMomenta"], #] &
  ];
  noVirtualLoopQ = virtualLoopMomenta === {};
  constraintReductionData = KeyTake[reduction, {
    "Status", "OriginalConstraints", "EliminatedConstraints", "ResidualConstraints",
    "ConstraintJacobianFactors", "CoordinateRules", "EliminatedCoordinates",
    "Systems", "TopLevelTermCount", "TermReductions", "Diagnostics"
  }];
  openDiracData = KeyTake[
    data,
    {"OpenDiracProjection", "OpenIndexPairs"}
  ];
  OnShellPhaseSpaceIR[
    integrandID,
    Join[<|
      (* Normalized describes this complete representation; unresolved
         constraints retain their independent status below. *)
      "Status" -> "Normalized",
      "Expression" -> data["Expression"],
      "OpenIndices" -> data["OpenIndices"],
      "Measure" -> data["Measure"],
      "CutParticles" -> data["CutParticles"],
      "CutMeasureData" -> data["CutMeasureData"],
      "CutMomentumBasis" -> data["CutMomentumBasis"],
      "TLoopMomentumBasis" -> data["TLoopMomentumBasis"],
      "AntiTLoopMomentumBasis" -> data["AntiTLoopMomentumBasis"],
      "PolePrescriptions" -> calculationPhaseSpacePoleData[data],
      "EdgeMomentumMap" -> data["EdgeMomentumMap"],
      "SourceMomentumMap" -> data["SourceMomentumMap"],
      "ProblemID" -> data["ProblemID"],
      "IntegrationMomenta" -> data["IntegrationMomenta"],
      "IntegrationVariables" -> integrationVariables,
      "PhaseSpaceVariables" -> phaseSpaceVariables,
      "VirtualLoopMomenta" -> virtualLoopMomenta,
      "OnShellParameterization" -> parameterizations,
      "LightConeBasis" -> data["LightConeBasis"],
      "KinematicRules" -> data["KinematicRules"],
      "SupportFactors" -> reduction["SupportFactors"],
      "ConstraintReduction" -> constraintReductionData,
      "MeasurementFactors" -> calculationPhaseSpaceMeasurementFactors[data],
      "RapidityFactors" -> calculationPhaseSpaceRapidityFactors[data],
      "NoVirtualLoopQ" -> noVirtualLoopQ,
      "Dimension" -> data["Dimension"],
      "Parameters" -> data["Parameters"],
      "PerturbativeOrder" -> data["PerturbativeOrder"],
      "ContributionMetadata" -> data["ContributionMetadata"],
      "Provenance" -> calculationPhaseSpaceProvenance[data],
      "Diagnostics" -> calculationPhaseSpaceDiagnostics[data]
    |>, openDiracData]
  ]
];

ReduceCutPhaseSpace[integrand_, basis_] := Failure[
  "InvalidCutPhaseSpaceInput", <|"Integrand" -> HoldForm[integrand], "Basis" -> basis|>
];
ReduceCutPhaseSpace[integrand_] := Failure[
  "InvalidCutPhaseSpaceInput", <|"Integrand" -> HoldForm[integrand]|>
];
