(* Normalize the remaining scalar support of a current radial result. The reusable interval algorithm is in Mathematics/Integrals/CoordinateCharts.wl. *)

ClearAll[
  scalarEndpointFailure,
  scalarEndpointData,
  BuildScalarEndpointParameterization,
  ValidateScalarEndpointParameterizationIR
];

scalarEndpointFailure[tag_, data_Association : <||>] := Failure[tag, data];

scalarEndpointData[
  source : RadialBesselReductionIR[sourceID_, data_Association],
  parameter_Symbol
] := Module[
  {
    validated, target, records, record, variable, assumptions, supportFactors,
    interval, lower, upper, width, forward, inverse, expression,
    expressionWithoutSupport, remainingTheta, targetExpression,
    regulatorFactors, targetRegulators, targetRecord, targetIntegral,
    targetValidation, sourceWitnesses, targetWitnesses, evidence,
    evidenceValidation
  },
  validated = ValidateRadialBesselReductionIR[source];
  If[FailureQ[validated], Return[validated]];
  target = data["TargetRepresentation"];
  records = data["Variables"];
  If[
    ! MatchQ[target, _IRDeclaredIntegral] || Length[records] =!= 1 ||
      records[[1, "Role"]] =!= "ScalarParameter" ||
      records[[1, "Domain"]] =!= "OpenUnitInterval" ||
      records[[1, "Dimension"]] =!= IRScalar[1] ||
      records[[1, "MassDimension"]] =!= 0,
    Return[scalarEndpointFailure[
      "SingleOpenUnitScalarParameterRequired",
      <|"TargetRepresentation" -> HoldForm[target], "Variables" -> records|>
    ]]
  ];
  record = First[records];
  variable = record["Variable"];
  If[
    ! MatchQ[variable, _Symbol] || Context[variable] === "System`" ||
      Context[parameter] === "System`" || SameQ[parameter, variable] ||
      ! FreeQ[source, parameter],
    Return[scalarEndpointFailure[
      "FreshScalarEndpointParameterRequired",
      <|"SourceVariable" -> variable, "Parameter" -> parameter|>
    ]]
  ];
  assumptions = Lookup[data, "Assumptions", {}];
  supportFactors = data["SupportFactors"];
  If[supportFactors === {},
    Return[scalarEndpointFailure[
      "NontrivialScalarSupportRequired"
    ]]
  ];
  If[! AllTrue[supportFactors, MatchQ[#, _IRTheta] &],
    Return[scalarEndpointFailure[
      "ScalarThetaSupportRequired",
      <|"SupportFactors" -> supportFactors|>
    ]]
  ];
  interval = scalarOpenSupportInterval[variable, 0 < variable < 1, supportFactors, assumptions];
  If[FailureQ[interval], Return[interval]];
  lower = interval["Lower"];
  upper = interval["Upper"];
  width = interval["Width"];
  forward = lower + width parameter;
  inverse = Together[(variable - lower)/width];
  If[
    Together[(forward /. parameter -> inverse) - variable] =!= 0 ||
      Together[(inverse /. variable -> forward) - parameter] =!= 0 ||
      Together[D[forward, parameter] - width] =!= 0,
    Return[scalarEndpointFailure[
      "ScalarEndpointChartIdentityFailed"
    ]]
  ];
  expression = data["Expression"];
  If[
    ! FreeQ[
      expression,
      _IRPlusDistribution | _IREndpointDelta |
        _IREndpointMeromorphicContinuation
    ],
    Return[scalarEndpointFailure[
      "PreexistingEndpointDistributionUnsupported",
      <|"Expression" -> HoldForm[expression]|>
    ]]
  ];
  expressionWithoutSupport = expression /.
    Thread[supportFactors -> ConstantArray[IRScalar[1], Length[supportFactors]]];
  remainingTheta = Cases[expressionWithoutSupport, _IRTheta, Infinity];
  If[remainingTheta =!= {},
    Return[scalarEndpointFailure[
      "UnaccountedScalarThetaFactorsRemain",
      <|"ThetaFactors" -> DeleteDuplicates[remainingTheta]|>
    ]]
  ];
  targetExpression = canonicalizeIR[IRProduct[{
    IRScalar[width],
    expressionWithoutSupport /. variable -> forward
  }]];
  sourceWitnesses = Lookup[data, "TargetWitnesses", Missing["NotAvailable"]];
  If[! AssociationQ[sourceWitnesses],
    Return[scalarEndpointFailure[
      "CurrentRadialWitnessesRequired"
    ]]
  ];
  regulatorFactors = Lookup[sourceWitnesses, "RegulatorFactors", {}];
  targetRegulators = regulatorFactors /. variable -> forward;
  If[! FreeQ[targetRegulators, variable],
    Return[scalarEndpointFailure[
      "ScalarRegulatorMappingFailed",
      <|"RegulatorFactors" -> targetRegulators|>
    ]]
  ];
  targetRecord = <|
    "Variable" -> parameter,
    "Dimension" -> IRScalar[1],
    "Domain" -> "OpenUnitInterval",
    "Role" -> "ScalarParameter",
    "MassDimension" -> 0
  |>;
  targetIntegral = IRDeclaredIntegral[
    {parameter},
    {"OpenUnitInterval"},
    targetExpression,
    <|
      "VariableDimensions" -> {IRScalar[1]},
      "Measure" -> IRScalar[1],
      "MeasureApplication" -> "IncludedInExpression"
    |>
  ];
  targetValidation = ValidateIRDeclaredIntegral[targetIntegral];
  If[FailureQ[targetValidation], Return[targetValidation]];
  targetWitnesses = <|
    "Measure" -> IRScalar[1],
    "MeasureApplication" -> "IncludedInExpression",
    "SupportFactors" -> {},
    "SupportApplication" -> "EncodedByOpenUnitIntervalDomain",
    "RegulatorFactors" -> targetRegulators,
    "RegulatorApplication" -> "IncludedInExpression",
    "MeasurementFactors" -> Lookup[
      sourceWitnesses,
      "MeasurementFactors",
      Missing["NotSpecified"]
    ],
    "WeightApplication" -> Lookup[
      sourceWitnesses,
      "WeightApplication",
      Missing["NotSpecified"]
    ],
    "SourceMomentumRouting" -> Lookup[
      sourceWitnesses,
      "SourceMomentumRouting",
      Missing["NotSpecified"]
    ],
    "RequestedLimits" -> Lookup[sourceWitnesses, "RequestedLimits", {}],
    "EndpointMap" -> <|
      "SourceLower" -> lower,
      "SourceUpper" -> upper,
      "TargetLower" -> 0,
      "TargetUpper" -> 1
    |>
  |>;
  evidence = TransformEvidenceIR[
    {sourceID, "ScalarEndpointSupportParameterization"},
    <|
      "Kind" -> "ScalarEndpointSupportParameterization",
      "Status" -> "Qualified",
      "SourceRepresentation" -> source,
      "TargetRepresentation" -> targetIntegral,
      "Substitution" -> <|
        "Variable" -> variable,
        "Parameter" -> parameter,
        "Forward" -> forward,
        "Inverse" -> inverse,
        "ConsumedSupportFactors" -> supportFactors,
        "MappedRegulatorFactors" -> targetRegulators
      |>,
      "Jacobian" -> IRScalar[width],
      "Domain" -> <|
        "Status" -> "MappedWithSupport",
        "Source" -> <|
          "DeclaredDomain" -> "OpenUnitInterval",
          "SupportCondition" -> interval["Condition"],
          "ReducedSupport" -> interval["ReducedSupport"]
        |>,
        "Target" -> <|
          "Variable" -> parameter,
          "Domain" -> "OpenUnitInterval"
        |>
      |>,
      "Orientation" -> <|
        "Status" -> "Preserved",
        "Factor" -> IRScalar[1]
      |>,
      "BranchConditions" -> {
        <|
          "SupportProofAssumptions" -> interval["ExternalAssumptions"],
          "SourceInterval" -> {lower, upper},
          "PositiveWidth" -> width > 0
        |>,
        <|
          "EndpointSemantics" ->
            "The two physical support boundaries are retained as the target open-interval endpoints x=0 and x=1."
        |>
      },
      "BoundaryTerms" -> <|
        "Status" -> "NotApplicable",
        "Reason" ->
          "Exact affine reparameterization of the proven support interval; no endpoint value, distribution expansion, integration by parts or regulator limit is taken."
      |>,
      "Provenance" -> <|
        "SourceRadialReductionID" -> sourceID,
        "Construction" -> "ExactScalarSupportIntervalNormalization"
      |>,
      "Diagnostics" -> {}
    |>
  ];
  evidenceValidation = ValidateTransformEvidenceIR[evidence];
  If[FailureQ[evidenceValidation], Return[evidenceValidation]];
  <|
    "SourceRadialReduction" -> source,
    "Integral" -> targetIntegral,
    "Variables" -> {targetRecord},
    "SourceVariable" -> variable,
    "Parameter" -> parameter,
    "SourceInterval" -> {lower, upper},
    "ForwardScalar" -> forward,
    "InverseScalar" -> inverse,
    "JacobianScalar" -> width,
    "TargetWitnesses" -> targetWitnesses,
    "TransformEvidence" -> evidence,
    "ContributionIdentity" -> data["ContributionIdentity"],
    "CalculationTarget" -> data["CalculationTarget"],
    "ExpansionTargets" -> data["ExpansionTargets"]
  |>
];

BuildScalarEndpointParameterization[
  source_RadialBesselReductionIR,
  parameter_Symbol
] := Module[{data},
  data = scalarEndpointData[source, parameter];
  If[
    FailureQ[data],
    data,
    ScalarEndpointParameterizationIR[
      {source[[1]], "ScalarEndpointSupportParameterization"},
      data
    ]
  ]
];

BuildScalarEndpointParameterization[source_, parameter_] :=
  scalarEndpointFailure[
    "InvalidScalarEndpointParameterizationInput",
    <|"Source" -> HoldForm[source], "Parameter" -> HoldForm[parameter]|>
  ];

ValidateScalarEndpointParameterizationIR[
  object : ScalarEndpointParameterizationIR[_, data_Association]
] := Module[{rebuilt},
  If[
    ! KeyExistsQ[data, "SourceRadialReduction"] ||
      ! KeyExistsQ[data, "Parameter"],
    Return[scalarEndpointFailure[
      "IncompleteScalarEndpointParameterizationIR"
    ]]
  ];
  rebuilt = BuildScalarEndpointParameterization[
    data["SourceRadialReduction"],
    data["Parameter"]
  ];
  If[FailureQ[rebuilt], Return[rebuilt]];
  If[
    SameQ[object, rebuilt],
    object,
    scalarEndpointFailure[
      "ScalarEndpointParameterizationReconstructionMismatch"
    ]
  ]
];

ValidateScalarEndpointParameterizationIR[_] := scalarEndpointFailure[
  "InvalidScalarEndpointParameterizationIR"
];
