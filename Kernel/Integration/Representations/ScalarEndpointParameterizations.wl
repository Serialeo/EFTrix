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
  (* An empty additional-support list means the entire already declared
     open unit interval, not missing domain information. The same interval
     solver proves its endpoints; no boundary is deleted or invented. *)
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
    "CalculationTarget" -> data["CalculationTarget"]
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
  object:ScalarEndpointParameterizationIR[id_,data_Association]
] := Module[
  {required,source,sourceData,integral,evidence,validated,parameter},
  required={
    "SourceRadialReduction","Integral","Variables","SourceVariable",
    "Parameter","SourceInterval","ForwardScalar","InverseScalar",
    "JacobianScalar","TargetWitnesses","TransformEvidence",
    "ContributionIdentity","CalculationTarget"
  };
  If[
    Sort[Keys[data]]=!=Sort[required],
    Return[
      scalarEndpointFailure[
        "InvalidScalarEndpointParameterizationIRData",
        <|
          "MissingKeys"->Complement[required,Keys[data]],
          "UnknownKeys"->Complement[Keys[data],required]
        |>
      ],
      Module
    ]
  ];

  source=data["SourceRadialReduction"];
  If[!MatchQ[source,_RadialBesselReductionIR],
    Return[
      scalarEndpointFailure[
        "SourceRadialBesselReductionRequired"
      ],
      Module
    ]
  ];
  validated=ValidateRadialBesselReductionIR[source];
  If[FailureQ[validated],Return[validated,Module]];
  sourceData=source[[2]];

  integral=data["Integral"];
  validated=ValidateIRDeclaredIntegral[integral];
  If[FailureQ[validated],Return[validated,Module]];

  evidence=data["TransformEvidence"];
  validated=ValidateTransformEvidenceIR[evidence];
  If[FailureQ[validated],Return[validated,Module]];

  parameter=data["Parameter"];
  If[
    !SameQ[id,{source[[1]],"ScalarEndpointSupportParameterization"}] ||
      !MatchQ[parameter,_Symbol] ||
      !ListQ[data["Variables"]] ||
      Length[data["Variables"]]=!=1 ||
      !AllTrue[data["Variables"],AssociationQ] ||
      !SameQ[
        Lookup[First[data["Variables"]],"Variable",Missing["NotSpecified"]],
        parameter
      ] ||
      !ListQ[data["SourceInterval"]] ||
      Length[data["SourceInterval"]]=!=2 ||
      !AssociationQ[data["TargetWitnesses"]] ||
      !SameQ[evidence[[2,"SourceRepresentation"]],source] ||
      !SameQ[evidence[[2,"TargetRepresentation"]],integral] ||
      !SameQ[
        data["ContributionIdentity"],
        sourceData["ContributionIdentity"]
      ] ||
      !SameQ[
        data["CalculationTarget"],
        sourceData["CalculationTarget"]
      ] ||
      !FreeQ[data,_Failure|$Failed|$Aborted],
    Return[
      scalarEndpointFailure[
        "InconsistentScalarEndpointParameterizationIR"
      ],
      Module
    ]
  ];

  object
];

ValidateScalarEndpointParameterizationIR[_] :=
  scalarEndpointFailure[
    "InvalidScalarEndpointParameterizationIR"
  ];
