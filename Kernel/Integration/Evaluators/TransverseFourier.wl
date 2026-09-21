(* Current parameterization to transverse Fourier reduction. Reconstructs source data, conditions, witnesses and transform evidence. *)

ClearAll[
  transverseFourierParameterAssumptions,
  transverseFourierData,
  ReduceTransverseFourier,
  ValidateTransverseFourierReductionIR
];

transverseFourierParameterAssumptions[data_Association] := Module[
  {parameters, records, parameterAssumptions, variableAssumptions,
   supportFactors, supportAssumptions},
  parameters = DeleteDuplicates@Cases[
    {data["SourceTask"][[2, "Parameters"]], data["CoordinateScales"]},
    p_IRScalarParameter :> p,
    Infinity
  ];
  parameterAssumptions = Flatten@Map[
    Function[p,
      Module[{pd = p[[2]], ordinary},
        ordinary = coefficientDomainToOrdinary[pd["Expression"]];
        If[
          MissingQ[ordinary],
          {},
          Join[{Element[ordinary, pd["Domain"]]}, pd["Assumptions"]]
        ]
      ]
    ],
    parameters
  ];
  records = data["Variables"];
  variableAssumptions = Flatten@Map[
    Function[record,
      Switch[record["Domain"],
        "OpenUnitInterval", {0 < record["Variable"] < 1},
        "Positive", {record["Variable"] > 0},
        _, {}
      ]
    ],
    records
  ];
  supportFactors = Lookup[
    Lookup[data, "TargetWitnesses", <||>],
    "SupportFactors",
    {}
  ];
  (* A theta support is used here only on the interior of its support to prove
     the local Fourier scale is real.  The endpoint itself is not removed; it
     remains an endpoint of the target radial/scalar integral and is carried in
     the transform evidence for later distribution/regulator treatment. *)
  supportAssumptions = DeleteMissing@Map[
    Function[factor,
      Replace[
        factor,
        IRTheta[argument_] :> With[{
          ordinary = coefficientDomainToOrdinary[argument]
        }, If[MissingQ[ordinary], Missing["Unsupported"], ordinary > 0]],
        {0}
      ]
    ],
    supportFactors
  ];
  DeleteDuplicates@Join[
    parameterAssumptions,
    variableAssumptions,
    supportAssumptions
  ]
];

transverseFourierData[
  source : PhaseSpaceParameterizationIR[sourceID_, sourceData_Association]
] := Module[
  {validated, sourceTask, sourceIntegral, records, transverseRecords,
   transverseRecord, transverse, dimension, parentSpace, parameterizations,
   parameterization, momentumRule, directions, rules, stabilized, terms, radial,
   positionSpaces, metricFactors, metricFactor, assumptions, termData,
   targetRecords, radialRecord, radialJacobian, targetExpression, sourceMeasure,
   scalarizedMeasure, targetMeasure, targetIntegral, targetValidation, sourceWitnesses,
   supportFactors, regulatorFactors, witnessFailure, targetWitnesses,
   evidence, evidenceValidation},
  validated = ValidatePhaseSpaceParameterizationIR[source];
  If[FailureQ[validated], Return[validated]];
  sourceTask = sourceData["SourceTask"];
  sourceIntegral = sourceData["Integral"];
  records = sourceData["Variables"];
  transverseRecords = Select[records, #["Role"] === "Transverse" &];
  If[Length[transverseRecords] =!= 1 ||
      transverseRecords[[1, "Domain"]] =!= "Full",
    Return[transverseFourierFailure[
      "SingleFullTransverseIntegrationRequired",
      <|"Variables" -> records|>
    ]]
  ];
  transverseRecord = First[transverseRecords];
  transverse = transverseRecord["Variable"];
  dimension = transverseRecord["Dimension"];
  If[! MatchQ[transverse, IRMomentum[_IRDummyMomentum, parent_IRAlgebraSpace]],
    Return[transverseFourierFailure[
      "TransverseMomentumVariableRequired",
      <|"Variable" -> HoldForm[transverse]|>
    ]]
  ];
  parentSpace = transverse[[2]];
  parameterizations = sourceTask[[2, "Integration", "OnShellParameterization"]];
  parameterization = SelectFirst[
    parameterizations,
    Lookup[#, "TransverseVariable", Missing["NotSpecified"]] === transverse &,
    Missing["NotFound"]
  ];
  If[MissingQ[parameterization],
    Return[transverseFourierFailure[
      "TransverseOnShellParameterizationRequired"
    ]]
  ];
  (* A region may retain only the leading hard component of the record
     owning the free coordinate.  Its soft recoil can simultaneously appear
     in another (eliminated) momentum's TransverseSolution.  Recover the common
     declared light-cone frame from all records sharing this coordinate,
     never from an assumption about which cut particle owned the pivot. *)
  momentumRule = Lookup[Select[parameterizations,
    SameQ[Lookup[#, "TransverseVariable", None], transverse] ||
      ! FreeQ[Lookup[#, "TransverseSolution", None], transverse] &],
    "MomentumRule", {}];
  directions = DeleteDuplicates@Cases[
    momentumRule,
    m : IRMomentum[_IRLightConeDirection, parentSpace] :> m,
    Infinity
  ];
  If[Length[directions] =!= 2,
    Return[transverseFourierFailure[
      "TwoLightConeDirectionsRequired",
      <|"MomentumRule" -> HoldForm[momentumRule]|>
    ]]
  ];
  rules = transverseFourierOrthogonalityRules[transverse, directions];
  stabilized = transverseScalarNormalize[
    sourceIntegral[[3]], {transverse}, directions, parentSpace, rules
  ];
  If[FailureQ[stabilized], Return[stabilized]];
  If[
    ! FreeQ[
      stabilized,
      (tensor : IRTensor["EikonalLinearDenominator", ___] /;
        ! FreeQ[tensor, transverse]) |
      (propagator : IRPropagatorDenominator[___] /;
        ! FreeQ[propagator, transverse])
    ],
    Return[transverseFourierFailure[
      "UnnormalizedTransverseDenominatorRemains"
    ]]
  ];
  (* The angular transform is linear.  Expose the exact additive terms of
     a summed scalar source before locating its Fourier characters; otherwise
     a factored sum of different phases is mistaken for one nonlinear phase. *)
  stabilized = canonicalizeIR[algebraExpandProducts[stabilized]];
  If[FailureQ[stabilized], Return[stabilized]];
  terms = If[Head[stabilized] === IRSum, stabilized[[1]], {stabilized}];
  (* The target coordinate identity must not itself contain the eliminated
     vector; otherwise a structural FreeQ check would mistake provenance in the
     coordinate label for residual transverse mathematics. *)
  radial = IRRadialCoordinate[{sourceID, "TransverseRadius"}];
  positionSpaces = DeleteDuplicates@Cases[
    stabilized,
    IRExternalVector[_, space_IRAlgebraSpace, data_Association] /;
      data["GeometricRole"] === "Position" :> space,
    Infinity
  ];
  If[positionSpaces === {},
    Return[transverseFourierFailure["FourierPositionSpaceRequired"]]
  ];
  metricFactors = DeleteDuplicates[
    Lookup[#[[2]], "EuclideanNormFactor", Missing["NotSpecified"]] & /@
      positionSpaces
  ];
  If[Length[metricFactors] =!= 1 ||
      ! MemberQ[{IRScalar[-1], IRScalar[1]}, First[metricFactors]],
    Return[transverseFourierFailure[
      "DeclaredEuclideanTransverseMetricRequired",
      <|"PositionSpaces" -> positionSpaces, "MetricFactors" -> metricFactors|>
    ]]
  ];
  metricFactor = First[metricFactors];
  assumptions = transverseFourierParameterAssumptions[sourceData];
  termData = transverseFourierTerm[
      #, transverse, radial, dimension, parentSpace, metricFactor, assumptions
    ] & /@ terms;
  If[AnyTrue[termData, FailureQ], Return[SelectFirst[termData, FailureQ]]];
  radialRecord = <|
    "Variable" -> radial,
    "Dimension" -> IRScalar[1],
    "Domain" -> "NonNegative",
    "Role" -> "Radial",
    "MassDimension" -> 1,
    "SourceVariable" -> transverse
  |>;
  targetRecords = records /. transverseRecord -> radialRecord;
  radialJacobian = IRPower[
    radial,
    transverseFourierSum[{dimension, IRScalar[-1]}]
  ];
  targetExpression = transverseFourierProduct[{
    radialJacobian,
    transverseFourierSum[Lookup[termData, "Expression"]]
  }];
  sourceMeasure = sourceIntegral[[4, "Measure"]];
  scalarizedMeasure = transverseScalarNormalize[
    sourceMeasure, {transverse}, directions, parentSpace, rules
  ];
  If[FailureQ[scalarizedMeasure], Return[scalarizedMeasure]];
  scalarizedMeasure = scalarizedMeasure /. First[termData]["SelfScalarProductRule"];
  If[! FreeQ[scalarizedMeasure, transverse],
    Return[transverseFourierFailure[
      "TransverseMeasureNotRadial",
      <|"Measure" -> HoldForm[scalarizedMeasure]|>
    ]]
  ];
  targetMeasure = transverseFourierProduct[{radialJacobian, scalarizedMeasure}];
  sourceWitnesses = sourceData["TargetWitnesses"];
  supportFactors = transverseFourierReduceWitness[
      #, transverse, directions, parentSpace, rules,
      First[termData]["SelfScalarProductRule"]
    ] & /@ Lookup[sourceWitnesses, "SupportFactors", {}];
  regulatorFactors = transverseFourierReduceWitness[
      #, transverse, directions, parentSpace, rules,
      First[termData]["SelfScalarProductRule"]
    ] & /@ Lookup[sourceWitnesses, "RegulatorFactors", {}];
  witnessFailure = SelectFirst[
    Join[supportFactors, regulatorFactors],
    FailureQ,
    Missing["NotFound"]
  ];
  If[FailureQ[witnessFailure], Return[witnessFailure]];
  targetWitnesses = <|
    "Measure" -> targetMeasure,
    "MeasureApplication" -> "IncludedInExpression",
    "SupportFactors" -> supportFactors,
    "SupportApplication" -> "IncludedInExpression",
    "RegulatorFactors" -> regulatorFactors,
    "RegulatorApplication" -> "IncludedInExpression",
    "MeasurementFactors" -> <|
      "Status" -> "ConsumedByFourierBesselTransform",
      "SourceFactors" -> Lookup[sourceWitnesses, "MeasurementFactors", {}]
    |>,
    "WeightApplication" -> "ConsumedIntoExpression",
    "SourceMomentumRouting" -> Lookup[
      sourceWitnesses,
      "SourceMomentumRouting",
      Missing["NotSpecified"]
    ]
  |>;
  targetIntegral = IRDeclaredIntegral[
    Lookup[targetRecords, "Variable"],
    Lookup[targetRecords, "Domain"],
    targetExpression,
    <|
      "VariableDimensions" -> Lookup[targetRecords, "Dimension"],
      "Measure" -> targetMeasure,
      "MeasureApplication" -> "IncludedInExpression"
    |>
  ];
  targetValidation = ValidateIRDeclaredIntegral[targetIntegral];
  If[FailureQ[targetValidation], Return[targetValidation]];
  evidence = TransformEvidenceIR[
    {sourceID, "FourierBesselTransform"},
    <|
      "Kind" -> "FourierBesselTransform",
      "Status" -> "Qualified",
      "SourceRepresentation" -> source,
      "TargetRepresentation" -> targetIntegral,
      "Substitution" -> <|
        "OrthogonalityRules" -> rules,
        "RadialCoordinate" -> radial,
        "EuclideanNormFactor" -> metricFactor,
        "TermTransforms" -> KeyTake[
          #,
          {
            "PhaseData", "FourierScale", "BesselOrder",
            "ZeroScaleAngularLimit", "SelfScalarProductRule"
          }
        ] & /@ termData
      |>,
      "Jacobian" -> radialJacobian,
      "Domain" -> <|
        "Status" -> "MappedWithSupport",
        "Source" -> <|"Variable" -> transverse, "Domain" -> "Full",
          "Dimension" -> dimension|>,
        "Target" -> <|"Variable" -> radial, "Domain" -> "NonNegative",
          "AngularIntegration" -> "ExactFourierBessel"|>
      |>,
      "Orientation" -> <|"Status" -> "Preserved", "Factor" -> IRScalar[1]|>,
      "BranchConditions" -> {
        <|"EuclideanNormFactor" -> metricFactor|>,
        <|"FourierScale" -> "Real", "AbsoluteValueUsed" -> True|>,
        <|
          "ZeroFourierScale" -> "ContinuousExtension",
          "AngularKernelLimits" -> Lookup[termData, "ZeroScaleAngularLimit"]
        |>,
        <|
          "FourierScaleRealityProofAssumptions" -> assumptions,
          "SupportBoundaryTreatment" ->
            "Support interior is used only for the reality proof; support endpoints remain in the target integral for later endpoint/distribution analysis."
        |>
      },
      "BoundaryTerms" -> <|
        "Status" -> "NotApplicable",
        "Reason" -> "Exact radial coordinates and exact angular Fourier integration; no integration by parts, endpoint discard or regulator limit is taken."
      |>,
      "Provenance" -> <|
        "SourceTaskID" -> sourceTask[[1]],
        "SourceParameterizationID" -> sourceID,
        "Construction" -> "ExactScalarTransverseFourierBesselReduction"
      |>,
      "Diagnostics" -> {}
    |>
  ];
  evidenceValidation = ValidateTransformEvidenceIR[evidence];
  If[FailureQ[evidenceValidation], Return[evidenceValidation]];
  <|
    "SourceParameterization" -> source,
    "Integral" -> targetIntegral,
    "Variables" -> targetRecords,
    "TransverseVariable" -> transverse,
    "RadialVariable" -> radial,
    "TransverseDimension" -> dimension,
    "EuclideanNormFactor" -> metricFactor,
    "TermData" -> termData,
    "TargetWitnesses" -> targetWitnesses,
    "TransformEvidence" -> evidence,
    "ContributionIdentity" -> sourceData["ContributionIdentity"],
    "CalculationTarget" -> sourceData["CalculationTarget"]
  |>
];

ReduceTransverseFourier[source_PhaseSpaceParameterizationIR] := Module[{data},
  data = transverseFourierData[source];
  If[
    FailureQ[data],
    data,
    TransverseFourierReductionIR[
      {source[[1]], "FourierBesselTransform"},
      data
    ]
  ]
];

ReduceTransverseFourier[source_] := transverseFourierFailure[
  "InvalidTransverseFourierInput",
  <|"Source" -> HoldForm[source]|>
];

ValidateTransverseFourierReductionIR[
  object:TransverseFourierReductionIR[id_,data_Association]
] := Module[
  {required,source,sourceData,integral,evidence,validated},
  required={
    "SourceParameterization","Integral","Variables","TransverseVariable",
    "RadialVariable","TransverseDimension","EuclideanNormFactor","TermData",
    "TargetWitnesses","TransformEvidence","ContributionIdentity",
    "CalculationTarget"
  };
  If[
    Sort[Keys[data]]=!=Sort[required],
    Return[
      transverseFourierFailure[
        "InvalidTransverseFourierReductionIRData",
        <|
          "MissingKeys"->Complement[required,Keys[data]],
          "UnknownKeys"->Complement[Keys[data],required]
        |>
      ],
      Module
    ]
  ];

  source=data["SourceParameterization"];
  If[!MatchQ[source,_PhaseSpaceParameterizationIR],
    Return[
      transverseFourierFailure[
        "SourcePhaseSpaceParameterizationRequired"
      ],
      Module
    ]
  ];
  validated=ValidatePhaseSpaceParameterizationIR[source];
  If[FailureQ[validated],Return[validated,Module]];
  sourceData=source[[2]];

  integral=data["Integral"];
  validated=ValidateIRDeclaredIntegral[integral];
  If[FailureQ[validated],Return[validated,Module]];

  evidence=data["TransformEvidence"];
  validated=ValidateTransformEvidenceIR[evidence];
  If[FailureQ[validated],Return[validated,Module]];

  If[
    !SameQ[id,{source[[1]],"FourierBesselTransform"}] ||
      !ListQ[data["Variables"]] ||
      !AllTrue[data["Variables"],AssociationQ] ||
      !ListQ[data["TermData"]] ||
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
      transverseFourierFailure[
        "InconsistentTransverseFourierReductionIR"
      ],
      Module
    ]
  ];

  object
];

ValidateTransverseFourierReductionIR[_] :=
  transverseFourierFailure[
    "InvalidTransverseFourierReductionIR"
  ];
