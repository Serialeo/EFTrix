(* Current Fourier reduction to radial reduction. Owns source validation, remaining variables, witnesses and evidence. *)

ClearAll[
  radialBesselAssumptions,
  radialBesselData,
  ReduceRadialBessel,
  ValidateRadialBesselReductionIR
];

radialBesselAssumptions[data_Association] := Module[{source},
  source = data["SourceParameterization"];
  transverseFourierParameterAssumptions[source[[2]]]
];

radialBesselData[
  source : TransverseFourierReductionIR[sourceID_, data_Association]
] := Module[
  {
    validated, integral, records, radialRecords, radialRecord, radial,
    dimension, assumptions, expanded, monomials, termData, remainingRecords,
    targetExpression, targetRepresentation, targetIntegral, validation,
    parameterization, parameterizationData, sourceWitnesses, evidence,
    evidenceValidation, supportFactors, regulatorFactors,
    targetWitnesses
  },
  validated = ValidateTransverseFourierReductionIR[source];
  If[FailureQ[validated], Return[validated, Module]];
  integral = data["Integral"];
  records = data["Variables"];
  radialRecords = Select[records, #["Role"] === "Radial" &];
  If[
    Length[radialRecords] =!= 1 ||
      radialRecords[[1, "Domain"]] =!= "NonNegative" ||
      radialRecords[[1, "Dimension"]] =!= IRScalar[1],
    Return[radialBesselFailure[
      "SingleNonNegativeRadialIntegrationRequired",
      <|"Variables" -> records|>
    ], Module]
  ];
  radialRecord = First[radialRecords];
  radial = radialRecord["Variable"];
  dimension = data["TransverseDimension"];
  assumptions = radialBesselAssumptions[data];
  (* Radial qualification is termwise.  Exact algebraic sums may remain
     nested inside products after an upstream gauge-complete aggregation; put
     the current scalar kernel into distributive additive normal form before
     classifying radial factors.  This is an exact representation change, not
     a physical contribution selection or an integration step. *)
  expanded = canonicalizeIR[algebraExpandProducts[integral[[3]]]];
  monomials = If[Head[expanded] === IRSum, expanded[[1]], {expanded}];
  monomials = Select[monomials, ! radialBesselZeroMonomialQ[#] &];
  termData = radialBesselTermData[
      #, radial, assumptions
    ] & /@ monomials;
  If[AnyTrue[termData, FailureQ],
    Return[SelectFirst[termData, FailureQ], Module]
  ];
  remainingRecords = DeleteCases[records, radialRecord];
  targetExpression = If[
    termData === {},
    IRScalar[0],
    radialBesselSum[Lookup[termData, "Expression"]]
  ];
  targetRepresentation = If[
    remainingRecords === {},
    targetExpression,
    targetIntegral = IRDeclaredIntegral[
      Lookup[remainingRecords, "Variable"],
      Lookup[remainingRecords, "Domain"],
      targetExpression,
      <|
        "VariableDimensions" -> Lookup[remainingRecords, "Dimension"],
        "Measure" -> IRScalar[1],
        "MeasureApplication" -> "IncludedInExpression"
      |>
    ];
    validation = ValidateIRDeclaredIntegral[targetIntegral];
    If[FailureQ[validation], Return[validation, Module]];
    targetIntegral
  ];
  parameterization = data["SourceParameterization"];
  parameterizationData = parameterization[[2]];
  sourceWitnesses = Lookup[
    data,
    "TargetWitnesses",
    Missing["NotAvailable"]
  ];
  If[! AssociationQ[sourceWitnesses],
    Return[radialBesselFailure[
      "CurrentFourierWitnessesRequired"
    ], Module]
  ];
  supportFactors = Lookup[sourceWitnesses, "SupportFactors", {}];
  regulatorFactors = Lookup[sourceWitnesses, "RegulatorFactors", {}];
  If[
    ! FreeQ[supportFactors, radial] ||
      ! FreeQ[regulatorFactors, radial],
    Return[radialBesselFailure[
      "RadialDependentSupportOrRegulatorWitnessUnsupported",
      <|
        "SupportFactors" -> supportFactors,
        "RegulatorFactors" -> regulatorFactors
      |>
    ], Module]
  ];
  targetWitnesses = <|
    "Measure" -> IRScalar[1],
    "MeasureApplication" -> "IncludedInExpression",
    "SupportFactors" -> supportFactors,
    "SupportApplication" -> Lookup[
      sourceWitnesses,
      "SupportApplication",
      "IncludedInExpression"
    ],
    "RegulatorFactors" -> regulatorFactors,
    "RegulatorApplication" -> Lookup[
      sourceWitnesses,
      "RegulatorApplication",
      "IncludedInExpression"
    ],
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
    ]
  |>;
  evidence = TransformEvidenceIR[
    {sourceID, "RadialBesselTransform"},
    <|
      "Kind" -> "RadialBesselTransform",
      "Status" -> "Qualified",
      "SourceRepresentation" -> source,
      "TargetRepresentation" -> targetRepresentation,
      "Substitution" -> <|
        "RadialVariable" -> radial,
        "TermIntegrals" -> KeyTake[
          #,
          {
            "KernelClass", "BesselOrder", "FourierScale",
            "RadialPowerOffset", "RationalNormalForm", "PieceIntegrals",
            "PoleResolution", "ContactTermResolutions"
          }
        ] & /@ termData,
        "ExactZeroAfterRadialNormalization" -> TrueQ[termData === {}],
        "ResidualMeasure" -> IRScalar[1],
        "MeasureAccounting" ->
          "The source declared-integral measure is already IncludedInExpression; the radial definite integral consumes its radial dependence and the remaining target measure is unity."
      |>,
      "Jacobian" -> IRScalar[1],
      "Domain" -> <|
        "Status" -> "MappedWithSupport",
        "Source" -> <|
          "Variable" -> radial,
          "Domain" -> "NonNegative",
          "RemainingVariables" -> remainingRecords
        |>,
        "Target" -> <|
          "RemainingVariables" -> remainingRecords,
          "SupportFactors" -> supportFactors
        |>
      |>,
      "Orientation" -> <|
        "Status" -> "NotApplicable",
        "Factor" -> IRScalar[1]
      |>,
      "BranchConditions" -> If[
        termData === {},
        {},
        Join[
          Lookup[termData, "FourierScaleBranch"],
          DeleteDuplicates@Flatten[
            Lookup[
              Lookup[termData, "RationalNormalForm"],
              "BranchConditions",
              {}
            ],
            1
          ],
          DeleteDuplicates@Flatten[
            Lookup[
              Flatten[Lookup[termData, "PieceIntegrals"], 1],
              "KinematicConditions",
              {}
            ],
            1
          ],
          Map[
            <|
              "Condition" -> "InitialRadialConvergenceStrip",
              "Inequalities" -> #,
              "Continuation" ->
                "The recorded exact rational-normal-form Hankel/Bessel representation defines the meromorphic continuation in the dimensional parameters away from its poles, after any recorded prescription/contact proof is established in a common initial strip."
            |> &,
            DeleteCases[Lookup[termData, "ConvergenceStrip"], None]
          ]
        ]
      ],
      "BoundaryTerms" -> <|
        "Status" -> "NotApplicable",
        "Reason" ->
          "Exact t=r^2 rational normalization is performed before Hankel/Bessel evaluation. Polynomial normal-form pieces are removed only as zero-Fourier-scale contact distributions on the explicit positive-scale branch; homogeneous +/-i0 factors are removed only by the recorded numerator-zero or initial-strip proof. No integration by parts, unproved endpoint discard, scalar endpoint distribution expansion or regulator limit is taken."
      |>,
      "Provenance" -> <|
        "SourceFourierReductionID" -> sourceID,
        "SourceTaskID" -> parameterizationData["SourceTask"][[1]],
        "Construction" -> If[
          termData === {},
          "ExactZeroRadialReduction",
          "ExactRadialRationalHankelReduction"
        ]
      |>,
      "Diagnostics" -> {}
    |>
  ];
  evidenceValidation = ValidateTransformEvidenceIR[evidence];
  If[FailureQ[evidenceValidation], Return[evidenceValidation, Module]];
  <|
    "SourceFourierReduction" -> source,
    "TargetRepresentation" -> targetRepresentation,
    "Variables" -> remainingRecords,
    "Expression" -> targetExpression,
    "RadialVariable" -> radial,
    "TermData" -> termData,
    "SourceMeasureWitness" -> integral[[4, "Measure"]],
    "SourceMeasureApplication" -> integral[[4, "MeasureApplication"]],
    "ResidualMeasure" -> IRScalar[1],
    "SupportFactors" -> supportFactors,
    "RegulatorFactors" -> regulatorFactors,
    "Assumptions" -> assumptions,
    "TargetWitnesses" -> targetWitnesses,
    "TransformEvidence" -> evidence,
    "ContributionIdentity" -> data["ContributionIdentity"],
    "CalculationTarget" -> data["CalculationTarget"]
  |>
];

ReduceRadialBessel[source_TransverseFourierReductionIR] := Module[{data},
  data = radialBesselData[source];
  If[
    FailureQ[data],
    data,
    RadialBesselReductionIR[
      {source[[1]], "RadialBesselTransform"},
      data
    ]
  ]
];

ReduceRadialBessel[source_] := radialBesselFailure[
  "InvalidRadialBesselReductionInput",
  <|"Source" -> HoldForm[source]|>
];

ValidateRadialBesselReductionIR[
  object:RadialBesselReductionIR[id_,data_Association]
] := Module[
  {required,source,sourceData,target,evidence,validated},
  required={
    "SourceFourierReduction","TargetRepresentation","Variables",
    "Expression","RadialVariable","TermData","SourceMeasureWitness",
    "SourceMeasureApplication","ResidualMeasure","SupportFactors",
    "RegulatorFactors","Assumptions","TargetWitnesses",
    "TransformEvidence","ContributionIdentity","CalculationTarget"
  };
  If[
    Sort[Keys[data]]=!=Sort[required],
    Return[
      radialBesselFailure[
        "InvalidRadialBesselReductionIRData",
        <|
          "MissingKeys"->Complement[required,Keys[data]],
          "UnknownKeys"->Complement[Keys[data],required]
        |>
      ],
      Module
    ]
  ];

  source=data["SourceFourierReduction"];
  If[!MatchQ[source,_TransverseFourierReductionIR],
    Return[
      radialBesselFailure[
        "SourceTransverseFourierReductionRequired"
      ],
      Module
    ]
  ];
  validated=ValidateTransverseFourierReductionIR[source];
  If[FailureQ[validated],Return[validated,Module]];
  sourceData=source[[2]];

  target=data["TargetRepresentation"];
  If[
    MatchQ[target,_IRDeclaredIntegral],
    validated=ValidateIRDeclaredIntegral[target];
    If[FailureQ[validated],Return[validated,Module]];
    If[
      !SameQ[target[[3]],data["Expression"]],
      Return[
        radialBesselFailure[
          "RadialTargetIntegralExpressionMismatch"
        ],
        Module
      ]
    ],
    If[
      !SameQ[target,data["Expression"]],
      Return[
        radialBesselFailure[
          "RadialTargetRepresentationMismatch"
        ],
        Module
      ]
    ]
  ];

  evidence=data["TransformEvidence"];
  validated=ValidateTransformEvidenceIR[evidence];
  If[FailureQ[validated],Return[validated,Module]];

  If[
    !SameQ[id,{source[[1]],"RadialBesselTransform"}] ||
      !ListQ[data["Variables"]] ||
      !AllTrue[data["Variables"],AssociationQ] ||
      !ListQ[data["TermData"]] ||
      data["SourceMeasureApplication"]=!="IncludedInExpression" ||
      data["ResidualMeasure"]=!=IRScalar[1] ||
      !ListQ[data["SupportFactors"]] ||
      !ListQ[data["RegulatorFactors"]] ||
      !AssociationQ[data["TargetWitnesses"]] ||
      !SameQ[evidence[[2,"SourceRepresentation"]],source] ||
      !SameQ[evidence[[2,"TargetRepresentation"]],target] ||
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
      radialBesselFailure[
        "InconsistentRadialBesselReductionIR"
      ],
      Module
    ]
  ];

  object
];

ValidateRadialBesselReductionIR[_] :=
  radialBesselFailure[
    "InvalidRadialBesselReductionIR"
  ];
