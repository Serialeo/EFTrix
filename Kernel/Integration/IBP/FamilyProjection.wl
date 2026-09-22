(* Exact task-to-family construction. Source tasks and algebraic scratch
   witnesses are consumed here; the result retains only reduction inputs and
   the coefficients needed to reconstruct the source integral. *)

ClearAll[
  ibpProjectionIneligible,
  BuildIBPFamilyProjection
];

ibpProjectionIneligible[tag_String, data_Association : <||>] :=
  loopScalarFailure[tag, data];

BuildIBPFamilyProjection[
  task : IntegralTaskIR[taskID_, data_Association]
] := Module[
  {
    context, loops, externalFactor, loopIntegrand, loopSymbols,
    externalData, externalRecords, scalarRules, uVariables, denominatorRecords,
    decompositionData, rawSubfamilies,
    subfamilies, families, dimension, parameters, excludedSymbols,
    parameterDimensions, dimensionSymbols, kinematicParameters,
    kinematicDimensions, boundary,
    problems, problemValidations, projection, projectionValidation,
    branchConditions, externalMomenta, integralCombination, familyPolynomials
  },
  context = loopScalarFullVirtualFamilyContext[task];
  If[FailureQ[context], Return[context, Module]];
  loops = context["Loops"];
  externalFactor = context["ExternalFactor"];
  loopIntegrand = context["LoopIntegrand"];
  loopSymbols = Array[
    Unique["EFTrix`Private`ibpl$"] &,
    Length[loops]
  ];
  externalData = loopScalarExternalData[
    task, loops, loopIntegrand, loops
  ];
  If[FailureQ[externalData], Return[externalData, Module]];
  externalRecords = externalData["Records"];
  scalarRules = loopScalarExternalScalarRules[externalRecords];
  If[FailureQ[scalarRules], Return[scalarRules, Module]];
  uVariables = Array[
    Unique["EFTrix`Private`ibpu$"] &,
    loopScalarScalarCoordinateCount[loops, externalRecords]
  ];
  denominatorRecords = loopScalarDenominatorRecords[
    loopIntegrand, loops, loopSymbols, externalRecords, uVariables, task
  ];
  If[FailureQ[denominatorRecords], Return[denominatorRecords, Module]];
  decompositionData = ibpFamilyRelatedDenominatorDecomposition[
    loopIntegrand,
    loops,
    loopSymbols,
    externalRecords,
    uVariables,
    denominatorRecords,
    scalarRules
  ];
  If[FailureQ[decompositionData], Return[decompositionData, Module]];
  rawSubfamilies = decompositionData["Subfamilies"];
  (* No family is needed if the complete scalar kernel is exactly zero with
     the prescribed denominators still independent formal objects. *)
  If[! ListQ[rawSubfamilies] || (rawSubfamilies === {} &&
      ! TrueQ[decompositionData["FormalScalarZero"]]),
    Return[ibpProjectionIneligible[
      "IBPProjectionNonemptySubfamilyDecompositionRequired"
    ], Module]
  ];
  (* Integral labels distinguish subfamilies within this projection. Reduction
     results are bound to the complete problem definition and target set. *)
  subfamilies = MapIndexed[
    Function[{subfamily, index},
      Module[{family, integralData},
        family = "eftrix_ibp_" <> ToString[First[index]];
        integralData = ibpFamilyIntegralCombinationFromScalarU[
          subfamily["ScalarUExpression"],
          uVariables,
          subfamily["FamilyData"],
          family
        ];
        If[
          FailureQ[integralData],
          integralData,
          Join[subfamily, <|
            "Family" -> family,
            "IntegralData" -> integralData
          |>]
        ]
      ]
    ],
    rawSubfamilies
  ];
  If[AnyTrue[subfamilies, FailureQ],
    Return[SelectFirst[subfamilies, FailureQ], Module]
  ];
  families = (#["Family"] &) /@ subfamilies;
  integralCombination = Total[
    (#["IntegralData"]["Combination"] &) /@ subfamilies
  ];
  dimension = coefficientDomainToOrdinary[data["Integration"]["Dimension"]];
  If[MissingQ[dimension],
    Return[ibpProjectionIneligible[
      "IBPProjectionDimensionUnsupported",
      <|"Dimension" -> HoldForm[data["Integration"]["Dimension"]]|>
    ], Module]
  ];
  externalMomenta = loopScalarExternalBackendMomenta[externalRecords];
  excludedSymbols = Join[loopSymbols, externalMomenta];
  familyPolynomials = Flatten[
    (#["FamilyData"]["ProblemPolynomials"] &) /@ subfamilies,
    1
  ];
  parameters = Sort@loopScalarUserSymbols[
    {dimension, familyPolynomials, Last /@ scalarRules},
    excludedSymbols
  ];
  parameterDimensions = loopScalarParameterDimensions[parameters, task];
  If[FailureQ[parameterDimensions], Return[parameterDimensions, Module]];
  dimensionSymbols = loopScalarUserSymbols[dimension, {}];
  kinematicParameters = Select[parameters, ! MemberQ[dimensionSymbols, #] &];
  kinematicDimensions = KeyTake[parameterDimensions, kinematicParameters];
  branchConditions = DeleteDuplicates@Join[
    externalData["BranchConditions"],
    Flatten[Lookup[denominatorRecords, "BranchConditions"], 1],
    decompositionData["BranchConditions"],
    Flatten[
      (#["IntegralData"]["BranchConditions"] &) /@ subfamilies,
      1
    ]
  ];
  boundary = <|
    "Status" -> "ProvenAbsent",
    "Assumptions" -> Join[
      {
        "All declared virtual loop variables have full D-dimensional integration domains",
        "No unresolved declared subintegrals or silently assumed spectator loops",
        "The complete loop-loop and loop-external scalar-product coordinate space is closed",
        "Affine polynomial denominator coordinates retain their pole prescriptions",
        "Prescription-safe exact partial fractions are used for dependent denominators",
        "Cut/support/regulator/measurement/source-routing semantics are independent of all virtual loops",
        "Dimensional-regularization analytic continuation"
      },
      branchConditions
    ]
  |>;
  problems = MapIndexed[
    Function[{subfamily, index},
      Module[{familyData, integralData, topSector, cut},
        familyData = subfamily["FamilyData"];
        integralData = subfamily["IntegralData"];
        topSector = familyData["TopSector"];
        cut = ConstantArray[0, Length[topSector]];
        IBPReductionProblemIR[
          {taskID, "IBPFamilyProjection", First[index]},
          <|
            "Family" -> subfamily["Family"],
            "Dimension" -> dimension,
            "Propagators" -> familyData["ProblemPolynomials"],
            "LoopMomenta" -> loopSymbols,
            "ExternalMomenta" -> externalMomenta,
            "MomentumConservation" -> {},
            "ScalarProducts" -> scalarRules,
            "TopSector" -> topSector,
            "NumericRules" -> {},
            "Cut" -> cut,
            "Prescription" -> familyData["Prescription"],
            "Targets" -> integralData["Targets"],
            "PreferredIntegrals" -> {},
            "Parameters" -> parameters,
            "IBPBoundaryTerms" -> boundary,
            "KinematicInvariantDimensions" -> kinematicDimensions
          |>
        ]
      ]
    ],
    subfamilies
  ];
  problemValidations = ValidateIBPReductionProblemIR /@ problems;
  If[AnyTrue[problemValidations, FailureQ],
    Return[SelectFirst[problemValidations, FailureQ], Module]
  ];
  projection = IBPFamilyProjectionIR[
    {taskID, "IBPFamilyProjection"},
    <|
      "Problems" -> problems,
      "ExternalFactor" -> externalFactor,
      "IntegralCombination" -> integralCombination,
      "FamilyMeasure" -> "MinkowskiDMeasure"
    |>
  ];
  projectionValidation = ValidateIBPFamilyProjectionIR[projection];
  If[FailureQ[projectionValidation], projectionValidation, projection]
];

BuildIBPFamilyProjection[task_] := loopScalarFailure[
  "InvalidIBPFamilyProjectionInput",
  <|"Task" -> HoldForm[task]|>
];

integralPipelineContract[BuildIBPFamilyProjection] = {{IntegralTaskIR},IBPFamilyProjectionIR,0};
