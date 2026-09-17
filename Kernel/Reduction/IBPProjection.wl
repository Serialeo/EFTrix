(* IntegralTaskIR to backend-neutral IBP projection. Owns task scope, normalization, evidence and result assembly; not the scalar algebra implementation. *)

ClearAll[
  ibpProjectionQualifiedEvidence,
  ibpProjectionIneligible,
  BuildIBPFamilyProjection
];

ibpProjectionQualifiedEvidence[
  task_IntegralTaskIR,
  families_List,
  loopMap_Association,
  externalMap_Association,
  scalarMap_Association,
  combination_,
  decomposition_Association,
  branchConditions_List,
  boundary_Association
] := TransformEvidenceIR[
  {task[[1]], "IBPFamilyProjection"},
  <|
    "Kind" -> "IBPFamilyProjection",
    "Status" -> "Qualified",
    "SourceRepresentation" -> task,
    "TargetRepresentation" -> <|
      "Kind" -> "IBPReductionProblemIRList",
      "Families" -> families,
      "Representation" -> "GeneralPolynomialScalarProductSubfamilies"
    |>,
    "Substitution" -> <|
      "LoopMomentumMap" -> loopMap,
      "ExternalMomentumMap" -> externalMap,
      "ScalarProductMap" -> scalarMap,
      "IntegralCombination" -> combination,
      "RelatedDenominatorDecomposition" -> KeyTake[
        decomposition,
        {"Relations", "ReconstructionResidual", "BranchConditions"}
      ]
    |>,
    "Jacobian" -> IRScalar[1],
    "Domain" -> <|
      "Status" -> "Preserved",
      "Source" -> task[[2, "Integration", "Variables"]],
      "Target" -> "FullVirtualLoopMomenta"
    |>,
    "Orientation" -> <|"Status" -> "Preserved", "Factor" -> IRScalar[1]|>,
    "BranchConditions" -> branchConditions,
    "BoundaryTerms" -> <|"Status" -> "Absent", "Reason" -> boundary|>,
    "Provenance" -> <|
      "SourceTaskID" -> task[[1]],
      "Construction" -> "ExactFullVirtualPolynomialSubfamilyProjection",
      "LoopCount" -> Length[loopMap]
    |>,
    "Diagnostics" -> {}
  |>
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
    kinematicDimensions, boundary, loopMap, externalMap, scalarMap,
    coordinateBindings, taskEvidence, projectionEvidence, allEvidence,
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
  coordinateBindings = loopScalarCoordinateBindings[
    loops, loopSymbols, externalRecords, uVariables
  ];
  If[FailureQ[coordinateBindings], Return[coordinateBindings, Module]];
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
     assembly checks the complete problem stored in qualification evidence;
     task-derived names are neither needed nor sufficient for that check. *)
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
    ],
    "Provenance" -> <|
      "Construction" -> "ExactFullVirtualPolynomialSubfamilyProjection",
      "SourceTaskID" -> taskID,
      "LoopCount" -> Length[loops]
    |>
  |>;
  loopMap = Association@MapIndexed[
    ("Loop" <> ToString[First[#2]]) -> <|
      "Source" -> #1,
      "Backend" -> loopSymbols[[First[#2]]],
      "Jacobian" -> IRScalar[1]
    |> &,
    loops
  ];
  externalMap = Association@MapIndexed[
    ("External" <> ToString[First[#2]]) -> #1 &,
    externalRecords
  ];
  scalarMap = <|
    "Rules" -> scalarRules,
    "KinematicInvariantDimensions" -> kinematicDimensions,
    "ScalarCoordinates" -> uVariables,
    "CoordinateBindings" -> coordinateBindings,
    "DenominatorRecords" -> denominatorRecords,
    "SubfamilyProjections" -> Map[
      Function[subfamily,
        <|
          "Family" -> subfamily["Family"],
          "ActiveDenominatorIndices" -> subfamily["ActiveDenominatorIndices"],
          "ScalarUExpression" -> subfamily["ScalarUExpression"],
          "CoordinateMap" -> subfamily["IntegralData"]["CoordinateMap"],
          "IntegralCombination" -> subfamily["IntegralData"]["Combination"],
          "Targets" -> subfamily["IntegralData"]["Targets"],
          "LaurentReconstructionResidual" ->
            subfamily["IntegralData"]["ReconstructionResidual"]
        |>
      ],
      subfamilies
    ],
    "RelatedDenominatorDecomposition" -> KeyTake[
      decompositionData,
      {
        "SourceScalarU",
        "DecomposedScalarU",
        "ReconstructionResidual",
        "Relations",
        "BranchConditions"
      }
    ]
  |>;
  projectionEvidence = ibpProjectionQualifiedEvidence[
    task,
    families,
    loopMap,
    externalMap,
    scalarMap,
    integralCombination,
    decompositionData,
    branchConditions,
    boundary
  ];
  If[FailureQ[ValidateTransformEvidenceIR[projectionEvidence]],
    Return[ValidateTransformEvidenceIR[projectionEvidence], Module]
  ];
  taskEvidence = BuildIntegralTaskTransformEvidence[task];
  If[FailureQ[taskEvidence], Return[taskEvidence, Module]];
  If[AnyTrue[taskEvidence, FailureQ],
    Return[SelectFirst[taskEvidence, FailureQ], Module]
  ];
  allEvidence = Append[taskEvidence, projectionEvidence];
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
            "TransformEvidence" -> allEvidence,
            "SourceTask" -> task,
            "Provenance" -> <|
              "SourceTaskID" -> taskID,
              "ProjectionKind" -> "ExactFullVirtualPolynomialSubfamilyProjection",
              "LoopCount" -> Length[loops],
              "SubfamilyIndex" -> First[index],
              "ActiveDenominatorIndices" ->
                subfamily["ActiveDenominatorIndices"]
            |>,
            "Diagnostics" -> {},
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
      "SourceTask" -> task,
      "Problems" -> problems,
      "ExternalFactor" -> externalFactor,
      "LoopIntegrand" -> loopIntegrand,
      "IntegralCombination" -> integralCombination,
      "IntegralNormalization" -> <|
        "FamilyMeasure" -> "MinkowskiDMeasure",
        "SourceMeasureApplication" -> data["Integration"]["MeasureApplication"],
        "SourceMeasureWitness" -> data["Integration"]["Measure"],
        "NormalizationAccounting" -> "ExactProjectionFactorization",
        "Jacobian" -> IRScalar[1],
        "SourceNormalizationNotReapplied" -> True
      |>,
      "LoopMomentumMap" -> loopMap,
      "ExternalMomentumMap" -> externalMap,
      "ScalarProductMap" -> scalarMap,
      "TransformEvidence" -> allEvidence,
      "Verification" -> <|
        "ExactFactorization" -> True,
        "LoopDomainPreserved" -> True,
        "ExternalSemanticsLoopIndependent" -> True,
        "NoUnresolvedSubintegrals" -> True,
        "CompleteScalarProductBasis" -> True,
        "CoordinateBindingsReconstructible" -> True,
        "ScalarFamilyClosed" -> True,
        "RelatedDenominatorDecompositionReconstructed" -> True,
        "PrescriptionSafePartialFractions" -> True,
        "BoundaryTermsProvenAbsent" -> True
      |>,
      "Provenance" -> <|
        "SourceTaskID" -> taskID,
        "Construction" -> "ExactFullVirtualPolynomialSubfamilyProjection",
        "LoopCount" -> Length[loops]
      |>,
      "Diagnostics" -> {}
    |>
  ];
  projectionValidation = ValidateIBPFamilyProjectionIR[projection];
  If[FailureQ[projectionValidation], projectionValidation, projection]
];

BuildIBPFamilyProjection[task_] := loopScalarFailure[
  "InvalidIBPFamilyProjectionInput",
  <|"Task" -> HoldForm[task]|>
];
