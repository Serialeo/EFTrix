(* Backend-neutral IBP reduction problem/result contracts.  A problem is an
   explicitly declared loop-integral family plus reduction targets.  It is not
   an IntegralTaskIR-to-IBP transformation proof, and a reduction result is not
   an evaluated master integral. *)

ClearAll[
  ibpReductionFailure,
  ibpReductionExplicitQ,
  ibpIntegralValidation,
  ValidateIBPIntegralIR,
  ibpProblemRequiredKeys,
  ibpProblemOptionalKeys,
  ibpProblemRuleListQ,
  ibpProblemBoundaryDataQ,
  ibpProblemValidation,
  ValidateIBPReductionProblemIR,
  ibpResultRequiredKeys,
  ibpResultValidation,
  ValidateIBPReductionResultIR,
  ibpFamilyProjectionRequiredKeys,
  ibpFamilyProjectionAlgebraValidation,
  ibpFamilyProjectionValidation,
  ValidateIBPFamilyProjectionIR,
  IBPFamilyProjectionProblems,
  IBPFamilyProjectionProblem
];

ibpReductionFailure[tag_, data_Association : <||>] := Failure[tag, data];

ibpReductionExplicitQ[value_] := FreeQ[
  HoldComplete[value],
  _Missing | _Failure | $Failed | Indeterminate | _DirectedInfinity
];

ibpIntegralValidation[family_String, powers_List] := If[
  StringTrim[family] =!= "" && powers =!= {} && AllTrue[powers, IntegerQ],
  True,
  ibpReductionFailure[
    "InvalidIBPIntegralIR",
    <|"Family" -> family, "Powers" -> powers|>
  ]
];

ibpIntegralValidation[family_, powers_] := ibpReductionFailure[
  "InvalidIBPIntegralIR",
  <|"Family" -> HoldForm[family], "Powers" -> HoldForm[powers]|>
];

ValidateIBPIntegralIR[integral : IBPIntegralIR[family_String, powers_List]] :=
  Module[{validation = ibpIntegralValidation[family, powers]},
    If[FailureQ[validation], validation, integral]
  ];

ValidateIBPIntegralIR[integral_] := ibpReductionFailure[
  "InvalidIBPIntegralIR",
  <|"Integral" -> HoldForm[integral]|>
];

ibpProblemRequiredKeys = {
  "Family",
  "Dimension",
  "Propagators",
  "LoopMomenta",
  "ExternalMomenta",
  "MomentumConservation",
  "ScalarProducts",
  "TopSector",
  "NumericRules",
  "Cut",
  "Prescription",
  "Targets",
  "PreferredIntegrals",
  "Parameters",
  "IBPBoundaryTerms",
  "TransformEvidence",
  "SourceTask",
  "Provenance",
  "Diagnostics"
};

(* Optional metadata shared by backends without forcing every backend to use it. *)
ibpProblemOptionalKeys = {
  "KinematicInvariantDimensions"
};

ibpProblemRuleListQ[value_] := ListQ[value] && AllTrue[value, MatchQ[#, _Rule] &];

ibpProblemBoundaryDataQ[value_Association] :=
  And @@ (KeyExistsQ[value, #] & /@ {"Status", "Assumptions", "Provenance"}) &&
    MemberQ[{"ProvenAbsent", "AccountedFor", "Unproven"}, value["Status"]] &&
    ListQ[value["Assumptions"]] && AssociationQ[value["Provenance"]] &&
    ibpReductionExplicitQ[value];

ibpProblemBoundaryDataQ[_] := False;

ibpProblemValidation[id_, data_Association] := Module[
  {
    missing,
    unknown,
    family,
    propagators,
    loopMomenta,
    externalMomenta,
    topSector,
    cut,
    prescription,
    targets,
    preferred,
    parameters,
    kinematicInvariantDimensions,
    evidence,
    sourceTask
  },
  missing = Select[ibpProblemRequiredKeys, ! KeyExistsQ[data, #] &];
  If[missing =!= {},
    Return[ibpReductionFailure[
      "IncompleteIBPReductionProblemIR",
      <|"ID" -> id, "MissingKeys" -> missing|>
    ]]
  ];
  unknown = Complement[Keys[data], Join[ibpProblemRequiredKeys, ibpProblemOptionalKeys]];
  If[unknown =!= {},
    Return[ibpReductionFailure[
      "UnknownIBPReductionProblemIRFields",
      <|"ID" -> id, "Fields" -> unknown|>
    ]]
  ];
  If[! ibpReductionExplicitQ[id],
    Return[ibpReductionFailure["InvalidIBPReductionProblemID", <|"ID" -> HoldForm[id]|>]]
  ];
  family = data["Family"];
  propagators = data["Propagators"];
  loopMomenta = data["LoopMomenta"];
  externalMomenta = data["ExternalMomenta"];
  topSector = data["TopSector"];
  cut = data["Cut"];
  prescription = data["Prescription"];
  targets = data["Targets"];
  preferred = data["PreferredIntegrals"];
  parameters = data["Parameters"];
  kinematicInvariantDimensions = Lookup[
    data,
    "KinematicInvariantDimensions",
    <||>
  ];
  evidence = data["TransformEvidence"];
  sourceTask = data["SourceTask"];
  If[
    ! StringQ[family] || StringTrim[family] === "" ||
      ! ListQ[propagators] || propagators === {} ||
      ! ListQ[loopMomenta] || loopMomenta === {} ||
      ! ListQ[externalMomenta] ||
      ! AllTrue[Join[loopMomenta, externalMomenta, parameters], MatchQ[#, _Symbol] &] ||
      ! DuplicateFreeQ[Join[loopMomenta, externalMomenta, parameters]] ||
      ! ibpProblemRuleListQ[data["MomentumConservation"]] ||
      ! ibpProblemRuleListQ[data["ScalarProducts"]] ||
      ! ibpProblemRuleListQ[data["NumericRules"]] ||
      ! ListQ[topSector] || Length[topSector] =!= Length[propagators] ||
      ! AllTrue[topSector, MemberQ[{0, 1}, #] &] ||
      ! ListQ[cut] || Length[cut] =!= Length[propagators] ||
      ! AllTrue[cut, MemberQ[{0, 1}, #] &] ||
      ! ListQ[prescription] || Length[prescription] =!= Length[propagators] ||
      ! AllTrue[prescription, MemberQ[{-1, 0, 1}, #] &] ||
      ! ListQ[targets] || targets === {} ||
      ! ListQ[preferred] || ! ListQ[parameters] ||
      ! AssociationQ[kinematicInvariantDimensions] ||
      ! ContainsAll[parameters, Keys[kinematicInvariantDimensions]] ||
      ! AllTrue[Values[kinematicInvariantDimensions], IntegerQ] ||
      ! ibpProblemBoundaryDataQ[data["IBPBoundaryTerms"]] ||
      ! ListQ[evidence] || ! AssociationQ[data["Provenance"]] ||
      ! ListQ[data["Diagnostics"]] || ! ibpReductionExplicitQ[data["Dimension"]],
    Return[ibpReductionFailure[
      "InvalidIBPReductionProblemData",
      <|"ID" -> id, "Data" -> data|>
    ]]
  ];
  If[
    ! AllTrue[Join[targets, preferred],
      MatchQ[#, IBPIntegralIR[family, powers_List] /; Length[powers] === Length[propagators]] &],
    Return[ibpReductionFailure[
      "IBPReductionIntegralFamilyMismatch",
      <|"Family" -> family, "Targets" -> targets, "PreferredIntegrals" -> preferred|>
    ]]
  ];
  If[
    ! AllTrue[Join[targets, preferred], ! FailureQ[ValidateIBPIntegralIR[#]] &],
    Return[ibpReductionFailure[
      "InvalidIBPReductionProblemIntegrals",
      <|"Targets" -> targets, "PreferredIntegrals" -> preferred|>
    ]]
  ];
  If[
    ! AllTrue[evidence, ! FailureQ[ValidateTransformEvidenceIR[#]] &],
    Return[ibpReductionFailure[
      "InvalidIBPReductionTransformEvidence",
      <|"TransformEvidence" -> evidence|>
    ]]
  ];
  If[
    ! (sourceTask === None || ! FailureQ[ValidateIntegralTaskIR[sourceTask]]),
    Return[ibpReductionFailure[
      "InvalidIBPReductionSourceTask",
      <|"SourceTask" -> HoldForm[sourceTask]|>
    ]]
  ];
  IBPReductionProblemIR[id, data]
];

ibpProblemValidation[id_, data_] := ibpReductionFailure[
  "InvalidIBPReductionProblemIRData",
  <|"ID" -> HoldForm[id], "Data" -> HoldForm[data]|>
];

ValidateIBPReductionProblemIR[
  problem : IBPReductionProblemIR[id_, data_Association]
] := ibpProblemValidation[id, data];

ValidateIBPReductionProblemIR[problem_] := ibpReductionFailure[
  "InvalidIBPReductionProblemIR",
  <|"Problem" -> HoldForm[problem]|>
];

ibpResultRequiredKeys = {
  "ProblemID",
  "Results",
  "Masters",
  "Backend",
  "Qualification",
  "Verification",
  "Provenance",
  "Diagnostics"
};

ibpResultValidation[id_, data_Association] := Module[{missing, unknown},
  missing = Select[ibpResultRequiredKeys, ! KeyExistsQ[data, #] &];
  unknown = Complement[Keys[data], ibpResultRequiredKeys];
  If[
    missing =!= {} || unknown =!= {} ||
      ! ListQ[data["Results"]] || ! ListQ[data["Masters"]] ||
      ! AssociationQ[data["Backend"]] ||
      FailureQ[ValidateBackendInputQualificationIR[data["Qualification"]]] ||
      ! AssociationQ[data["Verification"]] ||
      ! AssociationQ[data["Provenance"]] || ! ListQ[data["Diagnostics"]] ||
      ! ibpReductionExplicitQ[data["ProblemID"]],
    ibpReductionFailure[
      "InvalidIBPReductionResultIRData",
      <|"ID" -> id, "MissingKeys" -> missing, "UnknownKeys" -> unknown|>
    ],
    IBPReductionResultIR[id, data]
  ]
];

ibpResultValidation[id_, data_] := ibpReductionFailure[
  "InvalidIBPReductionResultIRData",
  <|"ID" -> HoldForm[id], "Data" -> HoldForm[data]|>
];

ValidateIBPReductionResultIR[
  result : IBPReductionResultIR[id_, data_Association]
] := ibpResultValidation[id, data];

ValidateIBPReductionResultIR[result_] := ibpReductionFailure[
  "InvalidIBPReductionResultIR",
  <|"Result" -> HoldForm[result]|>
];

ibpFamilyProjectionRequiredKeys = {
  "SourceTask",
  "Problems",
  "ExternalFactor",
  "LoopIntegrand",
  "IntegralCombination",
  "IntegralNormalization",
  "LoopMomentumMap",
  "ExternalMomentumMap",
  "ScalarProductMap",
  "TransformEvidence",
  "Verification",
  "Provenance",
  "Diagnostics"
};

ibpFamilyProjectionAlgebraValidation[data_Association] := Module[
  {scalarMap, scalarCoordinates, coordinateBindings, denominatorRecords,
   sourceTask, rebuiltContext, loopMap, loopRecords, loops, loopSymbols,
   externalRecords, expectedCoordinateCount, rebuiltExternalData,
   rebuiltExternalRecords, rebuiltCoordinateBindings, rebuiltDenominatorRecords,
   formalDenominators, rebuiltSource, rebuiltSourceScalar, sourceScalar,
   decomposition, decomposedScalar, globalResidual, relations, relationChecks,
   expectedBranchConditions, failure, subfamilies, problems,
   subfamilyScalarResidual, subfamilyChecks, reconstructedCombination},
  scalarMap = data["ScalarProductMap"];
  If[
    ! AssociationQ[scalarMap] ||
      ! ContainsAll[
        Keys[scalarMap],
        {"ScalarCoordinates", "CoordinateBindings", "DenominatorRecords",
         "RelatedDenominatorDecomposition", "SubfamilyProjections"}
      ],
    Return[ibpReductionFailure[
      "IBPFamilyProjectionAlgebraEvidenceRequired"
    ], Module]
  ];
  decomposition = scalarMap["RelatedDenominatorDecomposition"];
  If[
    ! AssociationQ[decomposition] ||
      ! ContainsAll[
        Keys[decomposition],
        {"SourceScalarU", "DecomposedScalarU", "ReconstructionResidual",
         "Relations", "BranchConditions"}
      ] ||
      ! ListQ[decomposition["Relations"]] ||
      ! ListQ[decomposition["BranchConditions"]],
    Return[ibpReductionFailure[
      "InvalidIBPRelatedDenominatorDecompositionEvidence"
    ], Module]
  ];
  scalarCoordinates = scalarMap["ScalarCoordinates"];
  coordinateBindings = scalarMap["CoordinateBindings"];
  denominatorRecords = scalarMap["DenominatorRecords"];
  If[
    ! ListQ[scalarCoordinates] || scalarCoordinates === {} ||
      ! AllTrue[scalarCoordinates, MatchQ[#, _Symbol] &] ||
      ! DuplicateFreeQ[scalarCoordinates] ||
      ! AssociationQ[coordinateBindings] ||
      ! ListQ[denominatorRecords] || denominatorRecords === {} ||
      ! AllTrue[denominatorRecords, AssociationQ],
    Return[ibpReductionFailure[
      "InvalidIBPFamilyProjectionScalarCoordinateEvidence"
    ], Module]
  ];
  sourceTask = data["SourceTask"];
  rebuiltContext = loopScalarFullVirtualFamilyContext[sourceTask];
  If[FailureQ[rebuiltContext], Return[rebuiltContext, Module]];
  loopMap = data["LoopMomentumMap"];
  If[
    ! AssociationQ[loopMap] || loopMap === <||> ||
      ! AllTrue[
        Values[loopMap],
        AssociationQ[#] && ContainsAll[Keys[#], {"Source", "Backend", "Jacobian"}] &
      ],
    Return[ibpReductionFailure[
      "InvalidIBPFamilyProjectionLoopMomentumMap"
    ], Module]
  ];
  loopRecords = Values[loopMap];
  loops = Lookup[loopRecords, "Source"];
  loopSymbols = Lookup[loopRecords, "Backend"];
  If[
    ! DuplicateFreeQ[loops] || ! DuplicateFreeQ[loopSymbols] ||
      ! AllTrue[loops, MatchQ[#, IRMomentum[_IRDummyMomentum, _IRAlgebraSpace]] &] ||
      ! AllTrue[loopSymbols, MatchQ[#, _Symbol] &] ||
      ! AllTrue[Lookup[loopRecords, "Jacobian"], SameQ[#, IRScalar[1]] &] ||
      ! SameQ[loops, rebuiltContext["Loops"]] ||
      ! SameQ[data["ExternalFactor"], rebuiltContext["ExternalFactor"]] ||
      ! SameQ[data["LoopIntegrand"], rebuiltContext["LoopIntegrand"]],
    Return[ibpReductionFailure[
      "IBPFamilyProjectionLoopContextReconstructionMismatch",
      <|"RecordedLoops" -> loops,
        "RebuiltLoops" -> rebuiltContext["Loops"]|>
    ], Module]
  ];
  externalRecords = Values[data["ExternalMomentumMap"]];
  If[
    ! ListQ[externalRecords] ||
      ! AllTrue[externalRecords, AssociationQ],
    Return[ibpReductionFailure[
      "InvalidIBPFamilyProjectionExternalMomentumMap"
    ], Module]
  ];
  expectedCoordinateCount = loopScalarScalarCoordinateCount[loops, externalRecords];
  If[Length[scalarCoordinates] =!= expectedCoordinateCount,
    Return[ibpReductionFailure[
      "IBPFamilyProjectionScalarCoordinateCountMismatch",
      <|"RecordedCount" -> Length[scalarCoordinates],
        "ExpectedCount" -> expectedCoordinateCount,
        "LoopCount" -> Length[loops],
        "ExternalMomentumCount" -> Length[externalRecords]|>
    ], Module]
  ];
  rebuiltExternalData = loopScalarExternalData[
    sourceTask, loops, data["LoopIntegrand"], loops
  ];
  If[FailureQ[rebuiltExternalData], Return[rebuiltExternalData, Module]];
  rebuiltExternalRecords = rebuiltExternalData["Records"];
  If[
    Length[rebuiltExternalRecords] =!= Length[externalRecords] ||
      ! SameQ[
        KeyDrop[#, "BackendMomentum"] & /@ rebuiltExternalRecords,
        KeyDrop[#, "BackendMomentum"] & /@ externalRecords
      ],
    Return[ibpReductionFailure[
      "IBPFamilyProjectionExternalScalarizationMismatch"
    ], Module]
  ];
  rebuiltCoordinateBindings = loopScalarCoordinateBindings[
    loops, loopSymbols, externalRecords, scalarCoordinates
  ];
  If[
    FailureQ[rebuiltCoordinateBindings] ||
      ! SameQ[coordinateBindings, rebuiltCoordinateBindings],
    Return[ibpReductionFailure[
      "IBPFamilyProjectionCoordinateBindingReconstructionMismatch"
    ], Module]
  ];
  rebuiltDenominatorRecords = loopScalarDenominatorRecords[
    data["LoopIntegrand"],
    loops,
    loopSymbols,
    externalRecords,
    scalarCoordinates,
    sourceTask
  ];
  If[FailureQ[rebuiltDenominatorRecords],
    Return[rebuiltDenominatorRecords, Module]
  ];
  If[! SameQ[denominatorRecords, rebuiltDenominatorRecords],
    Return[ibpReductionFailure[
      "IBPFamilyProjectionDenominatorRecordReconstructionMismatch"
    ], Module]
  ];
  formalDenominators = Array[
    Unique["EFTrix`Private`ibpProjectionValidationDenominator$"] &,
    Length[denominatorRecords]
  ];
  rebuiltSource = loopScalarToCoordinates[
    data["LoopIntegrand"],
    loops,
    externalRecords,
    scalarCoordinates,
    denominatorRecords,
    formalDenominators
  ];
  If[FailureQ[rebuiltSource], Return[rebuiltSource, Module]];
  rebuiltSource = loopScalarCancelUnprescribedFactors[
    rebuiltSource, scalarCoordinates, denominatorRecords, formalDenominators];
  If[FailureQ[rebuiltSource], Return[rebuiltSource, Module]];
  rebuiltSourceScalar = Quiet@Check[
    Cancel@Together[
      rebuiltSource /. Thread[
        formalDenominators -> Lookup[denominatorRecords, "UPolynomial"]
      ]
    ],
    $Failed
  ];
  sourceScalar = decomposition["SourceScalarU"];
  If[
    rebuiltSourceScalar === $Failed ||
      ! TrueQ[Cancel[Together[rebuiltSourceScalar - sourceScalar]] === 0],
    Return[ibpReductionFailure[
      "IBPFamilyProjectionSourceScalarReconstructionMismatch",
      <|"RebuiltSourceScalar" -> rebuiltSourceScalar,
        "RecordedSourceScalar" -> sourceScalar|>
    ], Module]
  ];
  decomposedScalar = decomposition["DecomposedScalarU"];
  globalResidual = Quiet@Check[
    Cancel[Together[sourceScalar - decomposedScalar]],
    $Failed
  ];
  If[
    globalResidual === $Failed || globalResidual =!= 0 ||
      ! TrueQ[decomposition["ReconstructionResidual"] === 0],
    Return[ibpReductionFailure[
      "IBPRelatedDenominatorReconstructionMismatch",
      <|"Residual" -> globalResidual,
        "RecordedResidual" -> decomposition["ReconstructionResidual"]|>
    ], Module]
  ];
  relations = decomposition["Relations"];
  relationChecks = Map[
    Function[relation,
      Module[
        {required, active, coefficients, unnormalized, polynomials,
         prescriptions, constant, normalized, relationResidual,
         prescriptionResidual, normalizedResidual,
         normalizedPrescriptionResidual},
        required = {
          "ActiveDenominatorIndices", "Coefficients",
          "UnnormalizedCoefficients", "Polynomials", "RelationConstant",
          "Prescriptions", "RelationResidual", "PrescriptionResidual",
          "BranchConditions"
        };
        If[
          ! AssociationQ[relation] || ! ContainsAll[Keys[relation], required],
          Return[ibpReductionFailure[
            "IncompleteIBPPartialFractionRelationEvidence"
          ], Module]
        ];
        active = relation["ActiveDenominatorIndices"];
        If[
          ! ListQ[active] || active === {} || ! DuplicateFreeQ[active] ||
            ! AllTrue[active, IntegerQ[#] && # > 0 &] ||
            ! AssociationQ[relation["Coefficients"]] ||
            ! AssociationQ[relation["UnnormalizedCoefficients"]] ||
            ! AssociationQ[relation["Polynomials"]] ||
            ! AssociationQ[relation["Prescriptions"]] ||
            ! ListQ[relation["BranchConditions"]] ||
            ! And @@ (ContainsAll[Keys[#], active] & /@ {
              relation["Coefficients"],
              relation["UnnormalizedCoefficients"],
              relation["Polynomials"],
              relation["Prescriptions"]
            }),
          Return[ibpReductionFailure[
            "InvalidIBPPartialFractionRelationEvidence"
          ], Module]
        ];
        coefficients = Lookup[relation["Coefficients"], active];
        unnormalized = Lookup[relation["UnnormalizedCoefficients"], active];
        polynomials = Lookup[relation["Polynomials"], active];
        prescriptions = Lookup[relation["Prescriptions"], active];
        constant = relation["RelationConstant"];
        normalized = ibpFamilyNormalizeSyzygy[unnormalized, constant];
        If[FailureQ[normalized], Return[normalized, Module]];
        relationResidual = Quiet@Check[
          Cancel[Together[unnormalized . polynomials - constant]],
          $Failed
        ];
        prescriptionResidual = Quiet@Check[
          Cancel[Together[unnormalized . prescriptions]],
          $Failed
        ];
        normalizedResidual = Quiet@Check[
          Cancel[Together[coefficients . polynomials - 1]],
          $Failed
        ];
        normalizedPrescriptionResidual = Quiet@Check[
          Cancel[Together[coefficients . prescriptions]],
          $Failed
        ];
        If[
          MemberQ[
            {relationResidual, prescriptionResidual, normalizedResidual,
             normalizedPrescriptionResidual},
            $Failed
          ] ||
            ! And @@ (TrueQ[# === 0] & /@ {
              relationResidual,
              prescriptionResidual,
              normalizedResidual,
              normalizedPrescriptionResidual,
              relation["RelationResidual"],
              relation["PrescriptionResidual"]
            }) ||
            ! SameQ[coefficients, normalized["Coefficients"]] ||
            ! SameQ[
              relation["BranchConditions"],
              normalized["BranchConditions"]
            ],
          Return[ibpReductionFailure[
            "IBPPartialFractionRelationReconstructionMismatch",
            <|"ActiveDenominatorIndices" -> active,
              "RelationResidual" -> relationResidual,
              "PrescriptionResidual" -> prescriptionResidual|>
          ], Module]
        ];
        True
      ]
    ],
    relations
  ];
  failure = SelectFirst[relationChecks, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  expectedBranchConditions = DeleteDuplicates@Flatten[
    Lookup[relations, "BranchConditions", {}],
    1
  ];
  If[
    Sort[decomposition["BranchConditions"]] =!= Sort[expectedBranchConditions],
    Return[ibpReductionFailure[
      "IBPPartialFractionBranchConditionMismatch",
      <|"Recorded" -> decomposition["BranchConditions"],
        "Expected" -> expectedBranchConditions|>
    ], Module]
  ];
  subfamilies = scalarMap["SubfamilyProjections"];
  problems = data["Problems"];
  If[
    ! ListQ[subfamilies] ||
      Length[subfamilies] =!= Length[problems],
    Return[ibpReductionFailure[
      "IBPSubfamilyProjectionCoverageMismatch"
    ], Module]
  ];
  If[subfamilies === {} &&
      ! TrueQ[Cancel[Together[rebuiltSource]] === 0],
    Return[ibpReductionFailure[
      "EmptyIBPProjectionRequiresFormalScalarZero"
    ], Module]
  ];
  If[
    ! AllTrue[
      problems,
      SameQ[#[[2, "LoopMomenta"]], loopSymbols] &&
        SameQ[#[[2, "ExternalMomenta"]], loopScalarExternalBackendMomenta[externalRecords]] &&
        Length[#[[2, "Propagators"]]] === expectedCoordinateCount &
    ],
    Return[ibpReductionFailure[
      "IBPFamilyProjectionProblemScalarSpaceMismatch",
      <|"ExpectedLoopMomenta" -> loopSymbols,
        "ExpectedExternalMomenta" -> loopScalarExternalBackendMomenta[externalRecords],
        "ExpectedScalarProductCount" -> expectedCoordinateCount|>
    ], Module]
  ];
  subfamilyScalarResidual = Quiet@Check[
    Cancel@Together[
      decomposedScalar - Total[(#["ScalarUExpression"] &) /@ subfamilies]
    ],
    $Failed
  ];
  If[subfamilyScalarResidual === $Failed || subfamilyScalarResidual =!= 0,
    Return[ibpReductionFailure[
      "IBPSubfamilyScalarReconstructionMismatch",
      <|"Residual" -> subfamilyScalarResidual|>
    ], Module]
  ];
  subfamilyChecks = Map[
    Function[subfamily,
      Module[
        {required, family, problem, coordinateMap, rebuiltMap, scalarU,
         decompositionData, expectedPairs, expectedCombination,
         expectedTargets, combinationResidual},
        required = {
          "Family", "ActiveDenominatorIndices", "ScalarUExpression",
          "CoordinateMap", "IntegralCombination", "Targets",
          "LaurentReconstructionResidual"
        };
        If[
          ! AssociationQ[subfamily] ||
            ! ContainsAll[Keys[subfamily], required],
          Return[ibpReductionFailure[
            "IncompleteIBPSubfamilyProjectionEvidence"
          ], Module]
        ];
        family = subfamily["Family"];
        problem = SelectFirst[
          problems,
          SameQ[#[[2, "Family"]], family] &,
          Missing["NotFound"]
        ];
        If[MissingQ[problem],
          Return[ibpReductionFailure[
            "IBPSubfamilyProblemMissing",
            <|"Family" -> family|>
          ], Module]
        ];
        coordinateMap = subfamily["CoordinateMap"];
        If[
          ! AssociationQ[coordinateMap] ||
            ! ContainsAll[
              Keys[coordinateMap],
              {"Polynomials", "Variables", "Coordinates", "InverseRules"}
            ],
          Return[ibpReductionFailure[
            "InvalidIBPSubfamilyCoordinateMap",
            <|"Family" -> family|>
          ], Module]
        ];
        rebuiltMap = polynomialAffineCoordinateMap[
          coordinateMap["Polynomials"],
          coordinateMap["Variables"],
          coordinateMap["Coordinates"]
        ];
        If[FailureQ[rebuiltMap] || ! SameQ[coordinateMap, rebuiltMap],
          Return[ibpReductionFailure[
            "IBPSubfamilyCoordinateMapReconstructionMismatch",
            <|"Family" -> family|>
          ], Module]
        ];
        scalarU = subfamily["ScalarUExpression"];
        decompositionData = polynomialLaurentDecomposition[
          scalarU /. coordinateMap["InverseRules"],
          coordinateMap["Coordinates"]
        ];
        If[FailureQ[decompositionData], Return[decompositionData, Module]];
        expectedPairs = ({
              IBPIntegralIR[family, -#[[1]]],
              #[[2]]
            } &) /@ decompositionData["Terms"];
        If[expectedPairs === {},
          Return[ibpReductionFailure[
            "IBPSubfamilyZeroIntegralCombination",
            <|"Family" -> family|>
          ], Module]
        ];
        expectedCombination = Total[(#[[2]] #[[1]]) & /@ expectedPairs];
        expectedTargets = DeleteDuplicates[expectedPairs[[All, 1]]];
        combinationResidual = Quiet@Check[
          Expand[subfamily["IntegralCombination"] - expectedCombination],
          $Failed
        ];
        If[
          combinationResidual === $Failed || combinationResidual =!= 0 ||
            Sort[subfamily["Targets"]] =!= Sort[expectedTargets] ||
            Sort[problem[[2, "Targets"]]] =!= Sort[expectedTargets] ||
            ! TrueQ[subfamily["LaurentReconstructionResidual"] === 0] ||
            ! TrueQ[decompositionData["ReconstructionResidual"] === 0],
          Return[ibpReductionFailure[
            "IBPSubfamilyIntegralReconstructionMismatch",
            <|"Family" -> family,
              "CombinationResidual" -> combinationResidual|>
          ], Module]
        ];
        True
      ]
    ],
    subfamilies
  ];
  failure = SelectFirst[subfamilyChecks, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  reconstructedCombination = Quiet@Check[
    Expand[
      data["IntegralCombination"] -
        Total[(#["IntegralCombination"] &) /@ subfamilies]
    ],
    $Failed
  ];
  If[reconstructedCombination === $Failed || reconstructedCombination =!= 0,
    Return[ibpReductionFailure[
      "IBPFamilyProjectionGlobalCombinationMismatch",
      <|"Residual" -> reconstructedCombination|>
    ], Module]
  ];
  True
];

ibpFamilyProjectionValidation[id_, data_Association] := Module[
  {missing, unknown, task, problems, problemValidations, evidence, verification,
   algebraValidation, combination, normalization, integrals, families,
   familyCounts, targets},
  missing = Select[ibpFamilyProjectionRequiredKeys, ! KeyExistsQ[data, #] &];
  unknown = Complement[Keys[data], ibpFamilyProjectionRequiredKeys];
  If[missing =!= {} || unknown =!= {},
    Return[ibpReductionFailure[
      "InvalidIBPFamilyProjectionIRData",
      <|"ID" -> id, "MissingKeys" -> missing, "UnknownKeys" -> unknown|>
    ], Module]
  ];
  task = data["SourceTask"];
  problems = data["Problems"];
  If[FailureQ[ValidateIntegralTaskIR[task]],
    Return[ibpReductionFailure[
      "InvalidIBPFamilyProjectionSourceTask",
      <|"ID" -> id, "SourceTask" -> HoldForm[task]|>
    ], Module]
  ];
  If[! ListQ[problems],
    Return[ibpReductionFailure[
      "IBPFamilyProjectionProblemListRequired",
      <|"ID" -> id, "Problems" -> HoldForm[problems]|>
    ], Module]
  ];
  problemValidations = ValidateIBPReductionProblemIR /@ problems;
  If[AnyTrue[problemValidations, FailureQ],
    Return[ibpReductionFailure[
      "InvalidIBPFamilyProjectionProblem",
      <|"ID" -> id,
        "Cause" -> SelectFirst[problemValidations, FailureQ]|>
    ], Module]
  ];
  If[! AllTrue[problems, SameQ[#[[2, "SourceTask"]], task] &],
    Return[ibpReductionFailure[
      "IBPFamilyProjectionSourceTaskMismatch",
      <|"ID" -> id|>
    ], Module]
  ];
  evidence = data["TransformEvidence"];
  If[
    ! ListQ[evidence] || evidence === {} ||
      ! AllTrue[evidence, ! FailureQ[ValidateTransformEvidenceIR[#]] &] ||
      ! AnyTrue[
        evidence,
        MatchQ[#, TransformEvidenceIR[_, ev_Association] /;
          ev["Kind"] === "IBPFamilyProjection" && ev["Status"] === "Qualified"] &
      ],
    Return[ibpReductionFailure[
      "IBPFamilyProjectionEvidenceRequired",
      <|"ID" -> id, "TransformEvidence" -> HoldForm[evidence]|>
    ], Module]
  ];
  If[
    ! AllTrue[
      problems,
      ContainsAll[#[[2, "TransformEvidence"]], evidence] &
    ],
    Return[ibpReductionFailure[
      "IBPFamilyProjectionProblemEvidenceMismatch",
      <|"ID" -> id|>
    ], Module]
  ];
  If[
    ! AssociationQ[data["LoopMomentumMap"]] ||
      ! AssociationQ[data["ExternalMomentumMap"]] ||
      ! AssociationQ[data["ScalarProductMap"]] ||
      ! AssociationQ[data["Verification"]] ||
      ! AssociationQ[data["Provenance"]] ||
      ! ListQ[data["Diagnostics"]] ||
      ! ibpReductionExplicitQ[data["ExternalFactor"]] ||
      ! ibpReductionExplicitQ[data["LoopIntegrand"]],
    Return[ibpReductionFailure[
      "InvalidIBPFamilyProjectionMetadata",
      <|"ID" -> id|>
    ], Module]
  ];
  algebraValidation = ibpFamilyProjectionAlgebraValidation[data];
  If[FailureQ[algebraValidation], Return[algebraValidation, Module]];
  verification = data["Verification"];
  If[
    ! And @@ TrueQ /@ Lookup[
      verification,
      {"ExactFactorization", "LoopDomainPreserved",
       "ExternalSemanticsLoopIndependent", "NoUnresolvedSubintegrals",
       "CompleteScalarProductBasis", "CoordinateBindingsReconstructible",
       "ScalarFamilyClosed", "RelatedDenominatorDecompositionReconstructed",
       "PrescriptionSafePartialFractions", "BoundaryTermsProvenAbsent"},
      False
    ],
    Return[ibpReductionFailure[
      "UnverifiedIBPFamilyProjection",
      <|"ID" -> id, "Verification" -> verification|>
    ], Module]
  ];
  normalization = data["IntegralNormalization"];
  If[
    ! AssociationQ[normalization] ||
      ! ContainsAll[
        Keys[normalization],
        {
          "FamilyMeasure",
          "SourceMeasureApplication",
          "SourceMeasureWitness",
          "NormalizationAccounting",
          "Jacobian",
          "SourceNormalizationNotReapplied"
        }
      ] ||
      normalization["FamilyMeasure"] =!= "MinkowskiDMeasure" ||
      normalization["SourceMeasureApplication"] =!=
        task[[2, "Integration", "MeasureApplication"]] ||
      normalization["SourceMeasureWitness"] =!=
        task[[2, "Integration", "Measure"]] ||
      normalization["NormalizationAccounting"] =!=
        "ExactProjectionFactorization" ||
      normalization["Jacobian"] =!= IRScalar[1] ||
      ! TrueQ[normalization["SourceNormalizationNotReapplied"]],
    Return[ibpReductionFailure[
      "InvalidIBPFamilyProjectionNormalization",
      <|"ID" -> id, "IntegralNormalization" -> normalization|>
    ], Module]
  ];
  families = (#[[2, "Family"]] &) /@ problems;
  If[! DuplicateFreeQ[families],
    Return[ibpReductionFailure[
      "UniqueIBPProjectionFamiliesRequired",
      <|"ID" -> id, "Families" -> families|>
    ], Module]
  ];
  familyCounts = Association@Map[
    #[[2, "Family"]] -> Length[#[[2, "Propagators"]]] &,
    problems
  ];
  combination = data["IntegralCombination"];
  integrals = DeleteDuplicates@Cases[
    combination,
    _IBPIntegralIR,
    {0, Infinity}
  ];
  targets = DeleteDuplicates@Flatten[
    (#[[2, "Targets"]] &) /@ problems,
    1
  ];
  If[
    (integrals === {} && !(problems === {} && combination === 0)) ||
      ! AllTrue[
        integrals,
        MatchQ[
          #,
          IBPIntegralIR[family_String, powers_List] /;
            KeyExistsQ[familyCounts, family] &&
              Length[powers] === familyCounts[family] &&
              AllTrue[powers, IntegerQ]
        ] &
      ] ||
      Sort[integrals] =!= Sort[targets],
    Return[ibpReductionFailure[
      "IBPFamilyProjectionTargetMismatch",
      <|"ID" -> id, "Integrals" -> integrals,
        "Targets" -> targets|>
    ], Module]
  ];
  IBPFamilyProjectionIR[id, data]
];

ibpFamilyProjectionValidation[id_, data_] := ibpReductionFailure[
  "InvalidIBPFamilyProjectionIRData",
  <|"ID" -> HoldForm[id], "Data" -> HoldForm[data]|>
];

ValidateIBPFamilyProjectionIR[
  projection : IBPFamilyProjectionIR[id_, data_Association]
] := ibpFamilyProjectionValidation[id, data];

ValidateIBPFamilyProjectionIR[projection_] := ibpReductionFailure[
  "InvalidIBPFamilyProjectionIR",
  <|"Projection" -> HoldForm[projection]|>
];

IBPFamilyProjectionProblems[
  projection : IBPFamilyProjectionIR[_, data_Association]
] := Module[{problems},
  problems = Lookup[data, "Problems", Missing["NotSpecified"]];
  If[
    ListQ[problems] &&
      (problems =!= {} || ! FailureQ[ValidateIBPFamilyProjectionIR[projection]]) &&
      AllTrue[problems, MatchQ[#, _IBPReductionProblemIR] &],
    problems,
    ibpReductionFailure[
      "InvalidIBPFamilyProjectionProblems",
      <|"Projection" -> HoldForm[projection], "Problems" -> HoldForm[problems]|>
    ]
  ]
];

IBPFamilyProjectionProblems[projection_] := ibpReductionFailure[
  "InvalidIBPFamilyProjectionIR",
  <|"Projection" -> HoldForm[projection]|>
];

IBPFamilyProjectionProblem[
  projection : IBPFamilyProjectionIR[_, data_Association]
] := Module[{problems = IBPFamilyProjectionProblems[projection]},
  If[
    FailureQ[problems],
    problems,
    If[
      Length[problems] === 1,
      First[problems],
      ibpReductionFailure[
        "UniqueIBPFamilyProjectionProblemRequired",
        <|"ProblemIDs" -> (#[[1]] &) /@ problems|>
      ]
    ]
  ]
];

IBPFamilyProjectionProblem[projection_] := ibpReductionFailure[
  "InvalidIBPFamilyProjectionIR",
  <|"Projection" -> HoldForm[projection]|>
];
