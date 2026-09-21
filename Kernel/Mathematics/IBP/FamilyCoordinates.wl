(* Complete affine denominator coordinates and assemble a finite family combination. Scalarization and polynomial algorithms have separate owners. *)

ClearAll[
  ibpFamilyExactZeroQ,
  ibpFamilyLaurentMonomial,
  ibpFamilyNormalizeSyzygy,
  ibpFamilyPrescriptionSafeSyzygy,
  ibpFamilyCombineLaurentTerms,
  ibpFamilyDecomposeLaurentTerm,
  ibpFamilyIndependentDenominatorSetQ,
  ibpFamilyGroupIndependentTerms,
  ibpFamilyRelatedDenominatorDecomposition,
  ibpFamilyCompleteCoordinates,
  ibpFamilyIntegralCombinationFromScalarU
];

ibpFamilyExactZeroQ[expression_] := TrueQ@Quiet@Check[
  Cancel[Together[expression]] === 0,
  False
];

ibpFamilyLaurentMonomial[
  term_Association,
  uVariables_List,
  denominatorRecords_List
] := Cancel@Together[
  term["Coefficient"] *
    (Times @@ MapThread[Power, {uVariables, term["UPowers"]}]) *
    (Times @@ MapThread[
      Power,
      {Lookup[denominatorRecords, "UPolynomial"], term["DenominatorPowers"]}
    ])
];

ibpFamilyNormalizeSyzygy[coefficients_List, constant_] := Module[
  {togetherConstant, normalized, denominators, constantNumerator,
   conditionExpressions, branchConditions},
  togetherConstant = Quiet@Check[Together[constant], $Failed];
  If[
    togetherConstant === $Failed || ibpFamilyExactZeroQ[togetherConstant],
    Return[loopScalarFailure[
      "IBPProjectionNonzeroPartialFractionRelationRequired",
      <|"RelationConstant" -> constant|>
    ], Module]
  ];
  normalized = Quiet@Check[
    Cancel[Together[#/togetherConstant]] & /@ coefficients,
    $Failed
  ];
  If[normalized === $Failed || ! ListQ[normalized],
    Return[loopScalarFailure[
      "IBPProjectionPartialFractionRelationNormalizationFailed"
    ], Module]
  ];
  denominators = DeleteDuplicates@DeleteCases[
    Denominator[Together[#]] & /@ Join[coefficients, {togetherConstant}],
    1 | -1
  ];
  constantNumerator = Numerator[togetherConstant];
  conditionExpressions = DeleteDuplicates@Join[
    Select[denominators, ! NumericQ[#] &],
    If[NumericQ[constantNumerator], {}, {constantNumerator}]
  ];
  branchConditions = (# != 0 &) /@ conditionExpressions;
  <|
    "Coefficients" -> normalized,
    "UnnormalizedCoefficients" -> coefficients,
    "RelationConstant" -> togetherConstant,
    "BranchConditions" -> branchConditions
  |>
];

ibpFamilyPrescriptionSafeSyzygy[
  denominatorRecords_List,
  uVariables_List
] := Module[
  {polynomials, prescriptions, dependency, ordinaryBasis, ordinaryConstants,
   ordinaryNonzero, extendedRows, safeBasis, safeConstants, candidateIndex,
   normalized, relationResidual, prescriptionResidual},
  polynomials = Lookup[denominatorRecords, "UPolynomial"];
  prescriptions = Lookup[denominatorRecords, "Prescription"];
  dependency = polynomialAffineDependencyData[polynomials, uVariables];
  If[FailureQ[dependency], Return[dependency, Module]];
  If[dependency["Rank"] === Length[polynomials],
    Return[Missing["Independent"], Module]
  ];
  ordinaryBasis = dependency["NullSpaceBasis"];
  ordinaryConstants = dependency["RelationConstants"];
  ordinaryNonzero = Select[
    Range[Length[ordinaryBasis]],
    ! ibpFamilyExactZeroQ[ordinaryConstants[[#]]] &
  ];
  extendedRows = MapThread[
    Append[#1, #2] &,
    {dependency["Rows"], prescriptions}
  ];
  safeBasis = Quiet@Check[NullSpace[Transpose[extendedRows]], $Failed];
  If[safeBasis === $Failed || ! ListQ[safeBasis],
    Return[loopScalarFailure[
      "IBPProjectionPrescriptionSafeRelationSolveFailed",
      <|"Denominators" -> polynomials, "Prescriptions" -> prescriptions|>
    ], Module]
  ];
  safeConstants = (Cancel[Together[# . dependency["Constants"]]] &) /@ safeBasis;
  candidateIndex = SelectFirst[
    Range[Length[safeBasis]],
    ! ibpFamilyExactZeroQ[safeConstants[[#]]] &,
    Missing["NotFound"]
  ];
  If[MissingQ[candidateIndex],
    Return[
      If[
        ordinaryNonzero === {},
        loopScalarFailure[
          "IBPProjectionHomogeneousDependentDenominatorRelationUnsupported",
          <|
            "Denominators" -> polynomials,
            "Prescriptions" -> prescriptions,
            "DependencyRank" -> dependency["Rank"],
            "RelationConstants" -> ordinaryConstants
          |>
        ],
        loopScalarFailure[
          "IBPProjectionPrescriptionUnsafeDenominatorRelation",
          <|
            "Denominators" -> polynomials,
            "Prescriptions" -> prescriptions,
            "OrdinaryRelationCoefficients" -> ordinaryBasis[[First[ordinaryNonzero]]],
            "OrdinaryRelationConstant" -> ordinaryConstants[[First[ordinaryNonzero]]]
          |>
        ]
      ],
      Module
    ]
  ];
  normalized = ibpFamilyNormalizeSyzygy[
    safeBasis[[candidateIndex]], safeConstants[[candidateIndex]]
  ];
  If[FailureQ[normalized], Return[normalized, Module]];
  relationResidual = Cancel@Together[
    normalized["Coefficients"] . polynomials - 1
  ];
  prescriptionResidual = Cancel@Together[
    normalized["Coefficients"] . prescriptions
  ];
  If[
    ! ibpFamilyExactZeroQ[relationResidual] ||
      ! ibpFamilyExactZeroQ[prescriptionResidual],
    Return[loopScalarFailure[
      "IBPProjectionPartialFractionRelationVerificationFailed",
      <|
        "RelationResidual" -> relationResidual,
        "PrescriptionResidual" -> prescriptionResidual
      |>
    ], Module]
  ];
  Join[
    normalized,
    <|
      "Polynomials" -> polynomials,
      "Prescriptions" -> prescriptions,
      "DependencyRank" -> dependency["Rank"],
      "RelationResidual" -> relationResidual,
      "PrescriptionResidual" -> prescriptionResidual
    |>
  ]
];

ibpFamilyCombineLaurentTerms[terms_List] := Module[{groups, combined},
  groups = GatherBy[
    terms,
    {Lookup[#, "UPowers"], Lookup[#, "DenominatorPowers"]} &
  ];
  combined = Map[
    Function[group,
      Join[
        First[group],
        <|"Coefficient" -> Cancel[Together[Total[Lookup[group, "Coefficient"]]]]|>
      ]
    ],
    groups
  ];
  Select[combined, ! ibpFamilyExactZeroQ[#["Coefficient"]] &]
];

ibpFamilyDecomposeLaurentTerm[
  term_Association,
  denominatorRecords_List,
  uVariables_List
] := Module[{decompose, result, sourceExpression, targetExpression, residual},
  decompose[current_Association] := Module[
    {powers, active, dependency, relation, nonzeroPositions, children,
     childPowers, child, childResults, relationRecord},
    powers = current["DenominatorPowers"];
    active = Select[Range[Length[powers]], powers[[#]] < 0 &];
    If[active === {},
      Return[<|"Terms" -> {Join[current, <|"ActiveDenominatorIndices" -> {}|>]},
        "Relations" -> {}, "BranchConditions" -> {}|>, Module]
    ];
    dependency = polynomialAffineDependencyData[
      Lookup[denominatorRecords[[active]], "UPolynomial"],
      uVariables
    ];
    If[FailureQ[dependency], Return[dependency, Module]];
    If[dependency["Rank"] === Length[active],
      Return[<|
        "Terms" -> {Join[current, <|"ActiveDenominatorIndices" -> active|>]},
        "Relations" -> {},
        "BranchConditions" -> {}
      |>, Module]
    ];
    relation = ibpFamilyPrescriptionSafeSyzygy[
      denominatorRecords[[active]], uVariables
    ];
    If[FailureQ[relation], Return[relation, Module]];
    nonzeroPositions = Select[
      Range[Length[active]],
      ! ibpFamilyExactZeroQ[relation["Coefficients"][[#]]] &
    ];
    If[nonzeroPositions === {},
      Return[loopScalarFailure[
        "IBPProjectionEmptyPartialFractionRelation"
      ], Module]
    ];
    children = Map[
      Function[position,
        childPowers = powers;
        childPowers[[active[[position]]]] += 1;
        child = Join[
          current,
          <|
            "Coefficient" -> Cancel@Together[
              current["Coefficient"] relation["Coefficients"][[position]]
            ],
            "DenominatorPowers" -> childPowers
          |>
        ];
        decompose[child]
      ],
      nonzeroPositions
    ];
    If[AnyTrue[children, FailureQ],
      Return[SelectFirst[children, FailureQ], Module]
    ];
    relationRecord = <|
      "ActiveDenominatorIndices" -> active,
      "Coefficients" -> AssociationThread[
        active, relation["Coefficients"]
      ],
      "UnnormalizedCoefficients" -> AssociationThread[
        active, relation["UnnormalizedCoefficients"]
      ],
      "Polynomials" -> AssociationThread[
        active, relation["Polynomials"]
      ],
      "RelationConstant" -> relation["RelationConstant"],
      "Prescriptions" -> AssociationThread[
        active, relation["Prescriptions"]
      ],
      "RelationResidual" -> relation["RelationResidual"],
      "PrescriptionResidual" -> relation["PrescriptionResidual"],
      "BranchConditions" -> relation["BranchConditions"]
    |>;
    <|
      "Terms" -> ibpFamilyCombineLaurentTerms[
        Flatten[Lookup[children, "Terms"], 1]
      ],
      "Relations" -> DeleteDuplicates@Join[
        {relationRecord},
        Flatten[Lookup[children, "Relations"], 1]
      ],
      "BranchConditions" -> DeleteDuplicates@Flatten[
        Join[{relation["BranchConditions"]}, Lookup[children, "BranchConditions"]],
        1
      ]
    |>
  ];
  result = decompose[term];
  If[FailureQ[result], Return[result, Module]];
  sourceExpression = ibpFamilyLaurentMonomial[
    term, uVariables, denominatorRecords
  ];
  targetExpression = Cancel@Together[Total[
    ibpFamilyLaurentMonomial[#, uVariables, denominatorRecords] & /@
      result["Terms"]
  ]];
  residual = Cancel[Together[sourceExpression - targetExpression]];
  If[! ibpFamilyExactZeroQ[residual],
    Return[loopScalarFailure[
      "IBPProjectionPartialFractionTermReconstructionFailed",
      <|"Residual" -> residual|>
    ], Module]
  ];
  Join[result, <|"ReconstructionResidual" -> residual|>]
];

ibpFamilyIndependentDenominatorSetQ[
  indices_List,
  denominatorRecords_List,
  uVariables_List
] := Module[{dependency},
  If[indices === {}, Return[True, Module]];
  dependency = polynomialAffineDependencyData[
    Lookup[denominatorRecords[[indices]], "UPolynomial"],
    uVariables
  ];
  ! FailureQ[dependency] && dependency["Rank"] === Length[indices]
];

ibpFamilyGroupIndependentTerms[
  terms_List,
  denominatorRecords_List,
  uVariables_List
] := Module[{ordered, groups = {}, active, position, merged},
  ordered = SortBy[
    terms,
    {(-Length[Lookup[#, "ActiveDenominatorIndices", {}]]) &,
      ToString[Lookup[#, "ActiveDenominatorIndices", {}], InputForm] &}
  ];
  Do[
    active = Lookup[term, "ActiveDenominatorIndices", {}];
    position = SelectFirst[
      Range[Length[groups]],
      Function[index,
        ibpFamilyIndependentDenominatorSetQ[
          Union[groups[[index, "ActiveDenominatorIndices"]], active],
          denominatorRecords,
          uVariables
        ]
      ],
      Missing["NotFound"]
    ];
    If[
      MissingQ[position],
      AppendTo[groups, <|
        "ActiveDenominatorIndices" -> active,
        "Terms" -> {term}
      |>],
      merged = Union[groups[[position, "ActiveDenominatorIndices"]], active];
      groups[[position]] = <|
        "ActiveDenominatorIndices" -> merged,
        "Terms" -> Append[groups[[position, "Terms"]], term]
      |>
    ],
    {term, ordered}
  ];
  groups
];

ibpFamilyRelatedDenominatorDecomposition[
  loopIntegrand_, loopSpec_, loopSymbolSpec_, externalRecords_List,
  uVariables_List, denominatorRecords_List, scalarRules_List
] := Module[
  {formalDenominators, formalScalar, laurent, parsedTerms, failure,
   termDecompositions, finalTerms, sourceU, targetU, residual, groups,
   subfamilies, active, scalarU, familyData, relationRecords,
   branchConditions, uCount},
  uCount = Length[uVariables];
  formalDenominators = Array[
    Unique["EFTrix`Private`ibpDependentDenominator$"] &,
    Length[denominatorRecords]
  ];
  formalScalar = loopScalarToCoordinates[
    loopIntegrand, loopSpec, externalRecords, uVariables,
    denominatorRecords, formalDenominators
  ];
  If[FailureQ[formalScalar], Return[formalScalar, Module]];
  formalScalar = loopScalarCancelUnprescribedFactors[
    formalScalar, uVariables, denominatorRecords, formalDenominators];
  If[FailureQ[formalScalar], Return[formalScalar, Module]];
  laurent = polynomialLaurentDecomposition[
    formalScalar,
    Join[uVariables, formalDenominators]
  ];
  If[FailureQ[laurent], Return[laurent, Module]];
  parsedTerms = Map[
    Function[item,
      With[
        {uPowers = Take[item[[1]], uCount],
         denominatorPowers = Drop[item[[1]], uCount]},
        If[
          AnyTrue[uPowers, # < 0 &],
          loopScalarFailure[
            "IBPProjectionUntrackedScalarProductDenominator",
            <|"Powers" -> uPowers|>
          ],
          <|
            "Coefficient" -> item[[2]],
            "UPowers" -> uPowers,
            "DenominatorPowers" -> denominatorPowers
          |>
        ]
      ]
    ],
    laurent["Terms"]
  ];
  failure = SelectFirst[parsedTerms, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  termDecompositions = ibpFamilyDecomposeLaurentTerm[
      #, denominatorRecords, uVariables
    ] & /@ parsedTerms;
  failure = SelectFirst[termDecompositions, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  finalTerms = ibpFamilyCombineLaurentTerms[
    Flatten[(#["Terms"] &) /@ termDecompositions, 1]
  ];
  finalTerms = Map[
    Function[current,
      Join[current, <|
        "ActiveDenominatorIndices" -> Select[
          Range[Length[current["DenominatorPowers"]]],
          current["DenominatorPowers"][[#]] < 0 &
        ]
      |>]
    ],
    finalTerms
  ];
  sourceU = Cancel@Together[
    formalScalar /. Thread[
      formalDenominators -> Lookup[denominatorRecords, "UPolynomial"]
    ]
  ];
  targetU = Cancel@Together[Total[
    ibpFamilyLaurentMonomial[#, uVariables, denominatorRecords] & /@ finalTerms
  ]];
  residual = Cancel[Together[sourceU - targetU]];
  If[! ibpFamilyExactZeroQ[residual],
    Return[loopScalarFailure[
      "IBPProjectionPartialFractionReconstructionFailed",
      <|"Residual" -> residual|>
    ], Module]
  ];
  groups = ibpFamilyGroupIndependentTerms[
    finalTerms, denominatorRecords, uVariables
  ];
  subfamilies = Map[
    Function[group,
      active = group["ActiveDenominatorIndices"];
      scalarU = Cancel@Together[Total[
        ibpFamilyLaurentMonomial[#, uVariables, denominatorRecords] & /@
          group["Terms"]
      ]];
      familyData = ibpFamilyCompleteCoordinates[
        denominatorRecords[[active]],
        loopSymbolSpec,
        externalRecords,
        uVariables,
        scalarRules
      ];
      If[
        FailureQ[familyData],
        familyData,
        <|
          "ActiveDenominatorIndices" -> active,
          "ScalarUExpression" -> scalarU,
          "FamilyData" -> familyData
        |>
      ]
    ],
    groups
  ];
  failure = SelectFirst[subfamilies, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  relationRecords = DeleteDuplicates@Flatten[
    (#["Relations"] &) /@ termDecompositions,
    1
  ];
  branchConditions = DeleteDuplicates@Flatten[
    (#["BranchConditions"] &) /@ termDecompositions,
    1
  ];
  <|
    "SourceScalarU" -> sourceU,
    "FormalScalarZero" -> ibpFamilyExactZeroQ[formalScalar],
    "DecomposedScalarU" -> targetU,
    "ReconstructionResidual" -> residual,
    "Relations" -> relationRecords,
    "BranchConditions" -> branchConditions,
    "Subfamilies" -> subfamilies
  |>
];

ibpFamilyCompleteCoordinates[
  denominatorRecords_List,
  loopSymbolSpec_,
  externalRecords_List,
  uVariables_List,
  scalarRules_List
] := Module[
  {loopSymbols, loopCount, externalCount, count, denominatorCount, rows, rank,
   candidates, selected = {}, selectedRows, targetRank, row, newRank,
   polynomials, uPolynomials, prescriptions, affine, loopPairs},
  loopSymbols = loopScalarLoopList[loopSymbolSpec];
  loopCount = Length[loopSymbols];
  externalCount = Length[externalRecords];
  If[loopCount < 1,
    Return[loopScalarFailure["IBPProjectionVirtualLoopRequired"], Module]
  ];
  count = Length[uVariables];
  If[count =!= loopScalarScalarCoordinateCount[loopSymbols, externalRecords],
    Return[loopScalarFailure[
      "IBPProjectionScalarCoordinateCountMismatch",
      <|"CoordinateCount" -> count,
        "RequiredCount" -> loopScalarScalarCoordinateCount[loopSymbols, externalRecords]|>
    ], Module]
  ];
  denominatorCount = Length[denominatorRecords];
  If[denominatorCount > count,
    Return[loopScalarFailure[
      "IBPProjectionPartialFractionRequired",
      <|
        "DenominatorCount" -> denominatorCount,
        "IndependentScalarProductCount" -> count,
        "Denominators" -> Lookup[denominatorRecords, "SourceBase"]
      |>
    ], Module]
  ];
  affine = polynomialAffineData[
    Lookup[denominatorRecords, "UPolynomial", {}], uVariables
  ];
  If[FailureQ[affine], Return[affine, Module]];
  rows = affine["Rows"];
  rank = If[rows === {}, 0, MatrixRank[rows]];
  If[rank < Length[rows],
    Return[loopScalarFailure[
      "IBPProjectionDependentDenominatorCoordinates",
      <|"DenominatorCount" -> denominatorCount, "Rank" -> rank|>
    ], Module]
  ];
  loopPairs = loopScalarLoopLoopPairs[loopCount];
  candidates = Join[
    Map[
      Function[pair,
        Module[{i, j, ii, jj, ij},
          i = pair[[1]];
          j = pair[[2]];
          ii = loopScalarLoopLoopCoordinateIndex[i, i, loopCount];
          If[
            i === j,
            <|
              "ProblemPolynomial" -> loopSymbols[[i]]^2,
              "UPolynomial" -> uVariables[[ii]],
              "Prescription" -> 0
            |>,
            jj = loopScalarLoopLoopCoordinateIndex[j, j, loopCount];
            ij = loopScalarLoopLoopCoordinateIndex[i, j, loopCount];
            <|
              "ProblemPolynomial" -> Expand[(loopSymbols[[i]] - loopSymbols[[j]])^2],
              "UPolynomial" -> Expand[
                uVariables[[ii]] - 2 uVariables[[ij]] + uVariables[[jj]]
              ],
              "Prescription" -> 0
            |>
          ]
        ]
      ],
      loopPairs
    ],
    Flatten@Table[
      With[
        {
          ii = loopScalarLoopLoopCoordinateIndex[i, i, loopCount],
          ie = loopScalarLoopExternalCoordinateIndex[
            i, externalIndex, loopCount, externalCount
          ],
          externalMomentum = externalRecords[[externalIndex, "BackendMomentum"]],
          scalar = Expand[
            externalRecords[[externalIndex, "BackendMomentum"]]^2 /. scalarRules
          ]
        },
        <|
          "ProblemPolynomial" -> Expand[(loopSymbols[[i]] - externalMomentum)^2],
          "UPolynomial" -> Expand[
            uVariables[[ii]] - 2 uVariables[[ie]] + scalar
          ],
          "Prescription" -> 0
        |>
      ],
      {i, loopCount}, {externalIndex, externalCount}
    ]
  ];
  candidates = Select[
    candidates,
    ! MemberQ[Lookup[denominatorRecords, "UPolynomial", {}], #["UPolynomial"]] &
  ];
  selectedRows = rows;
  targetRank = count;
  Do[
    If[rank >= targetRank, Break[]];
    row = Coefficient[candidate["UPolynomial"], uVariables];
    newRank = MatrixRank[Append[selectedRows, row]];
    If[newRank > rank,
      AppendTo[selected, candidate];
      AppendTo[selectedRows, row];
      rank = newRank
    ],
    {candidate, candidates}
  ];
  If[rank =!= targetRank,
    Return[loopScalarFailure[
      "IBPProjectionScalarProductBasisNotClosed",
      <|"RequiredRank" -> targetRank, "ObtainedRank" -> rank|>
    ], Module]
  ];
  polynomials = Join[
    Lookup[denominatorRecords, "ProblemPolynomial", {}],
    Lookup[selected, "ProblemPolynomial", {}]
  ];
  uPolynomials = Join[
    Lookup[denominatorRecords, "UPolynomial", {}],
    Lookup[selected, "UPolynomial", {}]
  ];
  prescriptions = Join[
    Lookup[denominatorRecords, "Prescription", {}],
    Lookup[selected, "Prescription", {}]
  ];
  <|
    "ProblemPolynomials" -> polynomials,
    "UPolynomials" -> uPolynomials,
    "DenominatorCount" -> denominatorCount,
    "AuxiliaryCount" -> Length[selected],
    "ScalarProductCount" -> count,
    "LoopCount" -> loopCount,
    "ExternalMomentumCount" -> externalCount,
    "TopSector" -> Join[
      ConstantArray[1, denominatorCount],
      ConstantArray[0, Length[selected]]
    ],
    "Prescription" -> prescriptions
  |>
];

ibpFamilyIntegralCombinationFromScalarU[
  scalarU_, uVariables_List,
  familyData_Association, family_String
] := Module[{zVariables, coordinateMap, decomposition, pairs},
  zVariables = Array[
    Unique["EFTrix`Private`ibpz$"] &,
    Length[familyData["UPolynomials"]]
  ];
  coordinateMap = polynomialAffineCoordinateMap[
    familyData["UPolynomials"], uVariables, zVariables
  ];
  If[FailureQ[coordinateMap], Return[coordinateMap, Module]];
  decomposition = polynomialLaurentDecomposition[
    scalarU /. coordinateMap["InverseRules"], zVariables
  ];
  If[FailureQ[decomposition], Return[decomposition, Module]];
  pairs = ({IBPIntegralIR[family, -#[[1]]], #[[2]]} &) /@
    decomposition["Terms"];
  If[pairs === {},
    Return[loopScalarFailure[
      "IBPProjectionZeroIntegralCombination"
    ], Module]
  ];
  <|
    "Combination" -> Total[(#[[2]] #[[1]]) & /@ pairs],
    "Targets" -> DeleteDuplicates[pairs[[All, 1]]],
    "CoefficientPairs" -> pairs,
    "CoordinateMap" -> coordinateMap,
    "BranchConditions" -> coordinateMap["BranchConditions"],
    "ReconstructionResidual" -> decomposition["ReconstructionResidual"]
  |>
];
