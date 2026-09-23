(* Complete affine denominator coordinates and assemble a finite family combination. Scalarization and polynomial algorithms have separate owners. *)

ClearAll[
  ibpFamilyExactZeroQ,
  ibpFamilyBoundaryValueTerms,
  ibpFamilyLaurentMonomial,
  ibpFamilyNormalizeSyzygy,
  ibpFamilyPartialFractionRelation,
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
    "BranchConditions" -> branchConditions
  |>
];

(* A dependent active set is split by an affine relation sum_i c_i d_i = 1.
   Such a relation forbids the d_i from vanishing together, and with their i0
   it reads 1 + i0 sum_i c_i s_i, which tends to 1: the partial-fraction
   identity holds for any prescriptions.  A set admitting only homogeneous
   relations has no such identity and is rejected. *)
ibpFamilyPartialFractionRelation[
  denominatorRecords_List,
  uVariables_List
] := Module[{polynomials, dependency, candidate, normalized, residual},
  polynomials = Lookup[denominatorRecords, "UPolynomial"];
  dependency = polynomialAffineDependencyData[polynomials, uVariables];
  If[FailureQ[dependency], Return[dependency, Module]];
  If[dependency["Rank"] === Length[polynomials],
    Return[Missing["Independent"], Module]
  ];
  candidate = SelectFirst[
    Range[Length[dependency["NullSpaceBasis"]]],
    ! ibpFamilyExactZeroQ[dependency["RelationConstants"][[#]]] &,
    Missing["NotFound"]
  ];
  If[MissingQ[candidate],
    Return[loopScalarFailure[
      "IBPProjectionHomogeneousDependentDenominatorRelationUnsupported",
      <|"Denominators" -> polynomials, "DependencyRank" -> dependency["Rank"]|>
    ], Module]
  ];
  normalized = ibpFamilyNormalizeSyzygy[
    dependency["NullSpaceBasis"][[candidate]],
    dependency["RelationConstants"][[candidate]]
  ];
  If[FailureQ[normalized], Return[normalized, Module]];
  residual = Cancel@Together[normalized["Coefficients"] . polynomials - 1];
  If[! ibpFamilyExactZeroQ[residual],
    Return[loopScalarFailure[
      "IBPProjectionPartialFractionRelationFailed",
      <|"RelationResidual" -> residual|>
    ], Module]
  ];
  normalized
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
     childPowers, child},
    powers = current["DenominatorPowers"];
    active = Select[Range[Length[powers]], powers[[#]] < 0 &];
    If[active === {},
      Return[<|"Terms" -> {Join[current, <|"ActiveDenominatorIndices" -> {}|>]},
        "BranchConditions" -> {}|>, Module]
    ];
    dependency = polynomialAffineDependencyData[
      Lookup[denominatorRecords[[active]], "UPolynomial"],
      uVariables
    ];
    If[FailureQ[dependency], Return[dependency, Module]];
    If[dependency["Rank"] === Length[active],
      Return[<|
        "Terms" -> {Join[current, <|"ActiveDenominatorIndices" -> active|>]},
        "BranchConditions" -> {}
      |>, Module]
    ];
    relation = ibpFamilyPartialFractionRelation[
      denominatorRecords[[active]], uVariables
    ];
    If[FailureQ[relation], Return[relation, Module]];
    If[AnyTrue[Range[Length[active]],
        TrueQ[Lookup[denominatorRecords[[active[[#]]]], "CutQ", False]] &&
          ! ibpFamilyExactZeroQ[relation["Coefficients"][[#]]] &],
      Return[loopScalarFailure[
        "IBPProjectionCutDenominatorPartialFractionUnsupported",
        <|"ActiveDenominators" -> active|>
      ], Module]
    ];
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
    <|
      "Terms" -> ibpFamilyCombineLaurentTerms[
        Flatten[Lookup[children, "Terms"], 1]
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
  result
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

(* A denominator whose source declares no i0 defines an integral only once its
   distribution is fixed.  Every such definition of 1/U is an affine combination
   w (U+i0)^-1 + (1-w) (U-i0)^-1 of the two boundary values (principal value,
   one-sided or asymmetric exclusions of the zero set differ only in w), and
   higher powers follow by differentiation with the same w.  Each boundary value
   becomes a line carrying the family's common prescription t; the opposite one
   is carried by the line -U, using 1/(U - i t 0) = -1/((-U) + i t 0).  IBP
   relations hold for either boundary value, so the family stays reducible with
   a uniform prescription; the weight w must drop out of the final value. *)
ibpFamilyBoundaryValueTerms[terms_List, records_List] := Module[
  {undeclared, target, extended = records, weights = {}, flipped, index, weight,
   padded, split},
  undeclared = Select[Range[Length[records]],
    records[[#, "Prescription"]] === None && ! TrueQ[Lookup[records[[#]], "CutQ", False]] &];
  If[undeclared === {},
    Return[<|"Terms" -> terms, "Records" -> records, "Weights" -> {}|>, Module]];
  target = With[{prescribed = DeleteDuplicates@Cases[Lookup[records, "Prescription"], 1 | -1]},
    If[Length[prescribed] === 1, First[prescribed], 1]];
  Do[
    flipped = Join[extended[[i]], <|
      "UPolynomial" -> Expand[-extended[[i, "UPolynomial"]]],
      "ProblemPolynomial" -> Expand[-extended[[i, "ProblemPolynomial"]]],
      "NormalizationFactor" -> -extended[[i, "NormalizationFactor"]],
      "NormalizationFactors" -> -Lookup[extended[[i]], "NormalizationFactors",
        {extended[[i, "NormalizationFactor"]]}],
      "SourceBases" -> {}, "Prescription" -> target|>];
    extended[[i, "Prescription"]] = target;
    index = FirstPosition[extended,
      record_ /; record["UPolynomial"] === flipped["UPolynomial"] &&
        record["Prescription"] === target, Missing["NotFound"], {1}, Heads -> False];
    If[MissingQ[index], AppendTo[extended, flipped]; index = Length[extended],
      index = First[index]];
    weight = Unique["EFTrix`Private`ibpBoundaryWeight$"];
    AppendTo[weights, <|"Weight" -> weight,
      "Denominators" -> Lookup[records[[i]], "SourceBases", {}],
      "Index" -> i, "FlipIndex" -> index|>],
    {i, undeclared}];
  padded = Map[Join[#, <|"DenominatorPowers" -> PadRight[#["DenominatorPowers"],
    Length[extended]]|>] &, terms];
  split[current_List, data_Association] := Flatten[Map[
    Function[term, With[{power = term["DenominatorPowers"][[data["Index"]]]},
      If[power >= 0, {term}, {
        Join[term, <|"Coefficient" -> data["Weight"] term["Coefficient"]|>],
        Join[term, <|
          "Coefficient" -> (1 - data["Weight"]) (-1)^power term["Coefficient"],
          "DenominatorPowers" -> ReplacePart[term["DenominatorPowers"], {
            data["Index"] -> 0,
            data["FlipIndex"] -> term["DenominatorPowers"][[data["FlipIndex"]]] + power}]|>]}]]],
    current], 1];
  <|"Terms" -> Fold[split, padded, weights], "Records" -> extended,
    "Weights" -> (KeyTake[#, {"Weight", "Denominators"}] & /@ weights)|>
];

ibpFamilyRelatedDenominatorDecomposition[
  loopIntegrand_, loopSpec_, loopSymbolSpec_, externalRecords_List,
  uVariables_List, denominatorRecords_List, scalarRules_List
] := Module[
  {formalDenominators, formalScalar, laurent, parsedTerms, failure,
   termDecompositions, finalTerms, sourceU, targetU, residual, groups,
   subfamilies, active, scalarU, familyData,
   branchConditions, uCount, boundary, records},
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
  boundary = ibpFamilyBoundaryValueTerms[parsedTerms, denominatorRecords];
  records = boundary["Records"];
  termDecompositions = ibpFamilyDecomposeLaurentTerm[
      #, records, uVariables
    ] & /@ boundary["Terms"];
  failure = SelectFirst[termDecompositions, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  finalTerms = ibpFamilyCombineLaurentTerms[
    Flatten[(#["Terms"] &) /@ termDecompositions, 1]
  ];
  If[AnyTrue[finalTerms,
      Function[term,
        AnyTrue[Range[Length[records]],
          TrueQ[Lookup[records[[#]], "CutQ", False]] &&
            term["DenominatorPowers"][[#]] >= 0 &]
      ]],
    Return[loopScalarFailure[
      "IBPProjectionCutShellMissingFromTerm"
    ], Module]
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
    ibpFamilyLaurentMonomial[#, uVariables, records] & /@ finalTerms
  ]];
  residual = Cancel[Together[sourceU - targetU]];
  If[! ibpFamilyExactZeroQ[residual],
    Return[loopScalarFailure[
      "IBPProjectionPartialFractionReconstructionFailed",
      <|"Residual" -> residual|>
    ], Module]
  ];
  groups = ibpFamilyGroupIndependentTerms[
    finalTerms, records, uVariables
  ];
  subfamilies = Map[
    Function[group,
      active = group["ActiveDenominatorIndices"];
      scalarU = Cancel@Together[Total[
        ibpFamilyLaurentMonomial[#, uVariables, records] & /@
          group["Terms"]
      ]];
      familyData = ibpFamilyCompleteCoordinates[
        records[[active]],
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
  branchConditions = DeleteDuplicates@Flatten[
    (#["BranchConditions"] &) /@ termDecompositions,
    1
  ];
  If[subfamilies === {} && !ibpFamilyExactZeroQ[formalScalar],
    Return[loopScalarFailure["IBPProjectionNonemptySubfamilyDecompositionRequired"]]];
  <|
    "BranchConditions" -> branchConditions,
    "Subfamilies" -> subfamilies,
    "BoundaryValueWeights" -> boundary["Weights"]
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
   polynomials, uPolynomials, prescriptions, cuts, affine, loopPairs},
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
  cuts = Boole[TrueQ[Lookup[#, "CutQ", False]]] & /@
    Join[denominatorRecords, selected];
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
    "Cut" -> cuts,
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
  (* A cut line with non-positive index carries (k^2)^n delta(k^2) with n >= 1,
     which vanishes identically as a distribution. *)
  pairs = Select[pairs, ! MemberQ[Pick[#[[1, 2]], familyData["Cut"], 1], _?NonPositive] &];
  <|
    "Combination" -> Total[(#[[2]] #[[1]]) & /@ pairs],
    "Targets" -> DeleteDuplicates[pairs[[All, 1]]],
    "CoefficientPairs" -> pairs,
    "CoordinateMap" -> coordinateMap,
    "BranchConditions" -> coordinateMap["BranchConditions"]
  |>
];
