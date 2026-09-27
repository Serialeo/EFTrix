(* Complete affine denominator coordinates and assemble a finite family combination. Scalarization and polynomial algorithms have separate owners. *)

ClearAll[
  ibpFamilyExactZeroQ,
  ibpFamilyBoundaryValueTerms,
  ibpFamilyLaurentMonomial,
  ibpFamilyNormalizeAffineRelation,
  ibpFamilyPartialFractionRelation,
  ibpFamilyCombineLaurentTerms,
  ibpFamilyDenominatorKey,
  ibpFamilyUnitNumerator,
  ibpFamilyRestoreNumerator,
  ibpFamilySplitComponentTerms,
  ibpFamilyParameterizeDependentTerms,
  ibpFamilyDecomposeLaurentTerm,
  ibpFamilyDecomposeLaurentTerms,
  ibpFamilyIndependentDenominatorSetQ,
  ibpFamilyGroupIndependentTerms,
  ibpFamilyMonomialBasis,
  ibpFamilyDecomposeDenominators,
  ibpFamilyCompleteCoordinates,
  ibpFamilyIntegralCombinations
];

ibpFamilyExactZeroQ[expression_] := TrueQ@Quiet@Check[
  Cancel[Together[expression]] === 0,
  False
];

ibpFamilyLaurentMonomial[
  term_Association,
  uVariables_List,
  denominatorRecords_List,
  markerVariables_List : {}
] := Cancel@Together[
  term["Coefficient"] *
    (Times @@ MapThread[Power, {uVariables, term["UPowers"]}]) *
    (Times @@ MapThread[
      Power,
      {Lookup[denominatorRecords, "UPolynomial"], term["DenominatorPowers"]}
    ]) *
    (Times @@ MapThread[
      Power,
      {markerVariables, Lookup[term, "MarkerPowers", ConstantArray[0, Length[markerVariables]]]}
    ])
];

ibpFamilyNormalizeAffineRelation[coefficients_List, constant_] := Module[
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
  uVariables_List,
  protectedPositions_List : {}
] := Module[{dependency=polynomialAffineDependencyData[
    Lookup[denominatorRecords,"UPolynomial"],uVariables]},
  If[FailureQ[dependency],dependency,
    ibpFamilyPartialFractionRelation[denominatorRecords,uVariables,protectedPositions,dependency]]
];
ibpFamilyPartialFractionRelation[
  denominatorRecords_List, uVariables_List, protectedPositions_List, dependency_Association
] := Module[
  {polynomials, basis, constants, combinations, candidate,
   coefficients, constant, normalized, residual},
  polynomials = Lookup[denominatorRecords, "UPolynomial"];
  If[dependency["Rank"] === Length[polynomials],
    Return[Missing["Independent"], Module]
  ];
  basis = dependency["NullSpaceBasis"];
  constants = dependency["RelationConstants"];
  combinations = If[
    protectedPositions === {},
    IdentityMatrix[Length[basis]],
    NullSpace[Transpose[basis[[All, protectedPositions]]]]
  ];
  candidate = SelectFirst[
    combinations,
    ! ibpFamilyExactZeroQ[# . constants] &,
    Missing["NotFound"]
  ];
  If[MissingQ[candidate],
    Return[loopScalarFailure[
      If[protectedPositions === {},
        "IBPProjectionHomogeneousDependentDenominatorRelationUnsupported",
        "IBPProjectionSymbolicPowerPartialFractionUnsupported"
      ],
      <|"Denominators" -> polynomials, "DependencyRank" -> dependency["Rank"],
        "ProtectedPositions" -> protectedPositions,
        "Prescriptions" -> Lookup[denominatorRecords, "Prescription"],
        "Cut" -> Lookup[denominatorRecords, "CutQ", False],
        "SourceBases" -> Lookup[denominatorRecords, "SourceBases", {}],
        "NormalizationFactors" ->
          Lookup[denominatorRecords, "NormalizationFactors", {}]|>
    ], Module]
  ];
  coefficients = Cancel[Together[#]] & /@ (candidate . basis);
  constant = Cancel[Together[candidate . constants]];
  normalized = ibpFamilyNormalizeAffineRelation[
    coefficients,
    constant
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
    {Lookup[#, "UPowers"], Lookup[#, "DenominatorPowers"],
      Lookup[#, "MarkerPowers", {}], Lookup[#, "SymbolicBasePowers", {}]} &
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

(* Denominator decomposition is linear in the numerator monomial and in every
   component marker.  Terms with the same integer and symbolic denominator
   powers therefore share one denominator decomposition. Derive and verify it
   with unit coefficient and unit numerator, then restore the numerator of
   each source term without repeating the recursive partial-fraction tree. *)
ibpFamilyDenominatorKey[term_Association] := {
  Lookup[term, "DenominatorPowers", {}],
  Lookup[term, "SymbolicBasePowers", {}],
  TrueQ[Lookup[term, "FeynmanParameterized", False]]
};

ibpFamilyUnitNumerator[term_Association] := Module[
  {uPowers, markerPowers, unitTerm},
  uPowers = Lookup[term, "UPowers", {}];
  markerPowers = Lookup[term, "MarkerPowers", {}];
  unitTerm = <|
    "Coefficient" -> 1,
    "UPowers" -> ConstantArray[0, Length[uPowers]],
    "DenominatorPowers" -> Lookup[term, "DenominatorPowers", {}],
    "MarkerPowers" -> ConstantArray[0, Length[markerPowers]],
    "SymbolicBasePowers" -> Lookup[term, "SymbolicBasePowers", {}]
  |>;
  If[TrueQ[Lookup[term, "FeynmanParameterized", False]],
    AssociateTo[unitTerm, "FeynmanParameterized" -> True]
  ];
  unitTerm
];

ibpFamilyRestoreNumerator[
  term_Association,
  result_Association
] := Module[{apply},
  apply[denominatorTerm_Association] := Join[
    term,
    KeyDrop[denominatorTerm, {"Coefficient", "UPowers", "MarkerPowers"}],
    <|"Coefficient" -> Cancel@Together[
      term["Coefficient"] denominatorTerm["Coefficient"]
    ]|>
  ];
  Join[result, <|
    "Terms" -> (apply /@ Lookup[result, "Terms", {}]),
    "CutVanishing" -> (apply /@ Lookup[result, "CutVanishing", {}])
  |>]
];

ibpFamilySplitComponentTerms[
  terms_List,
  componentMarkers_List
] := Module[
  {split = {}, rules, reconstruction, powers, position, coefficient},
  Do[
    rules = Quiet@Check[
      CoefficientRules[Expand[term["Coefficient"]], componentMarkers],
      $Failed
    ];
    If[rules === $Failed || ! ListQ[rules],
      Return[loopScalarFailure[
        "IBPProjectionComponentCoefficientDecompositionFailed"
      ], Module]
    ];
    reconstruction = Expand@Total[Map[
      Last[#] Times @@ MapThread[Power, {componentMarkers, First[#]}] &,
      rules
    ]];
    If[! ibpFamilyExactZeroQ[term["Coefficient"] - reconstruction],
      Return[loopScalarFailure[
        "IBPProjectionComponentCoefficientReconstructionFailed",
        <|"Residual" -> HoldForm[
          Expand[term["Coefficient"] - reconstruction]
        ]|>
      ], Module]
    ];
    Do[
      powers = First[rule];
      coefficient = Last[rule];
      If[coefficient === 0, Continue[]];
      If[Count[powers, 1] =!= 1 || Total[powers] =!= 1,
        Return[loopScalarFailure[
          "IBPProjectionComponentMarkerLinearityRequired",
          <|"Powers" -> powers|>
        ], Module]
      ];
      position = First@FirstPosition[powers, 1];
      AppendTo[split, Join[
        term,
        <|"Coefficient" -> coefficient,
          "ComponentMarker" -> componentMarkers[[position]]|>
      ]],
      {rule, rules}
    ],
    {term, terms}
  ];
  split
];

(* If a Laurent term contains a symbolic-power line and an ordinary inverse
   line with the same affine direction, no finite partial fraction can remove
   the ordinary line without changing the symbolic exponent.  Combine that
   pair with the Euler/Feynman identity instead.  This is term-local because
   numerator cancellation determines the actual integer powers.  Parameter
   markers keep distinct outer integrations separate until projection
   components are reconstructed. *)
ibpFamilyParameterizeDependentTerms[
  terms_List,
  denominatorRecords_List,
  uVariables_List
] := Module[
  {records = denominatorRecords, prepared, parameterData = {},
   pairCache = {}, markerCache = {}, prepare, prepareUnit, stateCache=<||>, dependencyCache=<||>, parameterizedQ = False,
   padTerm, states, representatives, transformations, position},
  prepare[current_Association] := Module[{key=ibpFamilyDenominatorKey[current],result},
    If[!KeyExistsQ[stateCache,key],
      result=prepareUnit[ibpFamilyUnitNumerator[current]];
      If[FailureQ[result],Return[result]];
      AssociateTo[stateCache,key->result]];
    ibpFamilyRestoreNumerator[current,stateCache[key]]
  ];
  prepareUnit[current_Association] := Module[
    {active, symbolic, ordinary, candidates, pair, s, j, dependency,
     parameter, recordIndex, cacheEntry, powers, symbolicPowers, qs, qj,
     total, marker, markerEntry, binding, newPowers, newSymbolicPowers,
     newRecord, problemPolynomial, protectedPositions, relation,
     nonzeroPositions, children, child, childPowers, failure},
    powers = current["DenominatorPowers"];
    symbolicPowers = Lookup[
      current, "SymbolicBasePowers", ConstantArray[0, Length[powers]]
    ];
    active = Select[Range[Length[powers]],
      powers[[#]] < 0 || ! ibpFamilyExactZeroQ[symbolicPowers[[#]]] &];
    If[active === {},
      Return[<|"Terms" -> {current}, "CutVanishing" -> {},
        "BranchConditions" -> {}|>, Module]
    ];
    symbolic = Select[active, !ibpFamilyExactZeroQ[symbolicPowers[[#]]]&];
    (* Ordinary partial fractions belong to the subsequent exact decomposition. *)
    If[symbolic==={},Return[<|"Terms"->{current},"CutVanishing"->{},"BranchConditions"->{}|>]];
    If[!KeyExistsQ[dependencyCache,active],AssociateTo[dependencyCache,
      active->polynomialAffineDependencyData[Lookup[records[[active]],"UPolynomial"],uVariables]]];
    dependency=dependencyCache[active];
    If[FailureQ[dependency], Return[dependency, Module]];
    If[dependency["Rank"] === Length[active],
      Return[<|"Terms" -> {current}, "CutVanishing" -> {},
        "BranchConditions" -> {}|>, Module]
    ];
    symbolic = Select[active,
      ! ibpFamilyExactZeroQ[symbolicPowers[[#]]] &];
    protectedPositions = Flatten[FirstPosition[active, #] & /@ symbolic];
    relation = ibpFamilyPartialFractionRelation[
      records[[active]], uVariables, protectedPositions, dependency
    ];
    If[! FailureQ[relation],
      nonzeroPositions = Select[Range[Length[active]],
        ! ibpFamilyExactZeroQ[relation["Coefficients"][[#]]] &];
      children = Map[
        Function[position,
          childPowers = powers;
          childPowers[[active[[position]]]] += 1;
          child = Join[current, <|
            "Coefficient" -> Cancel@Together[
              current["Coefficient"] relation["Coefficients"][[position]]
            ],
            "DenominatorPowers" -> childPowers
          |>];
          If[TrueQ[Lookup[records[[active[[position]]]], "CutQ", False]] &&
              childPowers[[active[[position]]]] >= 0,
            <|"Terms" -> {}, "CutVanishing" -> {child},
              "BranchConditions" -> {}|>,
            prepare[child]
          ]
        ],
        nonzeroPositions
      ];
      failure = SelectFirst[children, FailureQ, Missing["NotFound"]];
      If[FailureQ[failure], Return[failure, Module]];
      Return[<|
        "Terms" -> ibpFamilyCombineLaurentTerms[
          Flatten[Lookup[children, "Terms"], 1]
        ],
        "CutVanishing" -> Flatten[Lookup[children, "CutVanishing", {}], 1],
        "BranchConditions" -> DeleteDuplicates@Flatten[
          Join[{relation["BranchConditions"]},
            Lookup[children, "BranchConditions"]],
          1
        ]
      |>, Module]
    ];
    If[relation[[1]] =!=
        "IBPProjectionSymbolicPowerPartialFractionUnsupported",
      Return[relation, Module]
    ];
    ordinary = Select[active,
      ibpFamilyExactZeroQ[symbolicPowers[[#]]] &&
        IntegerQ[powers[[#]]] && powers[[#]] < 0 &&
        ! TrueQ[Lookup[records[[#]], "CutQ", False]] &];
    candidates = Select[
      Flatten[Outer[List, symbolic, ordinary], 1],
      Function[candidate,
        With[{left = candidate[[1]], right = candidate[[2]], pairDependency =
            polynomialAffineDependencyData[
              Lookup[records[[candidate]], "UPolynomial"], uVariables]},
          ! TrueQ[Lookup[records[[left]], "CutQ", False]] &&
            SameQ[records[[left, "Prescription"]],
              records[[right, "Prescription"]]] &&
            (MatchQ[records[[left, "Prescription"]], -1 | 1] ||
              (records[[left, "Prescription"]] === 0 &&
                MemberQ[{-1, 1}, Lookup[
                  records[[left]], "CutSupportOrientation", 0
                ]] &&
                SameQ[
                  Lookup[records[[left]], "CutSupportOrientation", 0],
                  Lookup[records[[right]], "CutSupportOrientation", 0]
                ])) &&
            ! FailureQ[pairDependency] && pairDependency["Rank"] < 2
        ]
      ]
    ];
    If[candidates === {}, Return[relation, Module]];
    pair = First[candidates];
    {s, j} = pair;
    qs = Expand[symbolicPowers[[s]] - powers[[s]]];
    qj = -powers[[j]];
    total = Expand[qs + qj];
    If[IntegerQ[total] && total <= 0,
      Return[loopScalarFailure[
        "IBPProjectionFeynmanParameterConvergenceDomainEmpty",
        <|"Powers" -> {qs, qj}, "TotalPower" -> total|>
      ], Module]
    ];
    cacheEntry = SelectFirst[
      pairCache, SameQ[#1["Pair"], pair] &, Missing["NotFound"]
    ];
    If[MissingQ[cacheEntry],
      parameter = Unique["EFTrix`Private`ibpy$", {Temporary}];
      problemPolynomial = Expand[
        parameter records[[s, "ProblemPolynomial"]] +
          (1 - parameter) records[[j, "ProblemPolynomial"]]
      ];
      newRecord = <|
        "SourceBase" -> Missing["FeynmanParameterized"],
        "SourceBases" -> {},
        "NormalizationFactor" -> 1,
        "NormalizationFactors" -> {},
        "UPolynomial" -> Expand[
          parameter records[[s, "UPolynomial"]] +
            (1 - parameter) records[[j, "UPolynomial"]]
        ],
        "ProblemPolynomial" -> problemPolynomial,
        "CutQ" -> False,
        "Prescription" -> records[[s, "Prescription"]],
        "CutSupportOrientation" -> If[
          records[[s, "Prescription"]] === 0,
          records[[s, "CutSupportOrientation"]],
          0
        ],
        "SymbolicSources" -> {},
        "BranchConditions" -> DeleteDuplicates@Flatten[{
          Lookup[records[[s]], "BranchConditions", {}],
          Lookup[records[[j]], "BranchConditions", {}]
        }, 1]
      |>;
      AppendTo[records, newRecord];
      recordIndex = Length[records];
      cacheEntry = <|"Pair" -> pair, "Parameter" -> parameter,
        "RecordIndex" -> recordIndex|>;
      AppendTo[pairCache, cacheEntry],
      parameter = cacheEntry["Parameter"];
      recordIndex = cacheEntry["RecordIndex"]
    ];
    markerEntry = SelectFirst[
      markerCache,
      SameQ[#1["Parameter"], parameter] &&
        SameQ[#1["FirstPower"], qs] &&
        SameQ[#1["SecondPower"], qj] &,
      Missing["NotFound"]
    ];
    If[MissingQ[markerEntry],
      marker = Unique["EFTrix`Private`ibpParameterMarker$", {Temporary}];
      binding = <|
        "Variables" -> {parameter}, "Domains" -> {{0, 1}},
        "Properties" -> <|
          "VariableDimensions" -> {0}, "Measure" -> "Lebesgue",
          "ConvergenceConditions" -> {Re[qs] > 0, Re[qj] > 0},
          "AnalyticContinuation" ->
            "MeromorphicContinuationFromConvergenceDomain"
        |>
      |>;
      markerEntry = <|
        "Marker" -> marker, "Parameter" -> parameter,
        "FirstPower" -> qs, "SecondPower" -> qj,
        "ParameterIntegral" -> binding,
        "ParameterDimensions" -> <|parameter -> 0|>,
        "Assumptions" -> {0 < parameter < 1}
      |>;
      AppendTo[markerCache, markerEntry];
      AppendTo[parameterData, markerEntry],
      marker = markerEntry["Marker"]
    ];
    newPowers = PadRight[powers, Length[records]];
    newSymbolicPowers = PadRight[symbolicPowers, Length[records]];
    newPowers[[s]] = 0;
    newPowers[[j]] = 0;
    newPowers[[recordIndex]] += powers[[s]] + powers[[j]];
    newSymbolicPowers[[s]] = 0;
    newSymbolicPowers[[recordIndex]] += symbolicPowers[[s]];
    parameterizedQ = True;
    prepare[Join[current, <|
      "Coefficient" -> Cancel@Together[
        current["Coefficient"] marker Gamma[total]/(Gamma[qs] Gamma[qj]) *
          parameter^(qs - 1) (1 - parameter)^(qj - 1)
      ],
      "DenominatorPowers" -> newPowers,
      "SymbolicBasePowers" -> newSymbolicPowers,
      "FeynmanParameterized" -> True
    |>]]
  ];
  states = DeleteDuplicates[ibpFamilyDenominatorKey /@ terms];
  representatives = Map[
    Function[state,
      SelectFirst[terms, SameQ[ibpFamilyDenominatorKey[#], state] &]
    ],
    states
  ];
  transformations = prepare[
      ibpFamilyUnitNumerator[#]
    ] & /@ representatives;
  If[AnyTrue[transformations, FailureQ],
    Return[SelectFirst[transformations, FailureQ], Module]
  ];
  prepared = Map[
    Function[term,
      position = First@FirstPosition[
        states, ibpFamilyDenominatorKey[term]
      ];
      ibpFamilyRestoreNumerator[
        term, transformations[[position]]
      ]
    ],
    terms
  ];
  padTerm[term_Association] := Join[term, <|
    "DenominatorPowers" -> PadRight[term["DenominatorPowers"], Length[records]],
    "SymbolicBasePowers" -> PadRight[
      term["SymbolicBasePowers"], Length[records]
    ]
  |>];
  <|
    "Terms" -> (padTerm /@ Flatten[Lookup[prepared, "Terms"], 1]),
    "CutVanishing" -> (padTerm /@
      Flatten[Lookup[prepared, "CutVanishing", {}], 1]),
    "BranchConditions" -> DeleteDuplicates@Flatten[
      Lookup[prepared, "BranchConditions"], 1
    ],
    "Records" -> records,
    "Parameters" -> parameterData,
    "ParameterizedQ" -> parameterizedQ
  |>
];

ibpFamilyDecomposeLaurentTerm[
  term_Association,
  denominatorRecords_List,
  uVariables_List,
  markerVariables_List : {}
] := Module[{decompose, decomposeUnit, stateCache=<||>, dependencyCache=<||>,
    result, sourceExpression, targetExpression, residual},
  decompose[current_Association] := Module[{key=ibpFamilyDenominatorKey[current],value},
    If[!KeyExistsQ[stateCache,key],
      value=decomposeUnit[ibpFamilyUnitNumerator[current]];
      If[FailureQ[value],Return[value]];
      AssociateTo[stateCache,key->value]];
    ibpFamilyRestoreNumerator[current,stateCache[key]]
  ];
  decomposeUnit[current_Association] := Module[
    {powers, active, dependency, relation, nonzeroPositions, children,
     childPowers, child, protectedPositions},
    powers = current["DenominatorPowers"];
    active = Select[
      Range[Length[powers]],
      powers[[#]] < 0 ||
        ! ibpFamilyExactZeroQ[Lookup[current, "SymbolicBasePowers", ConstantArray[0, Length[powers]]][[#]]] &
    ];
    If[active === {},
      Return[<|"Terms" -> {Join[current, <|"ActiveDenominatorIndices" -> {}|>]},
        "BranchConditions" -> {}|>, Module]
    ];
    If[!KeyExistsQ[dependencyCache,active],AssociateTo[dependencyCache,
      active->polynomialAffineDependencyData[
        Lookup[denominatorRecords[[active]],"UPolynomial"],uVariables]]];
    dependency=dependencyCache[active];
    If[FailureQ[dependency], Return[dependency, Module]];
    If[dependency["Rank"] === Length[active],
      Return[<|
        "Terms" -> {Join[current, <|"ActiveDenominatorIndices" -> active|>]},
        "BranchConditions" -> {}
      |>, Module]
    ];
    protectedPositions = Select[
      Range[Length[active]],
      ! ibpFamilyExactZeroQ[
        Lookup[current, "SymbolicBasePowers", ConstantArray[0, Length[powers]]][[
          active[[#]]
        ]]
      ] &
    ];
    relation = ibpFamilyPartialFractionRelation[
      denominatorRecords[[active]], uVariables, protectedPositions, dependency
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
        (* A cut line raised to a non-negative power multiplies its delta by
           a power of its own argument: x delta(x) = 0, so the term vanishes. *)
        If[TrueQ[Lookup[denominatorRecords[[active[[position]]]], "CutQ", False]] &&
            childPowers[[active[[position]]]] >= 0,
          <|"Terms" -> {}, "CutVanishing" -> {child}, "BranchConditions" -> {}|>,
          decompose[child]]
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
      "CutVanishing" -> Flatten[Lookup[children, "CutVanishing", {}], 1],
      "BranchConditions" -> DeleteDuplicates@Flatten[
        Join[{relation["BranchConditions"]}, Lookup[children, "BranchConditions"]],
        1
      ]
    |>
  ];
  result = decompose[term];
  If[FailureQ[result], Return[result, Module]];
  sourceExpression = ibpFamilyLaurentMonomial[
    term, uVariables, denominatorRecords, markerVariables
  ];
  targetExpression = Cancel@Together[Total[
    ibpFamilyLaurentMonomial[#, uVariables, denominatorRecords, markerVariables] & /@
      Join[result["Terms"], Lookup[result, "CutVanishing", {}]]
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

ibpFamilyDecomposeLaurentTerms[
  terms_List,
  denominatorRecords_List,
  uVariables_List,
  markerVariables_List : {}
] := Module[
  {states, representatives, transformations, failure, position},
  states = DeleteDuplicates[ibpFamilyDenominatorKey /@ terms];
  representatives = Map[
    Function[state,
      SelectFirst[terms, SameQ[ibpFamilyDenominatorKey[#], state] &]
    ],
    states
  ];
  transformations = ibpFamilyDecomposeLaurentTerm[
      ibpFamilyUnitNumerator[#], denominatorRecords, uVariables,
      markerVariables
    ] & /@ representatives;
  failure = SelectFirst[transformations, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  Map[
    Function[term,
      position = First@FirstPosition[
        states, ibpFamilyDenominatorKey[term]
      ];
      ibpFamilyRestoreNumerator[
        term, transformations[[position]]
      ]
    ],
    terms
  ]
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
        SameQ[
          groups[[index, "SymbolicBasePowers"]],
          Lookup[term, "SymbolicBasePowers", {}]
        ] &&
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
        "SymbolicBasePowers" -> Lookup[term, "SymbolicBasePowers", {}],
        "Terms" -> {term}
      |>],
      merged = Union[groups[[position, "ActiveDenominatorIndices"]], active];
      groups[[position]] = <|
        "ActiveDenominatorIndices" -> merged,
        "SymbolicBasePowers" -> groups[[position, "SymbolicBasePowers"]],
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
      "SourceBases" -> {}, "Prescription" -> target,
      "CutSupportOrientation" -> -Lookup[
        extended[[i]], "CutSupportOrientation", 0
      ]|>];
    extended[[i, "Prescription"]] = target;
    index = FirstPosition[extended,
      record_ /; record["UPolynomial"] === flipped["UPolynomial"] &&
        record["Prescription"] === target, Missing["NotFound"], {1}, Heads -> False];
    If[MissingQ[index], AppendTo[extended, flipped]; index = Length[extended],
      index = First[index]];
    weight = Unique["EFTrix`Private`ibpBoundaryWeight$", {Temporary}];
    AppendTo[weights, <|"Weight" -> weight,
      "Denominators" -> Lookup[records[[i]], "SourceBases", {}],
      "Index" -> i, "FlipIndex" -> index|>],
    {i, undeclared}];
  padded = Map[Join[#, <|
    "DenominatorPowers" -> PadRight[#["DenominatorPowers"], Length[extended]],
    "SymbolicBasePowers" -> PadRight[
      Lookup[#, "SymbolicBasePowers", {}], Length[extended]
    ]
  |>] &, terms];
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

(* Separate coefficients from coordinate monomials before changing basis.
   Each row contains {basis index, coefficient} pairs for one source marker. *)
ibpFamilyMonomialBasis[
  terms_List, uVariables_List, denominatorRecords_List
] := Module[{powers, basisIndex, basis, componentGroups, coefficientRows},
  powers = DeleteDuplicates[
    Lookup[#, {"UPowers", "DenominatorPowers"}] & /@ terms
  ];
  basisIndex = AssociationThread[powers, Range[Length[powers]]];
  basis = Apply[
    Function[{numeratorPowers, denominatorPowers},
      (Times @@ MapThread[Power, {uVariables, numeratorPowers}]) *
        (Times @@ MapThread[Power,
          {Lookup[denominatorRecords, "UPolynomial"], denominatorPowers}])
    ],
    powers,
    {1}
  ];
  componentGroups = GatherBy[terms, #["ComponentMarker"] &];
  coefficientRows = Map[
    Function[group,
      <|
        "Marker" -> First[group]["ComponentMarker"],
        "Terms" -> Map[
          Function[term,
            {basisIndex[Lookup[term, {"UPowers", "DenominatorPowers"}]],
              term["Coefficient"]}
          ],
          group
        ]
      |>
    ],
    componentGroups
  ];
  <|"ScalarUBasis" -> basis, "ComponentCoefficients" -> coefficientRows|>
];

ibpFamilyDecomposeDenominators[
  loopIntegrand_, loopSpec_, loopSymbolSpec_, externalRecords_List,
  uVariables_List, denominatorRecords_List, scalarRules_List,
  componentMarkers_List
] := Module[
  {formalDenominators, formalScalar, formalScalars, integrands, laurents,
   parsedTerms, failure,
   termDecompositions, finalTerms, sourceU, targetU, residual, groups,
   subfamilies,
   branchConditions, uCount, boundary, records, symbolicMarkers,
   markerVariables, denominatorCount, symbolicVector,
   parameterization},
  uCount = Length[uVariables];
  denominatorCount = Length[denominatorRecords];
  formalDenominators = Array[
    Unique["EFTrix`Private`ibpDependentDenominator$", {Temporary}] &,
    denominatorCount
  ];
  symbolicMarkers = Flatten@MapIndexed[
    Function[{record, index},
      Join[#, <|
        "RecordIndex" -> First[index]
      |>] & /@ Lookup[record, "SymbolicSources", {}]
    ],
    denominatorRecords
  ];
  markerVariables = Array[
    Unique["EFTrix`Private`ibpSymbolicPower$", {Temporary}] &,
    Length[symbolicMarkers]
  ];
  symbolicMarkers = MapThread[
    Join[#1, <|"Marker" -> #2|>] &,
    {symbolicMarkers, markerVariables}
  ];
  integrands = If[ListQ[loopIntegrand], loopIntegrand, {loopIntegrand}];
  formalScalars = Map[
    loopScalarToCoordinates[
      #, loopSpec, externalRecords, uVariables,
      denominatorRecords, formalDenominators, symbolicMarkers
    ] &,
    integrands
  ];
  failure = SelectFirst[formalScalars, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  formalScalars = Map[
    loopScalarCancelUnprescribedFactors[
      #, uVariables, denominatorRecords, formalDenominators
    ] &,
    formalScalars
  ];
  failure = SelectFirst[formalScalars, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  laurents = Map[
    polynomialLaurentDecomposition[
      #, Join[uVariables, formalDenominators, markerVariables]
    ] &,
    formalScalars
  ];
  failure = SelectFirst[laurents, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  formalScalar = Total[formalScalars];
  parsedTerms = Map[
    Function[item,
      With[
        {uPowers = Take[item[[1]], uCount],
         denominatorPowers = Take[
           item[[1]], {uCount + 1, uCount + denominatorCount}
         ],
         markerPowers = Drop[item[[1]], uCount + denominatorCount]},
        symbolicVector = Table[
          Total@MapThread[
            If[#1["RecordIndex"] === recordIndex,
              #1["BasePower"] #2,
              0
            ] &,
            {symbolicMarkers, markerPowers}
          ],
          {recordIndex, denominatorCount}
        ];
        If[
          AnyTrue[uPowers, # < 0 &],
          loopScalarFailure[
            "IBPProjectionUntrackedScalarProductDenominator",
            <|"Powers" -> uPowers|>
          ],
          <|
            "Coefficient" -> item[[2]],
            "UPowers" -> uPowers,
            "DenominatorPowers" -> denominatorPowers,
            "MarkerPowers" -> markerPowers,
            "SymbolicBasePowers" -> symbolicVector
          |>
        ]
      ]
    ],
    Flatten[Lookup[laurents, "Terms"], 1]
  ];
  failure = SelectFirst[parsedTerms, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  boundary = ibpFamilyBoundaryValueTerms[parsedTerms, denominatorRecords];
  records = boundary["Records"];
  parameterization = ibpFamilyParameterizeDependentTerms[
    boundary["Terms"], records, uVariables
  ];
  If[FailureQ[parameterization], Return[parameterization, Module]];
  records = parameterization["Records"];
  termDecompositions = ibpFamilyDecomposeLaurentTerms[
    parameterization["Terms"], records, uVariables, markerVariables
  ];
  If[FailureQ[termDecompositions], Return[termDecompositions, Module]];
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
          current["DenominatorPowers"][[#]] < 0 ||
            ! ibpFamilyExactZeroQ[current["SymbolicBasePowers"][[#]]] &
        ]
      |>]
    ],
    finalTerms
  ];
  If[! TrueQ[parameterization["ParameterizedQ"]],
    sourceU = Cancel@Together[
      formalScalar /. Thread[
        formalDenominators -> Lookup[denominatorRecords, "UPolynomial"]
      ]
    ];
    (* Terms whose cut line was cancelled vanish on the cut (x delta(x) = 0);
       they close the algebraic reconstruction but are not family integrals. *)
    targetU = Cancel@Together[Total[
      ibpFamilyLaurentMonomial[#, uVariables, records, markerVariables] & /@
        Join[finalTerms,
          parameterization["CutVanishing"],
          Flatten[Lookup[termDecompositions, "CutVanishing", {}], 1]]
    ]];
    residual = Cancel[Together[sourceU - targetU]];
    If[! ibpFamilyExactZeroQ[residual],
      Return[loopScalarFailure[
        "IBPProjectionPartialFractionReconstructionFailed",
        <|"Residual" -> residual|>
      ], Module]
    ]
  ];
  groups = ibpFamilyGroupIndependentTerms[
    finalTerms, records, uVariables
  ];
  subfamilies = Map[
    Function[group,
      Module[{active, componentTerms, basis, familyData, symbolicPowers, symbolicIBP},
        active = group["ActiveDenominatorIndices"];
        componentTerms = ibpFamilySplitComponentTerms[
          group["Terms"], componentMarkers
        ];
        If[FailureQ[componentTerms], Return[componentTerms, Module]];
        basis = ibpFamilyMonomialBasis[componentTerms, uVariables, records];
        familyData = ibpFamilyCompleteCoordinates[
          records[[active]], loopSymbolSpec, externalRecords, uVariables, scalarRules
        ];
        If[FailureQ[familyData], Return[familyData, Module]];
        symbolicPowers = group["SymbolicBasePowers"][[active]];
        symbolicIBP = Association@MapIndexed[
          If[ibpFamilyExactZeroQ[#1], Nothing, First[#2] -> #1] &,
          symbolicPowers
        ];
        Join[<|
          "ActiveDenominatorIndices" -> active,
          "FamilyData" -> Join[familyData, <|"SymbolicIBP" -> symbolicIBP|>]
        |>, basis]
      ]
    ],
    groups
  ];
  failure = SelectFirst[subfamilies, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  branchConditions = DeleteDuplicates@Flatten[
    Join[
      {parameterization["BranchConditions"]},
      (#["BranchConditions"] &) /@ termDecompositions
    ],
    1
  ];
  If[subfamilies === {} && !ibpFamilyExactZeroQ[formalScalar],
    Return[loopScalarFailure["IBPProjectionNonemptySubfamilyDecompositionRequired"]]];
  <|
    "BranchConditions" -> branchConditions,
    "Subfamilies" -> subfamilies,
    "BoundaryValueWeights" -> boundary["Weights"],
    "ParameterIntegrals" -> parameterization["Parameters"]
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

(* Negative denominator powers are coordinates of this completed family;
   numerator powers are nonnegative. Each basis element is therefore Laurent
   on its own. Its exact coordinate conversion and reconstruction apply to
   every scalar-weighted source row by linearity. *)
ibpFamilyIntegralCombinations[
  componentData_List, scalarUBasis_List, uVariables_List,
  familyData_Association, family_String
] := Module[
  {zVariables, coordinateMap, decompositions, basisTerms, combineRow,
   normalizeCoefficient, integralCombination, rows, rowIndex, integralRows,
   coefficients, normalizedCoefficients, combinations, components, failure},
  zVariables = Array[
    Unique["EFTrix`Private`ibpz$", {Temporary}] &,
    Length[familyData["UPolynomials"]]
  ];
  coordinateMap = polynomialAffineCoordinateMap[
    familyData["UPolynomials"], uVariables, zVariables
  ];
  If[FailureQ[coordinateMap], Return[coordinateMap, Module]];
  decompositions = polynomialLaurentDecomposition[
      # /. coordinateMap["InverseRules"], zVariables
    ] & /@ scalarUBasis;
  failure = SelectFirst[decompositions, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  basisTerms = Lookup[decompositions, "Terms"];
  combineRow[row_List] := Module[{terms, groups},
    terms = Flatten[Apply[
      Function[{basisIndex, coefficient},
        Function[{powers, basisCoefficient},
          {powers, coefficient basisCoefficient}
        ] @@@ basisTerms[[basisIndex]]
      ],
      row,
      {1}
    ], 1];
    groups = GatherBy[terms, First];
    Map[
      Function[group,
        {First[group][[1]], Total[group[[All, 2]]]}
      ],
      groups
    ]
  ];
  normalizeCoefficient[coefficient_] := Module[{normalized},
    normalized = Cancel@Together[coefficient];
    If[ibpFamilyExactZeroQ[normalized], 0, normalized]
  ];
  integralCombination[row_List] := Module[{pairs},
    pairs = Function[{powers, coefficient},
      {IBPIntegralIR[family, -powers], normalizedCoefficients[coefficient]}
    ] @@@ row;
    pairs = Select[pairs, Last[#] =!= 0 &];
    (* A cut line with non-positive index carries (k^2)^n delta(k^2) with
       n >= 1, which vanishes identically as a distribution. *)
    pairs = Select[
      pairs,
      ! MemberQ[
        Pick[#[[1, 2]], familyData["Cut"], 1], _?NonPositive
      ] &
    ];
    <|
      "Combination" -> Total[Times @@@ pairs],
      "Targets" -> DeleteDuplicates[First /@ pairs]
    |>
  ];
  (* Identical coefficient rows have the same image under this linear map,
     even when their external factors and source markers differ. This table
     belongs to the current coordinate map only. Restore every marker in the
     original component order; no source rows are combined or discarded. *)
  rows = DeleteDuplicates[Lookup[componentData, "Terms"]];
  rowIndex = AssociationThread[rows, Range[Length[rows]]];
  integralRows = combineRow /@ rows;
  (* Different rows can also contain identical coefficient sums. Normalize
     and check each distinct sum once within this coordinate conversion. *)
  coefficients = DeleteDuplicates[Last /@ Flatten[integralRows, 1]];
  normalizedCoefficients = AssociationThread[
    coefficients, normalizeCoefficient /@ coefficients
  ];
  combinations = integralCombination /@ integralRows;
  failure = SelectFirst[combinations, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  components = Map[
    Function[component,
      Join[KeyTake[component, {"Marker"}],
        combinations[[rowIndex[component["Terms"]]]]]
    ],
    componentData
  ];
  <|
    "Components" -> components,
    "BranchConditions" -> coordinateMap["BranchConditions"]
  |>
];
