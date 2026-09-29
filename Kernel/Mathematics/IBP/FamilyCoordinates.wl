(* Complete affine denominator coordinates and assemble a finite family combination. Scalarization and polynomial algorithms have separate owners. *)

ClearAll[
  ibpFamilyExactZeroQ,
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

(* A combination polynomial in its family integrals vanishes exactly when every
   integral-monomial coefficient vanishes; testing them separately avoids a
   common denominator across unrelated integrals. Other expressions are
   brought to canonical rational form as a whole. *)
ibpFamilyExactZeroQ[expression_] := TrueQ@Quiet@Check[
  Module[{integrals = DeleteDuplicates@Cases[expression, _IBPIntegralIR, {0, Infinity}]},
    If[integrals =!= {} && PolynomialQ[expression, integrals],
      AllTrue[Last /@ CoefficientRules[expression, integrals], identicallyZeroQ],
      identicallyZeroQ[expression]]],
  False
];

ibpFamilyNormalizeAffineRelation[coefficients_List, constant_] := Module[
  {togetherConstant, normalized, denominators, constantNumerator,
   conditionExpressions, branchConditions},
  togetherConstant = Together[constant];
  normalized = Cancel[Together[#/togetherConstant]] & /@ coefficients;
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
   relations has no such identity. *)
ibpFamilyPartialFractionRelation[
  protectedPositions_List, dependency_Association
] := Module[
  {basis, constants, combinations, candidate,
   coefficients, constant, normalized},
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
  If[MissingQ[candidate], Return[None, Module]];
  coefficients = Cancel[Together[#]] & /@ (candidate . basis);
  constant = Cancel[Together[candidate . constants]];
  normalized = ibpFamilyNormalizeAffineRelation[
    coefficients,
    constant
  ];
  normalized
];

ibpFamilyCombineLaurentTerms[terms_List] := Module[{groups, combined},
  groups = GatherBy[
    terms,
    {Lookup[#, "UPowers"], Lookup[#, "DenominatorPowers"],
      #["MarkerPowers"], #["SymbolicBasePowers"]} &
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
   powers therefore share one denominator decomposition. Derive it
   with unit coefficient and unit numerator, then restore the numerator of
   each source term without repeating the recursive partial-fraction tree. *)
ibpFamilyDenominatorKey[term_Association] := {
  term["DenominatorPowers"],
  term["SymbolicBasePowers"]
};

ibpFamilyUnitNumerator[term_Association] := Module[
  {uPowers, markerPowers, unitTerm},
  uPowers = term["UPowers"];
  markerPowers = term["MarkerPowers"];
  unitTerm = <|
    "Coefficient" -> 1,
    "UPowers" -> ConstantArray[0, Length[uPowers]],
    "DenominatorPowers" -> term["DenominatorPowers"],
    "MarkerPowers" -> ConstantArray[0, Length[markerPowers]],
    "SymbolicBasePowers" -> term["SymbolicBasePowers"]
  |>;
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
    "Terms" -> (apply /@ result["Terms"])
  |>]
];

ibpFamilySplitComponentTerms[
  terms_List,
  componentMarkers_List
] := Module[
  {split = {}, rules, powers, position, coefficient},
  Do[
    rules = CoefficientRules[Expand[term["Coefficient"]], componentMarkers];
    Do[
      powers = First[rule];
      coefficient = Last[rule];
      If[coefficient === 0, Continue[]];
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
   pairCache = {}, markerCache = {}, prepare, prepareUnit, stateCache=<||>, dependencyCache=<||>,
   padTerm, states, representatives, transformations, position},
  prepare[current_Association] := Module[{key=ibpFamilyDenominatorKey[current],result},
    If[!KeyExistsQ[stateCache,key],
      result=prepareUnit[ibpFamilyUnitNumerator[current]];
      If[result === None || FailureQ[result],Return[result]];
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
    symbolicPowers = current["SymbolicBasePowers"];
    active = Select[Range[Length[powers]],
      powers[[#]] < 0 || ! ibpFamilyExactZeroQ[symbolicPowers[[#]]] &];
    If[active === {},
      Return[<|"Terms" -> {current}, "BranchConditions" -> {}|>, Module]
    ];
    symbolic = Select[active, !ibpFamilyExactZeroQ[symbolicPowers[[#]]]&];
    (* Ordinary partial fractions belong to the subsequent exact decomposition. *)
    If[symbolic==={},Return[<|"Terms"->{current},"BranchConditions"->{}|>]];
    If[!KeyExistsQ[dependencyCache,active],AssociateTo[dependencyCache,
      active->polynomialAffineDependencyData[Lookup[records[[active]],"UPolynomial"],uVariables]]];
    dependency=dependencyCache[active];
    If[FailureQ[dependency], Return[dependency, Module]];
    If[dependency["Rank"] === Length[active],
      Return[<|"Terms" -> {current}, "BranchConditions" -> {}|>, Module]
    ];
    protectedPositions = Flatten[FirstPosition[active, #] & /@ symbolic];
    relation = ibpFamilyPartialFractionRelation[
      protectedPositions, dependency
    ];
    If[relation =!= None,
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
            <|"Terms" -> {}, "BranchConditions" -> {}|>,
            prepare[child]
          ]
        ],
        nonzeroPositions
      ];
      If[MemberQ[children, None], Return[None, Module]];
      failure = SelectFirst[children, FailureQ, Missing["NotFound"]];
      If[FailureQ[failure], Return[failure, Module]];
      Return[<|
        "Terms" -> ibpFamilyCombineLaurentTerms[
          Flatten[Lookup[children, "Terms"], 1]
        ],
        "BranchConditions" -> DeleteDuplicates@Flatten[
          Join[{relation["BranchConditions"]},
            Lookup[children, "BranchConditions"]],
          1
        ]
      |>, Module]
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
    If[candidates === {}, Return[None, Module]];
    pair = First[candidates];
    {s, j} = pair;
    qs = Expand[symbolicPowers[[s]] - powers[[s]]];
    qj = -powers[[j]];
    total = Expand[qs + qj];
    If[IntegerQ[total] && total <= 0, Return[None, Module]];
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
    prepare[Join[current, <|
      "Coefficient" -> Cancel@Together[
        current["Coefficient"] marker Gamma[total]/(Gamma[qs] Gamma[qj]) *
          parameter^(qs - 1) (1 - parameter)^(qj - 1)
      ],
      "DenominatorPowers" -> newPowers,
      "SymbolicBasePowers" -> newSymbolicPowers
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
  If[MemberQ[transformations, None], Return[None, Module]];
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
    "BranchConditions" -> DeleteDuplicates@Flatten[
      Lookup[prepared, "BranchConditions"], 1
    ],
    "Records" -> records,
    "Parameters" -> parameterData
  |>
];

ibpFamilyDecomposeLaurentTerm[
  term_Association,
  denominatorRecords_List,
  uVariables_List
] := Module[{decompose, decomposeUnit, stateCache=<||>, dependencyCache=<||>},
  decompose[current_Association] := Module[{key=ibpFamilyDenominatorKey[current],value},
    If[!KeyExistsQ[stateCache,key],
      value=decomposeUnit[ibpFamilyUnitNumerator[current]];
      If[value === None || FailureQ[value],Return[value]];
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
        ! ibpFamilyExactZeroQ[current["SymbolicBasePowers"][[#]]] &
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
        current["SymbolicBasePowers"][[
          active[[#]]
        ]]
      ] &
    ];
    relation = ibpFamilyPartialFractionRelation[
      protectedPositions, dependency
    ];
    If[relation === None, Return[None, Module]];
    nonzeroPositions = Select[
      Range[Length[active]],
      ! ibpFamilyExactZeroQ[relation["Coefficients"][[#]]] &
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
          <|"Terms" -> {}, "BranchConditions" -> {}|>,
          decompose[child]]
      ],
      nonzeroPositions
    ];
    If[MemberQ[children, None], Return[None, Module]];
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
  decompose[term]
];

ibpFamilyDecomposeLaurentTerms[
  terms_List,
  denominatorRecords_List,
  uVariables_List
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
      ibpFamilyUnitNumerator[#], denominatorRecords, uVariables
    ] & /@ representatives;
  If[MemberQ[transformations, None], Return[None, Module]];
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
    {(-Length[#["ActiveDenominatorIndices"]]) &,
      ToString[#["ActiveDenominatorIndices"], InputForm] &}
  ];
  Do[
    active = term["ActiveDenominatorIndices"];
    position = SelectFirst[
      Range[Length[groups]],
      Function[index,
        SameQ[
          groups[[index, "SymbolicBasePowers"]],
          term["SymbolicBasePowers"]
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
        "SymbolicBasePowers" -> term["SymbolicBasePowers"],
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
  {formalDenominators, formalScalars, integrands, laurents,
   parsedTerms, failure,
   termDecompositions, finalTerms, groups,
   subfamilies,
   branchConditions, uCount, records, symbolicMarkers,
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
          loopScalarInapplicable[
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
  parameterization = ibpFamilyParameterizeDependentTerms[
    parsedTerms, denominatorRecords, uVariables
  ];
  If[parameterization === None || FailureQ[parameterization], Return[parameterization, Module]];
  records = parameterization["Records"];
  termDecompositions = ibpFamilyDecomposeLaurentTerms[
    parameterization["Terms"], records, uVariables
  ];
  If[termDecompositions === None || FailureQ[termDecompositions], Return[termDecompositions, Module]];
  finalTerms = ibpFamilyCombineLaurentTerms[
    Flatten[(#["Terms"] &) /@ termDecompositions, 1]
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
        basis = ibpFamilyMonomialBasis[componentTerms, uVariables, records];
        familyData = ibpFamilyCompleteCoordinates[
          records[[active]], loopSymbolSpec, externalRecords, uVariables, scalarRules
        ];
        If[familyData === None || FailureQ[familyData], Return[familyData, Module]];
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
  If[MemberQ[subfamilies, None], Return[None, Module]];
  failure = SelectFirst[subfamilies, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  branchConditions = DeleteDuplicates@Flatten[
    Join[
      {parameterization["BranchConditions"]},
      (#["BranchConditions"] &) /@ termDecompositions
    ],
    1
  ];
  <|
    "BranchConditions" -> branchConditions,
    "Subfamilies" -> subfamilies,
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
  count = Length[uVariables];
  denominatorCount = Length[denominatorRecords];
  If[denominatorCount > count, Return[None, Module]];
  affine = polynomialAffineData[
    Lookup[denominatorRecords, "UPolynomial", {}], uVariables
  ];
  If[FailureQ[affine], Return[affine, Module]];
  rows = affine["Rows"];
  rank = If[rows === {}, 0, MatrixRank[rows]];
  If[rank < Length[rows], Return[None, Module]];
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
  If[rank =!= targetRank, Return[None, Module]];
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
