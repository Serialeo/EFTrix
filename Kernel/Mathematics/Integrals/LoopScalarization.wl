(* Exact scalarization of an explicit virtual-loop kernel. No family selection, backend execution or physical-case dispatch. *)

ClearAll[
  loopScalarFailure,
  loopScalarLoopList,
  loopScalarContainsLoopQ,
  loopScalarLoopIndex,
  loopScalarLoopLoopPairs,
  loopScalarLoopLoopCoordinateIndex,
  loopScalarLoopExternalCoordinateIndex,
  loopScalarScalarCoordinateCount,
  loopScalarExternalBackendMomenta,
  loopScalarProblemBasis,
  loopScalarCovariantCutRepresentation,
  loopScalarFullDimensionalFamilyContext,
  loopScalarFullVirtualFamilyContext,
  loopScalarFullVirtualContext,
  loopScalarProduct,
  loopScalarSum,
  loopScalarTopFactors,
  loopScalarRemoveFactorOnce,
  loopScalarCommonLoopFreeFactors,
  loopScalarFactorLoopPart,
  loopScalarCancelUnprescribedFactors,
  loopScalarExactFactorizationQ,
  loopScalarCombineVectorTerms,
  loopScalarVectorTerms,
  loopScalarParameterDeclarations,
  loopScalarParameterAssumptions,
  loopScalarPositiveUnderAssumptionsQ,
  loopScalarUnprescribedNormalizationFactor,
  loopScalarPrescribedNormalizationFactor,
  loopScalarDeclaredScaleCandidates,
  loopScalarCoefficientMassDimension,
  loopScalarPrimitiveScale,
  loopScalarBasisScalarProduct,
  loopScalarExternalData,
  loopScalarOuterInvariants,
  loopScalarPrimitiveIndex,
  loopScalarVectorBackendExpression,
  loopScalarPrimitivePairU,
  loopScalarScalarProductU,
  loopScalarExternalScalarRules,
  loopScalarScalarBaseToU,
  loopScalarDenominatorPrescription,
  loopScalarDenominatorRecords,
  loopScalarPropagatorRecordIndex,
  loopScalarToCoordinates,
  loopScalarUserSymbols,
  loopScalarDeclaredSymbols,
  loopScalarCutSupportLinearSignDefiniteQ,
  loopScalarCutSupportSignDefiniteQ,
  loopScalarSymbolicPowerData,
  loopScalarParameterDimensions
];

loopScalarFailure[tag_, data_Association : <||>] := Failure[tag, data];

loopScalarLoopList[loopSpec_] := If[ListQ[loopSpec], loopSpec, {loopSpec}];

loopScalarContainsLoopQ[expression_, loopSpec_] := Module[
  {loops = loopScalarLoopList[loopSpec]},
  loops =!= {} && ! FreeQ[expression, Alternatives @@ loops]
];

loopScalarLoopIndex[primitive_, loopSpec_] := FirstPosition[
  loopScalarLoopList[loopSpec], primitive, Missing["NotFound"], {1}
];

loopScalarLoopLoopPairs[loopCount_Integer?Positive] := Flatten[
  Table[{i, j}, {i, loopCount}, {j, i, loopCount}],
  1
];

loopScalarLoopLoopCoordinateIndex[
  i_Integer, j_Integer, loopCount_Integer?Positive
] := Module[{position},
  position = FirstPosition[
    loopScalarLoopLoopPairs[loopCount], Sort[{i, j}], Missing["NotFound"], {1}
  ];
  If[MissingQ[position], position, First[position]]
];

loopScalarLoopExternalCoordinateIndex[
  loopIndex_Integer, externalIndex_Integer,
  loopCount_Integer?Positive, externalCount_Integer?NonNegative
] := Length[loopScalarLoopLoopPairs[loopCount]] +
  (loopIndex - 1) externalCount + externalIndex;

loopScalarScalarCoordinateCount[loops_List, externalRecords_List] :=
  Length[loops] (Length[loops] + 1)/2 +
    Length[loops] Length[externalRecords];

loopScalarExternalBackendMomenta[externalRecords_List] := If[
  externalRecords === {},
  {},
  Lookup[externalRecords, "BackendMomentum"]
];

loopScalarProblemBasis[loopSymbols_List, externalRecords_List] := Module[
  {pairs, loopLoop, loopExternal, externalMomenta},
  pairs = loopScalarLoopLoopPairs[Length[loopSymbols]];
  loopLoop = Map[
    Function[pair,
      If[
        pair[[1]] === pair[[2]],
        loopSymbols[[pair[[1]]]]^2,
        loopSymbols[[pair[[1]]]] loopSymbols[[pair[[2]]]]
      ]
    ],
    pairs
  ];
  externalMomenta = loopScalarExternalBackendMomenta[externalRecords];
  loopExternal = Flatten@Table[
    loopSymbols[[i]] externalMomenta[[j]],
    {i, Length[loopSymbols]}, {j, Length[externalMomenta]}
  ];
  Join[loopLoop, loopExternal]
];



loopScalarProduct[factors_List] := Module[{flat},
  flat = DeleteCases[Flatten[Replace[factors, IRProduct[x_List] :> x, {1}], 1], IRScalar[1]];
  Which[
    MemberQ[flat, IRScalar[0]], IRScalar[0],
    flat === {}, IRScalar[1],
    Length[flat] === 1, First[flat],
    True, IRProduct[flat]
  ]
];

loopScalarSum[terms_List] := Module[{flat},
  flat = DeleteCases[Flatten[Replace[terms, IRSum[x_List] :> x, {1}], 1], IRScalar[0]];
  Which[
    flat === {}, IRScalar[0],
    Length[flat] === 1, First[flat],
    True, IRSum[flat]
  ]
];

loopScalarTopFactors[IRProduct[factors_List]] := flattenIRProductFactors[factors];
loopScalarTopFactors[expression_] := {expression};

loopScalarRemoveFactorOnce[factors_List, factor_] := Module[{position},
  position = FirstPosition[factors, factor, Missing["NotFound"], {1}];
  If[MissingQ[position], factors, Delete[factors, position]]
];

loopScalarCommonLoopFreeFactors[terms_List, loopSpec_] := Module[
  {factorLists, common, loops},
  If[terms === {}, Return[{}]];
  loops = loopScalarLoopList[loopSpec];
  factorLists = loopScalarTopFactors /@ terms;
  common = Select[
    First[factorLists],
    ! loopScalarContainsLoopQ[#, loops] && # =!= IRScalar[1] &
  ];
  Fold[
    Function[{current, factors},
      Module[{remaining = factors, kept = {}},
        Scan[
          Function[factor,
            If[MemberQ[remaining, factor],
              AppendTo[kept, factor];
              remaining = loopScalarRemoveFactorOnce[remaining, factor]
            ]
          ],
          current
        ];
        kept
      ]
    ],
    common,
    Rest[factorLists]
  ]
];

loopScalarFactorLoopPart[expression_, loopSpec_] := Module[
  {top, independent, dependent, core, terms, common, reducedTerms, external, loops},
  loops = loopScalarLoopList[loopSpec];
  top = loopScalarTopFactors[expression];
  independent = Select[top, ! loopScalarContainsLoopQ[#, loops] &];
  dependent = Select[top, loopScalarContainsLoopQ[#, loops] &];
  If[dependent === {},
    Return[loopScalarFailure[
      "IBPProjectionLoopDependentFactorRequired",
      <|"LoopDependentTopFactorCount" -> 0|>
    ]]
  ];
  (* A scalar loop integrand may be represented by several nested or sibling
     loop-dependent factors.  They are one exact loop integrand, not separate
     integration variables.  Keep every such factor and let the downstream
     polynomial/Laurent checks decide whether the combined object is in scope. *)
  core = loopScalarProduct[dependent];
  If[MatchQ[core, IRSum[_List]],
    terms = core[[1]];
    common = loopScalarCommonLoopFreeFactors[terms, loops];
    If[common =!= {},
      reducedTerms = Map[
        Function[term,
          Fold[
            Function[{factors, factor}, loopScalarRemoveFactorOnce[factors, factor]],
            loopScalarTopFactors[term],
            common
          ] // loopScalarProduct
        ],
        terms
      ];
      core = loopScalarSum[reducedTerms];
      independent = Join[independent, common]
    ]
  ];
  external = loopScalarProduct[independent];
  <|"ExternalFactor" -> external, "LoopIntegrand" -> core|>
];

(* Restore ONLY prescription-free denominator polynomials in the numerator,
   cancel exact polynomial divisors, and keep every prescribed denominator as
   an independent formal variable. Original source denominator domains remain
   in the denominator records and source. No i0 limit is used here. *)
loopScalarCancelUnprescribedFactors[expression_, variables_List,
    records_List, formal_List] := Module[
  {positions, rules, rational, numerator, denominator, powers, coefficient,
   candidate, result, residual},
  positions = Select[Range[Length[records]],
    MatchQ[records[[#, "Prescription"]], 0 | None] &&
      ! TrueQ[Lookup[records[[#]], "CutQ", False]] &];
  If[positions === {}, Return[expression, Module]];
  rules = Thread[formal[[positions]] -> Lookup[records[[positions]], "UPolynomial"]];
  rational = Cancel[Together[expression]];
  numerator = Expand[Numerator[rational] /. rules];
  denominator = Denominator[rational];
  powers = Exponent[denominator, #] & /@ formal[[positions]];
  If[! AllTrue[powers, IntegerQ[#] && # >= 0 &],
    Return[loopScalarFailure["UnprescribedDenominatorPowersRequired"], Module]];
  coefficient = Cancel[denominator / Times @@ MapThread[Power, {formal[[positions]], powers}]];
  If[! FreeQ[coefficient, Alternatives @@ formal[[positions]]],
    Return[loopScalarFailure["FormalDenominatorMonomialRequired"], Module]];
  Do[
    While[powers[[i]] > 0,
      candidate = Cancel[Together[numerator / records[[positions[[i]], "UPolynomial"]]]];
      If[! PolynomialQ[candidate, Join[variables, formal]], Break[]];
      numerator = candidate; powers[[i]]--
    ], {i, Length[positions]}];
  result = numerator / (coefficient Times @@ MapThread[Power, {formal[[positions]], powers}]);
  residual = Cancel[Together[(expression - result) /. rules]];
  If[residual =!= 0,
    loopScalarFailure["UnprescribedCancellationReconstructionFailed", <|"Residual" -> residual|>],
    result]
];

loopScalarExactFactorizationQ[source_, external_, loopIntegrand_] := Module[
  {left, right, rebuilt, convert, atom, residual},
  rebuilt = loopScalarProduct[{external, loopIntegrand}];
  If[! FreeQ[{source, rebuilt}, _Failure | $Failed | _Missing |
      Indeterminate | _DirectedInfinity | _Real], Return[False, Module]];
  left = CanonicalizeAlgebraIR[source];
  right = CanonicalizeAlgebraIR[rebuilt];
  If[FailureQ[left] || FailureQ[right], Return[False, Module]];
  If[SameQ[left, right], Return[True, Module]];
  (* The factorizer only uses the OUTER commutative component-product and sum
     laws. Prove those laws in a free polynomial algebra over exact scalars.
     Every other complete IR node is an opaque, shared atom: never commute
     inside an NC word, identify different tensor wires, cancel a pole, or
     split a noninteger power. Using the raw nodes after input validation also
     avoids order-dependent dummy renaming in separately expanded tensors. *)
  atom[e_] := atom[e] = Unique[];
  convert[IRScalar[value_]] := value;
  convert[IRProduct[factors_List]] := Times @@ (convert /@ factors);
  convert[IRSum[terms_List]] := Total[convert /@ terms];
  convert[e_] := atom[e];
  residual = Quiet@Check[Cancel[Together[convert[source] - convert[rebuilt]]], $Failed];
  SameQ[residual, 0]
];

loopScalarCombineVectorTerms[terms_List] := Module[{groups},
  groups = GatherBy[terms, First];
  DeleteCases[
    ({#[[1, 1]], Expand[Total[#[[All, 2]]]]} &) /@ groups,
    {_, 0}
  ]
];

loopScalarVectorTerms[expression_, loop_] := Module[
  {factors, vectorPositions, scalar, converted, nested},
  Which[
    SameQ[expression, IRScalar[0]], {},
    MatchQ[expression, _IRMomentum], {{expression, 1}},
    MatchQ[expression, IRSum[_List]],
      nested = loopScalarVectorTerms[#, loop] & /@ expression[[1]];
      If[AnyTrue[nested, FailureQ], SelectFirst[nested, FailureQ],
        loopScalarCombineVectorTerms[Flatten[nested, 1]]],
    MatchQ[expression, IRProduct[_List]],
      factors = expression[[1]];
      vectorPositions = Select[Range[Length[factors]], ! FreeQ[factors[[#]], _IRMomentum] &];
      If[Length[vectorPositions] =!= 1,
        Return[loopScalarFailure[
          "IBPProjectionNonlinearMomentumExpression",
          <|"Expression" -> HoldForm[expression]|>
        ]]
      ];
      scalar = loopScalarProduct[Delete[factors, First[vectorPositions]]];
      scalar = Quiet@Check[ReduceAlgebraIR[scalar], scalar];
      converted = coefficientDomainToOrdinary[scalar];
      If[MissingQ[converted],
        Return[loopScalarFailure[
          "IBPProjectionMomentumCoefficientUnsupported",
          <|"Coefficient" -> scalar|>
        ]]
      ];
      nested = loopScalarVectorTerms[factors[[First[vectorPositions]]], loop];
      If[FailureQ[nested], nested,
        loopScalarCombineVectorTerms[({#[[1]], Expand[converted #[[2]]]} &) /@ nested]],
    True,
      loopScalarFailure[
        "IBPProjectionLinearMomentumExpressionRequired",
        <|"Expression" -> HoldForm[expression]|>
      ]
  ]
];

loopScalarParameterDeclarations[source_Association] := DeleteDuplicates@Cases[
  source["Parameters"]["Declarations"],
  parameter_IRScalarParameter :> parameter,
  Infinity
];

(* The symbols of the declared parameters are the source's parameters. *)
loopScalarDeclaredSymbols[source_Association] := DeleteDuplicates@Cases[
  #[[2, "Expression"]] & /@ loopScalarParameterDeclarations[source],
  symbol_Symbol /; ! NumericQ[symbol], Infinity];

loopScalarParameterAssumptions[source_Association] := Module[
  {declarations, assumptions, binding, bindingAssumptions = {}},
  declarations = loopScalarParameterDeclarations[source];
  assumptions = Flatten@Map[
    Function[parameter,
      With[{data = parameter[[2]], scalar = parameter[[2, "Expression", 1]]},
        Join[
          Lookup[data, "Assumptions", {}],
          If[SameQ[Lookup[data, "Domain", Missing["NotSpecified"]], Reals],
            {Element[scalar, Reals]},
            {}
          ]
        ]
      ]
    ],
    declarations
  ];
  binding = Lookup[Lookup[source, "Regulators", <||>], "Binding", None];
  If[MatchQ[binding, RapidityRegulatorBinding[_, _Association]],
    bindingAssumptions = Join[
      {Element[binding[[2, "Scale"]], binding[[2, "ScaleDomain"]]]},
      binding[[2, "ScaleAssumptions"]]
    ]
  ];
  assumptions = Join[assumptions, bindingAssumptions];
  If[assumptions === {}, True, And @@ assumptions]
];

loopScalarPositiveUnderAssumptionsQ[value_, source_Association] :=
  TrueQ@Quiet@Check[
    FullSimplify[
      value > 0,
      Assumptions -> loopScalarParameterAssumptions[source]
    ],
    False
  ];

(* A prescription-free denominator may be rescaled by any loop-independent
   nonzero factor.  Prefer a coefficient that clears parameter denominators so
   the normalized family coordinate is polynomial; the caller records a
   nonzero branch condition for any symbolic factor.  Of a coefficient and its
   negative, a factor proven positive comes first: only a positive factor
   separates from a noninteger power, (c U)^b = c^b U^b. *)
loopScalarUnprescribedNormalizationFactor[
  rawUPolynomial_, coefficients_List, uVariables_List, source_Association
] := Module[{parameterSymbols, candidates, normalized},
  parameterSymbols = loopScalarDeclaredSymbols[source];
  If[
    PolynomialQ[rawUPolynomial, Join[uVariables, parameterSymbols]],
    Return[1]
  ];
  candidates = SortBy[DeleteDuplicates@Join[
    DeleteCases[coefficients, value_ /; TrueQ[value === 0]],
    DeleteCases[-coefficients, value_ /; TrueQ[value === 0]]
  ], ! loopScalarPositiveUnderAssumptionsQ[#, source] &];
  SelectFirst[
    candidates,
    Function[candidate,
      normalized = Quiet@Check[
        Together[rawUPolynomial/candidate] // Expand,
        $Failed
      ];
      normalized =!= $Failed &&
        PolynomialQ[normalized, Join[uVariables, parameterSymbols]]
    ],
    Missing["NotFound"]
  ]
];

(* A prescribed denominator may be rescaled without changing its +/-i0
   boundary value only by a scale verified positive on the current source domain.
   When the raw scalar-product coordinate contains parameter denominators, use
   such a positive coefficient (or its negative) only if dividing by it makes
   the whole coordinate an exact polynomial in the declared variables. *)
loopScalarPrescribedNormalizationFactor[
  rawUPolynomial_, coefficients_List, uVariables_List, source_Association
] := Module[{parameterSymbols, candidates, normalized},
  parameterSymbols = loopScalarDeclaredSymbols[source];
  If[
    PolynomialQ[rawUPolynomial, Join[uVariables, parameterSymbols]],
    Return[1]
  ];
  candidates = DeleteDuplicates@Join[
    DeleteCases[coefficients, value_ /; TrueQ[value === 0]],
    DeleteCases[-coefficients, value_ /; TrueQ[value === 0]]
  ];
  SelectFirst[
    candidates,
    Function[candidate,
      If[! loopScalarPositiveUnderAssumptionsQ[candidate, source],
        False,
        normalized = Quiet@Check[
          Together[rawUPolynomial/candidate] // Expand,
          $Failed
        ];
        normalized =!= $Failed &&
          PolynomialQ[normalized, Join[uVariables, parameterSymbols]]
      ]
    ],
    1
  ]
];

(* Declared parameters of mass dimension one, and inverses of those of mass
   dimension minus one. *)
loopScalarDeclaredScaleCandidates[source_Association] := DeleteDuplicates@Cases[
  loopScalarParameterDeclarations[source],
  IRScalarParameter[_, parameterData_Association] /;
      MemberQ[{1, -1}, parameterData["MassDimension"]] :>
    parameterData["Expression"][[1]]^parameterData["MassDimension"],
  Infinity
];
loopScalarCoefficientMassDimension[coefficient_, source_Association] :=
  Quiet@Check[
    algebraMassDimension[IRScalar[coefficient], loopScalarParameterDeclarations[source]],
    $Failed
  ];

loopScalarPrimitiveScale[
  primitive_,
  ownCandidates_List,
  globalCandidates_List,
  source_Association
] := Module[{candidates, dimensionOne},
  Which[
    MatchQ[primitive, IRMomentum[_IRExternalMomentum | _IRDummyMomentum, _IRAlgebraSpace]],
      1,
    MatchQ[primitive, IRMomentum[_IRLightConeDirection, _IRAlgebraSpace]],
      candidates = DeleteDuplicates@Join[ownCandidates, globalCandidates];
      dimensionOne = SelectFirst[
        candidates,
        TrueQ[loopScalarCoefficientMassDimension[#, source] === 1] &,
        Missing["NotFound"]
      ];
      If[MissingQ[dimensionOne],
        loopScalarFailure[
          "IBPProjectionDimensionfulExternalScaleRequired",
          <|"Primitive" -> HoldForm[primitive], "Candidates" -> candidates|>
        ],
        dimensionOne
      ],
    True,
      loopScalarFailure[
        "IBPProjectionExternalMomentumPrimitiveUnsupported",
        <|"Primitive" -> HoldForm[primitive]|>
      ]
  ]
];

loopScalarBasisScalarProduct[
  left : IRMomentum[leftPrimitive_, leftSpace_IRAlgebraSpace],
  right : IRMomentum[rightPrimitive_, rightSpace_IRAlgebraSpace]
] := Module[{rules, match},
  If[! SameQ[leftSpace, rightSpace],
    Return[loopScalarFailure[
      "IBPProjectionScalarProductSpaceMismatch",
      <|"Left" -> HoldForm[left], "Right" -> HoldForm[right]|>
    ]]
  ];
  rules = Lookup[leftSpace[[2]], "BasisScalarProducts", {}];
  match = SelectFirst[
    rules,
    (SameQ[#[[1]], leftPrimitive] && SameQ[#[[2]], rightPrimitive]) ||
      (SameQ[#[[1]], rightPrimitive] && SameQ[#[[2]], leftPrimitive]) &,
    Missing["NotFound"]
  ];
  If[MissingQ[match],
    loopScalarFailure[
      "IBPProjectionExternalScalarProductUndeclared",
      <|"Left" -> HoldForm[left], "Right" -> HoldForm[right]|>
    ],
    match[[3]]
  ]
];

(* A light-cone direction is dimensionless, while a backend external momentum
   carries mass dimension one.  Its scale is read from the momenta that actually
   occur in the loop integrand: the direction's own dimensionful coefficient,
   else another external coefficient there, and only for a scaleless integrand
   a declared parameter of mass dimension one. *)
loopScalarExternalData[
  source_Association,
  loopSpec_,
  loopIntegrand_
] := Module[
  {loops, primitives, momentumExpressions, decompositions, failure,
   allCoefficients, records, own, scale, symbol, branchConditions, invariants},
  loops = loopScalarLoopList[loopSpec];
  If[loops === {},
    Return[loopScalarFailure["IBPProjectionVirtualLoopRequired"]]
  ];
  primitives = DeleteDuplicates@Cases[
    loopIntegrand,
    momentum_IRMomentum /; ! MemberQ[loops, momentum] :> momentum,
    Infinity
  ];
  momentumExpressions = DeleteDuplicates@Join[
    Cases[loopIntegrand, IRScalarProduct[_, left_, right_] :> Sequence[left, right], Infinity],
    Cases[loopIntegrand, IRPropagatorDenominator[momentum_, ___] :> momentum, Infinity],
    Cases[loopIntegrand, IRTensor[_, _List, arguments_List, _Association] :>
      Sequence @@ Select[arguments, ! FreeQ[#, _IRMomentum] &], Infinity]];
  decompositions = loopScalarVectorTerms[#, loops] & /@ momentumExpressions;
  failure = SelectFirst[decompositions, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure]];
  allCoefficients = DeleteDuplicates@Join[
    DeleteCases[Cases[decompositions, {primitive_, coefficient_} /;
      ! MemberQ[loops, primitive] :> coefficient, {2}], 0],
    loopScalarDeclaredScaleCandidates[source]
  ];
  records = MapIndexed[
    Function[{primitive, index},
      own = DeleteCases[Cases[decompositions,
        {p_, coefficient_} /; SameQ[p, primitive] :> coefficient, {2}], 0];
      scale = loopScalarPrimitiveScale[primitive, own, allCoefficients, source];
      If[FailureQ[scale], Return[scale, Module]];
      symbol = Unique["EFTrix`Private`ibpe" <> ToString[First[index]] <> "$"];
      <|
        "Primitive" -> primitive,
        "Scale" -> Expand[scale],
        "BackendMomentum" -> symbol
      |>
    ],
    primitives
  ];
  failure = SelectFirst[records, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure]];
  branchConditions = DeleteDuplicates@Cases[
    records,
    record_Association /; ! TrueQ[record["Scale"] === 1] :>
      <|
        "Condition" -> "NonzeroExternalMomentumScale",
        "Expression" -> record["Scale"],
        "Primitive" -> record["Primitive"]
      |>
  ];
  invariants = loopScalarOuterInvariants[source, records];
  (* Each record carries the outer invariants it takes part in, so scalar
     products of two external primitives resolve without a declaration. *)
  records = Map[Function[record, Append[record, "OuterScalarProducts" ->
    Association@Cases[invariants, invariant_ /; MemberQ[invariant["Pair"], record["Primitive"]] :>
      (If[invariant["Pair"][[1]] === record["Primitive"], invariant["Pair"][[2]],
        invariant["Pair"][[1]]] -> invariant["Value"])]]], records];
  <|"Records" -> records, "BranchConditions" -> branchConditions,
    "Invariants" -> invariants|>
];

(* Scalar products involving an outer momentum (an integration momentum kept
   external to the family) are family kinematic invariants.  An outer momentum
   whose massless on-shell distribution multiplies the integrand has zero
   square; every other such product is an invariant symbol, recorded with the
   covariant scalar product it stands for and its mass dimension. *)
loopScalarOuterInvariants[source_Association, records_List] := Module[
  {primitives, onShell, outerQ, dimension, pairs},
  primitives = Lookup[records, "Primitive", {}];
  outerQ[primitive_] := MatchQ[primitive, IRMomentum[_IRDummyMomentum, _IRAlgebraSpace]];
  onShell = Cases[source["Expression"], IROnShellDelta[momentum_, IRScalar[0]] :> momentum,
    Infinity];
  dimension[primitive_] := If[MatchQ[primitive, IRMomentum[_IRLightConeDirection, _]], 0, 1];
  pairs = Select[Subsets[Range[Length[primitives]], {1, 2}] /. {i_} :> {i, i},
    outerQ[primitives[[#[[1]]]]] || outerQ[primitives[[#[[2]]]]] &];
  Map[Function[pair, With[{a = primitives[[pair[[1]]]], b = primitives[[pair[[2]]]]},
    <|"Pair" -> {a, b},
      "Value" -> If[a === b && MemberQ[onShell, a], 0, Unique["EFTrix`Private`ibpv$"]],
      "Expression" -> IRScalarProduct[a[[2]], a, b],
      "MassDimension" -> dimension[a] + dimension[b]|>]], pairs]
];
loopScalarPrimitiveIndex[primitive_, externalRecords_List] :=
  FirstPosition[Lookup[externalRecords, "Primitive"], primitive, Missing["NotFound"], {1}];

loopScalarVectorBackendExpression[
  expression_,
  loopSpec_,
  loopSymbolSpec_,
  externalRecords_List,
  requireRationalExternalCoefficients_: False
] := Module[
  {loops, loopSymbols, terms, converted, loopPosition, position, record, coefficient},
  loops = loopScalarLoopList[loopSpec];
  loopSymbols = loopScalarLoopList[loopSymbolSpec];
  If[Length[loops] =!= Length[loopSymbols],
    Return[loopScalarFailure[
      "IBPProjectionLoopMomentumMapLengthMismatch",
      <|"SourceLoopCount" -> Length[loops], "BackendLoopCount" -> Length[loopSymbols]|>
    ]]
  ];
  terms = loopScalarVectorTerms[expression, loops];
  If[FailureQ[terms], Return[terms]];
  converted = Map[
    Function[term,
      loopPosition = loopScalarLoopIndex[term[[1]], loops];
      If[
        ! MissingQ[loopPosition],
        term[[2]] loopSymbols[[First[loopPosition]]],
        position = loopScalarPrimitiveIndex[term[[1]], externalRecords];
        If[MissingQ[position],
          Return[loopScalarFailure[
            "IBPProjectionExternalMomentumMapIncomplete",
            <|"Primitive" -> HoldForm[term[[1]]]|>
          ], Module]
        ];
        record = externalRecords[[First[position]]];
        coefficient = Quiet@Check[Together[term[[2]]/record["Scale"]], $Failed];
        If[
          requireRationalExternalCoefficients &&
            ! (IntegerQ[coefficient] || MatchQ[coefficient, _Rational]),
          Return[loopScalarFailure[
            "IBPProjectionNonRationalFamilyMomentumCoefficient",
            <|"Coefficient" -> coefficient,
              "SourceCoefficient" -> term[[2]], "Scale" -> record["Scale"]|>
          ], Module]
        ];
        coefficient record["BackendMomentum"]
      ]
    ],
    terms
  ];
  If[FailureQ[converted], converted, Expand[Total[converted]]]
];
loopScalarPrimitivePairU[
  left_, right_, loopSpec_, externalRecords_List, uVariables_List
] := Module[
  {loops, loopCount, externalCount, leftLoopPosition, rightLoopPosition,
   leftPosition, rightPosition, coordinateIndex, scalar},
  loops = loopScalarLoopList[loopSpec];
  loopCount = Length[loops];
  externalCount = Length[externalRecords];
  leftLoopPosition = loopScalarLoopIndex[left, loops];
  rightLoopPosition = loopScalarLoopIndex[right, loops];
  Which[
    ! MissingQ[leftLoopPosition] && ! MissingQ[rightLoopPosition],
      coordinateIndex = loopScalarLoopLoopCoordinateIndex[
        First[leftLoopPosition], First[rightLoopPosition], loopCount
      ];
      If[MissingQ[coordinateIndex],
        loopScalarFailure["IBPProjectionLoopScalarCoordinateMissing"],
        uVariables[[coordinateIndex]]
      ],
    ! MissingQ[leftLoopPosition],
      rightPosition = loopScalarPrimitiveIndex[right, externalRecords];
      If[MissingQ[rightPosition], Return[loopScalarFailure[
        "IBPProjectionExternalMomentumMapIncomplete", <|"Primitive" -> HoldForm[right]|>]]];
      coordinateIndex = loopScalarLoopExternalCoordinateIndex[
        First[leftLoopPosition], First[rightPosition], loopCount, externalCount
      ];
      uVariables[[coordinateIndex]]/externalRecords[[First[rightPosition]]]["Scale"],
    ! MissingQ[rightLoopPosition],
      leftPosition = loopScalarPrimitiveIndex[left, externalRecords];
      If[MissingQ[leftPosition], Return[loopScalarFailure[
        "IBPProjectionExternalMomentumMapIncomplete", <|"Primitive" -> HoldForm[left]|>]]];
      coordinateIndex = loopScalarLoopExternalCoordinateIndex[
        First[rightLoopPosition], First[leftPosition], loopCount, externalCount
      ];
      uVariables[[coordinateIndex]]/externalRecords[[First[leftPosition]]]["Scale"],
    True,
      leftPosition = loopScalarPrimitiveIndex[left, externalRecords];
      scalar = If[MissingQ[leftPosition], Missing["NotFound"],
        Lookup[Lookup[externalRecords[[First[leftPosition]]], "OuterScalarProducts", <||>],
          Key[right], Missing["NotFound"]]];
      If[MissingQ[scalar], loopScalarBasisScalarProduct[left, right], scalar]
  ]
];
loopScalarScalarProductU[
  left_, right_, loopSpec_, externalRecords_List, uVariables_List
] := Module[{leftTerms, rightTerms, products, failure},
  leftTerms = loopScalarVectorTerms[left, loopSpec];
  rightTerms = loopScalarVectorTerms[right, loopSpec];
  If[FailureQ[leftTerms], Return[leftTerms]];
  If[FailureQ[rightTerms], Return[rightTerms]];
  products = Flatten@Table[
    With[{scalar = loopScalarPrimitivePairU[
        l[[1]], r[[1]], loopSpec, externalRecords, uVariables]},
      If[FailureQ[scalar], scalar, l[[2]] r[[2]] scalar]
    ],
    {l, leftTerms}, {r, rightTerms}
  ];
  failure = SelectFirst[products, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], failure, Expand[Total[products]]]
];
loopScalarExternalScalarRules[externalRecords_List] :=
  loopScalarExternalScalarRules[externalRecords, {}];

loopScalarExternalScalarRules[externalRecords_List, invariants_List] := Module[
  {rules = {}, scalar, left, right, invariant},
  Do[
    left = externalRecords[[i]];
    right = externalRecords[[j]];
    invariant = SelectFirst[invariants,
      #["Pair"] === {left["Primitive"], right["Primitive"]} ||
        #["Pair"] === {right["Primitive"], left["Primitive"]} &, None];
    scalar = If[invariant === None,
      loopScalarBasisScalarProduct[left["Primitive"], right["Primitive"]],
      invariant["Value"]];
    If[FailureQ[scalar], Return[scalar]];
    AppendTo[
      rules,
      If[i === j,
        left["BackendMomentum"]^2 ->
          Expand[left["Scale"]^2 scalar],
        left["BackendMomentum"] right["BackendMomentum"] ->
          Expand[left["Scale"] right["Scale"] scalar]
      ]
    ],
    {i, Length[externalRecords]}, {j, i, Length[externalRecords]}
  ];
  rules
];

loopScalarScalarBaseToU[
  expression_, loop_, externalRecords_List, uVariables_List
] := Module[{converted, exponent, role, arguments, massOrd},
  Which[
    MatchQ[expression, IRScalar[_]],
      coefficientDomainToOrdinary[expression],
    IntegerQ[expression] || MatchQ[expression, _Rational] || MatchQ[expression, _Symbol],
      expression,
    MatchQ[expression, IRSum[_List]],
      converted = loopScalarScalarBaseToU[#, loop, externalRecords, uVariables] & /@
        expression[[1]];
      If[AnyTrue[converted, FailureQ], SelectFirst[converted, FailureQ], Expand[Total[converted]]],
    MatchQ[expression, IRProduct[_List]],
      converted = loopScalarScalarBaseToU[#, loop, externalRecords, uVariables] & /@
        expression[[1]];
      If[AnyTrue[converted, FailureQ], SelectFirst[converted, FailureQ], Expand[Times @@ converted]],
    MatchQ[expression, IRPower[_, _]],
      exponent = coefficientDomainToOrdinary[expression[[2]]];
      If[! IntegerQ[exponent],
        Return[loopScalarFailure[
          "IBPProjectionGeneralLoopPowerUnsupported",
          <|"Power" -> HoldForm[expression]|>
        ]]
      ];
      converted = loopScalarScalarBaseToU[
        expression[[1]], loop, externalRecords, uVariables
      ];
      If[FailureQ[converted], converted, Expand[converted^exponent]],
    MatchQ[expression, IRScalarProduct[_IRAlgebraSpace, _, _]],
      loopScalarScalarProductU[
        expression[[2]], expression[[3]], loop, externalRecords, uVariables
      ],
    MatchQ[expression, IRPropagatorDenominator[_, _, _Integer, _IRPolePrescription]],
      converted = loopScalarScalarProductU[
        expression[[1]], expression[[1]], loop, externalRecords, uVariables
      ];
      massOrd = coefficientDomainToOrdinary[expression[[2]]];
      If[FailureQ[converted] || MissingQ[massOrd],
        loopScalarFailure[
          "IBPProjectionPropagatorMassUnsupported",
          <|"Propagator" -> HoldForm[expression],
            "Mass" -> HoldForm[expression[[2]]]|>
        ],
        Expand[converted - massOrd^2]
      ],
    MatchQ[expression, IRScalarPropagatorDenominator[_, _Integer, _IRPolePrescription]],
      loopScalarScalarBaseToU[
        expression[[1]], loop, externalRecords, uVariables
      ],
    MatchQ[expression, IRTensor[_, _List, _List, _Association]],
      role = Lookup[expression[[4]], "AlgebraRole", None];
      arguments = expression[[3]];
      Which[
        role === "LinearDenominator" && Length[arguments] >= 2,
          loopScalarScalarProductU[
            arguments[[1]], arguments[[2]], loop, externalRecords, uVariables
          ],
        role === "ScalarDenominator" && arguments =!= {},
          loopScalarScalarBaseToU[
            First[arguments], loop, externalRecords, uVariables
          ],
        True,
          loopScalarFailure[
            "IBPProjectionLoopTensorStructureUnsupported",
            <|"Tensor" -> HoldForm[expression], "Role" -> role|>
          ]
      ],
    True,
      loopScalarFailure[
        "IBPProjectionLoopCoefficientStructureUnsupported",
        <|"Expression" -> HoldForm[expression]|>
      ]
  ]
];

loopScalarDenominatorPrescription[
  IRPropagatorDenominator[_, _, _, IRPolePrescription[value_Integer]]
] := value;
loopScalarDenominatorPrescription[
  IRScalarPropagatorDenominator[_, _, IRPolePrescription[value_Integer]]
] := value;
loopScalarDenominatorPrescription[
  tensor : IRTensor[_, _List, arguments_List, data_Association]
] /; MemberQ[{"LinearDenominator", "ScalarDenominator"}, Lookup[data, "AlgebraRole", None]] :=
  Module[{poles = Cases[arguments, IRPolePrescription[value_Integer] :> value]},
    If[Length[poles] === 1, First[poles], None]
  ];
(* A denominator whose source declares no i0 has no prescription value; an
   explicit IRPolePrescription[0] declares that none is needed. *)
loopScalarDenominatorPrescription[_] := None;

(* On the cut support {k_i^2=0, k_i^0>0} every k_i.k_j and every k_i.v, with v a
   declared light-cone direction, is non-negative (the positivity the rapidity
   prescription and the light-cone chart already use).  A denominator that is a
   combination of such products with coefficients of one proven sign under the
   source assumptions, and no constant term, is sign-definite on the support and
   vanishes only on its boundary.  There the two i0 limits differ by a delta
   supported on that boundary; where the regulated integral converges
   absolutely they coincide by dominated convergence, hence also after analytic
   continuation in the regulators.  Its prescription is therefore not part of
   the integral's definition. *)
(* Every delta-plus pair theta(q^0) delta(q^2) of the integrand (family cut
   lines and outer on-shell momenta) makes q future causal on the support, and
   a combination of future causal momenta with coefficients of one sign is
   causal with a definite time direction.  Hence v.x (v a declared light-cone
   direction) and x^2 are sign-definite there when x is such a combination; the
   combination is solved over all momenta, loop and outer. *)
loopScalarCutSupportLinearSignDefiniteQ[
  base_, loops_List, cutMomenta_List, source_Association
] := Module[{scalar, terms, vectors, argument, momenta, causal, coordinates, target, rows,
    alpha, factors},
  scalar = base /. IRScalarPropagatorDenominator[inner_, _, _] :> inner;
  argument = Which[
    MatchQ[scalar, IRPropagatorDenominator[_, IRScalar[0], _, _]], scalar[[1]],
    True,
      terms = If[MatchQ[scalar, IRSum[_List]], scalar[[1]], {scalar}];
      vectors = Map[Function[term,
        factors = If[MatchQ[term, IRProduct[_List]], term[[1]], {term}];
        With[{products = Cases[factors, _IRScalarProduct]},
          If[Length[products] =!= 1, $Failed,
            With[{sides = List @@ Rest[First[products]],
                coefficient = loopScalarProduct[DeleteCases[factors, First[products]]]},
              Which[
                MatchQ[sides[[1]], IRMomentum[_IRLightConeDirection, _]] && FreeQ[coefficient, _IRMomentum],
                  {sides[[1]], IRProduct[{coefficient, sides[[2]]}]},
                MatchQ[sides[[2]], IRMomentum[_IRLightConeDirection, _]] && FreeQ[coefficient, _IRMomentum],
                  {sides[[2]], IRProduct[{coefficient, sides[[1]]}]},
                True, $Failed]]]]], terms];
      If[! FreeQ[vectors, $Failed] || ! SameQ @@ vectors[[All, 1]], Return[False, Module]];
      IRSum[vectors[[All, 2]]]];
  causal = DeleteDuplicates@Join[cutMomenta, Cases[Lookup[source, "Expression", {}],
    IROnShellDelta[q_, IRScalar[0]] /;
      ! FreeQ[source["Expression"], IRPositiveEnergyTheta[q]] :> q, Infinity]];
  momenta = DeleteDuplicates@Cases[{argument, causal},
    momentum : IRMomentum[_IRDummyMomentum, _IRAlgebraSpace], Infinity];
  coordinates[x_] := With[{decomposition = loopScalarVectorTerms[x, momenta]},
    If[FailureQ[decomposition] ||
        ! AllTrue[decomposition[[All, 1]], MemberQ[momenta, #] &] ||
        ! AllTrue[decomposition[[All, 2]], NumericQ], $Failed,
      Lookup[Association[Rule @@@ decomposition], momenta, 0]]];
  target = coordinates[argument];
  rows = DeleteCases[coordinates /@ causal, $Failed];
  If[target === $Failed || rows === {} || AllTrue[target, # == 0 &], Return[False]];
  alpha = Array[Unique["EFTrix`Private`ibpa$"] &, Length[rows]];
  AnyTrue[{target, -target}, Function[t, With[
    {equations = MapThread[Equal, {Transpose[rows].alpha, t}]},
    ! MemberQ[equations, False] &&
      FindInstance[Join[DeleteCases[equations, True], Thread[alpha >= 0]],
        alpha, Reals] =!= {}]]]
];

loopScalarCutSupportSignDefiniteQ[
  base_, loops_List, cutMomenta_List, source_Association
] := Module[{records, pairs, uVariables, polynomial, rules, coefficients,
    coordinateNonNegativeQ},
  If[loopScalarCutSupportLinearSignDefiniteQ[base, loops, cutMomenta, source],
    Return[True]];
  If[! SubsetQ[cutMomenta, Select[loops, ! FreeQ[base, #] &]], Return[False]];
  records = <|"Primitive" -> #, "Scale" -> 1,
      "BackendMomentum" -> Unique["EFTrix`Private`ibps$"]|> & /@
    DeleteDuplicates@Cases[base, momentum_IRMomentum /; ! MemberQ[loops, momentum], Infinity];
  pairs = loopScalarLoopLoopPairs[Length[loops]];
  uVariables = Array[Unique["EFTrix`Private`ibps$"] &,
    loopScalarScalarCoordinateCount[loops, records]];
  polynomial = loopScalarScalarBaseToU[base, loops, records, uVariables];
  If[FailureQ[polynomial], Return[False]];
  rules = Quiet@Check[CoefficientRules[Expand[polynomial], uVariables], $Failed];
  If[rules === $Failed || rules === {} || ! AllTrue[rules[[All, 1]], Total[#] === 1 &],
    Return[False]];
  coordinateNonNegativeQ[index_] := If[index <= Length[pairs],
    SubsetQ[cutMomenta, loops[[pairs[[index]]]]],
    With[{offset = index - Length[pairs] - 1},
      MemberQ[cutMomenta, loops[[Quotient[offset, Length[records]] + 1]]] &&
        MatchQ[records[[Mod[offset, Length[records]] + 1, "Primitive"]],
          IRMomentum[_IRLightConeDirection, _IRAlgebraSpace]]]];
  coefficients = rules[[All, 2]];
  AllTrue[rules[[All, 1]], coordinateNonNegativeQ[First@FirstPosition[#, 1]] &] &&
    (AllTrue[coefficients, loopScalarPositiveUnderAssumptionsQ[#, source] &] ||
      AllTrue[coefficients, loopScalarPositiveUnderAssumptionsQ[-#, source] &])
];

(* Kira symbolic_ibp uses an algebraic base power on a propagator while every
   integral label remains an integer offset.  Extract a noninteger source power
   B^a only when B is, up to a proven-positive loop-free factor, one affine
   sign-definite cut-support scalar or its inverse.  Then B^a = U^-b with
   b=-a for B=U and b=a for B=1/U. *)
loopScalarSymbolicPowerData[
  power : IRPower[base_, exponent_],
  loops_List,
  cutMomenta_List,
  externalRecords_List,
  uVariables_List,
  source_Association
] := Module[
  {basePower, factors, independent, dependent, external, denominator,
   denominatorPower, polynomial, rawUPolynomial},
  basePower = coefficientDomainToOrdinary[exponent];
  If[MissingQ[basePower] || IntegerQ[basePower] ||
      loopScalarContainsLoopQ[exponent, loops],
    Return[loopScalarFailure[
      "IBPProjectionSymbolicPowerExponentUnsupported",
      <|"Power" -> HoldForm[power]|>
    ]]
  ];
  factors = loopScalarTopFactors[base];
  independent = Select[factors, ! loopScalarContainsLoopQ[#, loops] &];
  dependent = Select[factors, loopScalarContainsLoopQ[#, loops] &];
  If[Length[dependent] =!= 1,
    Return[loopScalarFailure[
      "IBPProjectionSymbolicPowerSingleDenominatorRequired",
      <|"Power" -> HoldForm[power],
        "LoopDependentBaseFactors" -> HoldForm[dependent]|>
    ]]
  ];
  external = coefficientDomainToOrdinary[loopScalarProduct[independent]];
  If[MissingQ[external] ||
      ! loopScalarPositiveUnderAssumptionsQ[external, source],
    Return[loopScalarFailure[
      "IBPProjectionSymbolicPowerPositiveScaleRequired",
      <|"Power" -> HoldForm[power], "Scale" -> HoldForm[external]|>
    ]]
  ];
  Which[
    MatchQ[First[dependent],
      IRPropagatorDenominator[_, _, 1, IRPolePrescription[0]] |
      IRScalarPropagatorDenominator[_, 1, IRPolePrescription[0]]],
      denominator = First[dependent]; denominatorPower = -1,
    MatchQ[First[dependent], IRPower[_, _]],
      denominatorPower = coefficientDomainToOrdinary[First[dependent][[2]]];
      If[denominatorPower =!= -1,
        Return[loopScalarFailure[
          "IBPProjectionSymbolicPowerAffineBaseRequired",
          <|"Power" -> HoldForm[power]|>
        ]]
      ];
      denominator = First[dependent][[1]],
    MatchQ[First[dependent],
      IRTensor[_, _List, _List,
        KeyValuePattern["AlgebraRole" -> ("LinearDenominator" | "ScalarDenominator")]]],
      If[loopScalarDenominatorPrescription[First[dependent]] =!= 0,
        Return[loopScalarFailure[
          "IBPProjectionSymbolicPowerZeroPrescriptionRequired",
          <|"Power" -> HoldForm[power]|>
        ]]
      ];
      denominator = First[dependent]; denominatorPower = -1,
    True,
      denominator = First[dependent]; denominatorPower = 1
  ];
  If[! loopScalarCutSupportSignDefiniteQ[
      denominator, loops, cutMomenta, source],
    Return[loopScalarFailure[
      "IBPProjectionSymbolicPowerCutSupportRequired",
      <|"Power" -> HoldForm[power],
        "Denominator" -> HoldForm[denominator]|>
    ]]
  ];
  polynomial = loopScalarScalarBaseToU[
    denominator, loops, externalRecords, uVariables
  ];
  If[FailureQ[polynomial], Return[polynomial]];
  rawUPolynomial = Together[
    If[denominatorPower === -1, polynomial/external, external polynomial]
  ] // Expand;
  <|
    "Expression" -> power,
    "BasePower" -> Expand[-denominatorPower basePower],
    "RawUPolynomial" -> rawUPolynomial,
    "SourceBase" -> denominator
  |>
];

loopScalarDenominatorRecords[
  loopIntegrand_, loopSpec_, loopSymbolSpec_, externalRecords_List,
  uVariables_List, source_Association, cutBases_List : {}, cutMomenta_List : {}
] := Module[
  {loops, loopSymbols, symbolicPowers, symbolicData, scanIntegrand,
   explicit, powered, bases, inputs, problemBasis, records, failure,
   rawUPolynomial, uPolynomial, coefficientRules, coefficients,
   normalizationFactor, prescription, normalizationPositive, groups, conflict,
   branchConditions, orientationTarget, orientation, base, symbolicSources},
  loops = loopScalarLoopList[loopSpec];
  loopSymbols = loopScalarLoopList[loopSymbolSpec];
  If[
    loops === {} || Length[loops] =!= Length[loopSymbols],
    Return[loopScalarFailure[
      "IBPProjectionLoopMomentumMapLengthMismatch",
      <|"SourceLoopCount" -> Length[loops],
        "BackendLoopCount" -> Length[loopSymbols]|>
    ]]
  ];
  If[
    Length[uVariables] =!= loopScalarScalarCoordinateCount[loops, externalRecords],
    Return[loopScalarFailure[
      "IBPProjectionScalarCoordinateCountMismatch",
      <|"CoordinateCount" -> Length[uVariables],
        "RequiredCount" -> loopScalarScalarCoordinateCount[loops, externalRecords]|>
    ]]
  ];
  symbolicPowers = DeleteDuplicates@Cases[
    loopIntegrand,
    power : IRPower[base_, exponent_] /; Module[
        {value = coefficientDomainToOrdinary[exponent]},
        ! MissingQ[value] && ! IntegerQ[value] &&
          loopScalarContainsLoopQ[base, loops]
      ] :> power,
    {0, Infinity}
  ];
  symbolicData = loopScalarSymbolicPowerData[
      #, loops, cutMomenta, externalRecords, uVariables, source
    ] & /@ symbolicPowers;
  failure = SelectFirst[symbolicData, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure]];
  scanIntegrand = loopIntegrand /. Thread[symbolicPowers -> IRScalar[1]];
  explicit = Cases[
    scanIntegrand,
    denominator : (_IRPropagatorDenominator | _IRScalarPropagatorDenominator) /;
        loopScalarContainsLoopQ[denominator, loops] :> denominator,
    {0, Infinity}
  ];
  powered = Cases[
    scanIntegrand,
    IRPower[base_, exponent_] /; Module[{value = coefficientDomainToOrdinary[exponent]},
        IntegerQ[value] && value < 0 && loopScalarContainsLoopQ[base, loops]
      ] :> base,
    {0, Infinity}
  ];
  bases = DeleteDuplicates@Join[explicit, powered];
  If[bases === {} && symbolicData === {},
    Return[loopScalarFailure["IBPProjectionLoopDenominatorRequired"]]
  ];
  inputs = Join[
    (<|"SourceBase" -> #, "SymbolicSources" -> {}|> &) /@ bases,
    Map[
      <|
        "SourceBase" -> #["SourceBase"],
        "RawUPolynomial" -> #["RawUPolynomial"],
        "Prescription" -> 0,
        "SymbolicSources" -> {KeyTake[#, {"Expression", "BasePower"}]}
      |> &,
      symbolicData
    ]
  ];
  problemBasis = loopScalarProblemBasis[loopSymbols, externalRecords];
  (* Prescribed lines are oriented towards the quadratic propagators' common
     i0, or +i0 when no quadratic propagator carries one. *)
  orientationTarget = With[{prescriptions = DeleteDuplicates@Cases[
      loopScalarDenominatorPrescription /@ Cases[bases, _IRPropagatorDenominator], 1 | -1]},
    Switch[prescriptions, {}, 1, {1} | {-1}, First[prescriptions], _, None]];
  records = Map[
    Function[input,
      base = input["SourceBase"];
      symbolicSources = input["SymbolicSources"];
      rawUPolynomial = Lookup[input, "RawUPolynomial", Automatic];
      If[rawUPolynomial === Automatic,
        rawUPolynomial = loopScalarScalarBaseToU[
          base, loops, externalRecords, uVariables
        ]
      ];
      If[FailureQ[rawUPolynomial], Return[rawUPolynomial, Module]];
      rawUPolynomial = Together[Expand[rawUPolynomial]];
      If[! PolynomialQ[rawUPolynomial, uVariables],
        Return[loopScalarFailure[
          "IBPProjectionNonPolynomialDenominator",
          <|"Denominator" -> HoldForm[base], "UPolynomial" -> rawUPolynomial|>
        ], Module]
      ];
      coefficientRules = Quiet@Check[CoefficientRules[rawUPolynomial, uVariables], $Failed];
      If[
        coefficientRules === $Failed || coefficientRules === {} ||
          Max[Total /@ (First /@ coefficientRules)] > 1,
        Return[loopScalarFailure[
          "IBPProjectionNonAffineScalarProductDenominator",
          <|"Denominator" -> HoldForm[base], "UPolynomial" -> rawUPolynomial|>
        ], Module]
      ];
      prescription = Lookup[
        input, "Prescription", loopScalarDenominatorPrescription[base]
      ];
      (* 1/(B + i s 0) = -1/((-B) - i s 0): orient a linear denominator so its
         prescription agrees with the source's quadratic propagators. *)
      orientation = If[orientationTarget =!= None && ! MatchQ[base, _IRPropagatorDenominator] &&
          prescription === -orientationTarget, -1, 1];
      rawUPolynomial = orientation rawUPolynomial;
      prescription = orientation prescription;
      coefficients = Join[
        {Together[rawUPolynomial /. Thread[uVariables -> 0]]},
        Together[Coefficient[rawUPolynomial, #]] & /@ uVariables
      ];
      normalizationFactor = If[
        MatchQ[prescription, 0 | None],
        loopScalarUnprescribedNormalizationFactor[
          rawUPolynomial, coefficients, uVariables, source
        ],
        loopScalarPrescribedNormalizationFactor[
          rawUPolynomial, coefficients, uVariables, source
        ]
      ];
      If[MissingQ[normalizationFactor] || TrueQ[normalizationFactor === 0],
        Return[loopScalarFailure[
          "IBPProjectionZeroDenominatorCoordinate",
          <|"Denominator" -> HoldForm[base]|>
        ], Module]
      ];
      If[symbolicSources =!= {} &&
          ! loopScalarPositiveUnderAssumptionsQ[normalizationFactor, source],
        Return[loopScalarFailure[
          "IBPProjectionSymbolicPowerPositiveNormalizationRequired",
          <|"Denominator" -> HoldForm[base],
            "NormalizationFactor" -> normalizationFactor|>
        ], Module]
      ];
      If[MemberQ[cutBases, base] && ! TrueQ[normalizationFactor === 1],
        Return[loopScalarFailure[
          "IBPProjectionCutShellNormalizationUnsupported",
          <|"Denominator" -> HoldForm[base],
            "NormalizationFactor" -> normalizationFactor|>
        ], Module]
      ];
      uPolynomial = Together[rawUPolynomial/normalizationFactor] // Expand;
      normalizationPositive = MatchQ[prescription, 0 | None] ||
        TrueQ[normalizationFactor === 1] ||
        loopScalarPositiveUnderAssumptionsQ[normalizationFactor, source];
      branchConditions = Which[
        NumericQ[normalizationFactor],
          {},
        MatchQ[prescription, 1 | -1] && normalizationPositive,
          {<|"Condition" -> "PositiveDenominatorNormalization",
              "Expression" -> normalizationFactor,
              "Assumptions" -> loopScalarParameterAssumptions[source]|>},
        True,
          {<|"Condition" -> "NonzeroDenominatorNormalization",
              "Expression" -> normalizationFactor|>}
      ];
      <|
        "SourceBase" -> base,
        "NormalizationFactor" -> orientation normalizationFactor,
        "UPolynomial" -> uPolynomial,
        "ProblemPolynomial" -> Expand[
          uPolynomial /. Thread[uVariables -> problemBasis]
        ],
        "CutQ" -> MemberQ[cutBases, base],
        "Prescription" -> prescription,
        "SymbolicSources" -> Map[
          Join[#, <|
            "NormalizationFactor" -> orientation normalizationFactor
          |>] &,
          symbolicSources
        ],
        "BranchConditions" -> branchConditions
      |>
    ],
    inputs
  ];
  failure = SelectFirst[records, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure]];
  groups = GatherBy[records, # ["UPolynomial"] &];
  conflict = SelectFirst[
    groups,
    Length[DeleteDuplicates[Lookup[#, "Prescription"]]] > 1 &,
    Missing["NotFound"]
  ];
  If[! MissingQ[conflict],
    Return[loopScalarFailure[
      "IBPProjectionPrescriptionConflict",
      <|
        "UPolynomial" -> conflict[[1, "UPolynomial"]],
        "Prescriptions" -> Lookup[conflict, "Prescription"],
        "SourceBases" -> Lookup[conflict, "SourceBase"]
      |>
    ]]
  ];
  conflict = SelectFirst[
    groups,
    Length[DeleteDuplicates[Lookup[#, "CutQ"]]] > 1 &,
    Missing["NotFound"]
  ];
  If[! MissingQ[conflict],
    Return[loopScalarFailure[
      "IBPProjectionCutAndUncutShellConflict",
      <|"UPolynomial" -> conflict[[1, "UPolynomial"]]|>
    ]]
  ];
  Map[
    Function[group,
      Join[
        First[group],
        <|
          "SourceBases" -> Lookup[group, "SourceBase"],
          "NormalizationFactors" -> Lookup[group, "NormalizationFactor"],
          "SymbolicSources" -> DeleteDuplicates@Flatten[
            Lookup[group, "SymbolicSources"], 1
          ],
          "BranchConditions" -> DeleteDuplicates@Flatten[
            Lookup[group, "BranchConditions"],
            1
          ]
        |>
      ]
    ],
    groups
  ]
];
(* Records are built from this integrand's own denominators; each source
   denominator maps to its record and the exact factor relating them. *)
loopScalarPropagatorRecordIndex[denominator_, records_List] := Module[{position},
  position = FirstPosition[Lookup[records, "SourceBases"], denominator,
    Missing["NotFound"], {2}, Heads -> False];
  If[MissingQ[position], position,
    {position[[1]], records[[position[[1]], "NormalizationFactors", position[[2]]]]}]
];
loopScalarToCoordinates[
  expression_, loop_, externalRecords_List, uVariables_List,
  denominatorRecords_List, zVariables_List, symbolicMarkers_List : {}
] := Module[{converted, exponent, position, ordinary, symbolic},
  symbolic = SelectFirst[
    symbolicMarkers,
    SameQ[#["Expression"], expression] &,
    Missing["NotFound"]
  ];
  If[AssociationQ[symbolic],
    Return[
      symbolic["NormalizationFactor"]^(-symbolic["BasePower"]) *
        symbolic["Marker"]
    ]
  ];
  Which[
    MatchQ[expression, IRScalar[_]], expression[[1]],
    IntegerQ[expression] || MatchQ[expression, _Rational] || MatchQ[expression, _Symbol],
      expression,
    MatchQ[expression, IRSum[_List]],
      converted = loopScalarToCoordinates[
          #, loop, externalRecords, uVariables, denominatorRecords, zVariables,
          symbolicMarkers] & /@
        expression[[1]];
      If[AnyTrue[converted, FailureQ], SelectFirst[converted, FailureQ], Expand[Total[converted]]],
    MatchQ[expression, IRProduct[_List]],
      converted = loopScalarToCoordinates[
          #, loop, externalRecords, uVariables, denominatorRecords, zVariables,
          symbolicMarkers] & /@
        expression[[1]];
      If[AnyTrue[converted, FailureQ], SelectFirst[converted, FailureQ], Times @@ converted],
    MatchQ[expression, IRPower[_, _]],
      exponent = coefficientDomainToOrdinary[expression[[2]]];
      If[! IntegerQ[exponent],
        Return[loopScalarFailure[
          "IBPProjectionGeneralLoopPowerUnsupported",
          <|"Power" -> HoldForm[expression]|>
        ]]
      ];
      If[
        exponent < 0 && loopScalarContainsLoopQ[expression[[1]], loop],
        position = loopScalarPropagatorRecordIndex[expression[[1]], denominatorRecords];
        If[FailureQ[position], Return[position]];
        If[
          MissingQ[position],
          Return[loopScalarFailure[
            "IBPProjectionPowerDenominatorMapIncomplete",
            <|
              "Base" -> HoldForm[expression[[1]]],
              "Power" -> exponent,
              "UPolynomial" -> loopScalarScalarBaseToU[
                expression[[1]], loop, externalRecords, uVariables
              ],
              "DenominatorRecords" ->
                (KeyTake[#, {"UPolynomial", "Prescription", "NormalizationFactor"}] & /@
                  denominatorRecords)
            |>
          ]]
        ];
        Return[(position[[2]] zVariables[[position[[1]]]])^exponent]
      ];
      converted = loopScalarToCoordinates[
        expression[[1]], loop, externalRecords, uVariables, denominatorRecords,
        zVariables, symbolicMarkers
      ];
      If[FailureQ[converted], converted, converted^exponent],
    MatchQ[expression, IRScalarProduct[_IRAlgebraSpace, _, _]],
      loopScalarScalarProductU[
        expression[[2]], expression[[3]], loop, externalRecords, uVariables
      ],
    MatchQ[expression, IRPropagatorDenominator[_, _, _Integer, _IRPolePrescription]],
      If[! loopScalarContainsLoopQ[expression[[1]], loop],
        converted = loopScalarScalarProductU[
          expression[[1]], expression[[1]], loop, externalRecords, uVariables
        ];
        ordinary = coefficientDomainToOrdinary[expression[[2]]];
        If[FailureQ[converted] || MissingQ[ordinary],
          loopScalarFailure[
            "IBPProjectionStaticPropagatorUnsupported",
            <|"Propagator" -> HoldForm[expression],
                "UPolynomial" -> loopScalarScalarBaseToU[
                  expression, loop, externalRecords, uVariables
                ],
                "Prescription" -> loopScalarDenominatorPrescription[expression],
                "DenominatorRecords" -> (KeyTake[#, {"UPolynomial", "Prescription", "NormalizationFactor"}] & /@ denominatorRecords)
              |>
          ],
          (converted - ordinary^2)^(-expression[[3]])
        ],
        position = loopScalarPropagatorRecordIndex[expression, denominatorRecords];
        If[FailureQ[position],
          position,
          If[MissingQ[position],
            loopScalarFailure[
              "IBPProjectionPropagatorMapIncomplete",
              <|"Propagator" -> HoldForm[expression],
                "UPolynomial" -> loopScalarScalarBaseToU[
                  expression, loop, externalRecords, uVariables
                ],
                "Prescription" -> loopScalarDenominatorPrescription[expression],
                "DenominatorRecords" -> (KeyTake[#, {"UPolynomial", "Prescription", "NormalizationFactor"}] & /@ denominatorRecords)
              |>
            ],
            (position[[2]] zVariables[[position[[1]]]])^(-expression[[3]])
          ]
        ]
      ],
    MatchQ[expression, IRScalarPropagatorDenominator[_, _Integer, _IRPolePrescription]],
      If[! loopScalarContainsLoopQ[expression[[1]], loop],
        converted = loopScalarScalarBaseToU[
          expression[[1]], loop, externalRecords, uVariables
        ];
        If[FailureQ[converted], converted, converted^(-expression[[2]])],
        position = loopScalarPropagatorRecordIndex[expression, denominatorRecords];
        If[FailureQ[position],
          position,
          If[MissingQ[position],
            loopScalarFailure[
              "IBPProjectionPropagatorMapIncomplete",
              <|"Propagator" -> HoldForm[expression],
                "UPolynomial" -> loopScalarScalarBaseToU[
                  expression, loop, externalRecords, uVariables
                ],
                "Prescription" -> loopScalarDenominatorPrescription[expression],
                "DenominatorRecords" -> (KeyTake[#, {"UPolynomial", "Prescription", "NormalizationFactor"}] & /@ denominatorRecords)
              |>
            ],
            (position[[2]] zVariables[[position[[1]]]])^(-expression[[2]])
          ]
        ]
      ],
    MatchQ[expression, IRTensor[_, _List, _List, _Association]] &&
      MemberQ[
        {"LinearDenominator", "ScalarDenominator"},
        Lookup[expression[[4]], "AlgebraRole", None]
      ],
      If[
        ! loopScalarContainsLoopQ[expression, loop],
        loopScalarScalarBaseToU[
          expression, loop, externalRecords, uVariables
        ],
        position = loopScalarPropagatorRecordIndex[expression, denominatorRecords];
        If[
          FailureQ[position],
          position,
          If[
            MissingQ[position],
            loopScalarFailure[
              "IBPProjectionScalarDenominatorMapIncomplete",
              <|"Denominator" -> HoldForm[expression],
                "UPolynomial" -> loopScalarScalarBaseToU[
                  expression, loop, externalRecords, uVariables
                ],
                "Prescription" -> loopScalarDenominatorPrescription[expression],
                "DenominatorRecords" ->
                  (KeyTake[#, {"UPolynomial", "Prescription", "NormalizationFactor"}] & /@
                    denominatorRecords)|>
            ],
            position[[2]] zVariables[[position[[1]]]]
          ]
        ]
      ],
    True,
      loopScalarFailure[
        "IBPProjectionLoopCoefficientStructureUnsupported",
        <|"Expression" -> HoldForm[expression]|>
      ]
  ]
];
loopScalarUserSymbols[expression_, excluded_List] := DeleteDuplicates@Cases[
  HoldComplete[expression],
  symbol_Symbol /;
      Context[Unevaluated[symbol]] =!= "System`" &&
        ! MemberQ[excluded, Unevaluated[symbol]] :> Unevaluated[symbol],
  Infinity
];

loopScalarParameterDimensions[parameters_List, source_Association] := Module[
  {declarations, pairs, dimension},
  declarations = loopScalarParameterDeclarations[source];
  pairs = Map[
    Function[parameter,
      dimension = Quiet@Check[
        algebraMassDimension[IRScalar[parameter], declarations],
        $Failed
      ];
      If[dimension === $Failed || FailureQ[dimension],
        loopScalarFailure[
          "IBPProjectionParameterMassDimensionUnavailable",
          <|"Parameter" -> parameter|>
        ],
        parameter -> dimension
      ]
    ],
    parameters
  ];
  If[AnyTrue[pairs, FailureQ], SelectFirst[pairs, FailureQ], Association[pairs]]
];

(* A full-dimensional cut line is an on-shell distribution theta(q^0) delta(q^2)
   whose momentum q depends on the family momenta (the variables whose roles are
   listed; the others are outer momenta and stay external).  Replace only such
   explicitly matched delta-plus pairs by marked cut denominators, and the
   measures of the family momenta by the family measure.  This is a formal
   reverse-unitarity representation of the whole integrand; its positive-energy
   support and boundary assumptions remain part of the returned data. *)
loopScalarCovariantCutRepresentation[source_Association] :=
  loopScalarCovariantCutRepresentation[source, {"Integration", "CutIntegration"}];

loopScalarCovariantCutRepresentation[source_Association, familyRoles_List] :=
  loopScalarCovariantCutRepresentation[source, familyRoles, {}];

(* excluded: momenta of the listed roles held fixed as external momenta. *)
loopScalarCovariantCutRepresentation[source_Association, familyRoles_List,
    excluded_List] := Module[
  {data, integration, variables, allMomenta, loops, cuts, cutVariables,
   invalidRecord, unresolved, expression, terms, shells, thetas, measures, cutBases,
   substitutions, transformed, allShells},
  data = source;
  integration = data["Integration"];
  variables = integration["Variables"];
  If[variables === {} || ! AllTrue[variables,
      MemberQ[{"Integration", "CutIntegration", "Outer"}, Lookup[#, "Role", None]] &],
    Return[loopScalarFailure[
      "FullDimensionalIntegrationVariablesRequired",
      <|"IntegrationVariables" -> variables|>
    ]]
  ];
  invalidRecord = SelectFirst[variables,
    Lookup[#, "Domain", None] =!= "Full" ||
      ! SameQ[Lookup[#, "Dimension", None], integration["Dimension"]] &,
    Missing["NotFound"]];
  If[! MissingQ[invalidRecord],
    Return[loopScalarFailure[
      "FullDimensionalIntegrationDomainRequired",
      <|"VariableRecord" -> invalidRecord|>
    ]]
  ];
  allMomenta = #["Variable"] & /@ variables;
  loops = Complement[#["Variable"] & /@ Select[variables, MemberQ[familyRoles, #["Role"]] &],
    excluded];
  cutVariables = Complement[#["Variable"] & /@ Select[variables,
    MemberQ[familyRoles, #["Role"]] && #["Role"] =!= "Integration" &], excluded];
  If[loops === {} || ! DuplicateFreeQ[allMomenta] ||
      ! AllTrue[allMomenta, MatchQ[#, IRMomentum[_IRDummyMomentum, _IRAlgebraSpace]] &],
    Return[loopScalarFailure[
      "CovariantCutMomentumBasisMismatch",
      <|"Variables" -> allMomenta, "FamilyMomenta" -> loops|>
    ]]
  ];
  unresolved = DeleteDuplicates@Cases[data["Expression"],
    momentum : IRMomentum[_IRDummyMomentum, _IRAlgebraSpace] /;
      ! MemberQ[allMomenta, momentum] :> momentum, Infinity];
  If[unresolved =!= {} || integration["DeclaredSubintegrals"] =!= {} ||
      ! FreeQ[data["Expression"], _IRDeclaredIntegral],
    Return[loopScalarFailure[
      "CovariantFamilyUnresolvedIntegrationMomentum",
      <|"UndeclaredMomenta" -> unresolved,
        "DeclaredSubintegrals" -> integration["DeclaredSubintegrals"]|>
    ]]
  ];
  expression = data["Expression"];
  terms = If[MatchQ[expression, IRSum[_List]], expression[[1]], {expression}];
  allShells = DeleteDuplicates@Cases[expression, IROnShellDelta[q_, _], Infinity];
  cuts = DeleteDuplicates@Cases[allShells,
    IROnShellDelta[q_, IRScalar[0]] /; loopScalarContainsLoopQ[q, loops] :> q];
  If[cuts =!= {} && MemberQ[terms, IRScalar[0]],
    Return[loopScalarFailure["CovariantCutZeroKernelRequiresDomainHandling"]]
  ];
  (* Each term contains exactly one massless delta-plus pair per family cut
     line and the measure of each family cut momentum; family cut momenta are
     exactly the momenta whose own delta appears. *)
  shells = IROnShellDelta[#, IRScalar[0]] & /@ cuts;
  thetas = IRPositiveEnergyTheta /@ cuts;
  measures = DeleteDuplicates@Cases[expression,
    IRTensor["DifferentialMomentumMeasure", {}, {momentum_}, _Association] /;
      MemberQ[cutVariables, momentum], Infinity];
  If[Sort[measures[[All, 3, 1]]] =!= Sort[cutVariables] ||
      ! AllTrue[measures, SameQ[#[[4]]["Dimension"], integration["Dimension"]] &] ||
      ! AllTrue[terms, Function[term,
        AllTrue[Join[shells, thetas, measures], Count[term, #, {0, Infinity}] === 1 &]]] ||
      Complement[Cases[allShells, IROnShellDelta[q_, _] /; loopScalarContainsLoopQ[q, loops]],
        shells] =!= {} ||
      Complement[Cases[expression, IRPositiveEnergyTheta[q_] /; loopScalarContainsLoopQ[q, loops],
        Infinity], thetas] =!= {},
    Return[loopScalarFailure[
      "CovariantMasslessCutPhaseSpaceFactorRequired",
      <|"CutMomenta" -> cuts,
        "Distributions" -> DeleteDuplicates@Cases[expression,
          _IROnShellDelta | _IRPositiveEnergyTheta, Infinity],
        "Measures" -> measures|>
    ]]
  ];
  cutBases = IRPropagatorDenominator[#, IRScalar[0], 1, IRPolePrescription[0]] & /@ cuts;
  substitutions = Join[Thread[shells -> cutBases],
    Thread[Join[thetas, measures] -> IRScalar[1]]];
  (* A denominator sign-definite on the cut support needs no i0: a declared
     one drops it, an undeclared one is marked as needing none. *)
  transformed = expression /. substitutions /. {
    denominator : (_IRPropagatorDenominator | _IRScalarPropagatorDenominator |
        IRTensor[_, _List, _List, KeyValuePattern["AlgebraRole" -> "LinearDenominator"]]) /;
      ! FreeQ[denominator, IRPolePrescription[Except[0]]] &&
        loopScalarCutSupportSignDefiniteQ[denominator, loops, cuts, source] :>
      (denominator /. IRPolePrescription[_] -> IRPolePrescription[0]),
    IRPower[base_, exponent_] /; FreeQ[base, IRPolePrescription] &&
        MatchQ[coefficientDomainToOrdinary[exponent], _Integer?Negative] &&
        loopScalarContainsLoopQ[base, loops] &&
        loopScalarCutSupportSignDefiniteQ[base, loops, cuts, source] :>
      IRScalarPropagatorDenominator[base, -coefficientDomainToOrdinary[exponent],
        IRPolePrescription[0]]};
  <|"Loops" -> loops, "CutMomenta" -> cuts, "CutBases" -> cutBases,
    "OuterMomenta" -> Complement[allMomenta, loops], "Expression" -> transformed|>
];

loopScalarFullDimensionalFamilyContext[source_Association] := Module[
  {representation, loops, transformed, factors},
  representation = loopScalarCovariantCutRepresentation[source];
  If[FailureQ[representation], Return[representation]];
  loops = representation["Loops"]; transformed = representation["Expression"];
  (* Other loop-dependent support and source constraints require their own
     exact external-momentum insertion before this family can be constructed. *)
  If[loopScalarContainsLoopQ[{source["Integration"]["SupportFactors"],
      source["SourceMomentumRouting"]}, loops],
    Return[loopScalarFailure["CovariantCutExternalConstraintRequired"]]
  ];
  factors = loopScalarFactorLoopPart[transformed, loops];
  If[FailureQ[factors], Return[factors]];
  If[! loopScalarExactFactorizationQ[
      transformed, factors["ExternalFactor"], factors["LoopIntegrand"]],
    Return[loopScalarFailure["CovariantCutExactFactorizationFailed"]]
  ];
  Join[KeyDrop[representation, "Expression"], factors]
];

(* Admission boundary for full-dimensional virtual-loop family projection. Every
   integration variable is explicit, full-dimensional and integrated in the same
   declared Dimension. External semantics must be independent of all loop
   momenta, and unresolved declared subintegrals are rejected rather than
   silently treated as spectators. *)
loopScalarFullVirtualFamilyContext[source_Association] := Module[
  {data, integration, variables, loops, invalidRecord,
   unresolvedSpectators, semantics, factors},
  data = source;
  integration = data["Integration"];
  variables = integration["Variables"];
  If[
    variables === {} ||
      ! AllTrue[variables, Lookup[#, "Role", None] === "Integration" &],
    Return[loopScalarFailure[
      "FullDimensionalVirtualLoopsRequired",
      <|"IntegrationVariables" -> variables|>
    ]]
  ];
  invalidRecord = SelectFirst[
    variables,
    Lookup[#, "Domain", Missing["NotSpecified"]] =!= "Full" ||
      ! SameQ[Lookup[#, "Dimension", Missing["NotSpecified"]], integration["Dimension"]] &,
    Missing["NotFound"]
  ];
  If[! MissingQ[invalidRecord],
    Return[loopScalarFailure[
      "FullVirtualLoopDomainAndDimensionRequired",
      <|"VariableRecord" -> invalidRecord,
        "IntegrationDimension" -> integration["Dimension"]|>
    ]]
  ];
  loops = Lookup[variables, "Variable"];
  If[
    ! DuplicateFreeQ[loops] ||
      ! AllTrue[loops, MatchQ[#, IRMomentum[_IRDummyMomentum, _IRAlgebraSpace]] &],
    Return[loopScalarFailure[
      "VirtualLoopMomentaRequired",
      <|"LoopMomenta" -> loops|>
    ]]
  ];
  unresolvedSpectators = DeleteDuplicates@Cases[
    data["Expression"],
    momentum : IRMomentum[_IRDummyMomentum, _IRAlgebraSpace] /;
        ! MemberQ[loops, momentum] :> momentum,
    Infinity
  ];
  If[unresolvedSpectators =!= {},
    Return[loopScalarFailure[
      "UndeclaredVirtualSpectatorMomentaNotSupported",
      <|"LoopMomenta" -> loops,
        "UndeclaredVirtualMomenta" -> unresolvedSpectators|>
    ]]
  ];
  If[integration["DeclaredSubintegrals"] =!= {} ||
      ! FreeQ[data["Expression"], _IRDeclaredIntegral],
    Return[loopScalarFailure[
      "UnresolvedVirtualSubintegralsNotSupported",
      <|"DeclaredSubintegrals" -> integration["DeclaredSubintegrals"]|>
    ]]
  ];
  semantics = <|
    "Measure" -> integration["Measure"],
    "Support" -> integration["SupportFactors"],
    "CutMomentumBases" -> data["MomentumBases"]["Cut"],
    "Regulators" -> data["Regulators"]["Factors"],
    "Measurement" -> data["MeasurementFactors"],
    "SourceMomentumRouting" -> data["SourceMomentumRouting"]|>;
  If[loopScalarContainsLoopQ[semantics, loops],
    Return[loopScalarFailure[
      "ExternalSemanticsDependOnVirtualLoop",
      <|"LoopMomenta" -> loops|>
    ]]
  ];
  factors = loopScalarFactorLoopPart[data["Expression"], loops];
  If[FailureQ[factors], Return[factors]];
  If[! loopScalarExactFactorizationQ[
      data["Expression"], factors["ExternalFactor"], factors["LoopIntegrand"]],
    Return[loopScalarFailure["VirtualLoopExactFactorizationFailed"]]
  ];
  Join[
    <|
      "Loops" -> loops,
      "VariableRecords" -> variables
    |>,
    factors
  ]
];

(* The null-scale theorem remains intentionally one-loop. It reuses the general
   admission condition but refuses to extrapolate that theorem to several loops. *)
loopScalarFullVirtualContext[source_Association] := Module[{context},
  context = loopScalarFullVirtualFamilyContext[source];
  If[FailureQ[context], Return[context]];
  If[Length[context["Loops"]] =!= 1,
    Return[loopScalarFailure[
      "OneFullDimensionalVirtualLoopRequired",
      <|"IntegrationVariables" -> context["VariableRecords"]|>
    ]]
  ];
  Join[
    KeyDrop[context, {"Loops", "VariableRecords"}],
    <|"Loop" -> First[context["Loops"]]|>
  ]
];
