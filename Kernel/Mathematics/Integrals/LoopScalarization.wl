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
  loopScalarBranchOccurrenceBounds,
  loopScalarFactorLoopComponents,
  loopScalarFactorLoopPart,
  loopScalarCancelUnprescribedFactors,
  loopScalarCombineVectorTerms,
  loopScalarVectorTerms,
  loopScalarParameterDeclarations,
  loopScalarParameterAssumptions,
  loopScalarRelevantAssumptions,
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
  loopScalarCutSupportLinearOrientation,
  loopScalarCutSupportLinearOrientationValue,
  loopScalarWithOrientationTable,
  loopScalarCutSupportLinearSignDefiniteQ,
  loopScalarCutSupportOrientation,
  loopScalarCutSupportSignDefiniteQ,
  loopScalarDenominatorIRPolynomial,
  loopScalarSymbolicPowerData,
  loopScalarSymbolicPowerKey,
  loopScalarParameterizeDependentSymbolicPowers,
  loopScalarParameterDimensions
];

loopScalarFailure[tag_, data_Association : <||>] := Failure[tag, data];

(* Only explicit mathematical-form boundaries decline a routing attempt.
   Construction failures and external-process errors keep their Failure. *)
$loopScalarProjectionTag=None;
SetAttributes[loopScalarProjectionScope,HoldFirst];
loopScalarProjectionScope[expression_] := Block[
  {$loopScalarProjectionTag=Unique["IBPProjection"]},Catch[expression,$loopScalarProjectionTag]];
loopScalarInapplicable[tag_,data_Association:<||>] :=
  If[$loopScalarProjectionTag===None,Failure[tag,data],Throw[None,$loopScalarProjectionTag]];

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

(* Minimum and maximum multiplicity of one exact factor over the algebraic
   branches represented by nested sums and products.  This checks the
   distributed terms without constructing their potentially large expansion. *)
loopScalarBranchOccurrenceBounds[expression_, factor_] := Which[
  SameQ[expression, factor], {1, 1},
  MatchQ[expression, IRSum[_List]],
    With[{bounds = loopScalarBranchOccurrenceBounds[#, factor] & /@ expression[[1]]},
      If[bounds === {}, {0, 0}, {Min[bounds[[All, 1]]], Max[bounds[[All, 2]]]}]],
  MatchQ[expression, IRProduct[_List]],
    With[{bounds = loopScalarBranchOccurrenceBounds[#, factor] & /@ expression[[1]]},
      If[bounds === {}, {0, 0},
        {Min[2, Total[bounds[[All, 1]]]], Min[2, Total[bounds[[All, 2]]]]}]],
  True, {0, 0}
];

(* Write a scalar expression as a finite sum of loop-free coefficients times
   loop-dependent kernels. Distribution is performed only along explicit IR
   sums that obstruct this separation; unrelated scalar algebra is untouched. *)
loopScalarFactorLoopComponents[expression_, loopSpec_] := Module[
  {loops, split, multiply, raw, groups, components},
  loops = loopScalarLoopList[loopSpec];
  multiply[left_List, right_List] := Flatten[
    Table[
      {
        loopScalarProduct[{a[[1]], b[[1]]}],
        loopScalarProduct[{a[[2]], b[[2]]}]
      },
      {a, left}, {b, right}
    ],
    1
  ];
  split[current_] := Which[
    ! loopScalarContainsLoopQ[current, loops], {{current, IRScalar[1]}},
    MatchQ[current, IRSum[_List]], Flatten[split /@ current[[1]], 1],
    MatchQ[current, IRProduct[_List]],
      Fold[multiply, {{IRScalar[1], IRScalar[1]}}, split /@ current[[1]]],
    True, {{IRScalar[1], current}}
  ];
  raw = split[expression];
  If[raw === {} || AnyTrue[raw, ! loopScalarContainsLoopQ[#[[2]], loops] &],
    Return[loopScalarInapplicable[
      "IBPProjectionLoopDependentFactorRequired",
      <|"LoopDependentComponentCount" ->
          Count[raw, pair_ /; loopScalarContainsLoopQ[pair[[2]], loops]]|>
    ], Module]
  ];
  groups = GatherBy[raw, Last];
  components = Map[
    <|
      "ExternalFactor" -> loopScalarSum[#[[All, 1]]],
      "LoopIntegrand" -> #[[1, 2]]
    |> &,
    groups
  ];
  components
];

loopScalarFactorLoopPart[expression_, loopSpec_] := Module[
  {top, independent, dependent, core, terms, common, reducedTerms, external, loops},
  loops = loopScalarLoopList[loopSpec];
  top = loopScalarTopFactors[expression];
  independent = Select[top, ! loopScalarContainsLoopQ[#, loops] &];
  dependent = Select[top, loopScalarContainsLoopQ[#, loops] &];
  If[dependent === {},
    Return[loopScalarInapplicable[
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
   candidate},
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
  numerator / (coefficient Times @@ MapThread[Power, {formal[[positions]], powers}])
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
    MatchQ[expression, _IRMomentum | _IRExternalVector], {{expression, 1}},
    MatchQ[expression, IRSum[_List]],
      nested = loopScalarVectorTerms[#, loop] & /@ expression[[1]];
      If[AnyTrue[nested, FailureQ], SelectFirst[nested, FailureQ],
        loopScalarCombineVectorTerms[Flatten[nested, 1]]],
    MatchQ[expression, IRProduct[_List]],
      factors = expression[[1]];
      vectorPositions = Select[Range[Length[factors]], ! FreeQ[factors[[#]], _IRMomentum | _IRExternalVector] &];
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
  {declarations, assumptions, explicitAssumptions, binding,
   bindingAssumptions = {}},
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
  explicitAssumptions = Lookup[source, "Assumptions", True];
  If[explicitAssumptions =!= True,
    assumptions = Join[
      assumptions,
      If[ListQ[explicitAssumptions], explicitAssumptions, {explicitAssumptions}]
    ]
  ];
  binding = Lookup[Lookup[source, "Regulators", <||>], "Binding", None];
  If[MatchQ[binding, RapidityRegulatorBinding[_, _Association]],
    bindingAssumptions = Join[
      {Element[binding[[2, "Scale"]], binding[[2, "ScaleDomain"]]]},
      binding[[2, "ScaleAssumptions"]]
    ]
  ];
  assumptions = Join[assumptions, bindingAssumptions];
  assumptions = FixedPoint[
    Flatten[Replace[#, condition_And :> List @@ condition, {1}], 1] &,
    assumptions
  ];
  assumptions = DeleteDuplicates[assumptions];
  If[assumptions === {}, True, And @@ assumptions]
];

(* Positivity and branch checks must see every assumption connected to the
   expression, but not the unrelated parameter domains of other finite
   components in the same projection.  Close transitively over shared symbols. *)
loopScalarRelevantAssumptions[value_, source_Association] := Module[
  {all, items, local, symbols, selected},
  all = loopScalarParameterAssumptions[source];
  items = If[all === True, {}, If[Head[all] === And, List @@ all, {all}]];
  local = Lookup[source, "LocalParameterAssumptions", {}];
  If[! ListQ[local], local = {local}];
  items = DeleteDuplicates@Join[items, local];
  symbols = loopScalarUserSymbols[value, {}];
  selected = FixedPoint[
    Function[current,
      With[{connected = DeleteDuplicates@Join[
          symbols,
          Flatten[loopScalarUserSymbols[#, {}] & /@ current]
        ]},
        Select[items,
          Intersection[loopScalarUserSymbols[#, {}], connected] =!= {} &]
      ]
    ],
    {}
  ];
  If[selected === {}, True, And @@ selected]
];

loopScalarPositiveUnderAssumptionsQ[value_, source_Association] :=
  TrueQ@Quiet@Check[
    FullSimplify[
      value > 0,
      Assumptions -> loopScalarRelevantAssumptions[value, source]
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
] := Module[{parameterSymbols, coefficientDenominators, commonDenominator,
    commonScales, candidates, normalized},
  parameterSymbols = loopScalarDeclaredSymbols[source];
  If[
    PolynomialQ[rawUPolynomial, Join[uVariables, parameterSymbols]],
    Return[1]
  ];
  coefficientDenominators = DeleteDuplicates[
    Denominator[Together[#]] & /@ coefficients
  ];
  commonDenominator = Quiet@Check[
    Apply[PolynomialLCM, coefficientDenominators],
    $Failed
  ];
  commonScales = If[
    commonDenominator === $Failed || TrueQ[commonDenominator === 0],
    {},
    {Together[1/commonDenominator], Together[-1/commonDenominator]}
  ];
  candidates = SortBy[DeleteDuplicates@Join[
    commonScales,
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
] := Module[{candidates, dimensionOne,dimension},
  Which[
    MatchQ[primitive, IRMomentum[_IRExternalMomentum | _IRDummyMomentum, _IRAlgebraSpace]],
      1,
    MatchQ[primitive, IRMomentum[_IRLightConeDirection, _IRAlgebraSpace] | _IRExternalVector],
      dimension=If[Head[primitive]===IRExternalVector,primitive[[3,"MassDimension"]],0];
      If[dimension===1,Return[1,Module]];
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
        dimensionOne^(1-dimension)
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
    momentum : (_IRMomentum | _IRExternalVector) /; ! MemberQ[loops, momentum] :> momentum,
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
      Unequal[record["Scale"], 0]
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
  {primitives, onShell, outerQ, dimension, pairs,space,product,value},
  primitives = Lookup[records, "Primitive", {}];
  outerQ[primitive_] := MatchQ[primitive, IRMomentum[_IRDummyMomentum, _IRAlgebraSpace] | _IRExternalVector];
  onShell = Cases[source["Expression"], IROnShellDelta[momentum_, IRScalar[0]] :> momentum,
    Infinity];
  dimension[primitive_] := Which[Head[primitive]===IRExternalVector,primitive[[3,"MassDimension"]],
    MatchQ[primitive, IRMomentum[_IRLightConeDirection, _]],0,True,1];
  pairs = Select[Subsets[Range[Length[primitives]], {1, 2}] /. {i_} :> {i, i},
    outerQ[primitives[[#[[1]]]]] || outerQ[primitives[[#[[2]]]]] &];
  Map[Function[pair, With[{a = primitives[[pair[[1]]]], b = primitives[[pair[[2]]]]},
    space=Lookup[a[[2,2]],"ParentSpace",a[[2]]];
    product=ReduceLorentzAlgebraIR[IRScalarProduct[space,a,b]];
    value=If[MatchQ[product,IRScalar[_]],product[[1]],
      If[a===b && MemberQ[onShell,a],0,Unique["EFTrix`Private`ibpv$",{Temporary}]]];
    <|"Pair" -> {a, b},
      "Value" -> value,
      "Expression" -> product,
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
        Return[loopScalarInapplicable[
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
          loopScalarInapplicable[
            "IBPProjectionLoopTensorStructureUnsupported",
            <|"Tensor" -> HoldForm[expression], "Role" -> role|>
          ]
      ],
    True,
      loopScalarInapplicable[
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
(* The orientation of one denominator on the cut support depends only on these
   arguments. Within one projection it is requested by several constructions
   for the same denominator; a table local to that projection computes each
   exact decision once. Outside such a scope every request is computed. *)
$loopScalarOrientationTable = None;
SetAttributes[loopScalarWithOrientationTable, HoldFirst];
loopScalarWithOrientationTable[expression_] :=
  Block[{$loopScalarOrientationTable = <||>}, expression];
loopScalarCutSupportLinearOrientation[
  base_, loops_List, cutMomenta_List, source_Association
] := If[AssociationQ[$loopScalarOrientationTable],
  With[{key = {base, loops, cutMomenta, source}},
    Lookup[$loopScalarOrientationTable, Key[key],
      $loopScalarOrientationTable[key] =
        loopScalarCutSupportLinearOrientationValue[base, loops, cutMomenta, source]]],
  loopScalarCutSupportLinearOrientationValue[base, loops, cutMomenta, source]
];

loopScalarCutSupportLinearOrientationValue[
  base_, loops_List, cutMomenta_List, source_Association
] := Module[{scalar, terms, vectors, argument, momenta, causal, coordinates, target, rows,
    alpha, factors, assumptions, nonnegativeQ, solution, subsets,
    representationQ, lightConeData, data, positions, coefficient, sides,
    positive, negative, feasibleQ, subsetRepresentationQ,
    findRepresentationQ},
  scalar = base /. IRScalarPropagatorDenominator[inner_, _, _] :> inner;
  lightConeData[expression_] := Which[
    MatchQ[expression, _IRScalarProduct],
      sides = List @@ Rest[expression];
      Which[
        MatchQ[sides[[1]], IRMomentum[_IRLightConeDirection, _]],
          {sides[[1]], sides[[2]]},
        MatchQ[sides[[2]], IRMomentum[_IRLightConeDirection, _]],
          {sides[[2]], sides[[1]]},
        True, $Failed
      ],
    MatchQ[expression, IRSum[_List]],
      vectors = lightConeData /@ expression[[1]];
      If[! FreeQ[vectors, $Failed] && vectors =!= {}, $Failed,
        If[vectors === {} || ! SameQ @@ vectors[[All, 1]], $Failed,
          {vectors[[1, 1]], loopScalarSum[vectors[[All, 2]]]}
        ]
      ],
    MatchQ[expression, IRProduct[_List]],
      factors = expression[[1]];
      positions = Select[
        Range[Length[factors]], ! FreeQ[factors[[#]], _IRScalarProduct] &
      ];
      If[Length[positions] =!= 1, $Failed,
        coefficient = loopScalarProduct[Delete[factors, First[positions]]];
        data = lightConeData[factors[[First[positions]]]];
        If[data === $Failed || ! FreeQ[coefficient, _IRMomentum], $Failed,
          {data[[1]], loopScalarProduct[{coefficient, data[[2]]}]}
        ]
      ],
    True, $Failed
  ];
  argument = Which[
    MatchQ[scalar, IRPropagatorDenominator[_, IRScalar[0], _, _]], scalar[[1]],
    MatchQ[scalar,
      IRTensor[_, _List, arguments_List,
        KeyValuePattern["AlgebraRole" -> "LinearDenominator"]] /;
          Length[arguments] >= 2],
      sides = Take[scalar[[3]], 2];
      Which[
        MatchQ[sides[[1]], IRMomentum[_IRLightConeDirection, _]], sides[[2]],
        MatchQ[sides[[2]], IRMomentum[_IRLightConeDirection, _]], sides[[1]],
        True, Return[0, Module]
      ],
    MatchQ[scalar,
      IRTensor[_, _List, arguments_List,
        KeyValuePattern["AlgebraRole" -> "ScalarDenominator"]] /;
          arguments =!= {}],
      First[scalar[[3]]],
    True,
      data = lightConeData[scalar];
      If[data === $Failed, Return[0, Module]];
      data[[2]]];
  causal = DeleteDuplicates@Join[cutMomenta, Cases[Lookup[source, "Expression", {}],
    IROnShellDelta[q_, IRScalar[0]] /;
      ! FreeQ[source["Expression"], IRPositiveEnergyTheta[q]] :> q, Infinity]];
  momenta = DeleteDuplicates@Cases[{argument, causal},
    momentum : IRMomentum[Except[_IRLightConeDirection], _IRAlgebraSpace],
    Infinity];
  coordinates[x_, numericOnly_] := With[{decomposition = loopScalarVectorTerms[x, momenta]},
    If[FailureQ[decomposition] ||
        ! AllTrue[decomposition[[All, 1]], MemberQ[momenta, #] &] ||
        ! AllTrue[decomposition[[All, 2]],
          If[numericOnly, NumericQ[#], FreeQ[#, Alternatives @@ momenta]] &], $Failed,
      Lookup[Association[Rule @@@ decomposition], momenta, 0]]];
  target = coordinates[argument, False];
  rows = DeleteCases[coordinates[#, False] & /@ causal, $Failed];
  If[target === $Failed || rows === {} || AllTrue[target, # == 0 &], Return[0]];
  assumptions = loopScalarRelevantAssumptions[{target, rows}, source];
  nonnegativeQ[value_] := TrueQ@Quiet@Check[
    FullSimplify[value >= 0,
      Assumptions -> loopScalarRelevantAssumptions[value, source]],
    False
  ];
  (* Redundant cut-momentum rows admit many representations.  LinearSolve on
     the full rectangular system may select a negative one even when the
     denominator is the manifest convex combination of two cut momenta.
     Enumerate independent row subsets and accept an exact non-negative
     representation under the parameter assumptions. *)
  representationQ[rowSet_List, t_List] := Module[{selected = rows[[rowSet]]},
    solution = Quiet@Check[LinearSolve[Transpose[selected], t], $Failed];
    solution =!= $Failed && VectorQ[solution] &&
      FreeQ[solution, _C] &&
      TrueQ@Quiet@Check[
        FullSimplify[Transpose[selected].solution == t,
          Assumptions -> assumptions],
        False
      ] && AllTrue[solution, nonnegativeQ]
  ];
  subsetRepresentationQ[size_Integer, t_List] := Module[{search},
    search[start_Integer, chosen_List] := If[
      Length[chosen] === size,
      representationQ[chosen, t],
      AnyTrue[
        Range[start, Length[rows] - (size - Length[chosen]) + 1],
        search[# + 1, Append[chosen, #]] &
      ]
    ];
    search[1, {}]
  ];
  findRepresentationQ[t_List] :=
    representationQ[Range[Length[rows]], t] ||
      AnyTrue[
        Range[Min[Length[target], Length[rows]]],
        subsetRepresentationQ[#, t] &
      ];
  (* Future-causal positive-energy vectors form a pointed cone.  Since target
     is nonzero, finding one orientation excludes the opposite orientation. *)
  If[findRepresentationQ[target], Return[1, Module]];
  If[findRepresentationQ[-target], Return[-1, Module]];
  If[! AllTrue[Flatten[{target, rows}], NumericQ], Return[0, Module]];
  alpha = Array[Unique["EFTrix`Private`ibpa$", {Temporary}] &, Length[rows]];
  feasibleQ[t_List] := With[
    {equations = MapThread[Equal, {Transpose[rows].alpha, t}]},
    ! MemberQ[equations, False] &&
      FindInstance[Join[DeleteCases[equations, True], Thread[alpha >= 0]],
        alpha, Reals] =!= {}];
  positive = feasibleQ[target];
  negative = feasibleQ[-target];
  Which[positive && ! negative, 1, negative && ! positive, -1, True, 0]
];

loopScalarCutSupportLinearSignDefiniteQ[
  base_, loops_List, cutMomenta_List, source_Association
] := loopScalarCutSupportLinearOrientation[
  base, loops, cutMomenta, source
] =!= 0;

loopScalarCutSupportOrientation[
  base_, loops_List, cutMomenta_List, source_Association
] := Module[{records, pairs, uVariables, polynomial, rules, coefficients,
    coordinateNonNegativeQ, orientation},
  orientation = loopScalarCutSupportLinearOrientation[
    base, loops, cutMomenta, source
  ];
  If[orientation =!= 0, Return[orientation]];
  If[! SubsetQ[cutMomenta, Select[loops, ! FreeQ[base, #] &]], Return[0]];
  records = <|"Primitive" -> #, "Scale" -> 1,
      "BackendMomentum" -> Unique["EFTrix`Private`ibps$", {Temporary}]|> & /@
    DeleteDuplicates@Cases[base, momentum_IRMomentum /; ! MemberQ[loops, momentum], Infinity];
  pairs = loopScalarLoopLoopPairs[Length[loops]];
  uVariables = Array[Unique["EFTrix`Private`ibps$", {Temporary}] &,
    loopScalarScalarCoordinateCount[loops, records]];
  polynomial = loopScalarScalarBaseToU[base, loops, records, uVariables];
  If[FailureQ[polynomial], Return[0]];
  rules = Quiet@Check[CoefficientRules[Expand[polynomial], uVariables], $Failed];
  If[rules === $Failed || rules === {} || ! AllTrue[rules[[All, 1]], Total[#] === 1 &],
    Return[0]];
  coordinateNonNegativeQ[index_] := If[index <= Length[pairs],
    SubsetQ[cutMomenta, loops[[pairs[[index]]]]],
    With[{offset = index - Length[pairs] - 1},
      MemberQ[cutMomenta, loops[[Quotient[offset, Length[records]] + 1]]] &&
        MatchQ[records[[Mod[offset, Length[records]] + 1, "Primitive"]],
          IRMomentum[_IRLightConeDirection, _IRAlgebraSpace]]]];
  coefficients = rules[[All, 2]];
  If[! AllTrue[rules[[All, 1]],
      coordinateNonNegativeQ[First@FirstPosition[#, 1]] &],
    Return[0]
  ];
  Which[
    AllTrue[coefficients, loopScalarPositiveUnderAssumptionsQ[#, source] &], 1,
    AllTrue[coefficients, loopScalarPositiveUnderAssumptionsQ[-#, source] &], -1,
    True, 0
  ]
];

loopScalarCutSupportSignDefiniteQ[
  base_, loops_List, cutMomenta_List, source_Association
] := loopScalarCutSupportOrientation[
  base, loops, cutMomenta, source
] =!= 0;

(* Return the actual affine scalar D represented by a denominator object.  The
   propagator heads themselves are inverse powers of D and therefore cannot be
   used as the base of an Euler/Feynman interpolation. *)
loopScalarDenominatorIRPolynomial[
  IRScalarPropagatorDenominator[denominator_, 1, _IRPolePrescription]
] := denominator;
loopScalarDenominatorIRPolynomial[
  propagator : IRPropagatorDenominator[
    momentum_, mass_, 1, _IRPolePrescription
  ]
] := Module[{spaces},
  spaces = DeleteDuplicates@Join[
    Cases[momentum, IRMomentum[_, space_] :> space, {0, Infinity}],
    Cases[momentum, IRExternalVector[_, space_, _Association] :> space,
      {0, Infinity}]
  ];
  If[Length[spaces] =!= 1,
    Return[loopScalarFailure[
      "IBPProjectionPropagatorSpaceUnavailable",
      <|"Propagator" -> HoldForm[propagator]|>
    ]]
  ];
  loopScalarSum[{
    IRScalarProduct[First[spaces], momentum, momentum],
    loopScalarProduct[{IRScalar[-1], IRPower[mass, IRScalar[2]]}]
  }]
];
loopScalarDenominatorIRPolynomial[base_] := base;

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
   denominatorPower, polynomial, rawUPolynomial, irUPolynomialBase,
   algebraicDenominator, nestedPower, cutSupportOrientation},
  basePower = coefficientDomainToOrdinary[exponent];
  If[MissingQ[basePower] || IntegerQ[basePower] ||
      loopScalarContainsLoopQ[exponent, loops],
    Return[loopScalarInapplicable[
      "IBPProjectionSymbolicPowerExponentUnsupported",
      <|"Power" -> HoldForm[power]|>
    ]]
  ];
  factors = loopScalarTopFactors[base];
  independent = Select[factors, ! loopScalarContainsLoopQ[#, loops] &];
  dependent = Select[factors, loopScalarContainsLoopQ[#, loops] &];
  If[Length[dependent] =!= 1,
    Return[loopScalarInapplicable[
      "IBPProjectionSymbolicPowerSingleDenominatorRequired",
      <|"Power" -> HoldForm[power],
        "LoopDependentBaseFactors" -> HoldForm[dependent]|>
    ]]
  ];
  external = coefficientDomainToOrdinary[loopScalarProduct[independent]];
  If[MissingQ[external] ||
      ! loopScalarPositiveUnderAssumptionsQ[external, source],
    Return[loopScalarInapplicable[
      "IBPProjectionSymbolicPowerPositiveScaleRequired",
      <|"Power" -> HoldForm[power], "Scale" -> HoldForm[external]|>
    ]]
  ];
  Which[
    MatchQ[First[dependent],
      IRPropagatorDenominator[_, _, 1, IRPolePrescription[0]] |
      IRScalarPropagatorDenominator[_, 1, IRPolePrescription[0]]],
      denominator = First[dependent]; denominatorPower = -1;
      algebraicDenominator = loopScalarDenominatorIRPolynomial[denominator],
    MatchQ[First[dependent], IRPower[_, _]],
      nestedPower = coefficientDomainToOrdinary[First[dependent][[2]]];
      If[nestedPower =!= -1,
        Return[loopScalarInapplicable[
          "IBPProjectionSymbolicPowerAffineBaseRequired",
          <|"Power" -> HoldForm[power]|>
        ]]
      ];
      denominator = First[dependent][[1]];
      If[MatchQ[denominator,
          IRPropagatorDenominator[_, _, 1, IRPolePrescription[0]] |
          IRScalarPropagatorDenominator[_, 1, IRPolePrescription[0]]],
        denominatorPower = 1;
        algebraicDenominator = loopScalarDenominatorIRPolynomial[denominator],
        denominatorPower = -1;
        algebraicDenominator = denominator
      ],
    MatchQ[First[dependent],
      IRTensor[_, _List, _List,
        KeyValuePattern["AlgebraRole" -> ("LinearDenominator" | "ScalarDenominator")]]],
      If[loopScalarDenominatorPrescription[First[dependent]] =!= 0,
        Return[loopScalarInapplicable[
          "IBPProjectionSymbolicPowerZeroPrescriptionRequired",
          <|"Power" -> HoldForm[power]|>
        ]]
      ];
      denominator = First[dependent]; denominatorPower = 1;
      algebraicDenominator = denominator,
    True,
      denominator = First[dependent]; denominatorPower = 1;
      algebraicDenominator = denominator
  ];
  If[FailureQ[algebraicDenominator], Return[algebraicDenominator]];
  polynomial = loopScalarScalarBaseToU[
    algebraicDenominator, loops, externalRecords, uVariables
  ];
  If[FailureQ[polynomial], Return[polynomial]];
  cutSupportOrientation = loopScalarCutSupportOrientation[
    algebraicDenominator, loops, cutMomenta, source
  ];
  If[cutSupportOrientation === 0,
    Return[loopScalarInapplicable[
      "IBPProjectionSymbolicPowerCutSupportRequired",
      <|"Power" -> HoldForm[power],
        "Denominator" -> HoldForm[denominator],
        "UPolynomial" -> polynomial,
        "Assumptions" -> loopScalarParameterAssumptions[source]|>
    ]]
  ];
  rawUPolynomial = Together[
    If[denominatorPower === -1, polynomial/external, external polynomial]
  ] // Expand;
  irUPolynomialBase = If[
    denominatorPower === -1,
    loopScalarProduct[{
      algebraicDenominator,
      IRPower[IRScalar[external], IRScalar[-1]]
    }],
    loopScalarProduct[{IRScalar[external], algebraicDenominator}]
  ];
  <|
    "Expression" -> power,
    "BasePower" -> Expand[-denominatorPower basePower],
    "RawUPolynomial" -> rawUPolynomial,
    "IRUPolynomialBase" -> irUPolynomialBase,
    "SourceBase" -> denominator,
    "CutSupportOrientation" -> cutSupportOrientation
  |>
];

loopScalarSymbolicPowerKey[expression_, loopSpec_] := Module[{loops},
  loops = loopScalarLoopList[loopSpec];
  Sort@DeleteDuplicates@Cases[
    expression,
    power : IRPower[base_, exponent_] /; Module[
        {value = coefficientDomainToOrdinary[exponent]},
        ! MissingQ[value] && ! IntegerQ[value] &&
          loopScalarContainsLoopQ[base, loops]
      ] :> power,
    {0, Infinity}
  ]
];

(* Combine exactly two dependent, prescription-free symbolic-power lines by
   the Euler/Feynman identity in its initial convergence domain.  The returned
   parameter integral remains an explicit outer operation after IBP; no series
   expansion or endpoint limit is taken here. *)
loopScalarParameterizeDependentSymbolicPowers[
  expression_, loopSpec_, externalRecords_List, uVariables_List,
  source_Association, cutMomenta_List : {}, parameterSpec_ : Automatic
] := Module[
  {loops, symbolicPowers, symbolicData, failure, dependency, factors,
   positions, parameter, first, second, a, b, totalPower, combinedBase,
   weight, transformed, binding},
  loops = loopScalarLoopList[loopSpec];
  symbolicPowers = loopScalarSymbolicPowerKey[expression, loops];
  If[Length[symbolicPowers] =!= 2,
    Return[<|
      "LoopIntegrand" -> expression,
      "ParameterIntegral" -> None,
      "ParameterDimensions" -> <||>,
      "Assumptions" -> {},
      "SymbolicPowerData" -> {}
    |>, Module]
  ];
  symbolicData = loopScalarSymbolicPowerData[
      #, loops, cutMomenta, externalRecords, uVariables, source
    ] & /@ symbolicPowers;
  failure = SelectFirst[symbolicData, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  dependency = polynomialAffineDependencyData[
    Lookup[symbolicData, "RawUPolynomial"], uVariables
  ];
  If[FailureQ[dependency], Return[dependency, Module]];
  If[dependency["Rank"] === Length[symbolicData],
    Return[<|
      "LoopIntegrand" -> expression,
      "ParameterIntegral" -> None,
      "ParameterDimensions" -> <||>,
      "Assumptions" -> {},
      "SymbolicPowerData" -> {}
    |>, Module]
  ];
  factors = loopScalarTopFactors[expression];
  positions = FirstPosition[factors, #, Missing["NotFound"], {1}] & /@
    symbolicPowers;
  If[AnyTrue[positions, MissingQ] || First[positions] === Last[positions],
    Return[loopScalarFailure[
      "IBPProjectionSymbolicPowerProductRequired",
      <|"SymbolicPowers" -> HoldForm[symbolicPowers]|>
    ], Module]
  ];
  parameter = If[parameterSpec === Automatic,
    Unique["EFTrix`Private`ibpx$", {Temporary}], parameterSpec];
  If[! MatchQ[parameter, _Symbol],
    Return[loopScalarFailure[
      "IBPProjectionFeynmanParameterSymbolRequired",
      <|"Parameter" -> HoldForm[parameter]|>
    ], Module]
  ];
  first = symbolicData[[1]];
  second = symbolicData[[2]];
  If[first["CutSupportOrientation"] =!= second["CutSupportOrientation"],
    Return[loopScalarFailure[
      "IBPProjectionFeynmanParameterCommonPhaseRequired",
      <|"Orientations" -> Lookup[
        symbolicData, "CutSupportOrientation", 0
      ]|>
    ], Module]
  ];
  a = first["BasePower"];
  b = second["BasePower"];
  totalPower = Expand[a + b];
  If[IntegerQ[totalPower] && totalPower <= 0,
    Return[loopScalarFailure[
      "IBPProjectionFeynmanParameterConvergenceDomainEmpty",
      <|"Powers" -> {a, b}, "TotalPower" -> totalPower|>
    ], Module]
  ];
  combinedBase = loopScalarSum[{
    loopScalarProduct[{IRScalar[parameter], first["IRUPolynomialBase"]}],
    loopScalarProduct[{
      IRScalar[1 - parameter], second["IRUPolynomialBase"]
    }]
  }];
  weight = Gamma[totalPower]/(Gamma[a] Gamma[b]) *
    parameter^(a - 1) (1 - parameter)^(b - 1);
  transformed = loopScalarProduct@Join[
    Delete[factors, List /@ Sort[First /@ positions]],
    {
      IRScalar[weight],
      IRPower[combinedBase, IRScalar[-totalPower]]
    }
  ];
  binding = <|
    "Variables" -> {parameter},
    "Domains" -> {{0, 1}},
    "Properties" -> <|
      "VariableDimensions" -> {0},
      "Measure" -> "Lebesgue",
      "ConvergenceConditions" -> {Re[a] > 0, Re[b] > 0},
      "AnalyticContinuation" -> "MeromorphicContinuationFromConvergenceDomain"
    |>
  |>;
  <|
    "LoopIntegrand" -> transformed,
    "ParameterIntegral" -> binding,
    "ParameterDimensions" -> <|parameter -> 0|>,
    "Assumptions" -> {0 < parameter < 1},
    "SymbolicPowerData" -> {<|
      "Expression" -> IRPower[combinedBase, IRScalar[-totalPower]],
      "BasePower" -> totalPower,
      "RawUPolynomial" -> Expand[
        parameter first["RawUPolynomial"] +
          (1 - parameter) second["RawUPolynomial"]
      ],
      "IRUPolynomialBase" -> combinedBase,
      "SourceBase" -> combinedBase,
      "CutSupportOrientation" -> first["CutSupportOrientation"]
    |>}
  |>
];

loopScalarDenominatorRecords[
  loopIntegrand_, loopSpec_, loopSymbolSpec_, externalRecords_List,
  uVariables_List, source_Association, cutBases_List : {}, cutMomenta_List : {},
  precomputedSymbolicData_List : {}
] := Module[
  {loops, loopSymbols, symbolicPowers, symbolicData, scanIntegrand,
   explicit, powered, bases, inputs, problemBasis, records, failure,
   rawUPolynomial, uPolynomial, coefficientRules, coefficients,
   normalizationFactor, prescription, normalizationPositive, groups, conflict,
   branchConditions, orientationTarget, orientation, base, symbolicSources,
   canonicalRecords, record, match, cutSupportOrientation,
   normalizationOrientation},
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
  symbolicData = Map[
    Function[power,
      With[{known = SelectFirst[
          precomputedSymbolicData,
          SameQ[Lookup[#, "Expression", Missing["NotSpecified"]], power] &,
          Missing["NotFound"]
        ]},
        If[AssociationQ[known], known,
          loopScalarSymbolicPowerData[
            power, loops, cutMomenta, externalRecords, uVariables, source
          ]
        ]
      ]
    ],
    symbolicPowers
  ];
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
    Return[loopScalarInapplicable["IBPProjectionLoopDenominatorRequired"]]
  ];
  inputs = Join[
    (<|"SourceBase" -> #, "SymbolicSources" -> {}|> &) /@ bases,
    Map[
      <|
        "SourceBase" -> #["SourceBase"],
        "RawUPolynomial" -> #["RawUPolynomial"],
        "Prescription" -> 0,
        "CutSupportOrientation" -> Lookup[#, "CutSupportOrientation", 0],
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
        Return[loopScalarInapplicable[
          "IBPProjectionNonPolynomialDenominator",
          <|"Denominator" -> HoldForm[base], "UPolynomial" -> rawUPolynomial|>
        ], Module]
      ];
      coefficientRules = Quiet@Check[CoefficientRules[rawUPolynomial, uVariables], $Failed];
      If[
        coefficientRules === $Failed || coefficientRules === {} ||
          Max[Total /@ (First /@ coefficientRules)] > 1,
        Return[loopScalarInapplicable[
          "IBPProjectionNonAffineScalarProductDenominator",
          <|"Denominator" -> HoldForm[base], "UPolynomial" -> rawUPolynomial|>
        ], Module]
      ];
      prescription = Lookup[
        input, "Prescription", loopScalarDenominatorPrescription[base]
      ];
      cutSupportOrientation = Lookup[
        input,
        "CutSupportOrientation",
        loopScalarCutSupportOrientation[base, loops, cutMomenta, source]
      ];
      If[prescription === None && cutSupportOrientation =!= 0,
        prescription = 0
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
      normalizationFactor = If[MemberQ[cutBases,base],1,If[
        MatchQ[prescription, 0 | None],
        loopScalarUnprescribedNormalizationFactor[
          rawUPolynomial, coefficients, uVariables, source
        ],
        loopScalarPrescribedNormalizationFactor[
          rawUPolynomial, coefficients, uVariables, source
        ]
      ]];
      If[MissingQ[normalizationFactor] || TrueQ[normalizationFactor === 0],
        Return[loopScalarFailure[
          "IBPProjectionZeroDenominatorCoordinate",
          <|"Denominator" -> HoldForm[base]|>
        ], Module]
      ];
      normalizationOrientation = Which[
        loopScalarPositiveUnderAssumptionsQ[normalizationFactor, source], 1,
        loopScalarPositiveUnderAssumptionsQ[-normalizationFactor, source], -1,
        True, 0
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
          {Greater[normalizationFactor, 0]},
        True,
          {Unequal[normalizationFactor, 0]}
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
        "CutSupportOrientation" ->
          orientation normalizationOrientation cutSupportOrientation,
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
  (* Integer-power uncut lines related by U -> -U are one algebraic line.
     For an explicit nonzero i0 the prescription reverses with the polynomial;
     for zero or undeclared prescription it is unchanged.  Canonicalize before
     boundary-value expansion so an undeclared line and its opposite do not
     acquire two independent artificial boundary weights. *)
  canonicalRecords = {};
  Do[
    match = If[
      TrueQ[Lookup[record, "CutQ", False]] ||
        Lookup[record, "SymbolicSources", {}] =!= {},
      Missing["NotFound"],
      SelectFirst[
        canonicalRecords,
        ! TrueQ[Lookup[#, "CutQ", False]] &&
          Lookup[#, "SymbolicSources", {}] === {} &&
          #["Prescription"] === Switch[
            record["Prescription"],
            1 | -1, -record["Prescription"],
            0 | None, record["Prescription"],
            _, Missing["Unsupported"]
          ] &&
          TrueQ[Expand[#["UPolynomial"] + record["UPolynomial"]] === 0] &,
        Missing["NotFound"]
      ]
    ];
    If[AssociationQ[match],
      record = Join[record, <|
        "NormalizationFactor" -> -record["NormalizationFactor"],
        "UPolynomial" -> Expand[-record["UPolynomial"]],
        "ProblemPolynomial" -> Expand[-record["ProblemPolynomial"]],
        "CutSupportOrientation" -> -Lookup[
          record, "CutSupportOrientation", 0
        ],
        "Prescription" -> Switch[
          record["Prescription"],
          1 | -1, -record["Prescription"],
          _, record["Prescription"]
        ]
      |>]
    ];
    AppendTo[canonicalRecords, record],
    {record, records}
  ];
  records = canonicalRecords;
  (* A sum may contain distinct boundary values of the same polynomial.
     Whether they conflict is a property of each multiplicative term. *)
  groups = GatherBy[records,
    {#["UPolynomial"], #["Prescription"], #["CutQ"]} &];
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
        Return[loopScalarInapplicable[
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
      loopScalarInapplicable[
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
  {declarations, pairs, dimension, binding, bindingData},
  declarations = loopScalarParameterDeclarations[source];
  binding = Lookup[Lookup[source, "Regulators", <||>], "Binding", None];
  bindingData = If[
    MatchQ[binding, RapidityRegulatorBinding[_, _Association]],
    binding[[2]],
    <||>
  ];
  pairs = Map[
    Function[parameter,
      dimension = If[
        SameQ[parameter, Lookup[bindingData, "Scale", Missing["NotSpecified"]]],
        Lookup[bindingData, "ScaleMassDimension", $Failed],
        Quiet@Check[
          algebraMassDimension[IRScalar[parameter], declarations],
          $Failed
        ]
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
    Return[loopScalarInapplicable[
      "FullDimensionalIntegrationVariablesRequired",
      <|"IntegrationVariables" -> variables|>
    ]]
  ];
  invalidRecord = SelectFirst[variables,
    Lookup[#, "Domain", None] =!= "Full" ||
      ! SameQ[Lookup[#, "Dimension", None], integration["Dimension"]] &,
    Missing["NotFound"]];
  If[! MissingQ[invalidRecord],
    Return[loopScalarInapplicable[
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
    Return[loopScalarInapplicable[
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
    Return[loopScalarInapplicable["CovariantCutZeroKernelRequiresDomainHandling"]]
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
      ! AllTrue[Join[shells, thetas, measures],
        loopScalarBranchOccurrenceBounds[expression, #] === {1, 1} &] ||
      Complement[Cases[allShells, IROnShellDelta[q_, _] /; loopScalarContainsLoopQ[q, loops]],
        shells] =!= {} ||
      Complement[Cases[expression, IRPositiveEnergyTheta[q_] /; loopScalarContainsLoopQ[q, loops],
        Infinity], thetas] =!= {},
    Return[loopScalarInapplicable[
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
    Return[loopScalarInapplicable["CovariantCutExternalConstraintRequired"]]
  ];
  factors = loopScalarFactorLoopPart[transformed, loops];
  If[FailureQ[factors], Return[factors]];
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
    Return[loopScalarInapplicable[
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
    Return[loopScalarInapplicable[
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
    Return[loopScalarInapplicable[
      "UndeclaredVirtualSpectatorMomentaNotSupported",
      <|"LoopMomenta" -> loops,
        "UndeclaredVirtualMomenta" -> unresolvedSpectators|>
    ]]
  ];
  If[integration["DeclaredSubintegrals"] =!= {} ||
      ! FreeQ[data["Expression"], _IRDeclaredIntegral],
    Return[loopScalarInapplicable[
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
    Return[loopScalarInapplicable[
      "ExternalSemanticsDependOnVirtualLoop",
      <|"LoopMomenta" -> loops|>
    ]]
  ];
  factors = loopScalarFactorLoopPart[data["Expression"], loops];
  If[FailureQ[factors], Return[factors]];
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
