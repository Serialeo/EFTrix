(* Exact ordinary radial rational normal form in t=r^2.
   This layer performs only algebra on prescription-free radial factors.  It
   does not evaluate Hankel integrals and never removes a nonzero i0
   prescription. *)

ClearAll[
  radialRationalFailure,
  radialRationalOrdinary,
  radialRationalLowestPolynomialPower,
  radialRationalBranchConditions,
  radialRationalTKernelData,
  radialRationalPolynomialPieces,
  radialRationalPieceExpression,
  radialRationalPieceData,
  radialRationalNormalForm
];

radialRationalFailure[tag_, data_Association : <||>] := Failure[tag, data];

radialRationalOrdinary[expression_] := Module[{prepared, ordinary},
  prepared = canonicalizeIR[expression] /. {
    IRScalarPropagatorDenominator[
      scalar_, power_Integer?Positive, IRPolePrescription[0]
    ] :> IRPower[scalar, IRScalar[-power]],
    IRTensor[
      "EikonalScalarDenominator",
      {},
      {scalar_, IRPolePrescription[0]},
      _Association
    ] :> scalar
  };
  If[
    ! FreeQ[
      prepared,
      IRPolePrescription[value_Integer] /; value =!= 0
    ],
    Return[radialRationalFailure[
      "PrescribedRadialFactorOutsideRationalNormalForm",
      <|"Expression" -> HoldForm[expression]|>
    ], Module]
  ];
  ordinary = Quiet@Check[
    coefficientDomainToOrdinary[prepared],
    Missing["Unsupported"]
  ];
  If[
    MissingQ[ordinary] || ! FreeQ[ordinary, _Real],
    radialRationalFailure[
      "ExactOrdinaryRadialRationalExpressionRequired",
      <|"Expression" -> HoldForm[expression]|>
    ],
    ordinary
  ]
];

radialRationalLowestPolynomialPower[polynomial_, variable_Symbol] := Module[
  {rules, powers},
  If[TrueQ[polynomial === 0],
    Return[radialRationalFailure[
      "NonzeroRadialRationalPolynomialRequired"
    ], Module]
  ];
  rules = Quiet@Check[
    CoefficientRules[Expand[polynomial], {variable}],
    $Failed
  ];
  If[rules === $Failed || rules === {},
    Return[radialRationalFailure[
      "RadialRationalPolynomialCoefficientExtractionFailed",
      <|"Polynomial" -> polynomial|>
    ], Module]
  ];
  powers = First /@ (First /@ rules);
  Min[powers]
];

radialRationalBranchConditions[expressions_List] := Module[
  {denominators, factorData, factors},
  denominators = DeleteDuplicates@DeleteCases[
    Quiet@Check[Denominator[Together[#]], 1] & /@ expressions,
    denominator_ /; NumericQ[denominator] || TrueQ[denominator === 1] ||
      TrueQ[denominator === -1]
  ];
  factorData = Map[
    Function[denominator,
      With[{list = Quiet@Check[FactorList[denominator], $Failed]},
        If[
          list === $Failed,
          {denominator},
          Select[First /@ Rest[list], ! NumericQ[#] &]
        ]
      ]
    ],
    denominators
  ];
  factors = DeleteDuplicates[Flatten[factorData, 1]];
  (<|
      "Condition" -> "NonzeroRadialRationalNormalization",
      "Expression" -> #
    |> &) /@ factors
];

radialRationalTKernelData[
  expression_, radial_, radialPowerOffset_Integer
] := Module[
  {ordinaryRadial, ordinary, sourceOrdinary, variable, mapped, numerator,
   denominator, numeratorOrder, denominatorOrder, reconstruction},
  ordinary = radialRationalOrdinary[expression /. radial -> ordinaryRadial];
  If[FailureQ[ordinary], Return[ordinary, Module]];
  sourceOrdinary = Quiet@Check[
    Cancel[Together[ordinary ordinaryRadial^(2 radialPowerOffset)]],
    $Failed
  ];
  If[sourceOrdinary === $Failed,
    Return[radialRationalFailure[
      "RadialRationalSourceNormalizationFailed"
    ], Module]
  ];
  mapped = Quiet@Check[
    Cancel@Together[
      (ordinary /. ordinaryRadial -> Sqrt[variable]) variable^radialPowerOffset
    ],
    $Failed
  ];
  If[mapped === $Failed,
    Return[radialRationalFailure["RadialSquareCoordinateMapFailed"], Module]];
  If[
    ! FreeQ[mapped, radial] ||
      ! PolynomialQ[Numerator[mapped], variable] ||
      ! PolynomialQ[Denominator[mapped], variable],
    Return[radialRationalFailure[
      "EvenRationalRadialDependenceRequired",
      <|"Expression" -> HoldForm[expression],
        "RadialPowerOffset" -> radialPowerOffset|>
    ], Module]
  ];
  reconstruction = Quiet@Check[
    Cancel[Together[(mapped /. variable -> ordinaryRadial^2) - sourceOrdinary]],
    $Failed
  ];
  If[reconstruction === $Failed || reconstruction =!= 0,
    Return[radialRationalFailure[
      "RadialSquareCoordinateReconstructionFailed",
      <|"Residual" -> reconstruction|>
    ], Module]
  ];
  numerator = Numerator[mapped];
  denominator = Denominator[mapped];
  numeratorOrder = radialRationalLowestPolynomialPower[numerator, variable];
  If[FailureQ[numeratorOrder], Return[numeratorOrder, Module]];
  denominatorOrder = radialRationalLowestPolynomialPower[denominator, variable];
  If[FailureQ[denominatorOrder], Return[denominatorOrder, Module]];
  <|
    "Variable" -> variable,
    "TExpression" -> mapped,
    "RadialPowerOffset" -> radialPowerOffset,
    "TValuation" -> numeratorOrder - denominatorOrder,
    "SourceReconstructionResidual" -> reconstruction
  |>
];

radialRationalPolynomialPieces[polynomial_, variable_Symbol] := Module[
  {rules},
  rules = Quiet@Check[
    CoefficientRules[Expand[polynomial], {variable}],
    $Failed
  ];
  If[rules === $Failed,
    Return[radialRationalFailure[
      "RadialPolynomialPieceExtractionFailed",
      <|"Polynomial" -> polynomial|>
    ], Module]
  ];
  Map[
    Function[rule,
      <|
        "Kind" -> "Polynomial",
        "Power" -> First[First[rule]],
        "Coefficient" -> Last[rule],
        "BranchConditions" -> radialRationalBranchConditions[{Last[rule]}]
      |>
    ],
    rules
  ]
];

radialRationalPieceExpression[piece_Association, variable_Symbol] := Switch[
  piece["Kind"],
  "Polynomial",
    piece["Coefficient"] variable^piece["Power"],
  "Homogeneous",
    piece["Coefficient"] variable^(-piece["Power"]),
  "Affine",
    piece["Coefficient"] *
      (variable + piece["MassSquared"])^(-piece["Power"]),
  _,
    $Failed
];

radialRationalPieceData[term_, variable_Symbol] := Module[
  {together, numerator, denominator, factors, tFactors, independentFactors,
   independentDenominator, affine, power, leading, constant, coefficient,
   massSquared, reconstruction, branchConditions},
  together = Quiet@Check[Cancel[Together[term]], $Failed];
  If[together === $Failed,
    Return[radialRationalFailure[
      "RadialPartialFractionTermNormalizationFailed",
      <|"Term" -> term|>
    ], Module]
  ];
  If[PolynomialQ[together, variable],
    Return[radialRationalPolynomialPieces[together, variable], Module]
  ];
  numerator = Numerator[together];
  denominator = Denominator[together];
  If[
    ! PolynomialQ[numerator, variable] ||
      ! PolynomialQ[denominator, variable],
    Return[radialRationalFailure[
      "RationalRadialPartialFractionTermRequired",
      <|"Term" -> term|>
    ], Module]
  ];
  factors = Quiet@Check[FactorList[denominator], $Failed];
  If[factors === $Failed || factors === {},
    Return[radialRationalFailure[
      "RadialPartialFractionDenominatorFactorizationFailed",
      <|"Denominator" -> denominator|>
    ], Module]
  ];
  tFactors = Select[Rest[factors], ! FreeQ[First[#], variable] &];
  independentFactors = Select[Rest[factors], FreeQ[First[#], variable] &];
  If[Length[tFactors] =!= 1,
    Return[radialRationalFailure[
      "SingleAffineRadialPartialFractionDenominatorRequired",
      <|"Term" -> term, "VariableFactors" -> tFactors|>
    ], Module]
  ];
  {affine, power} = First[tFactors];
  If[
    ! IntegerQ[power] || power <= 0 ||
      Exponent[affine, variable] =!= 1,
    Return[radialRationalFailure[
      "AffineRadialPartialFractionDenominatorRequired",
      <|"Term" -> term, "Factor" -> affine, "Power" -> power|>
    ], Module]
  ];
  leading = Together[Coefficient[affine, variable]];
  constant = Together[affine /. variable -> 0];
  If[TrueQ[leading === 0] || ! FreeQ[{leading, constant}, variable],
    Return[radialRationalFailure[
      "NondegenerateAffineRadialPartialFractionRequired",
      <|"Factor" -> affine|>
    ], Module]
  ];
  independentDenominator = Together[
    First[factors][[1]] *
      Times @@ (Power[First[#], Last[#]] & /@ independentFactors)
  ];
  coefficient = Quiet@Check[
    Cancel[Together[numerator/(independentDenominator leading^power)]],
    $Failed
  ];
  If[coefficient === $Failed || ! FreeQ[coefficient, variable],
    Return[radialRationalFailure[
      "RadialPartialFractionCoefficientExtractionFailed",
      <|"Term" -> term|>
    ], Module]
  ];
  massSquared = Quiet@Check[Cancel[Together[constant/leading]], $Failed];
  If[massSquared === $Failed || ! FreeQ[massSquared, variable],
    Return[radialRationalFailure[
      "RadialPartialFractionMassRatioFailed",
      <|"Factor" -> affine|>
    ], Module]
  ];
  branchConditions = radialRationalBranchConditions[
    {coefficient, massSquared, leading}
  ];
  reconstruction = Quiet@Check[
    Cancel@Together[
      together - If[
        TrueQ[massSquared === 0],
        coefficient variable^(-power),
        coefficient (variable + massSquared)^(-power)
      ]
    ],
    $Failed
  ];
  If[reconstruction === $Failed || reconstruction =!= 0,
    Return[radialRationalFailure[
      "RadialPartialFractionTermReconstructionFailed",
      <|"Residual" -> reconstruction|>
    ], Module]
  ];
  <|
    "Kind" -> If[TrueQ[massSquared === 0], "Homogeneous", "Affine"],
    "Power" -> power,
    "Coefficient" -> coefficient,
    "AffineLeadingCoefficient" -> leading,
    "MassSquared" -> massSquared,
    "BranchConditions" -> branchConditions
  |>
];

radialRationalNormalForm[expression_, variable_Symbol] := Module[
  {source, partialFraction, terms, parsed, failure, pieces,
   reconstruction, branchConditions},
  source = Quiet@Check[Cancel[Together[expression]], $Failed];
  If[
    source === $Failed ||
      ! PolynomialQ[Numerator[source], variable] ||
      ! PolynomialQ[Denominator[source], variable],
    Return[radialRationalFailure[
      "UnivariateRadialRationalFunctionRequired",
      <|"Expression" -> expression|>
    ], Module]
  ];
  partialFraction = Quiet@Check[Apart[source, variable], $Failed];
  If[partialFraction === $Failed,
    Return[radialRationalFailure[
      "RadialPartialFractionDecompositionFailed",
      <|"Expression" -> source|>
    ], Module]
  ];
  terms = If[Head[partialFraction] === Plus, List @@ partialFraction, {partialFraction}];
  parsed = radialRationalPieceData[#, variable] & /@ terms;
  failure = SelectFirst[parsed, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  pieces = Join @@ Map[If[ListQ[#], #, {#}] &, parsed];
  pieces = Select[pieces, ! TrueQ[Together[#["Coefficient"]] === 0] &];
  If[pieces === {},
    Return[radialRationalFailure[
      "NonzeroRadialRationalNormalFormRequired"
    ], Module]
  ];
  reconstruction = Quiet@Check[
    Cancel@Together[
      source - Total[radialRationalPieceExpression[#, variable] & /@ pieces]
    ],
    $Failed
  ];
  If[reconstruction === $Failed || reconstruction =!= 0,
    Return[radialRationalFailure[
      "RadialRationalNormalFormReconstructionFailed",
      <|"Residual" -> reconstruction|>
    ], Module]
  ];
  branchConditions = DeleteDuplicates@Flatten[
    Lookup[pieces, "BranchConditions", {}],
    1
  ];
  <|
    "Pieces" -> pieces,
    "BranchConditions" -> branchConditions,
    "ReconstructionResidual" -> reconstruction
  |>
];
