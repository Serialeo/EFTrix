(* Exact coefficient-domain classification.
   Classification inspects the complete supplied expression.  Unknown IR
   factors make the input unsupported; they are never dropped to manufacture
   a rational coefficient. *)

ClearAll[
  coefficientDomainFailure,
  coefficientDomainDistributionalQ,
  coefficientDomainSpecialFunctionQ,
  coefficientDomainGeneralPowerQ,
  coefficientDomainAlgebraicQ,
  coefficientDomainInexactQ,
  coefficientDomainExplicitZeroDenominatorQ,
  coefficientDomainToOrdinary,
  coefficientDomainUserSymbols,
  coefficientDomainFeatureList,
  coefficientDomainPrimaryCategory,
  coefficientDomainRationalCoefficientQ,
  coefficientDomainRationalPolynomialQ,
  coefficientDomainRationalQ,
  ClassifyCoefficientDomain,
  integralTaskCoefficientVariables,
  integralTaskCoefficientParameters,
  ClassifyIntegralTaskCoefficientDomain
];

coefficientDomainFailure[tag_, data_Association] := Failure[tag, data];

coefficientDomainDistributionalQ[expression_] := ! FreeQ[
  expression,
  _IRDelta | _IRTheta | _IRCutPhaseSpaceFactor | _IROnShellDelta |
    _IRPositiveEnergyTheta | _IRCutStateConstraintDelta |
    _IRPlusDistribution |
    _IRFixedTransverseSupport
];

coefficientDomainSpecialFunctionQ[expression_] :=
  ! FreeQ[expression, _IRBesselJ | _IRBesselK | _IRGamma] ||
    ! FreeQ[
      HoldComplete[expression],
      _Gamma | _BesselJ | _BesselY | _HypergeometricPFQ | _PolyLog |
        _Zeta | _EllipticK | _EllipticE
    ];

coefficientDomainGeneralPowerQ[expression_] :=
  ! FreeQ[expression, _IRExp] ||
    ! FreeQ[HoldComplete[expression], _Exp | _Log | _Sin | _Cos | _Tan] ||
    ! FreeQ[
      HoldComplete[expression],
      IRPower[_, exponent_] /; Module[{value},
        value = Replace[exponent, IRScalar[x_] :> x];
        ! IntegerQ[value] && ! (
          MatchQ[value, _Rational] && Denominator[value] > 1
        )
      ]
    ];

coefficientDomainAlgebraicQ[expression_] :=
  ! FreeQ[HoldComplete[expression], _AlgebraicNumber | _Root] ||
    ! FreeQ[
      HoldComplete[expression],
      z_Complex /; FreeQ[HoldComplete[z], _Real]
    ] ||
    ! FreeQ[
      HoldComplete[expression],
      IRPower[_, exponent_] /; Module[{value},
        value = Replace[exponent, IRScalar[x_] :> x];
        MatchQ[value, _Rational] && Denominator[value] > 1
      ]
    ] ||
    ! FreeQ[
      HoldComplete[expression],
      Power[_, exponent_Rational] /; Denominator[exponent] > 1
    ];

coefficientDomainInexactQ[expression_] := ! FreeQ[
  HoldComplete[expression],
  _Real
];

coefficientDomainExplicitZeroDenominatorQ[expression_] :=
  ! FreeQ[
    HoldComplete[expression],
    IRPower[IRScalar[0], IRScalar[power_Integer?Negative]]
  ] || ! FreeQ[
    HoldComplete[expression],
    ComplexInfinity | _DirectedInfinity
  ];

coefficientDomainToOrdinary[IRScalar[value_]] := value;

coefficientDomainToOrdinary[IRSum[terms_List]] := Module[{converted},
  converted = coefficientDomainToOrdinary /@ terms;
  If[AnyTrue[converted, MissingQ], Missing["Unsupported"], Total[converted]]
];

coefficientDomainToOrdinary[IRProduct[factors_List]] := Module[{converted},
  converted = coefficientDomainToOrdinary /@ factors;
  If[AnyTrue[converted, MissingQ], Missing["Unsupported"], Times @@ converted]
];

coefficientDomainToOrdinary[IRPower[base_, exponent_]] := Module[
  {convertedBase, convertedExponent},
  convertedBase = coefficientDomainToOrdinary[base];
  convertedExponent = coefficientDomainToOrdinary[exponent];
  If[
    MissingQ[convertedBase] || MissingQ[convertedExponent],
    Missing["Unsupported"],
    If[
      TrueQ[convertedBase === 0] && IntegerQ[convertedExponent] &&
        TrueQ[convertedExponent < 0],
      Missing["ZeroDenominator"],
      Power[convertedBase, convertedExponent]
    ]
  ]
];

coefficientDomainToOrdinary[value_Plus] := Module[{converted},
  converted = coefficientDomainToOrdinary /@ (List @@ value);
  If[AnyTrue[converted, MissingQ], Missing["Unsupported"], Total[converted]]
];

coefficientDomainToOrdinary[value_Times] := Module[{converted},
  converted = coefficientDomainToOrdinary /@ (List @@ value);
  If[AnyTrue[converted, MissingQ], Missing["Unsupported"], Times @@ converted]
];

coefficientDomainToOrdinary[value_Power] := Module[
  {convertedBase, convertedExponent},
  convertedBase = coefficientDomainToOrdinary[value[[1]]];
  convertedExponent = coefficientDomainToOrdinary[value[[2]]];
  If[
    MissingQ[convertedBase] || MissingQ[convertedExponent],
    Missing["Unsupported"],
    If[
      TrueQ[convertedBase === 0] && IntegerQ[convertedExponent] &&
        TrueQ[convertedExponent < 0],
      Missing["ZeroDenominator"],
      Power[convertedBase, convertedExponent]
    ]
  ]
];

coefficientDomainToOrdinary[value_Integer] := value;
coefficientDomainToOrdinary[value_Rational] := value;
coefficientDomainToOrdinary[value_Symbol] := value;
coefficientDomainToOrdinary[_] := Missing["Unsupported"];

coefficientDomainUserSymbols[expression_] := DeleteDuplicates@Cases[
  HoldComplete[expression],
  symbol_Symbol /; Context[Unevaluated[symbol]] =!= "System`" :>
    Unevaluated[symbol],
  Infinity
];

coefficientDomainFeatureList[expression_] := DeleteCases[
  {
    If[coefficientDomainDistributionalQ[expression], "Distributional", Nothing],
    If[coefficientDomainSpecialFunctionQ[expression], "SpecialFunction", Nothing],
    If[coefficientDomainGeneralPowerQ[expression], "GeneralPowerExponential", Nothing],
    If[coefficientDomainAlgebraicQ[expression], "AlgebraicExtension", Nothing],
    If[coefficientDomainInexactQ[expression], "Inexact", Nothing]
  },
  Nothing
];

coefficientDomainRationalCoefficientQ[value_] :=
  IntegerQ[value] || MatchQ[value, _Rational];

coefficientDomainRationalPolynomialQ[polynomial_, declarations_List] := Module[
  {coefficients},
  If[! PolynomialQ[polynomial, declarations], Return[False]];
  coefficients = If[
    declarations === {},
    {polynomial},
    Quiet@Check[Last /@ CoefficientRules[polynomial, declarations], $Failed]
  ];
  coefficients =!= $Failed &&
    AllTrue[coefficients, coefficientDomainRationalCoefficientQ]
];

coefficientDomainRationalQ[ordinary_, declarations_List] := Module[
  {together, numerator, denominator},
  If[MissingQ[ordinary], Return[False]];
  together = Quiet@Check[Together[ordinary], $Failed];
  If[together === $Failed || ! FreeQ[together, _Real], Return[False]];
  numerator = Numerator[together];
  denominator = Denominator[together];
  coefficientDomainRationalPolynomialQ[numerator, declarations] &&
    coefficientDomainRationalPolynomialQ[denominator, declarations] &&
    ! TrueQ[denominator === 0]
];

coefficientDomainPrimaryCategory[
  expression_,
  ordinary_,
  declarations_List
] := Which[
  coefficientDomainDistributionalQ[expression], "Distributional",
  coefficientDomainSpecialFunctionQ[expression], "SpecialFunction",
  coefficientDomainGeneralPowerQ[expression], "GeneralPowerExponential",
  coefficientDomainAlgebraicQ[expression], "AlgebraicExtension",
  coefficientDomainInexactQ[expression], "Inexact",
  coefficientDomainRationalQ[ordinary, declarations], "RationalFunction",
  True, "UnsupportedStructure"
];


ClassifyCoefficientDomain[
  expression_,
  variables_List,
  parameters_List
] := Module[
  {
    declarations,
    ordinary,
    userSymbols,
    undeclared,
    category,
    features,
    data,
    object,
    validation
  },
  If[
    ! DuplicateFreeQ[variables] || ! DuplicateFreeQ[parameters] ||
      Intersection[variables, parameters] =!= {},
    Return[coefficientDomainFailure[
      "InvalidCoefficientDomainDeclarations",
      <|"Variables" -> variables, "Parameters" -> parameters|>
    ]]
  ];
  declarations = Join[variables, parameters];
  ordinary = coefficientDomainToOrdinary[expression];
  userSymbols = If[
    MissingQ[ordinary],
    coefficientDomainUserSymbols[expression],
    coefficientDomainUserSymbols[ordinary]
  ];
  undeclared = Complement[userSymbols, Cases[declarations, _Symbol]];
  features = coefficientDomainFeatureList[expression];
  category = coefficientDomainPrimaryCategory[
    expression,
    ordinary,
    declarations
  ];
  If[undeclared =!= {},
    category = "UnsupportedStructure";
    features = Append[features, "UndeclaredSymbols"]
  ];
  data = <|
    "Expression" -> expression,
    "Variables" -> variables,
    "Parameters" -> parameters,
    "Exact" -> ! coefficientDomainInexactQ[expression],
    "Features" -> DeleteDuplicates[features],
    "UndeclaredSymbols" -> undeclared,
    "OrdinaryExpression" -> ordinary
  |>;
  object = CoefficientDomainIR[category, data];
  validation = ValidateCoefficientDomainIR[object];
  If[FailureQ[validation], validation, object]
];

ClassifyCoefficientDomain[expression_, variables_, parameters_] :=
  coefficientDomainFailure[
    "InvalidCoefficientDomainInput",
    <|
      "Expression" -> HoldForm[expression],
      "Variables" -> HoldForm[variables],
      "Parameters" -> HoldForm[parameters]
    |>
  ];

integralTaskCoefficientVariables[
  IntegralTaskIR[_, data_Association]
] := Lookup[data["Integration"]["Variables"], "Variable", {}];

integralTaskCoefficientParameters[
  IntegralTaskIR[_, data_Association]
] := DeleteDuplicates@Cases[
  data["Parameters"]["Declarations"],
  IRScalarParameter[_, parameterData_Association] :>
    Replace[parameterData["Expression"], IRScalar[value_] :> value],
  Infinity
];

ClassifyIntegralTaskCoefficientDomain[
  task : IntegralTaskIR[_, data_Association]
] := Module[{validated},
  validated = ValidateIntegralTaskIR[task];
  If[FailureQ[validated], Return[validated]];
  ClassifyCoefficientDomain[
    data["Expression"],
    integralTaskCoefficientVariables[task],
    integralTaskCoefficientParameters[task]
  ]
];

ClassifyIntegralTaskCoefficientDomain[task_] := coefficientDomainFailure[
  "InvalidIntegralTaskCoefficientDomainInput",
  <|"Task" -> HoldForm[task]|>
];
