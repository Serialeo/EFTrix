(* Exact coefficient-domain classification and finite-field eligibility.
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
  coefficientDomainSpecialKinematicRiskQ,
  ClassifyCoefficientDomain,
  integralTaskCoefficientVariables,
  integralTaskCoefficientParameters,
  ClassifyIntegralTaskCoefficientDomain,
  finiteFieldQualificationReasons,
  QualifyFiniteFieldInput,
  formExactAlgebraOrdinaryQ,
  formExactAlgebraQualificationReasons,
  QualifyFORMExactAlgebraInput,
  QualifyFORMIntegralTaskInput
];

coefficientDomainFailure[tag_, data_Association] := Failure[tag, data];

coefficientDomainDistributionalQ[expression_] := ! FreeQ[
  expression,
  _IRDelta | _IRTheta | _IRCutPhaseSpaceFactor | _IROnShellDelta |
    _IRPositiveEnergyTheta | _IRCutStateConstraintDelta |
    _IRPlusDistribution | _IREndpointDelta |
    _IREndpointMeromorphicContinuation | _IRDistributionAction |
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

coefficientDomainSpecialKinematicRiskQ[
  denominator_,
  declarations_List
] := Module[{symbols},
  If[MissingQ[denominator] || TrueQ[denominator === 0], Return[False]];
  symbols = DeleteDuplicates@Cases[declarations, _Symbol];
  symbols =!= {} && ! FreeQ[HoldComplete[denominator], Alternatives @@ symbols]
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

finiteFieldQualificationReasons[
  domain_CoefficientDomainIR,
  requirements_Association,
  denominator_
] := Module[{reasons, category, data, policy, samples, risk},
  reasons = {};
  category = domain[[1]];
  data = domain[[2]];
  policy = Lookup[requirements, "BadPrimePolicy", Missing["NotSpecified"]];
  samples = Lookup[
    requirements,
    "IndependentExactSamples",
    Missing["NotSpecified"]
  ];
  risk = coefficientDomainSpecialKinematicRiskQ[
    denominator,
    Join[data["Variables"], data["Parameters"]]
  ];
  If[category =!= "RationalFunction",
    AppendTo[reasons, <|
      "Code" -> "NonRationalCoefficientDomain",
      "Category" -> category,
      "Features" -> data["Features"]
    |>]
  ];
  If[! TrueQ[data["Exact"]],
    AppendTo[reasons, <|"Code" -> "InexactCoefficientData"|>]
  ];
  If[data["UndeclaredSymbols"] =!= {},
    AppendTo[reasons, <|
      "Code" -> "UndeclaredCoefficientSymbols",
      "Symbols" -> data["UndeclaredSymbols"]
    |>]
  ];
  If[
    coefficientDomainExplicitZeroDenominatorQ[data["Expression"]] ||
      TrueQ[denominator === 0],
    AppendTo[reasons, <|"Code" -> "ZeroDenominator"|>]
  ];
  If[risk && ! TrueQ[Lookup[requirements, "GenericKinematics", False]],
    AppendTo[reasons, <|
      "Code" -> "SpecialKinematicDegeneracyRiskUnresolved",
      "ExcludedCondition" -> HoldForm[denominator == 0]
    |>]
  ];
  If[
    ! AssociationQ[policy] ||
      ! TrueQ[Lookup[policy, "RejectDenominatorZeros", False]] ||
      ! TrueQ[Lookup[policy, "RejectSingularSamples", False]],
    AppendTo[reasons, <|"Code" -> "BadPrimePolicyRequired"|>]
  ];
  If[! IntegerQ[samples] || samples < 2,
    AppendTo[reasons, <|
      "Code" -> "IndependentExactSampleValidationRequired",
      "MinimumSamples" -> 2,
      "Provided" -> samples
    |>]
  ];
  reasons
];

QualifyFiniteFieldInput[
  expression_,
  requirements_Association
] := Module[
  {
    required,
    missing,
    variables,
    parameters,
    domain,
    domainData,
    ordinary,
    denominator,
    risk,
    reasons,
    object,
    validation
  },
  required = {
    "Variables",
    "Parameters",
    "GenericKinematics",
    "BadPrimePolicy",
    "IndependentExactSamples"
  };
  missing = Select[required, ! KeyExistsQ[requirements, #] &];
  If[missing =!= {},
    Return[coefficientDomainFailure[
      "IncompleteFiniteFieldQualificationRequirements",
      <|"MissingKeys" -> missing|>
    ]]
  ];
  variables = requirements["Variables"];
  parameters = requirements["Parameters"];
  If[! ListQ[variables] || ! ListQ[parameters],
    Return[coefficientDomainFailure[
      "InvalidFiniteFieldDeclarations",
      <|"Variables" -> variables, "Parameters" -> parameters|>
    ]]
  ];
  domain = ClassifyCoefficientDomain[expression, variables, parameters];
  If[FailureQ[domain], Return[domain]];
  domainData = domain[[2]];
  ordinary = domainData["OrdinaryExpression"];
  denominator = If[
    domain[[1]] === "RationalFunction" && ! MissingQ[ordinary],
    Quiet@Check[Denominator[Together[ordinary]], Missing["Unavailable"]],
    Missing["NotRational"]
  ];
  risk = coefficientDomainSpecialKinematicRiskQ[
    denominator,
    Join[variables, parameters]
  ];
  reasons = finiteFieldQualificationReasons[domain, requirements, denominator];
  object = BackendInputQualificationIR[
    "FiniteFieldRationalReconstruction",
    <|
      "Status" -> If[reasons === {}, "Eligible", "Ineligible"],
      "CoefficientDomain" -> domain,
      "Denominator" -> denominator,
      "SpecialKinematicDegeneracyRisk" -> TrueQ[risk],
      "Requirements" -> <|
        "Variables" -> variables,
        "Parameters" -> parameters,
        "GenericKinematics" -> requirements["GenericKinematics"],
        "ExcludedSpecialKinematics" -> If[
          TrueQ[risk],
          {HoldForm[denominator == 0]},
          {}
        ],
        "BadPrimePolicy" -> requirements["BadPrimePolicy"],
        "IndependentExactSamples" ->
          requirements["IndependentExactSamples"]
      |>,
      "Reasons" -> reasons
    |>
  ];
  validation = ValidateBackendInputQualificationIR[object];
  If[FailureQ[validation], validation, object]
];

QualifyFiniteFieldInput[expression_, requirements_] := coefficientDomainFailure[
  "InvalidFiniteFieldQualificationInput",
  <|
    "Expression" -> HoldForm[expression],
    "Requirements" -> HoldForm[requirements]
  |>
];

formExactAlgebraOrdinaryQ[expression_, declarations_List] := Which[
  IntegerQ[expression] || MatchQ[expression, _Rational],
    True,
  MatchQ[Unevaluated[expression], _Symbol],
    MemberQ[declarations, expression],
  Head[expression] === Plus || Head[expression] === Times,
    AllTrue[List @@ expression, formExactAlgebraOrdinaryQ[#, declarations] &],
  Head[expression] === Power && Length[expression] === 2 &&
      Head[expression[[1]]] === Symbol &&
      IntegerQ[expression[[2]]],
    MemberQ[declarations, expression[[1]]],
  True,
    False
];

formExactAlgebraQualificationReasons[
  domain_CoefficientDomainIR,
  declarations_List,
  denominator_
] := Module[{reasons, category, data, expanded},
  reasons = {};
  category = domain[[1]];
  data = domain[[2]];
  If[category =!= "RationalFunction",
    AppendTo[reasons, <|
      "Code" -> "NonRationalCoefficientDomain",
      "Category" -> category,
      "Features" -> data["Features"]
    |>]
  ];
  If[! TrueQ[data["Exact"]],
    AppendTo[reasons, <|"Code" -> "InexactCoefficientData"|>]
  ];
  If[data["UndeclaredSymbols"] =!= {},
    AppendTo[reasons, <|
      "Code" -> "UndeclaredCoefficientSymbols",
      "Symbols" -> data["UndeclaredSymbols"]
    |>]
  ];
  If[
    coefficientDomainExplicitZeroDenominatorQ[data["Expression"]] ||
      TrueQ[denominator === 0],
    AppendTo[reasons, <|"Code" -> "ZeroDenominator"|>]
  ];
  expanded = If[
    MissingQ[data["OrdinaryExpression"]],
    Missing["Unavailable"],
    Quiet@Check[Expand[data["OrdinaryExpression"]], Missing["Unavailable"]]
  ];
  If[
    category === "RationalFunction" &&
      (MissingQ[expanded] || ! formExactAlgebraOrdinaryQ[expanded, declarations]),
    AppendTo[reasons, <|
      "Code" -> "FORMExactAlgebraRepresentationUnsupported",
      "RequiredRepresentation" ->
        "Exact Laurent polynomial in explicitly declared scalar symbols"
    |>]
  ];
  reasons
];

QualifyFORMExactAlgebraInput[
  expression_,
  requirements_Association
] := Module[
  {
    required,
    missing,
    variables,
    parameters,
    declarations,
    domain,
    domainData,
    ordinary,
    denominator,
    reasons,
    object,
    validation
  },
  required = {"Variables", "Parameters"};
  missing = Select[required, ! KeyExistsQ[requirements, #] &];
  If[missing =!= {},
    Return[coefficientDomainFailure[
      "IncompleteFORMExactAlgebraQualificationRequirements",
      <|"MissingKeys" -> missing|>
    ]]
  ];
  variables = requirements["Variables"];
  parameters = requirements["Parameters"];
  If[
    ! ListQ[variables] || ! ListQ[parameters] ||
      ! AllTrue[Join[variables, parameters], MatchQ[#, _Symbol] &],
    Return[coefficientDomainFailure[
      "InvalidFORMExactAlgebraDeclarations",
      <|"Variables" -> variables, "Parameters" -> parameters|>
    ]]
  ];
  declarations = Join[variables, parameters];
  domain = ClassifyCoefficientDomain[expression, variables, parameters];
  If[FailureQ[domain], Return[domain]];
  domainData = domain[[2]];
  ordinary = domainData["OrdinaryExpression"];
  denominator = If[
    domain[[1]] === "RationalFunction" && ! MissingQ[ordinary],
    Quiet@Check[Denominator[Together[ordinary]], Missing["Unavailable"]],
    Missing["NotRational"]
  ];
  reasons = formExactAlgebraQualificationReasons[
    domain,
    declarations,
    denominator
  ];
  object = BackendInputQualificationIR[
    "FORMExactAlgebra",
    <|
      "Status" -> If[reasons === {}, "Eligible", "Ineligible"],
      "CoefficientDomain" -> domain,
      "Denominator" -> denominator,
      "SpecialKinematicDegeneracyRisk" ->
        coefficientDomainSpecialKinematicRiskQ[denominator, declarations],
      "Requirements" -> <|
        "Variables" -> variables,
        "Parameters" -> parameters,
        "Representation" -> "ExactLaurentPolynomial"
      |>,
      "Reasons" -> reasons
    |>
  ];
  validation = ValidateBackendInputQualificationIR[object];
  If[FailureQ[validation], validation, object]
];

QualifyFORMExactAlgebraInput[expression_, requirements_] :=
  coefficientDomainFailure[
    "InvalidFORMExactAlgebraQualificationInput",
    <|
      "Expression" -> HoldForm[expression],
      "Requirements" -> HoldForm[requirements]
    |>
  ];

QualifyFORMIntegralTaskInput[
  task : IntegralTaskIR[_, data_Association]
] := Module[
  {
    validated,
    evidence,
    unqualifiedEvidence,
    qualification,
    qualificationData,
    requirements,
    object,
    validation
  },
  validated = ValidateIntegralTaskIR[task];
  If[FailureQ[validated], Return[validated]];
  evidence = BuildIntegralTaskTransformEvidence[task];
  If[FailureQ[evidence], Return[evidence]];
  unqualifiedEvidence = Select[
    evidence,
    MatchQ[#, TransformEvidenceIR[_, evidenceData_Association] /;
      evidenceData["Status"] =!= "Qualified"] &
  ];
  requirements = <|
    "Variables" -> integralTaskCoefficientVariables[task],
    "Parameters" -> integralTaskCoefficientParameters[task]
  |>;
  qualification = QualifyFORMExactAlgebraInput[
    data["Expression"],
    requirements
  ];
  If[FailureQ[qualification], Return[qualification]];
  qualificationData = qualification[[2]];
  If[unqualifiedEvidence =!= {},
    qualificationData = Join[
      qualificationData,
      <|
        "Status" -> "Ineligible",
        "Reasons" -> Append[
          qualificationData["Reasons"],
          <|
            "Code" -> "UnqualifiedIntegralTransformEvidence",
            "EvidenceIDs" -> (#[[1]] & /@ unqualifiedEvidence)
          |>
        ]
      |>
    ]
  ];
  object = BackendInputQualificationIR[
    "FORMExactAlgebra",
    Join[
      qualificationData,
      <|"Requirements" -> Join[
        qualificationData["Requirements"],
        <|"TransformEvidence" -> evidence|>
      ]|>
    ]
  ];
  validation = ValidateBackendInputQualificationIR[object];
  If[FailureQ[validation], validation, object]
];

QualifyFORMIntegralTaskInput[task_] := coefficientDomainFailure[
  "InvalidFORMIntegralTaskQualificationInput",
  <|"Task" -> HoldForm[task]|>
];
