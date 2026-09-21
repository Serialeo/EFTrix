(* Mass dimensions from explicit scalar declarations and mathematical IR roles.
   This is not a kinematic simplifier: no constraints are solved, no integral is
   evaluated, and an undeclared scalar or tensor never defaults to dimension zero.
   The private zero marker denotes an expression with no intrinsic mass dimension.
   Callers use requireAlgebraMassDimension rather than assigning that marker a unit. *)

ClearAll[
  massDimensionFailure, massDimensionEqualQ, massDimensionValueQ,
  massDimensionParameterPairs, massDimensionVectorPairs,
  resolveMassDimensionEnvironment, massDimensionSum, massDimensionProduct,
  massDimensionScalar, massDimensionExponent, massDimensionPower,
  massDimensionRequireZero, massDimensionMassShell, massDimensionTensor,
  massDimensionWalk, algebraMassDimensionResolved,
  requireAlgebraMassDimensionResolved, algebraMassDimension,
  requireAlgebraMassDimension, massDimensionZero
];

massDimensionFailure[tag_, data_Association] :=
  Throw[Failure[tag, data], massDimensionFailureTag];
massDimensionEqualQ[left_, right_] := TrueQ[Simplify[left == right]];
massDimensionValueQ[value_?NumberQ] := TrueQ[Im[value] == 0];
massDimensionValueQ[value_Symbol] :=
  ! MemberQ[{Indeterminate, True, False, Null, None, Automatic, All}, value];
massDimensionValueQ[value : (_Plus | _Times | _Power)] :=
  AllTrue[List @@ value, massDimensionValueQ];
massDimensionValueQ[_] := False;

massDimensionParameterPairs[parameters_List] := Module[
  {validated, failure, pairs, groups, conflicting},
  validated = ValidateIRScalarParameter /@ parameters;
  failure = SelectFirst[validated, FailureQ, None];
  If[FailureQ[failure], Throw[failure, massDimensionFailureTag]];
  pairs = ({#[[2]]["Expression"][[1]], #[[2]]["MassDimension"]} &) /@ validated;
  If[! AllTrue[pairs, massDimensionValueQ[Last[#]] &],
    massDimensionFailure["InvalidScalarMassDimension", <|"Declarations" -> parameters|>]];
  If[AnyTrue[pairs, NumericQ[First[#]] && ! massDimensionEqualQ[Last[#], 0] &],
    massDimensionFailure["DimensionfulNumericScalarDeclaration", <|"Declarations" -> parameters|>]];
  (* Numeric declarations carry no extra unit information. In particular they
     must not fix the otherwise polymorphic dimension of the zero expression. *)
  pairs = Select[pairs, ! NumericQ[First[#]] &];
  groups = GatherBy[pairs, First];
  conflicting = Select[groups,
    Function[group, ! AllTrue[group, massDimensionEqualQ[Last[#], group[[1, 2]]] &]]];
  If[conflicting =!= {},
    massDimensionFailure["ConflictingScalarMassDimensions", <|"Declarations" -> conflicting|>]];
  First /@ groups
];

massDimensionVectorPairs[vectors_List] := Module[
  {unique, validated, failure, pairs},
  unique = DeleteDuplicates[vectors];
  validated = ValidateIRExternalVector /@ unique;
  failure = SelectFirst[validated, FailureQ, None];
  If[FailureQ[failure], Throw[failure, massDimensionFailureTag]];
  pairs = ({#, #[[3]]["MassDimension"]} &) /@ validated;
  If[! AllTrue[pairs, massDimensionValueQ[Last[#]] &],
    massDimensionFailure[
      "InvalidVectorMassDimension",
      <|"Declarations" -> unique|>
    ]
  ];
  pairs
];

resolveMassDimensionEnvironment[
  expressions_,
  parameters_List : {}
] := Catch[
  Module[{declaredParameters, vectors, scalarPairs, vectorPairs},
    If[
      ! FreeQ[
        {expressions, parameters},
        _Failure | _Missing | $Failed | Indeterminate | _DirectedInfinity
      ],
      massDimensionFailure[
        "InvalidMassDimensionInput",
        <|"Expression" -> expressions, "Parameters" -> parameters|>
      ]
    ];
    declaredParameters = DeleteDuplicates@Join[
      parameters,
      Cases[expressions, parameter_IRScalarParameter :> parameter, {0, Infinity}]
    ];
    vectors = DeleteDuplicates@Cases[
      expressions,
      vector_IRExternalVector :> vector,
      {0, Infinity}
    ];
    scalarPairs = massDimensionParameterPairs[declaredParameters];
    vectorPairs = massDimensionVectorPairs[vectors];
    <|
      "ScalarPairs" -> scalarPairs,
      "VectorPairs" -> vectorPairs
    |>
  ],
  massDimensionFailureTag
];

massDimensionSum[dimensions_List, expression_] := Module[{nonzero},
  nonzero = DeleteCases[dimensions, massDimensionZero];
  Which[
    nonzero === {}, massDimensionZero,
    ! AllTrue[nonzero, massDimensionEqualQ[#, First[nonzero]] &],
      massDimensionFailure["InhomogeneousMassDimension",
        <|"Expression" -> expression, "TermDimensions" -> dimensions|>],
    True, First[nonzero]
  ]
];
massDimensionProduct[dimensions_List] := If[MemberQ[dimensions, massDimensionZero],
  massDimensionZero, Simplify[Total[dimensions]]];
massDimensionRequireZero[dimension_, expression_] :=
  If[dimension =!= massDimensionZero && ! massDimensionEqualQ[dimension, 0],
    massDimensionFailure["DimensionfulFunctionArgument",
      <|"Expression" -> expression, "MassDimension" -> dimension|>]];

massDimensionScalar[value_, environment_Association] := Module[
  {declarations, matches, head, arguments},
  declarations = environment["ScalarPairs"];
  matches = Select[declarations, SameQ[First[#], value] &];
  head = Head[value];
  arguments = If[AtomQ[value], {}, List @@ value];
  Which[
    value === 0, massDimensionZero,
    matches =!= {}, matches[[1, 2]],
    NumericQ[value], 0,
    True, Switch[head,
    Plus, massDimensionSum[massDimensionScalar[#, environment] & /@ arguments, IRScalar[value]],
    Times, massDimensionProduct[massDimensionScalar[#, environment] & /@ arguments],
    Power, massDimensionPower[IRScalar[arguments[[1]]], IRScalar[arguments[[2]]], environment],
    Conjugate | Re | Im | Abs, massDimensionScalar[First[arguments], environment],
    Exp | Log | Sin | Cos | Tan | Sinh | Cosh | Tanh | Gamma,
      Scan[massDimensionRequireZero[massDimensionScalar[#, environment], IRScalar[#]] &, arguments]; 0,
    _, massDimensionFailure["UndeclaredScalarMassDimension", <|"Scalar" -> value|>]
    ]
  ]
];

massDimensionExponent[IRScalar[value_]] := value;
massDimensionExponent[value_?NumberQ] := value;
massDimensionExponent[IRSum[terms_List]] := Total[massDimensionExponent /@ terms];
massDimensionExponent[IRProduct[factors_List]] := Times @@ (massDimensionExponent /@ factors);
massDimensionExponent[IRPower[base_, exponent_]] :=
  massDimensionExponent[base]^massDimensionExponent[exponent];
massDimensionExponent[expression_] := massDimensionFailure[
  "ScalarMassDimensionExponentRequired", <|"Exponent" -> expression|>];

massDimensionPower[base_, exponent_, environment_Association] := Module[{dimension, power},
  dimension = massDimensionWalk[base, environment];
  massDimensionRequireZero[massDimensionWalk[exponent, environment], exponent];
  Which[
    dimension =!= massDimensionZero && massDimensionEqualQ[dimension, 0], 0,
    True,
      power = massDimensionExponent[exponent];
      If[dimension === massDimensionZero,
        If[TrueQ[power > 0], massDimensionZero,
          massDimensionFailure["UndeterminedZeroPowerMassDimension",
            <|"Base" -> base, "Exponent" -> exponent|>]],
        Simplify[dimension power]]
  ]
];

massDimensionMassShell[momentum_, mass_, environment_Association] := Module[{pDimension, mDimension},
  pDimension = massDimensionWalk[momentum, environment];
  mDimension = massDimensionWalk[mass, environment];
  If[pDimension === massDimensionZero ||
      (mDimension =!= massDimensionZero && ! massDimensionEqualQ[pDimension, mDimension]),
    massDimensionFailure["MassShellDimensionMismatch",
      <|"Momentum" -> momentum, "Mass" -> mass,
        "Dimensions" -> {pDimension, mDimension}|>]];
  pDimension
];

massDimensionTensor[tensor_IRTensor, environment_Association] := Module[
  {data = tensor[[4]], arguments = tensor[[3]], role, position, declared, computed, momentumDimension},
  role = Lookup[data, "AlgebraRole", None];
  declared = Lookup[data, "MassDimension", None];
  If[declared =!= None && ! massDimensionValueQ[declared],
    massDimensionFailure["InvalidTensorMassDimension", <|"Tensor" -> tensor|>]];
  computed = Which[
    KeyExistsQ[data, "Definition"] && ! StringQ[data["Definition"]],
      massDimensionWalk[data["Definition"], environment],
    MemberQ[{"Metric", "IdentityTensor", "Gamma", "LieGenerator",
        "LieGeneratorChain", "StructureConstant"}, role], 0,
    MemberQ[{"VectorComponent", "Slash"}, role],
      position = Lookup[data, "VectorArgument", 1];
      If[! IntegerQ[position] || ! TrueQ[1 <= position <= Length[arguments]],
        massDimensionFailure["InvalidTensorDimensionArgument", <|"Tensor" -> tensor|>]];
      massDimensionWalk[arguments[[position]], environment],
    role === "LinearDenominator" && Length[arguments] >= 2,
      massDimensionProduct[massDimensionWalk[#, environment] & /@ Take[arguments, 2]],
    role === "MomentumMeasure" && Length[arguments] === 1 && KeyExistsQ[data, "Dimension"],
      If[! massDimensionValueQ[data["Dimension"]],
        massDimensionFailure["InvalidMeasureDimension", <|"Tensor" -> tensor|>]];
      momentumDimension = massDimensionWalk[First[arguments], environment];
      If[momentumDimension === massDimensionZero,
        massDimensionFailure["UndeterminedMeasureMassDimension", <|"Tensor" -> tensor|>]];
      Simplify[data["Dimension"] momentumDimension],
    declared =!= None, declared,
    True, massDimensionFailure["UndeclaredTensorMassDimension", <|"Tensor" -> tensor|>]
  ];
  If[declared =!= None && computed =!= massDimensionZero &&
      ! massDimensionEqualQ[declared, computed],
    massDimensionFailure["TensorMassDimensionMismatch",
      <|"Tensor" -> tensor, "Declared" -> declared, "Computed" -> computed|>]];
  computed
];

massDimensionWalk[IRScalar[value_], environment_Association] :=
  massDimensionScalar[value, environment];
massDimensionWalk[value_?NumberQ, environment_Association] :=
  massDimensionScalar[value, environment];
massDimensionWalk[
  parameter_IRScalarParameter,
  environment_Association
] := Module[{expression, matches},
  expression = irScalarParameterExpressionResolved[parameter];
  (* Numeric declarations were checked while building the environment; they
     introduce no units. Zero retains its polymorphic mass dimension. *)
  If[NumericQ[expression[[1]]],
    Return[massDimensionScalar[expression[[1]], environment]]
  ];
  matches = Select[
    environment["ScalarPairs"],
    SameQ[First[#], expression[[1]]] &
  ];
  If[
    Length[matches] === 1,
    matches[[1, 2]],
    massDimensionFailure[
      "UnresolvedScalarParameterMassDimension",
      <|"Parameter" -> parameter|>
    ]
  ]
];
massDimensionWalk[
  vector_IRExternalVector,
  environment_Association
] := Module[{matches},
  matches = Select[
    environment["VectorPairs"],
    SameQ[First[#], vector] &
  ];
  If[
    Length[matches] === 1,
    matches[[1, 2]],
    massDimensionFailure[
      "UnresolvedExternalVectorMassDimension",
      <|"Vector" -> vector|>
    ]
  ]
];
massDimensionWalk[
  IRMomentum[_IRLightConeDirection, _IRAlgebraSpace],
  _Association
] := 0;
massDimensionWalk[
  IRMomentum[_IRDummyMomentum | _IRExternalMomentum, _IRAlgebraSpace],
  _Association
] := 1;
massDimensionWalk[IRSum[terms_List], environment_Association] :=
  massDimensionSum[
    massDimensionWalk[#, environment] & /@ terms,
    IRSum[terms]
  ];
massDimensionWalk[IRProduct[factors_List], environment_Association] :=
  massDimensionProduct[massDimensionWalk[#, environment] & /@ factors];
massDimensionWalk[
  IRNCProduct[_IRAlgebraSpace, factors_List],
  environment_Association
] := massDimensionProduct[massDimensionWalk[#, environment] & /@ factors];
massDimensionWalk[IRPower[base_, exponent_], environment_Association] :=
  massDimensionPower[base, exponent, environment];
massDimensionWalk[
  IRScalarProduct[_IRAlgebraSpace, left_, right_],
  environment_Association
] := massDimensionProduct[
  massDimensionWalk[#, environment] & /@ {left, right}
];
massDimensionWalk[
  IRTrace[_IRAlgebraSpace, body_],
  environment_Association
] := massDimensionWalk[body, environment];
massDimensionWalk[
  IRMatrixElement[_IRAlgebraSpace, _List, body_],
  environment_Association
] := massDimensionWalk[body, environment];
massDimensionWalk[
  IRBoundExpression[body_, _List],
  environment_Association
] := massDimensionWalk[body, environment];
massDimensionWalk[
  expression : (IRExp[_] | IRLog[_]),
  environment_Association
] := (
  massDimensionRequireZero[
    massDimensionWalk[expression[[1]], environment],
    expression[[1]]
  ];
  0
);
massDimensionWalk[
  expression : (IRBesselJ[_, _] | IRBesselK[_, _]),
  environment_Association
] := (
  massDimensionRequireZero[
    massDimensionWalk[expression[[1]], environment],
    expression[[1]]
  ];
  massDimensionRequireZero[
    massDimensionWalk[expression[[2]], environment],
    expression[[2]]
  ];
  0
);
massDimensionWalk[IRGamma[argument_], environment_Association] := (
  massDimensionRequireZero[
    massDimensionWalk[argument, environment],
    argument
  ];
  0
);
massDimensionWalk[IRAbs[body_], environment_Association] :=
  massDimensionWalk[body, environment];
massDimensionWalk[
  expression : (IRTheta[_] | IRPositiveEnergyTheta[_]),
  environment_Association
] := (
  massDimensionWalk[expression[[1]], environment];
  0
);
massDimensionWalk[
  IROnShellDelta[momentum_, mass_],
  environment_Association
] := -2 massDimensionMassShell[momentum, mass, environment];
massDimensionWalk[
  IRPropagatorDenominator[
    momentum_,
    mass_,
    power_Integer,
    _IRPolePrescription
  ],
  environment_Association
] := -2 power massDimensionMassShell[momentum, mass, environment];
massDimensionWalk[
  IRScalarPropagatorDenominator[
    denominator_,
    power_Integer,
    _IRPolePrescription
  ],
  environment_Association
] := massDimensionWalk[IRPower[denominator, -power], environment];
massDimensionWalk[
  IRDelta[argument_],
  environment_Association
] := Module[{dimension},
  dimension = massDimensionWalk[argument, environment];
  If[dimension === massDimensionZero,
    massDimensionFailure[
      "UndeterminedDeltaMassDimension",
      <|"Argument" -> argument|>
    ]
  ];
  -dimension
];
massDimensionWalk[
  tensor : IRTensor[_, _List, _List, _Association],
  environment_Association
] := massDimensionTensor[tensor, environment];
massDimensionWalk[expression_, _Association] := massDimensionFailure[
  "UnsupportedMassDimensionStructure",
  <|"Expression" -> expression|>
];

algebraMassDimensionResolved[
  expression_,
  environment_Association
] := Catch[
  If[
    ! FreeQ[
      expression,
      _Failure | _Missing | $Failed | Indeterminate | _DirectedInfinity
    ],
    massDimensionFailure[
      "InvalidMassDimensionInput",
      <|"Expression" -> expression|>
    ]
  ];
  massDimensionWalk[expression, environment],
  massDimensionFailureTag
];

requireAlgebraMassDimensionResolved[
  expression_,
  expected_,
  environment_Association
] := Module[{dimension},
  If[
    ! massDimensionValueQ[expected],
    Failure[
      "InvalidExpectedMassDimension",
      <|"Expected" -> expected|>
    ],
    dimension = algebraMassDimensionResolved[expression, environment];
    Which[
      FailureQ[dimension], dimension,
      dimension === massDimensionZero || massDimensionEqualQ[dimension, expected],
        True,
      True,
        Failure[
          "AlgebraMassDimensionMismatch",
          <|
            "Expression" -> expression,
            "Expected" -> expected,
            "Computed" -> dimension
          |>
        ]
    ]
  ]
];

algebraMassDimension[
  expression_,
  parameters_List : {}
] := Module[{environment},
  environment = resolveMassDimensionEnvironment[expression, parameters];
  If[
    FailureQ[environment],
    environment,
    algebraMassDimensionResolved[expression, environment]
  ]
];

requireAlgebraMassDimension[
  expression_,
  expected_,
  parameters_List : {}
] := Module[{environment},
  If[
    ! massDimensionValueQ[expected],
    Failure[
      "InvalidExpectedMassDimension",
      <|"Expected" -> expected|>
    ],
    environment = resolveMassDimensionEnvironment[expression, parameters];
    If[
      FailureQ[environment],
      environment,
      requireAlgebraMassDimensionResolved[expression, expected, environment]
    ]
  ]
];
