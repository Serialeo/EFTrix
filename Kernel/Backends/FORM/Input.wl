(* Exact Laurent input preparation for the FORM adapter. *)
ClearAll[formExactAlgebraOrdinaryQ,formExactAlgebraInputReasons,formExactAlgebraInput];

formExactAlgebraOrdinaryQ[expression_, declarations_List] := Which[
  IntegerQ[expression] || MatchQ[expression, _Rational],
    True,
  MatchQ[Unevaluated[expression], _Symbol],
    MemberQ[declarations, expression],
  Head[expression] === Plus || Head[expression] === Times,
    AllTrue[List @@ expression, formExactAlgebraOrdinaryQ[#, declarations] &],
  Head[expression] === Power && IntegerQ[expression[[2]]],
    If[expression[[2]]>=0,
      formExactAlgebraOrdinaryQ[expression[[1]],declarations],
      Head[expression[[1]]]===Symbol && MemberQ[declarations,expression[[1]]]],
  True,
    False
];

formExactAlgebraInputReasons[
  domain_CoefficientDomainIR,
  declarations_List,
  denominator_
] := Module[{reasons, category, data, ordinary},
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
  ordinary = data["OrdinaryExpression"];
  If[
    category === "RationalFunction" &&
      (MissingQ[ordinary] || ! formExactAlgebraOrdinaryQ[ordinary, declarations]),
    AppendTo[reasons, <|
      "Code" -> "FORMExactAlgebraRepresentationUnsupported",
      "RequiredRepresentation" ->
        "Exact Laurent polynomial in explicitly declared scalar symbols"
    |>]
  ];
  reasons
];

formExactAlgebraInput[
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
    reasons
  },
  required = {"Variables", "Parameters"};
  missing = Select[required, ! KeyExistsQ[requirements, #] &];
  If[missing =!= {} || Complement[Keys[requirements], required] =!= {},
    Return[coefficientDomainFailure[
      "IncompleteFORMExactAlgebraInputDeclarations",
      <|"MissingKeys" -> missing, "UnknownKeys" -> Complement[Keys[requirements], required]|>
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
  reasons = formExactAlgebraInputReasons[
    domain,
    declarations,
    denominator
  ];
  If[reasons =!= {}, Return[coefficientDomainFailure[
    "UnsupportedFORMExactAlgebraInput", <|"Reasons" -> reasons|>]]];
  <|"Expression" -> ordinary, "Variables" -> variables, "Parameters" -> parameters|>
];

formExactAlgebraInput[expression_, requirements_] :=
  coefficientDomainFailure[
    "InvalidFORMExactAlgebraInput",
    <|
      "Expression" -> HoldForm[expression],
      "Requirements" -> HoldForm[requirements]
    |>
  ];
