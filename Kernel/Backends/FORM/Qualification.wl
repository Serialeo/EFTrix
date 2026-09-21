(* Qualification for the exact-algebra scope supported by this FORM adapter. *)
ClearAll[formExactAlgebraOrdinaryQ,formExactAlgebraQualificationReasons,QualifyFORMExactAlgebraInput,QualifyFORMIntegralTaskInput];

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
