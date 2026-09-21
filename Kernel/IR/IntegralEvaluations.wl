(* A family integral result has its own declared measure and analytic domain.
   It is not a completed source contribution. Validation inspects the result;
   it never repeats the integration or reconstructs its derivation. *)

ClearAll[completedAnalyticExpressionQ, ValidateFamilyIntegralEvaluationIR];

completedAnalyticExpressionQ[expression_] := FreeQ[
  expression,
  _IRDeclaredIntegral | _IRIteratedIntegral | _IBPIntegralIR | _Integrate |
    _Inactive | _Series | _SeriesData | _SeriesCoefficient | _Limit |
    _Failure | _Missing | $Failed | $Aborted | Indeterminate |
    _DirectedInfinity | _Real
];

ValidateFamilyIntegralEvaluationIR[
  object : FamilyIntegralEvaluationIR[_, data_Association]
] := Module[{required, integral, validation},
  required = {
    "ProblemID", "ProblemSignature", "Integral", "Expression", "Normalization",
    "KinematicConditions", "ConvergenceDomain", "AnalyticContinuation"
  };
  If[Sort[Keys[data]] =!= Sort[required],
    Return[Failure["IncompleteFamilyIntegralEvaluationIR", <|
      "MissingKeys" -> Complement[required, Keys[data]],
      "UnknownKeys" -> Complement[Keys[data], required]|>]]
  ];
  integral = data["Integral"];
  validation = ValidateIBPIntegralIR[integral];
  If[FailureQ[validation], Return[validation]];
  If[! ibpReductionExplicitQ[data["ProblemID"]] ||
      !IntegerQ[data["ProblemSignature"]] ||
      ! MemberQ[{"MinkowskiDMeasure", "MinkowskiIPiNormalized"},
        data["Normalization"]] ||
      ! completedAnalyticExpressionQ[data["Expression"]] ||
      ! completedAnalyticExpressionQ[
        {data["KinematicConditions"], data["ConvergenceDomain"]}] ||
      MemberQ[{data["KinematicConditions"], data["ConvergenceDomain"]}, False] ||
      ! StringQ[data["AnalyticContinuation"]] ||
      StringTrim[data["AnalyticContinuation"]] === "",
    Return[Failure["CompletedFamilyIntegralExpressionAndDomainRequired", <||>]]
  ];
  object
];

ValidateFamilyIntegralEvaluationIR[_] :=
  Failure["InvalidFamilyIntegralEvaluationIR", <||>];
