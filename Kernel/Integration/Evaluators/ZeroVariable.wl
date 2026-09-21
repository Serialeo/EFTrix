(* Exact evaluation of Bare tasks with no remaining integration variables.
   This is a terminal analytic contribution evaluator, not a collection or
   matrix-element assembler. *)

ClearAll[zeroVariableIntegralExpression,zeroVariableIntegralEvaluation,EvaluateZeroVariableIntegral];

zeroVariableIntegralExpression[d_Association] := Module[{expr},

  If[
    d["Integration"]["Variables"]=!={} ||
      d["Integration"]["DeclaredSubintegrals"]=!={} ||
      d["ResidualConstraints"]=!={} ||
      d["CutCount"]=!=0 ||
      d["Integration"]["SupportFactors"]=!={},
    Return[
      bareEvaluationFailure[
        "NoIntegrationVariablesOrUnresolvedDistributionsRequired"
      ],
      Module
    ]
  ];

  expr=coefficientDomainToOrdinary[d["Expression"]];
  If[
    !completedAnalyticExpressionQ[expr] ||
      !FreeQ[
        expr,
        _IRMomentum | _IRDeclaredIntegral | _IRIndex | _IRTensor |
          _IRPlusDistribution
      ],
    Return[
      bareEvaluationFailure[
        "ExplicitScalarZeroVariableKernelRequired"
      ],
      Module
    ]
  ];

  expr
];

zeroVariableIntegralEvaluation[d_Association] := Module[{expr},
  expr=zeroVariableIntegralExpression[d];If[FailureQ[expr],Return[expr]];
  BareIntegralEvaluationIR[
    {d["SourceBinding"]["ID"],"ZeroVariable"},
    <|
      "EvaluationKind"->"ZeroVariableIntegral",
      "Sources"->{d["SourceBinding"]},
      "Expression"->IRScalar[expr],
      "AnalyticContext"->d["AnalyticContext"],
      "BareRegulatorStatus"->"Retained",
        "CalculationTarget"->d["CalculationTarget"]
    |>
  ]
];

EvaluateZeroVariableIntegral[___] :=
  bareEvaluationFailure["ExplicitIntegralTaskRequired"];

EvaluateZeroVariableIntegral[task_IntegralTaskIR] := Module[{valid},
  valid=ValidateIntegralTaskIR[task];If[FailureQ[valid],Return[valid]];
  zeroVariableIntegralEvaluation[integralTaskMathematicalInput[task,bareEvaluationSourceBinding[task]]]
];
