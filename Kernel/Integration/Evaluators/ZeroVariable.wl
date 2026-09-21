(* Exact evaluation of Bare tasks with no remaining integration variables.
   This is a terminal analytic contribution evaluator, not a collection or
   matrix-element assembler. *)

ClearAll[EvaluateZeroVariableIntegral];

EvaluateZeroVariableIntegral[
  task:IntegralTaskIR[id_,d_Association]
] := Module[{validation,expr},
  validation=ValidateIntegralTaskIR[task];
  If[FailureQ[validation],Return[validation,Module]];

  If[
    d["Integration"]["Variables"]=!={} ||
      d["Integration"]["DeclaredSubintegrals"]=!={} ||
      d["Cut"]["Particles"]=!={} ||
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

  BareIntegralEvaluationIR[
    {id,"ZeroVariable"},
    <|
      "EvaluationKind"->"ZeroVariableIntegral",
      "Sources"->{bareEvaluationSourceBinding[task]},
      "Expression"->IRScalar[expr],
      "BareRegulatorStatus"->"Retained",
        "CalculationTarget"->d["CalculationTarget"]
    |>
  ]
];

EvaluateZeroVariableIntegral[___] :=
  bareEvaluationFailure["ExplicitIntegralTaskRequired"];
