(* Exact evaluation of Bare tasks with no remaining integration variables.
   This is a terminal analytic contribution evaluator, not a collection or
   matrix-element assembler. *)

ClearAll[zeroVariableIntegralExpression,zeroVariableIntegralAdmission,zeroVariableIntegralEvaluation,
  zeroVariablePrepare];

DefineIntegralReduction["ZeroVariable",<|
  "Structure"-><|"CoordinateRoles"->{}|>,
  "Domain"->"An explicit scalar analytic kernel with no integration variables, cut particles, support factors, unresolved distributions or declared subintegrals.",
  "Priority"->0,"Prepare"->zeroVariablePrepare,"Prepared"->Association,
  "Evaluate"->zeroVariableIntegralEvaluation|>];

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

zeroVariableIntegralAdmission[d_Association] := Module[{expr},
  expr=zeroVariableIntegralExpression[d];If[FailureQ[expr],Return[expr]];
  <|"Expression"->IRScalar[expr]|>
];

zeroVariableIntegralEvaluation[d_Association] := IntegralReductionValue[d["Expression"]];
zeroVariablePrepare[input_Association,_Association] :=
  Replace[zeroVariableIntegralAdmission[input],Failure[tag:(
    "NoIntegrationVariablesOrUnresolvedDistributionsRequired"|
    "ExplicitScalarZeroVariableKernelRequired"),details_Association] :>
      IntegralReductionNotApplicable[tag,details]];
