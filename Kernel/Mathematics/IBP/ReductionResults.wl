(* Exact linear combinations over a declared rational coefficient field and
   complete target/master closure. Backend adapters own parsing and convert
   their native payloads to these current mathematical rules. *)
ClearAll[ibpReductionExpressionQ,ibpValidateReductionRules];

ibpReductionExpressionQ[
  expression_,
  family_String,
  propagatorCount_Integer,
  parameters_List
] := Module[{integrals, variables, converted, constant, coefficients},
  If[! FreeQ[HoldComplete[expression], _Real | _Missing | _Failure | $Failed],
    Return[False]
  ];
  integrals = DeleteDuplicates@Cases[expression, _IBPIntegralIR, {0, Infinity}];
  If[
    ! AllTrue[integrals, MatchQ[#, IBPIntegralIR[family, p_List] /;
      Length[p] === propagatorCount && AllTrue[p, IntegerQ]] &],
    Return[False]
  ];
  variables = Table[Unique["ibpMaster"], Length[integrals]];
  converted = Expand[expression /. Thread[integrals -> variables]];
  If[
    ! PolynomialQ[converted, variables] ||
      AnyTrue[variables, Exponent[converted, #] > 1 &],
    Return[False]
  ];
  constant = converted /. Thread[variables -> 0];
  If[! TrueQ[PossibleZeroQ[constant]], Return[False]];
  coefficients = Coefficient[converted, #] & /@ variables;
  AllTrue[coefficients, coefficientDomainRationalQ[#, parameters] &]
];

ibpValidateReductionRules[
  rules_,
  masters_List,
  problem : IBPReductionProblemIR[_, problemData_Association]
] := Module[{targets, family, count, parameters, left, right, integrals},
  targets = problemData["Targets"];
  family = problemData["Family"];
  count = Length[problemData["Propagators"]];
  parameters = problemData["Parameters"];
  If[
    ! ListQ[rules] || ! AllTrue[rules, MatchQ[#, _Rule] &] ||
      Sort[First /@ rules] =!= Sort[targets],
    Return[Failure[
      "IBPReductionTargetsMismatch",
      <|"ExpectedTargets" -> targets, "Rules" -> HoldForm[rules]|>
    ]]
  ];
  If[
    ! AllTrue[masters, MatchQ[#, IBPIntegralIR[family, p_List] /;
      Length[p] === count && AllTrue[p, IntegerQ]] &],
    Return[Failure[
      "IBPMasterStructureInvalid",
      <|"Masters" -> HoldForm[masters]|>
    ]]
  ];
  Do[
    left = rule[[1]];
    right = rule[[2]];
    If[
      ! ibpReductionExpressionQ[right, family, count, parameters],
      Return[Failure[
        "IBPReductionCoefficientStructureInvalid",
        <|"Target" -> left, "RightHandSide" -> HoldForm[right]|>
      ], Module]
    ];
    integrals = DeleteDuplicates@Cases[right, _IBPIntegralIR, {0, Infinity}];
    If[! ContainsAll[masters, integrals],
      Return[Failure[
        "IBPReductionUsesUndeclaredMaster",
        <|"Target" -> left, "Integrals" -> integrals, "Masters" -> masters|>
      ], Module]
    ],
    {rule, rules}
  ];
  <|"Results" -> rules, "Masters" -> masters|>
];
