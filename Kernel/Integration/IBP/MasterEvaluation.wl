(* Structure-driven analytic evaluation of the masters declared by one exact
   IBP reduction. Evaluators are mathematical capabilities: None means their
   form does not match, Failure means a matched calculation failed, and a
   FamilyIntegralEvaluationIR is a complete analytic value. *)

ClearAll[
  ibpDefineMasterEvaluator,
  ibpMasterEvaluatorDefinitions,
  ibpMasterEvaluationRequirements,
  ibpMasterCandidateResult,
  ibpEvaluateOneMaster,
  ibpOrderMasterEvaluations,
  EvaluateIBPMasters
];

$ibpMasterEvaluators = <||>;

ibpDefineMasterEvaluator[name_String, declaration_Association] := Module[
  {required = {"Priority", "Evaluate"}},
  If[StringTrim[name] === "" || KeyExistsQ[$ibpMasterEvaluators, name] ||
      Sort[Keys[declaration]] =!= Sort[required] ||
      ! IntegerQ[declaration["Priority"]] ||
      ! MatchQ[declaration["Evaluate"], _Symbol],
    Return[Failure[
      "InvalidIBPMasterEvaluatorDeclaration",
      <|"Name" -> name, "Declaration" -> HoldForm[declaration]|>
    ], Module]
  ];
  AssociateTo[$ibpMasterEvaluators, name -> declaration];
  name
];

ibpDefineMasterEvaluator[arguments___] := Failure[
  "InvalidIBPMasterEvaluatorDeclaration",
  <|"Arguments" -> HoldForm[{arguments}]|>
];

ibpMasterEvaluatorDefinitions[] := SortBy[
  KeyValueMap[Append[#2, "Name" -> #1] &, $ibpMasterEvaluators],
  {Lookup[#, "Priority"] &, Lookup[#, "Name"] &}
];

ibpMasterEvaluationRequirements[
  problem_IBPReductionProblemIR,
  requirements_Association
] := Module[{required, conditions, permittedSymbols, conditionSymbols},
  required = {"Normalization", "KinematicConditions"};
  If[Sort[Keys[requirements]] =!= Sort[required] ||
      ! MemberQ[
        {"MinkowskiDMeasure", "MinkowskiIPiNormalized"},
        requirements["Normalization"]
      ],
    Return[Failure["InvalidIBPMasterEvaluationRequirements", <||>], Module]
  ];
  conditions = DeleteDuplicates@Join[
    Lookup[problem[[2]], "BranchConditions", {}],
    requirements["KinematicConditions"]
  ];
  If[! ListQ[conditions] || ! analyticConditionStructureQ[conditions] ||
      MemberQ[conditions, False],
    Return[Failure["InvalidIBPMasterEvaluationConditions", <||>], Module]
  ];
  permittedSymbols = Union[
    problem[[2, "Parameters"]],
    analyticExpressionScalarSymbols[problem[[2, "Dimension"]]]
  ];
  conditionSymbols = analyticExpressionScalarSymbols[conditions];
  If[! ContainsAll[permittedSymbols, conditionSymbols],
    Return[Failure[
      "IBPMasterEvaluationConditionsUseUndeclaredParameters",
      <|"Undeclared" -> Complement[conditionSymbols, permittedSymbols]|>
    ], Module]
  ];
  Join[requirements, <|"KinematicConditions" -> conditions|>]
];

ibpMasterCandidateResult[
  evaluator_Association,
  problem_IBPReductionProblemIR,
  master_IBPIntegralIR,
  requirements_Association
] := Module[{result, validation},
  result = evaluator["Evaluate"][problem, master, requirements];
  If[result === None || FailureQ[result], Return[result, Module]];
  If[! MatchQ[result, _FamilyIntegralEvaluationIR],
    Return[Failure[
      "IBPMasterEvaluatorContractViolation",
      <|"Evaluator" -> evaluator["Name"], "Actual" -> Head[result]|>
    ], Module]
  ];
  validation = ValidateFamilyIntegralEvaluationIR[result];
  If[FailureQ[validation],
    Return[Failure[
      "IBPMasterEvaluatorContractViolation",
      <|"Evaluator" -> evaluator["Name"], "Cause" -> validation|>
    ], Module]
  ];
  If[result[[2, "Integral"]] =!= master ||
      result[[2, "ProblemID"]] =!= problem[[1]] ||
      result[[2, "ProblemSignature"]] =!= Hash[problem, "SHA256"] ||
      result[[2, "Normalization"]] =!= requirements["Normalization"],
    Return[Failure[
      "IBPMasterEvaluatorIdentityMismatch",
      <|"Evaluator" -> evaluator["Name"], "Master" -> master|>
    ], Module]
  ];
  result
];

ibpEvaluateOneMaster[
  problem_IBPReductionProblemIR,
  master_IBPIntegralIR,
  requirements_Association
] := Module[{result},
  Do[
    result = ibpMasterCandidateResult[
      evaluator, problem, master, requirements
    ];
    If[result === None, Continue[]];
    Return[result, Module],
    {evaluator, ibpMasterEvaluatorDefinitions[]}
  ];
  None
];

ibpOrderMasterEvaluations[masters_List, evaluations_List] := Map[
  Function[master,
    SelectFirst[
      evaluations,
      SameQ[#[[2, "Integral"]], master] &,
      Missing["NotFound"]
    ]
  ],
  masters
];

EvaluateIBPMasters[
  problem_IBPReductionProblemIR,
  reduction_IBPReductionResultIR,
  requirements_Association
] := Module[
  {record, checkedRequirements, masters, routed,
   failure, evaluations, remaining, remainder},
  record = ibpMasterEvaluationReductionRecord[problem, reduction];
  If[FailureQ[record], Return[record, Module]];
  checkedRequirements = ibpMasterEvaluationRequirements[problem, requirements];
  If[FailureQ[checkedRequirements], Return[checkedRequirements, Module]];
  masters = record["Masters"];
  If[masters === {}, Return[{}, Module]];
  routed = ibpEvaluateOneMaster[problem, #, checkedRequirements] & /@ masters;
  failure = SelectFirst[routed, FailureQ, None];
  If[FailureQ[failure], Return[failure, Module]];
  evaluations = DeleteCases[routed, None];
  remaining = Pick[masters, SameQ[#, None] & /@ routed];
  If[remaining === {}, Return[evaluations, Module]];
  remainder = IBPMasterEvaluationRemainderIR[
    {problem[[1]], "IBPMasterEvaluationRemainder"},
    <|
      "Problem" -> problem,
      "Reduction" -> reduction,
      "Evaluations" -> evaluations,
      "RemainingMasters" -> remaining,
      "Normalization" -> checkedRequirements["Normalization"],
      "KinematicConditions" -> checkedRequirements["KinematicConditions"]
    |>
  ];
  ValidateIBPMasterEvaluationRemainderIR[remainder]
];

EvaluateIBPMasters[
  input_IBPMasterEvaluationRemainderIR
] := Module[
  {
    validated, data, problem, reduction, record, checkedRequirements,
    routed, failure, newEvaluations, evaluations, remaining, ordered,
    remainder
  },
  validated = ValidateIBPMasterEvaluationRemainderIR[input];
  If[FailureQ[validated], Return[validated, Module]];
  data = validated[[2]];
  problem = data["Problem"];
  reduction = data["Reduction"];
  record = ibpMasterEvaluationReductionRecord[problem, reduction];
  If[FailureQ[record], Return[record, Module]];
  checkedRequirements = ibpMasterEvaluationRequirements[
    problem,
    <|
      "Normalization" -> data["Normalization"],
      "KinematicConditions" -> data["KinematicConditions"]
    |>
  ];
  If[FailureQ[checkedRequirements], Return[checkedRequirements, Module]];
  routed = ibpEvaluateOneMaster[
      problem, #, checkedRequirements
    ] & /@ data["RemainingMasters"];
  failure = SelectFirst[routed, FailureQ, None];
  If[FailureQ[failure], Return[failure, Module]];
  newEvaluations = DeleteCases[routed, None];
  evaluations = Join[data["Evaluations"], newEvaluations];
  remaining = Pick[
    data["RemainingMasters"],
    SameQ[#, None] & /@ routed
  ];
  ordered = ibpOrderMasterEvaluations[record["Masters"], evaluations];
  If[remaining === {},
    If[MemberQ[ordered, _Missing],
      Return[Failure["IncompleteIBPMasterEvaluationContinuation", <||>], Module]
    ];
    Return[ordered, Module]
  ];
  remainder = IBPMasterEvaluationRemainderIR[
    input[[1]],
    Join[
      data,
      <|
        "Evaluations" -> DeleteCases[ordered, _Missing],
        "RemainingMasters" -> remaining,
        "KinematicConditions" -> checkedRequirements["KinematicConditions"]
      |>
    ]
  ];
  ValidateIBPMasterEvaluationRemainderIR[remainder]
];

EvaluateIBPMasters[arguments___] := Failure[
  "InvalidIBPMasterEvaluationInput",
  <|"Arguments" -> HoldForm[{arguments}]|>
];
