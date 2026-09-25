(* A master-evaluation remainder is the unresolved mathematical family
   problem, not a solver status. Completed values and remaining masters form
   an exact partition of the reduction's declared master basis. *)

ClearAll[
  ibpMasterEvaluationFailure,
  ibpMasterEvaluationIntegral,
  ibpMasterEvaluationReductionRecord,
  ibpMasterEvaluationRemainderValidation,
  ValidateIBPMasterEvaluationRemainderIR,
  ibpSourceMasterResultValidation,
  ibpSourceEvaluationRemainderValidation,
  ValidateIBPSourceEvaluationRemainderIR
];

ibpMasterEvaluationFailure[tag_, data_Association : <||>] := Failure[tag, data];

ibpMasterEvaluationIntegral[
  FamilyIntegralEvaluationIR[_, data_Association]
] := Lookup[data, "Integral", Missing["NotSpecified"]];

ibpMasterEvaluationReductionRecord[
  problem_IBPReductionProblemIR,
  reduction_IBPReductionResultIR
] := Module[
  {
    problemValidation, reductionValidation, record, rules, masters, targets,
    validation
  },
  problemValidation = ValidateIBPReductionProblemIR[problem];
  If[FailureQ[problemValidation], Return[problemValidation, Module]];
  reductionValidation = ValidateIBPReductionResultIR[reduction];
  If[FailureQ[reductionValidation], Return[reductionValidation, Module]];
  record = ibpSourceEvaluationReductionRecord[problem, reduction];
  If[FailureQ[record], Return[record, Module]];
  rules = record["ResultRules"];
  masters = record["Masters"];
  targets = problem[[2, "Targets"]];
  rules = Join[
    rules,
    (# -> #) & /@ Select[
      targets,
      MemberQ[masters, #] && ! MemberQ[First /@ rules, #] &
    ]
  ];
  validation = ibpValidateReductionRules[rules, masters, problem];
  If[FailureQ[validation], validation, record]
];

ibpMasterEvaluationRemainderValidation[id_, data_Association] := Module[
  {
    required, problem, reduction, record, normalization, conditions,
    evaluations, validatedEvaluations, badEvaluation, evaluationIntegrals,
    remaining, masters, permittedSymbols, conditionSymbols
  },
  required = {
    "Problem", "Reduction", "Evaluations", "RemainingMasters",
    "Normalization", "KinematicConditions"
  };
  If[Sort[Keys[data]] =!= Sort[required],
    Return[ibpMasterEvaluationFailure[
      "InvalidIBPMasterEvaluationRemainderFields",
      <|"MissingKeys" -> Complement[required, Keys[data]],
        "UnknownKeys" -> Complement[Keys[data], required]|>
    ], Module]
  ];
  If[! ibpReductionExplicitQ[id],
    Return[ibpMasterEvaluationFailure[
      "InvalidIBPMasterEvaluationRemainderID",
      <|"ID" -> HoldForm[id]|>
    ], Module]
  ];
  problem = data["Problem"];
  reduction = data["Reduction"];
  If[FailureQ[ValidateIBPReductionProblemIR[problem]] ||
      FailureQ[ValidateIBPReductionResultIR[reduction]],
    Return[ibpMasterEvaluationFailure[
      "InvalidIBPMasterEvaluationRemainderInputs"
    ], Module]
  ];
  If[id =!= {problem[[1]], "IBPMasterEvaluationRemainder"},
    Return[ibpMasterEvaluationFailure[
      "InvalidIBPMasterEvaluationRemainderID",
      <|"ID" -> HoldForm[id], "ProblemID" -> problem[[1]]|>
    ], Module]
  ];
  record = ibpMasterEvaluationReductionRecord[problem, reduction];
  If[FailureQ[record], Return[record, Module]];
  normalization = data["Normalization"];
  conditions = data["KinematicConditions"];
  If[! MemberQ[{"MinkowskiDMeasure", "MinkowskiIPiNormalized"}, normalization] ||
      ! ListQ[conditions] || ! analyticConditionStructureQ[conditions] ||
      MemberQ[conditions, False],
    Return[ibpMasterEvaluationFailure[
      "InvalidIBPMasterEvaluationRequirements"
    ], Module]
  ];
  permittedSymbols = Union[
    problem[[2, "Parameters"]],
    analyticExpressionScalarSymbols[problem[[2, "Dimension"]]]
  ];
  conditionSymbols = analyticExpressionScalarSymbols[conditions];
  If[! ContainsAll[permittedSymbols, conditionSymbols],
    Return[ibpMasterEvaluationFailure[
      "IBPMasterEvaluationConditionsUseUndeclaredParameters",
      <|"Undeclared" -> Complement[conditionSymbols, permittedSymbols]|>
    ], Module]
  ];
  evaluations = data["Evaluations"];
  remaining = data["RemainingMasters"];
  If[! ListQ[evaluations] || ! ListQ[remaining] || remaining === {} ||
      ! DuplicateFreeQ[remaining],
    Return[ibpMasterEvaluationFailure[
      "InvalidIBPMasterEvaluationPartition"
    ], Module]
  ];
  validatedEvaluations = ValidateFamilyIntegralEvaluationIR /@ evaluations;
  badEvaluation = SelectFirst[validatedEvaluations, FailureQ, None];
  If[FailureQ[badEvaluation], Return[badEvaluation, Module]];
  evaluationIntegrals = ibpMasterEvaluationIntegral /@ validatedEvaluations;
  If[! DuplicateFreeQ[evaluationIntegrals],
    Return[ibpMasterEvaluationFailure[
      "DuplicateIBPMasterEvaluations"
    ], Module]
  ];
  masters = record["Masters"];
  If[Sort[Join[evaluationIntegrals, remaining]] =!= Sort[masters] ||
      Length[evaluationIntegrals] + Length[remaining] =!= Length[masters] ||
      ! AllTrue[
        validatedEvaluations,
        Function[evaluation,
          evaluation[[2, "ProblemID"]] === problem[[1]] &&
            evaluation[[2, "ProblemSignature"]] === Hash[problem, "SHA256"] &&
            evaluation[[2, "Normalization"]] === normalization
        ]
      ],
    Return[ibpMasterEvaluationFailure[
      "InvalidIBPMasterEvaluationPartition"
    ], Module]
  ];
  IBPMasterEvaluationRemainderIR[id, data]
];

ibpMasterEvaluationRemainderValidation[id_, data_] :=
  ibpMasterEvaluationFailure[
    "InvalidIBPMasterEvaluationRemainderData",
    <|"ID" -> HoldForm[id], "Data" -> HoldForm[data]|>
  ];

ValidateIBPMasterEvaluationRemainderIR[
  remainder : IBPMasterEvaluationRemainderIR[id_, data_Association]
] := ibpMasterEvaluationRemainderValidation[id, data];

ValidateIBPMasterEvaluationRemainderIR[remainder_] :=
  ibpMasterEvaluationFailure[
    "InvalidIBPMasterEvaluationRemainderIR",
    <|"Remainder" -> HoldForm[remainder]|>
  ];

ibpSourceMasterResultValidation[
  problem_IBPReductionProblemIR,
  reduction_IBPReductionResultIR,
  result_List,
  normalization_String
] := Module[
  {record, evaluations, badEvaluation, integrals},
  record = ibpMasterEvaluationReductionRecord[problem, reduction];
  If[FailureQ[record], Return[record, Module]];
  evaluations = ValidateFamilyIntegralEvaluationIR /@ result;
  badEvaluation = SelectFirst[evaluations, FailureQ, None];
  If[FailureQ[badEvaluation], Return[badEvaluation, Module]];
  integrals = ibpMasterEvaluationIntegral /@ evaluations;
  If[! DuplicateFreeQ[integrals] ||
      Sort[integrals] =!= Sort[record["Masters"]] ||
      ! AllTrue[
        evaluations,
        Function[evaluation,
          evaluation[[2, "ProblemID"]] === problem[[1]] &&
            evaluation[[2, "ProblemSignature"]] === Hash[problem, "SHA256"] &&
            evaluation[[2, "Normalization"]] === normalization
        ]
      ],
    Return[ibpMasterEvaluationFailure[
      "InvalidIBPSourceMasterEvaluationCoverage",
      <|"ProblemID" -> problem[[1]]|>
    ], Module]
  ];
  evaluations
];

ibpSourceMasterResultValidation[
  problem_IBPReductionProblemIR,
  reduction_IBPReductionResultIR,
  remainder_IBPMasterEvaluationRemainderIR,
  normalization_String
] := Module[{validated},
  validated = ValidateIBPMasterEvaluationRemainderIR[remainder];
  If[FailureQ[validated], Return[validated, Module]];
  If[validated[[2, "Problem"]] =!= problem ||
      validated[[2, "Reduction"]] =!= reduction ||
      validated[[2, "Normalization"]] =!= normalization,
    Return[ibpMasterEvaluationFailure[
      "IBPSourceMasterEvaluationRemainderMismatch",
      <|"ProblemID" -> problem[[1]]|>
    ], Module]
  ];
  validated
];

ibpSourceMasterResultValidation[problem_, reduction_, result_, normalization_] :=
  ibpMasterEvaluationFailure[
    "InvalidIBPSourceMasterEvaluationResult",
    <|
      "Problem" -> HoldForm[problem],
      "Reduction" -> HoldForm[reduction],
      "Result" -> HoldForm[result],
      "Normalization" -> HoldForm[normalization]
    |>
  ];

ibpSourceEvaluationRemainderValidation[id_, data_Association] := Module[
  {
    required, projection, projectionValidation, problems, reductions,
    masterResults, normalization, remainingData, remainingVariables,
    reductionValidations, resultValidations, failure, probe
  },
  required = {
    "Projection", "Reductions", "MasterResults", "RemainingIntegralData"
  };
  If[Sort[Keys[data]] =!= Sort[required],
    Return[ibpMasterEvaluationFailure[
      "InvalidIBPSourceEvaluationRemainderFields",
      <|
        "MissingKeys" -> Complement[required, Keys[data]],
        "UnknownKeys" -> Complement[Keys[data], required]
      |>
    ], Module]
  ];
  projection = data["Projection"];
  projectionValidation = ValidateIBPFamilyProjectionIR[projection];
  If[FailureQ[projectionValidation], Return[projectionValidation, Module]];
  If[id =!= {projection[[1, 1]], "IBPSourceEvaluationRemainder"} ||
      ! ibpReductionExplicitQ[id],
    Return[ibpMasterEvaluationFailure[
      "InvalidIBPSourceEvaluationRemainderID",
      <|"ID" -> HoldForm[id]|>
    ], Module]
  ];
  problems = projection[[2, "Problems"]];
  reductions = data["Reductions"];
  masterResults = data["MasterResults"];
  normalization = projection[[2, "FamilyMeasure"]];
  If[! ListQ[reductions] || ! ListQ[masterResults] ||
      Length[reductions] =!= Length[problems] ||
      Length[masterResults] =!= Length[problems] ||
      FreeQ[masterResults, _IBPMasterEvaluationRemainderIR, {1}],
    Return[ibpMasterEvaluationFailure[
      "InvalidIBPSourceEvaluationRemainderCoverage"
    ], Module]
  ];
  reductionValidations = ValidateIBPReductionResultIR /@ reductions;
  failure = SelectFirst[reductionValidations, FailureQ, None];
  If[FailureQ[failure], Return[failure, Module]];
  resultValidations = MapThread[
    ibpSourceMasterResultValidation[#1, #2, #3, normalization] &,
    {problems, reductions, masterResults}
  ];
  failure = SelectFirst[resultValidations, FailureQ, None];
  If[FailureQ[failure], Return[failure, Module]];
  remainingData = data["RemainingIntegralData"];
  remainingVariables = If[
    AssociationQ[remainingData] &&
      AssociationQ[Lookup[remainingData, "Integration", None]],
    Lookup[remainingData["Integration"], "Variables", Missing["NotSpecified"]],
    Missing["NotSpecified"]
  ];
  If[! AssociationQ[remainingData] ||
      Intersection[
        Keys[remainingData],
        {"Expression", "Sources", "SourceBinding", "CalculationTarget",
          "AnalyticContext"}
      ] =!= {} ||
      ! AssociationQ[Lookup[remainingData, "Integration", None]] ||
      ! ListQ[remainingVariables] ||
      ! AllTrue[
        remainingVariables,
        AssociationQ[#] && Lookup[#, "Role", None] === "Outer" &
      ],
    Return[ibpMasterEvaluationFailure[
      "InvalidIBPSourceRemainingIntegralData"
    ], Module]
  ];
  probe = Append[remainingData, "Expression" -> IRScalar[1]];
  If[FailureQ[integralReductionRemainderCheck[probe]],
    Return[ibpMasterEvaluationFailure[
      "InvalidIBPSourceRemainingIntegralData"
    ], Module]
  ];
  IBPSourceEvaluationRemainderIR[id, data]
];

ibpSourceEvaluationRemainderValidation[id_, data_] :=
  ibpMasterEvaluationFailure[
    "InvalidIBPSourceEvaluationRemainderData",
    <|"ID" -> HoldForm[id], "Data" -> HoldForm[data]|>
  ];

ValidateIBPSourceEvaluationRemainderIR[
  remainder : IBPSourceEvaluationRemainderIR[id_, data_Association]
] := ibpSourceEvaluationRemainderValidation[id, data];

ValidateIBPSourceEvaluationRemainderIR[remainder_] :=
  ibpMasterEvaluationFailure[
    "InvalidIBPSourceEvaluationRemainderIR",
    <|"Remainder" -> HoldForm[remainder]|>
  ];
