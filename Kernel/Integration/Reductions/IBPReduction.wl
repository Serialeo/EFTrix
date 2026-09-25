(* Integration-by-parts evaluation of a full-dimensional integral over virtual
   loop momenta and reverse-unitarity cut momenta. The integral is projected
   exactly onto polynomial families, each family is reduced by Kira, and the
   resulting masters enter the structure-driven analytic evaluator registry.
   Complete values are reassembled immediately; unsupported masters remain an
   exact source-level mathematical remainder. *)

ClearAll[
  ibpReductionBackendContext,
  ibpReductionPrepare,
  ibpReductionKinematicConditions,
  ibpReductionMasterResults,
  ibpReductionEvaluate
];

DefineIntegralReduction["IBPReduction", <|
  "Structure" -> (<|"CoordinateKinds" -> #|> & /@ {{"Integration"}, {"CutIntegration"},
    {"CutIntegration", "Integration"}, {"Integration", "Outer"}, {"CutIntegration", "Outer"},
    {"CutIntegration", "Integration", "Outer"}}),
  "Context" -> <|"IBPBackend" -> ibpReductionBackendContext|>,
  "Priority" -> 50,
  "Prepare" -> ibpReductionPrepare,
  "Evaluate" -> ibpReductionEvaluate
|>];

ibpReductionBackendContext[backend_KiraBackend] := kiraBackendValidation[backend];
ibpReductionBackendContext[backend_] :=
  Failure["IBPBackendRequired", <|"Backend" -> HoldForm[backend]|>];

ibpReductionPrepare[input_Association, context_Association] := Module[{projection},
  projection = ibpFamilyProjection[input];
  If[FailureQ[projection], Return[projection]];
  If[! KeyExistsQ[context, "IBPBackend"], Return[Failure["IBPBackendRequired", <||>]]];
  <|
    "Projection" -> projection,
    "Backend" -> context["IBPBackend"],
    "Input" -> input
  |>
];

ibpReductionKinematicConditions[
  input_Association,
  problem_IBPReductionProblemIR
] := Module[{conditions, invalid, permitted},
  conditions = DeleteDuplicates@Join[
    ibpSourceEvaluationConditionList[Lookup[input, "Assumptions", True]],
    Lookup[Lookup[input, "AnalyticContext", <||>], "Conditions", {}]
  ];
  invalid = Select[conditions, ! analyticConditionStructureQ[#] &];
  If[invalid =!= {},
    Return[Failure[
      "InvalidIBPMasterSourceConditions",
      <|"Conditions" -> HoldForm[invalid]|>
    ], Module]
  ];
  permitted = Union[
    problem[[2, "Parameters"]],
    analyticExpressionScalarSymbols[problem[[2, "Dimension"]]]
  ];
  Select[
    conditions,
    ContainsAll[permitted, analyticExpressionScalarSymbols[#]] &
  ]
];

ibpReductionMasterResults[
  projection_IBPFamilyProjectionIR,
  reductions_List,
  input_Association
] := Module[{problems, normalization, conditions, results, failure},
  problems = projection[[2, "Problems"]];
  normalization = projection[[2, "FamilyMeasure"]];
  conditions = ibpReductionKinematicConditions[input, #] & /@ problems;
  failure = SelectFirst[conditions, FailureQ, None];
  If[FailureQ[failure], Return[failure, Module]];
  results = MapThread[
    EvaluateIBPMasters[
      #1,
      #2,
      <|
        "Normalization" -> normalization,
        "KinematicConditions" -> #3
      |>
    ] &,
    {problems, reductions, conditions}
  ];
  failure = SelectFirst[results, FailureQ, None];
  If[FailureQ[failure], failure, results]
];

ibpReductionEvaluate[prepared_Association] := Module[
  {
    projection, problems, reductions, masterResults, failure, remainder,
    remainingData
  },
  projection = prepared["Projection"];
  problems = IBPFamilyProjectionProblems[prepared["Projection"]];
  reductions = Map[
    Function[problem, With[{job = CompileKiraReductionJob[
        StringRiffle[ToString /@ Flatten[{problem[[1]]}], "-"], problem, prepared["Backend"]]},
      If[FailureQ[job], job, RunKiraReduction[job]]]],
    problems];
  failure = SelectFirst[reductions, FailureQ, None];
  If[failure =!= None, Return[failure]];
  masterResults = ibpReductionMasterResults[
    projection, reductions, prepared["Input"]
  ];
  If[FailureQ[masterResults], Return[masterResults, Module]];
  remainingData = ibpSourceRemainingIntegralData[prepared["Input"]];
  If[! FreeQ[masterResults, _IBPMasterEvaluationRemainderIR, {1}],
    remainder = ibpSourceEvaluationRemainder[
      projection, reductions, masterResults, prepared["Input"]
    ];
    If[FailureQ[remainder], Return[remainder, Module]];
    Return[IntegralReductionRemainder[remainder], Module]
  ];
  ibpFinishSourceEvaluation[
    projection, reductions, masterResults, remainingData
  ]
];
