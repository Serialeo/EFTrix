(* Connect the exact reductions of all projection subfamilies to exact analytic
   evaluations of the actual masters. This layer does not select a master basis
   and does not infer an integral normalization. It consumes the normalization
   convention recorded by the exact IntegralTaskIR -> IBPFamilyProjection
   transformation. *)

ClearAll[
  masterEvaluationFailure,
  masterEvaluationIntegral,
  masterEvaluationReductionRecord,
  masterEvaluationData,
  BuildIBPMasterEvaluation,
  ValidateIBPMasterEvaluationIR
];

masterEvaluationFailure[tag_, data_Association : <||>] := Failure[tag, data];

masterEvaluationIntegral[
  AnalyticIntegralEvaluationIR[_, data_Association]
] := Lookup[data, "Integral", Missing["NotSpecified"]];

masterEvaluationReductionRecord[
  problem : IBPReductionProblemIR[problemID_, problemData_Association],
  reduction : IBPReductionResultIR[_, reductionData_Association]
] := Module[
  {family, requirements, masters, masterValidations, resultRules, invalidRules, resultLeft,
   allowedReducedIntegrals, incompleteTargets},
  If[! SameQ[reductionData["ProblemID"], problemID],
    Return[masterEvaluationFailure[
      "IBPMasterReductionProblemMismatch",
      <|"ProjectionProblemID" -> problemID,
        "ReductionProblemID" -> reductionData["ProblemID"]|>
    ], Module]
  ];
  requirements = reductionData["Qualification"][[2, "Requirements"]];
  If[! SameQ[Lookup[requirements, "ProblemID", None], problemID] ||
      ! SameQ[Lookup[requirements, "Problem", None], problem],
    Return[masterEvaluationFailure[
      "IBPReductionProblemEvidenceMismatch",
      <|"ProblemID" -> problemID, "ReductionID" -> reduction[[1]]|>
    ], Module]
  ];
  family = problemData["Family"];
  masters = DeleteDuplicates[reductionData["Masters"]];
  If[Length[masters] =!= Length[reductionData["Masters"]],
    Return[masterEvaluationFailure[
      "UniqueIBPMastersRequired",
      <|"ProblemID" -> problemID, "Masters" -> reductionData["Masters"]|>
    ], Module]
  ];
  masterValidations = ValidateIBPIntegralIR /@ masters;
  If[AnyTrue[masterValidations, FailureQ],
    Return[SelectFirst[masterValidations, FailureQ], Module]
  ];
  If[! AllTrue[
      masters,
      MatchQ[#, IBPIntegralIR[family, powers_List] /;
        Length[powers] === Length[problemData["Propagators"]]] &
    ],
    Return[masterEvaluationFailure[
      "IBPMasterFamilyMismatch",
      <|"ProblemID" -> problemID, "Family" -> family,
        "Masters" -> masters|>
    ], Module]
  ];
  resultRules = reductionData["Results"];
  invalidRules = Select[
    resultRules,
    ! MatchQ[#, Rule[_IBPIntegralIR, _]] &
  ];
  If[invalidRules =!= {},
    Return[masterEvaluationFailure[
      "InvalidIBPReductionRulesForMasterEvaluation",
      <|"ProblemID" -> problemID, "Rules" -> invalidRules|>
    ], Module]
  ];
  resultLeft = First /@ resultRules;
  If[
    ! DuplicateFreeQ[resultLeft] ||
      ! AllTrue[
        resultLeft,
        MatchQ[#, IBPIntegralIR[family, powers_List] /;
          Length[powers] === Length[problemData["Propagators"]]] &
      ],
    Return[masterEvaluationFailure[
      "InvalidIBPReductionRuleTargets",
      <|"ProblemID" -> problemID, "Targets" -> resultLeft|>
    ], Module]
  ];
  allowedReducedIntegrals = Join[resultLeft, masters];
  incompleteTargets = Select[
    problemData["Targets"],
    ! MemberQ[allowedReducedIntegrals, #] &
  ];
  If[incompleteTargets =!= {},
    Return[masterEvaluationFailure[
      "IBPReductionDoesNotCoverProjectionTargets",
      <|"ProblemID" -> problemID, "Targets" -> incompleteTargets|>
    ], Module]
  ];
  If[
    ! AllTrue[
      resultRules,
      Function[rule,
        Complement[
          DeleteDuplicates@Cases[
            Last[rule], _IBPIntegralIR, {0, Infinity}
          ],
          masters
        ] === {}
      ]
    ],
    Return[masterEvaluationFailure[
      "IBPReductionNotClosedOnDeclaredMasters",
      <|"ProblemID" -> problemID, "Results" -> resultRules,
        "Masters" -> masters|>
    ], Module]
  ];
  <|
    "Problem" -> problem,
    "ReductionResult" -> reduction,
    "Masters" -> masters,
    "ResultRules" -> resultRules
  |>
];

masterEvaluationData[
  projection : IBPFamilyProjectionIR[projectionID_, projectionData_Association],
  reductions_List,
  evaluations_List
] := Module[
  {projectionValidation, problems, reductionValidations, problemIDs,
   reductionProblemIDs, orderedReductions, reductionRecords, failure,
   normalization, masters, evaluatedObjects, badEvaluation, evaluationIntegrals,
   groups, missingMasters, extraMasters, masterRules, resultRules,
   reducedCombination, remainingMasters, evaluatedCombination, evaluatedResults,
   sourceExpression, boundaryData, verification},
  projectionValidation = ValidateIBPFamilyProjectionIR[projection];
  If[FailureQ[projectionValidation], Return[projectionValidation, Module]];
  problems = projectionData["Problems"];
  If[Length[reductions] =!= Length[problems],
    Return[masterEvaluationFailure[
      "IBPMasterReductionProblemCoverageMismatch",
      <|"ProjectionProblemIDs" -> (#[[1]] &) /@ problems,
        "ReductionProblemIDs" -> Cases[
          reductions,
          IBPReductionResultIR[_, reductionData_Association] :>
            Lookup[reductionData, "ProblemID", Missing["NotSpecified"]],
          {1}
        ]|>
    ], Module]
  ];
  reductionValidations = ValidateIBPReductionResultIR /@ reductions;
  If[AnyTrue[reductionValidations, FailureQ],
    Return[SelectFirst[reductionValidations, FailureQ], Module]
  ];
  problemIDs = (#[[1]] &) /@ problems;
  reductionProblemIDs = (#[[2, "ProblemID"]] &) /@ reductions;
  If[
    ! DuplicateFreeQ[reductionProblemIDs] ||
      ! AllTrue[problemIDs, Count[reductionProblemIDs, #, {1}] === 1 &],
    Return[masterEvaluationFailure[
      "IBPMasterReductionProblemCoverageMismatch",
      <|"ProjectionProblemIDs" -> problemIDs,
        "ReductionProblemIDs" -> reductionProblemIDs|>
    ], Module]
  ];
  orderedReductions = Map[
    Function[problemID,
      SelectFirst[
        reductions,
        SameQ[#[[2, "ProblemID"]], problemID] &
      ]
    ],
    problemIDs
  ];
  reductionRecords = MapThread[
    masterEvaluationReductionRecord,
    {problems, orderedReductions}
  ];
  failure = SelectFirst[reductionRecords, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  normalization = projectionData["IntegralNormalization"];
  If[
    normalization["FamilyMeasure"] =!= "MinkowskiDMeasure" ||
      normalization["NormalizationAccounting"] =!=
        "ExactProjectionFactorization" ||
      ! TrueQ[normalization["SourceNormalizationNotReapplied"]],
    Return[masterEvaluationFailure[
      "UnsupportedIBPMasterIntegralNormalization",
      <|"IntegralNormalization" -> normalization|>
    ], Module]
  ];
  masters = DeleteDuplicates@Flatten[(#["Masters"] &) /@ reductionRecords, 1];
  evaluatedObjects = ValidateAnalyticIntegralEvaluationIR /@ evaluations;
  badEvaluation = SelectFirst[evaluatedObjects, FailureQ, Missing["NotFound"]];
  If[FailureQ[badEvaluation], Return[badEvaluation, Module]];
  evaluationIntegrals = masterEvaluationIntegral /@ evaluatedObjects;
  groups = GatherBy[evaluatedObjects, masterEvaluationIntegral];
  If[AnyTrue[groups, Length[#] =!= 1 &],
    Return[masterEvaluationFailure[
      "DuplicateIBPMasterAnalyticEvaluation",
      <|"Integrals" -> evaluationIntegrals|>
    ], Module]
  ];
  missingMasters = Complement[masters, evaluationIntegrals];
  extraMasters = Complement[evaluationIntegrals, masters];
  If[missingMasters =!= {} || extraMasters =!= {},
    Return[masterEvaluationFailure[
      "IncompleteIBPMasterAnalyticEvaluations",
      <|"MissingMasters" -> missingMasters,
        "ExtraIntegrals" -> extraMasters|>
    ], Module]
  ];
  If[
    ! AllTrue[
      evaluatedObjects,
      Function[evaluation,
        evaluation[[2, "Normalization"]] === normalization["FamilyMeasure"] &&
          AnyTrue[
            reductionRecords,
            Function[record,
              SameQ[evaluation[[2, "Problem"]], record["Problem"]] &&
                MemberQ[record["Masters"], evaluation[[2, "Integral"]]]
            ]
          ]
      ]
    ],
    Return[masterEvaluationFailure[
      "IBPMasterAnalyticEvaluationConventionMismatch",
      <|"FamilyMeasure" -> normalization["FamilyMeasure"]|>
    ], Module]
  ];
  masterRules = Map[
    Function[evaluation,
      evaluation[[2, "Integral"]] -> evaluation[[2, "Expression"]]
    ],
    evaluatedObjects
  ];
  resultRules = Flatten[(#["ResultRules"] &) /@ reductionRecords, 1];
  reducedCombination = projectionData["IntegralCombination"] /. resultRules;
  remainingMasters = DeleteDuplicates@Cases[
    reducedCombination, _IBPIntegralIR, {0, Infinity}
  ];
  If[Complement[remainingMasters, masters] =!= {},
    Return[masterEvaluationFailure[
      "ProjectionCombinationNotReducedToDeclaredMasters",
      <|"RemainingIntegrals" -> remainingMasters|>
    ], Module]
  ];
  evaluatedCombination = reducedCombination /. masterRules;
  If[! FreeQ[evaluatedCombination, _IBPIntegralIR],
    Return[masterEvaluationFailure[
      "UnevaluatedIBPMasterRemains",
      <|"Expression" -> HoldForm[evaluatedCombination]|>
    ], Module]
  ];
  evaluatedResults = resultRules /. Rule[left_, right_] :>
    Rule[left, right /. masterRules];
  If[
    ! AllTrue[evaluatedResults, FreeQ[Last[#], _IBPIntegralIR] &],
    Return[masterEvaluationFailure[
      "UnevaluatedIBPMasterInReductionRules",
      <|"Results" -> evaluatedResults|>
    ], Module]
  ];
  sourceExpression = If[
    projectionData["ExternalFactor"] === IRScalar[1],
    IRScalar[evaluatedCombination],
    IRProduct[{
      projectionData["ExternalFactor"],
      IRScalar[evaluatedCombination]
    }]
  ];
  boundaryData = Map[
    Function[evaluation,
      <|
        "Master" -> evaluation[[2, "Integral"]],
        "ProblemID" -> evaluation[[2, "Problem"]][[1]],
        "ScaleSquared" -> evaluation[[2, "ScaleSquared"]],
        "ScalePower" -> evaluation[[2, "ScalePower"]],
        "BoundaryCoefficient" -> evaluation[[2, "BoundaryCoefficient"]],
        "ConvergenceDomain" -> evaluation[[2, "ConvergenceDomain"]],
        "KinematicConditions" -> evaluation[[2, "KinematicConditions"]],
        "AnalyticContinuation" -> evaluation[[2, "AnalyticContinuation"]]
      |>
    ],
    evaluatedObjects
  ];
  verification = <|
    "ProjectionValidated" -> True,
    "AllReductionProblemsMatched" -> True,
    "AllProjectionTargetsReduced" -> True,
    "ReductionsClosedOnDeclaredMasters" -> True,
    "AllMastersAnalyticallyEvaluated" -> True,
    "MasterFreeReduction" -> (masters === {}),
    "FamilyMeasureConventionMatched" -> True,
    "SourceMeasureAlreadyIncludedByProjection" -> True,
    "NoSourceMeasureReapplication" -> True,
    "NoUnevaluatedMasterRemains" -> True
  |>;
  <|
    "SourceProjection" -> projection,
    "ReductionResults" -> orderedReductions,
    "MasterEvaluations" -> evaluatedObjects,
    "MasterRules" -> masterRules,
    "EvaluatedReductionRules" -> evaluatedResults,
    "EvaluatedIntegralCombination" -> evaluatedCombination,
    "SourceIntegratedExpression" -> sourceExpression,
    "IntegralNormalization" -> normalization,
    "BoundaryData" -> boundaryData,
    "Verification" -> verification,
    "Provenance" -> <|
      "ProjectionID" -> projectionID,
      "ReductionResultIDs" -> (#[[1]] &) /@ orderedReductions,
      "ProblemIDs" -> problemIDs,
      "Construction" -> "ExactReductionMasterSubstitution"
    |>,
    "Diagnostics" -> {}
  |>
];

BuildIBPMasterEvaluation[
  projection_IBPFamilyProjectionIR,
  reductions_List,
  evaluations_List
] := Module[{data},
  data = masterEvaluationData[projection, reductions, evaluations];
  If[
    FailureQ[data],
    data,
    IBPMasterEvaluationIR[
      {projection[[1]], (#[[1]] &) /@ reductions, "AnalyticMasters"},
      data
    ]
  ]
];

BuildIBPMasterEvaluation[projection_, reductions_, evaluations_] :=
  masterEvaluationFailure[
    "InvalidIBPMasterEvaluationInput",
    <|
      "Projection" -> HoldForm[projection],
      "ReductionResults" -> HoldForm[reductions],
      "Evaluations" -> HoldForm[evaluations]
    |>
  ];

ValidateIBPMasterEvaluationIR[
  object : IBPMasterEvaluationIR[_, data_Association]
] := Module[{required, missing, rebuilt},
  required = {"SourceProjection", "ReductionResults", "MasterEvaluations"};
  missing = Select[required, ! KeyExistsQ[data, #] &];
  If[missing =!= {},
    Return[masterEvaluationFailure[
      "IncompleteIBPMasterEvaluationIR",
      <|"MissingKeys" -> missing|>
    ], Module]
  ];
  rebuilt = BuildIBPMasterEvaluation[
    data["SourceProjection"],
    data["ReductionResults"],
    data["MasterEvaluations"]
  ];
  If[FailureQ[rebuilt], Return[rebuilt, Module]];
  If[
    SameQ[object, rebuilt],
    object,
    masterEvaluationFailure[
      "IBPMasterEvaluationReconstructionMismatch"
    ]
  ]
];

ValidateIBPMasterEvaluationIR[_] := masterEvaluationFailure[
  "InvalidIBPMasterEvaluationIR"
];
