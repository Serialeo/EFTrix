(* Connect the exact reductions of all projection subfamilies to exact analytic
   evaluations of the actual masters. This layer does not select a master basis
   and does not infer an integral normalization. It consumes the normalization
   convention recorded by the exact IntegralTaskIR -> IBPFamilyProjection
   transformation. *)

ClearAll[
  ibpSourceEvaluationIntegral,
  ibpSourceEvaluationReductionRecord,
  ibpSourceEvaluationData,
  AssembleIBPSourceEvaluation
];

ibpSourceEvaluationIntegral[
  FamilyIntegralEvaluationIR[_, data_Association]
] := Lookup[data, "Integral", Missing["NotSpecified"]];

ibpSourceEvaluationReductionRecord[
  problem : IBPReductionProblemIR[problemID_, problemData_Association],
  reduction : IBPReductionResultIR[_, reductionData_Association]
] := Module[
  {family, masters, masterValidations, resultRules, invalidRules, resultLeft,
   allowedReducedIntegrals, incompleteTargets},
  If[! SameQ[reductionData["ProblemID"], problemID],
    Return[ibpSourceEvaluationFailure[
      "IBPMasterReductionProblemMismatch",
      <|"ProjectionProblemID" -> problemID,
        "ReductionProblemID" -> reductionData["ProblemID"]|>
    ], Module]
  ];
  If[reductionData["ProblemSignature"] =!= Hash[problem,"SHA256"],
    Return[ibpSourceEvaluationFailure["IBPReductionProblemMismatch",
      <|"ProblemID"->problemID,"ReductionID"->reduction[[1]]|>],Module]];
  family = problemData["Family"];
  masters = DeleteDuplicates[reductionData["Masters"]];
  If[Length[masters] =!= Length[reductionData["Masters"]],
    Return[ibpSourceEvaluationFailure[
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
    Return[ibpSourceEvaluationFailure[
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
    Return[ibpSourceEvaluationFailure[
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
    Return[ibpSourceEvaluationFailure[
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
    Return[ibpSourceEvaluationFailure[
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
    Return[ibpSourceEvaluationFailure[
      "IBPReductionNotClosedOnDeclaredMasters",
      <|"ProblemID" -> problemID, "Results" -> resultRules,
        "Masters" -> masters|>
    ], Module]
  ];
  <|
    "ProblemID" -> problemID,
    "ProblemSignature" -> reductionData["ProblemSignature"],
    "Masters" -> masters,
    "ResultRules" -> resultRules
  |>
];

ibpSourceEvaluationData[
  projection : IBPFamilyProjectionIR[_, projectionData_Association],
  reductions_List,
  evaluations_List
] := Module[
  {projectionValidation, problems, reductionValidations, problemIDs,
   reductionProblemIDs, orderedReductions, reductionRecords, failure,
   normalization, masters, evaluatedObjects, badEvaluation, evaluationIntegrals,
   groups, missingMasters, extraMasters, masterRules, resultRules,
   reducedCombination, remainingMasters, evaluatedCombination, evaluatedResults,
   sourceExpression, boundaryData},
  projectionValidation = ValidateIBPFamilyProjectionIR[projection];
  If[FailureQ[projectionValidation], Return[projectionValidation, Module]];
  problems = projectionData["Problems"];
  If[Length[reductions] =!= Length[problems],
    Return[ibpSourceEvaluationFailure[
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
    Return[ibpSourceEvaluationFailure[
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
    ibpSourceEvaluationReductionRecord,
    {problems, orderedReductions}
  ];
  failure = SelectFirst[reductionRecords, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  normalization = projectionData["FamilyMeasure"];
  If[
    normalization =!= "MinkowskiDMeasure",
    Return[ibpSourceEvaluationFailure[
      "UnsupportedIBPMasterIntegralNormalization",
      <|"IntegralNormalization" -> normalization|>
    ], Module]
  ];
  masters = DeleteDuplicates@Flatten[(#["Masters"] &) /@ reductionRecords, 1];
  evaluatedObjects = ValidateFamilyIntegralEvaluationIR /@ evaluations;
  badEvaluation = SelectFirst[evaluatedObjects, FailureQ, Missing["NotFound"]];
  If[FailureQ[badEvaluation], Return[badEvaluation, Module]];
  evaluationIntegrals = ibpSourceEvaluationIntegral /@ evaluatedObjects;
  groups = GatherBy[evaluatedObjects, ibpSourceEvaluationIntegral];
  If[AnyTrue[groups, Length[#] =!= 1 &],
    Return[ibpSourceEvaluationFailure[
      "DuplicateIBPMasterAnalyticEvaluation",
      <|"Integrals" -> evaluationIntegrals|>
    ], Module]
  ];
  missingMasters = Complement[masters, evaluationIntegrals];
  extraMasters = Complement[evaluationIntegrals, masters];
  If[missingMasters =!= {} || extraMasters =!= {},
    Return[ibpSourceEvaluationFailure[
      "IncompleteIBPMasterAnalyticEvaluations",
      <|"MissingMasters" -> missingMasters,
        "ExtraIntegrals" -> extraMasters|>
    ], Module]
  ];
  If[
    ! AllTrue[
      evaluatedObjects,
      Function[evaluation,
        evaluation[[2, "Normalization"]] === normalization &&
          AnyTrue[
            reductionRecords,
            Function[record,
              SameQ[evaluation[[2, "ProblemID"]], record["ProblemID"]] &&
                evaluation[[2,"ProblemSignature"]] === record["ProblemSignature"] &&
                MemberQ[record["Masters"], evaluation[[2, "Integral"]]]
            ]
          ]
      ]
    ],
    Return[ibpSourceEvaluationFailure[
      "IBPMasterAnalyticEvaluationConventionMismatch",
      <|"FamilyMeasure" -> normalization|>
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
    Return[ibpSourceEvaluationFailure[
      "ProjectionCombinationNotReducedToDeclaredMasters",
      <|"RemainingIntegrals" -> remainingMasters|>
    ], Module]
  ];
  evaluatedCombination = reducedCombination /. masterRules;
  If[! FreeQ[evaluatedCombination, _IBPIntegralIR],
    Return[ibpSourceEvaluationFailure[
      "UnevaluatedIBPMasterRemains",
      <|"Expression" -> HoldForm[evaluatedCombination]|>
    ], Module]
  ];
  (* An undeclared-i0 denominator's boundary-value weight must drop out. *)
  With[{weights = Lookup[projectionData["BoundaryValueWeights"], "Weight"]},
    If[weights =!= {},
      evaluatedCombination = Together[evaluatedCombination];
      If[! FreeQ[evaluatedCombination, Alternatives @@ weights],
        Return[ibpSourceEvaluationFailure["UndeclaredDistributionDependence"], Module]]]];
  evaluatedResults = resultRules /. Rule[left_, right_] :>
    Rule[left, right /. masterRules];
  If[
    ! AllTrue[evaluatedResults, FreeQ[Last[#], _IBPIntegralIR] &],
    Return[ibpSourceEvaluationFailure[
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
      KeyTake[evaluation[[2]],
        {"ConvergenceDomain", "KinematicConditions", "AnalyticContinuation"}]
    ],
    evaluatedObjects
  ];
  <|
    "SourceIntegratedExpression" -> sourceExpression,
    "AnalyticDomain" -> DeleteDuplicates[boundaryData]
  |>
];

AssembleIBPSourceEvaluation[
  projection_IBPFamilyProjectionIR,
  reductions_List,
  evaluations_List
] := Module[{data},
  data = ibpSourceEvaluationData[projection, reductions, evaluations];
  If[
    FailureQ[data],
    data,
    IBPSourceEvaluationIR[
      {projection[[1,1]], "IBPSourceEvaluation"},
      data
    ]
  ]
];

AssembleIBPSourceEvaluation[projection_, reductions_, evaluations_] :=
  ibpSourceEvaluationFailure[
    "InvalidIBPSourceEvaluationInput",
    <|
      "ProjectionHead" -> Head[projection],
      "ReductionCount" -> If[ListQ[reductions],Length[reductions],Missing["NotAList"]],
      "EvaluationCount" -> If[ListQ[evaluations],Length[evaluations],Missing["NotAList"]]
    |>
  ];
