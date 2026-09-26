(* Connect the exact reductions of all projection subfamilies to exact analytic
   evaluations of the actual masters. This layer does not select a master basis
   and does not infer an integral normalization. It consumes the normalization
   convention recorded by the exact IntegralTaskIR -> IBPFamilyProjection
   transformation. *)

ClearAll[
  ibpSourceEvaluationIntegral,
  ibpSourceEvaluationReductionRecord,
  ibpSourceScalarExpression,
  ibpSourceAnalyticCondition,
  ibpSourceAnalyticExpression,
  ibpSourceCanonicalizeWithOuterMomenta,
  ibpSourceComponentExpression,
  ibpSourceEvaluationData,
  ibpSourceEvaluationConditionList,
  ibpSourceEvaluationContextAdditions,
  ibpSourceRemainingIntegralData,
  ibpSourceEvaluationRemainder,
  ibpFinishSourceEvaluation,
  AssembleIBPSourceEvaluation
];

ibpSourceScalarExpression[value_, outerRules_List] := Module[
  {symbols = First /@ outerRules, converted, arguments},
  If[symbols === {} || FreeQ[value, Alternatives @@ symbols],
    Return[IRScalar[value], Module]
  ];
  If[MemberQ[symbols, value],
    Return[Replace[value, outerRules], Module]
  ];
  Which[
    Head[value] === Plus,
      converted = ibpSourceScalarExpression[#, outerRules] & /@ (List @@ value);
      If[AnyTrue[converted, FailureQ],
        SelectFirst[converted, FailureQ],
        canonicalizeIR[IRSum[converted]]
      ],
    Head[value] === Times,
      converted = ibpSourceScalarExpression[#, outerRules] & /@ (List @@ value);
      If[AnyTrue[converted, FailureQ],
        SelectFirst[converted, FailureQ],
        canonicalizeIR[IRProduct[converted]]
      ],
    Head[value] === Power,
      converted = ibpSourceScalarExpression[#, outerRules] & /@ (List @@ value);
      If[AnyTrue[converted, FailureQ],
        SelectFirst[converted, FailureQ],
        canonicalizeIR[IRPower @@ converted]
      ],
    MemberQ[{Exp, Log, Gamma, Abs, BesselJ, BesselK}, Head[value]],
      arguments = ibpSourceScalarExpression[#, outerRules] & /@ (List @@ value);
      If[AnyTrue[arguments, FailureQ],
        SelectFirst[arguments, FailureQ],
        Apply[
          Switch[Head[value],
            Exp, IRExp, Log, IRLog, Gamma, IRGamma, Abs, IRAbs,
            BesselJ, IRBesselJ, BesselK, IRBesselK
          ],
          arguments
        ]
      ],
    ListQ[value],
      ibpSourceScalarExpression[#, outerRules] & /@ value,
    With[{head = Head[value]}, Head[head] === Symbol && Context[head] === "System`" &&
        MemberQ[Attributes[head], NumericFunction]],
      arguments = ibpSourceScalarExpression[#, outerRules] & /@ (List @@ value);
      If[! FreeQ[arguments, _Failure], FirstCase[arguments, _Failure, None, Infinity],
        Apply[Head[value], arguments /. IRScalar[x_] :> x]],
    True,
      ibpSourceEvaluationFailure[
        "IBPOuterInvariantAnalyticFunctionUnsupported",
        <|"Expression" -> HoldForm[value]|>
      ]
  ]
];

ibpSourceAnalyticCondition[True, _List] := True;
ibpSourceAnalyticCondition[conditions_List, outerRules_List] := Module[
  {converted = ibpSourceAnalyticCondition[#, outerRules] & /@ conditions},
  If[AnyTrue[converted, FailureQ], SelectFirst[converted, FailureQ], converted]
];
ibpSourceAnalyticCondition[condition : (And | Or | Not)[__], outerRules_List] :=
  Module[{converted = ibpSourceAnalyticCondition[#, outerRules] & /@ (List @@ condition)},
    If[AnyTrue[converted, FailureQ],
      SelectFirst[converted, FailureQ], Apply[Head[condition], converted]
    ]
  ];
ibpSourceAnalyticCondition[
  condition : (Equal | Unequal | Less | LessEqual | Greater | GreaterEqual)[__],
  outerRules_List
] := Module[
  {converted = ibpSourceAnalyticExpression[#, outerRules] & /@ (List @@ condition)},
  If[AnyTrue[converted, FailureQ],
    SelectFirst[converted, FailureQ], Apply[Head[condition], converted]
  ]
];
ibpSourceAnalyticCondition[
  Element[values_Alternatives, domain : (Reals | Complexes | Integers | Rationals)],
  outerRules_List
] := Module[{converted = ibpSourceAnalyticExpression[#, outerRules] & /@ (List @@ values)},
  If[AnyTrue[converted, FailureQ], SelectFirst[converted, FailureQ],
    And @@ (Element[#, domain] & /@ converted)]
];
ibpSourceAnalyticCondition[
  Element[value_, domain : (Reals | Complexes | Integers | Rationals)],
  outerRules_List
] := Module[{converted = ibpSourceAnalyticExpression[value, outerRules]},
  If[FailureQ[converted], converted, Element[converted, domain]]
];
ibpSourceAnalyticCondition[condition_, _List] := ibpSourceEvaluationFailure[
  "InvalidIBPSourceAnalyticCondition",
  <|"Condition" -> HoldForm[condition]|>
];

ibpSourceAnalyticExpression[expression_, outerRules_List] := Module[
  {converted, condition, pieces, default},
  Which[
    MatchQ[expression, IRScalar[value_] /; analyticScalarStructureQ[value]],
      ibpSourceScalarExpression[expression[[1]], outerRules],
    analyticScalarStructureQ[expression],
      ibpSourceScalarExpression[expression, outerRules],
    MemberQ[{Plus, Times}, Head[expression]],
      converted = ibpSourceAnalyticExpression[#, outerRules] & /@ (List @@ expression);
      If[AnyTrue[converted, FailureQ],
        SelectFirst[converted, FailureQ],
        canonicalizeIR[
          Apply[If[Head[expression] === Plus, IRSum, IRProduct], {converted}]
        ]
      ],
    Head[expression] === Power,
      converted = ibpSourceAnalyticExpression[#, outerRules] & /@ (List @@ expression);
      If[AnyTrue[converted, FailureQ],
        SelectFirst[converted, FailureQ], canonicalizeIR[IRPower @@ converted]
      ],
    MatchQ[expression, _IRSum | _IRProduct],
      converted = ibpSourceAnalyticExpression[#, outerRules] & /@ expression[[1]];
      If[AnyTrue[converted, FailureQ],
        SelectFirst[converted, FailureQ],
        canonicalizeIR[Apply[Head[expression], {converted}]]
      ],
    MatchQ[expression, _IRPower],
      converted = ibpSourceAnalyticExpression[#, outerRules] & /@ (List @@ expression);
      If[AnyTrue[converted, FailureQ],
        SelectFirst[converted, FailureQ], canonicalizeIR[IRPower @@ converted]
      ],
    MatchQ[expression,
      _IRAbs | _IRExp | _IRLog | _IRGamma | _IRBesselJ | _IRBesselK |
        _IRDelta | _IRTheta | _IRPositiveEnergyTheta | _IRPositionDifference |
        _IROnShellDelta],
      converted = ibpSourceAnalyticExpression[#, outerRules] & /@ (List @@ expression);
      If[AnyTrue[converted, FailureQ],
        SelectFirst[converted, FailureQ], Apply[Head[expression], converted]
      ],
    MatchQ[expression, ConditionalExpression[_, _]],
      converted = ibpSourceAnalyticExpression[expression[[1]], outerRules];
      condition = ibpSourceAnalyticCondition[expression[[2]], outerRules];
      If[FailureQ[converted], converted,
        If[FailureQ[condition], condition, ConditionalExpression[converted, condition]]
      ],
    MatchQ[Unevaluated[expression], Piecewise[_, _]],
      pieces = Map[
        Function[piece,
          {
            ibpSourceAnalyticExpression[piece[[1]], outerRules],
            ibpSourceAnalyticCondition[piece[[2]], outerRules]
          }
        ],
        expression[[1]]
      ];
      default = ibpSourceAnalyticExpression[expression[[2]], outerRules];
      converted = FirstCase[{pieces, default}, item_Failure :> item, None, Infinity];
      If[FailureQ[converted], converted, Piecewise[pieces, default]],
    MatchQ[expression, (DiracDelta | HeavisideTheta)[__]],
      converted = ibpSourceAnalyticExpression[#, outerRules] & /@ (List @@ expression);
      If[AnyTrue[converted, FailureQ],
        SelectFirst[converted, FailureQ], Apply[Head[expression], converted]
      ],
    ListQ[expression],
      converted = ibpSourceAnalyticExpression[#, outerRules] & /@ expression;
      If[AnyTrue[converted, FailureQ], SelectFirst[converted, FailureQ], converted],
    analyticExpressionStructureQ[expression] &&
        (outerRules === {} ||
          FreeQ[expression, Alternatives @@ (First /@ outerRules)]),
      expression,
    True,
      ibpSourceEvaluationFailure[
        "IBPSourceAnalyticExpressionNormalizationFailed",
        <|"Expression" -> HoldForm[expression]|>
      ]
  ]
];

ibpSourceCanonicalizeWithOuterMomenta[expression_, outerMomenta_List] := Module[
  {forward, backward, canonical},
  forward = Map[
    Function[momentum,
      momentum -> IRMomentum[
        IRExternalMomentum[
          Unique["EFTrix`Private`ibpSourceCanonicalOuter$"]
        ],
        momentum[[2]]
      ]
    ],
    outerMomenta
  ];
  backward = Reverse /@ forward;
  canonical = CanonicalizeAlgebraIR[expression /. forward];
  If[FailureQ[canonical], canonical, canonical /. backward]
];

ibpSourceComponentExpression[
  component_Association, scalar_, outerRules_List : {}
] := Module[
  {
    expression,
    binding, integral
  },
  expression = If[
    FreeQ[scalar, _IBPIntegralIR],
    ibpSourceAnalyticExpression[scalar, outerRules],
    If[analyticScalarStructureQ[scalar], IRScalar[scalar], scalar]
  ];
  If[FailureQ[expression], Return[expression, Module]];
  binding = component["ParameterIntegral"];
  If[AssociationQ[binding],
    integral = IRDeclaredIntegral[
      binding["Variables"], binding["Domains"], expression,
      binding["Properties"]
    ];
    integral = ValidateIRDeclaredIntegral[integral];
    If[FailureQ[integral], Return[integral, Module]];
    expression = integral
  ];
  If[component["ExternalFactor"] === IRScalar[1],
    expression,
    loopScalarProduct[{component["ExternalFactor"], expression}]
  ]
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
   components, reducedCombinations, remainingMasters, evaluatedCombinations,
   evaluatedResults,
   sourceExpression, boundaryData, matchingProblem, permittedSymbols,
   resultSymbols, outerRules, outerMomenta},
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
  Do[
    matchingProblem = SelectFirst[problems,
      SameQ[#[[1]], evaluation[[2, "ProblemID"]]] &, None];
    If[matchingProblem === None,
      Return[ibpSourceEvaluationFailure[
        "IBPMasterAnalyticEvaluationProblemMissing"], Module]];
    permittedSymbols = Union[
      matchingProblem[[2, "Parameters"]], matchingProblem[[2, "ExternalMomenta"]],
      analyticExpressionScalarSymbols[matchingProblem[[2, "Dimension"]]]];
    resultSymbols = Union[
      analyticExpressionScalarSymbols[evaluation[[2, "Expression"]]],
      analyticExpressionScalarSymbols[evaluation[[2, "KinematicConditions"]]],
      analyticExpressionScalarSymbols[evaluation[[2, "ConvergenceDomain"]]]];
    If[! ContainsAll[permittedSymbols, resultSymbols],
      Return[ibpSourceEvaluationFailure[
        "IBPMasterAnalyticEvaluationUndeclaredParameters", <|
          "Integral" -> evaluation[[2, "Integral"]],
          "Undeclared" -> Complement[resultSymbols, permittedSymbols]|>], Module]],
    {evaluation, evaluatedObjects}
  ];
  masterRules = Map[
    Function[evaluation,
      evaluation[[2, "Integral"]] -> evaluation[[2, "Expression"]]
    ],
    evaluatedObjects
  ];
  outerRules = projectionData["ExternalKinematics"];
  outerMomenta = DeleteDuplicates@Cases[
    {projectionData["Components"], Last /@ outerRules},
    _IRMomentum?(
      MatchQ[#, IRMomentum[_IRDummyMomentum, _IRAlgebraSpace]] &
    ),
    {0, Infinity}
  ];
  resultRules = Flatten[(#["ResultRules"] &) /@ reductionRecords, 1];
  components = projectionData["Components"];
  reducedCombinations =
    (#["IntegralCombination"] /. resultRules) & /@ components;
  remainingMasters = DeleteDuplicates@Cases[
    reducedCombinations, _IBPIntegralIR, {0, Infinity}
  ];
  If[Complement[remainingMasters, masters] =!= {},
    Return[ibpSourceEvaluationFailure[
      "ProjectionCombinationNotReducedToDeclaredMasters",
      <|"RemainingIntegrals" -> remainingMasters|>
    ], Module]
  ];
  evaluatedCombinations = (# /. masterRules) & /@ reducedCombinations;
  If[! FreeQ[evaluatedCombinations, _IBPIntegralIR],
    Return[ibpSourceEvaluationFailure[
      "UnevaluatedIBPMasterRemains",
      <|"Expression" -> HoldForm[evaluatedCombinations]|>
    ], Module]
  ];
  evaluatedResults = resultRules /. Rule[left_, right_] :>
    Rule[left, right /. masterRules];
  If[
    ! AllTrue[evaluatedResults, FreeQ[Last[#], _IBPIntegralIR] &],
    Return[ibpSourceEvaluationFailure[
      "UnevaluatedIBPMasterInReductionRules",
      <|"Results" -> evaluatedResults|>
    ], Module]
  ];
  sourceExpression = loopScalarSum[
    MapThread[
      ibpSourceComponentExpression[#1, #2, outerRules] &,
      {components, evaluatedCombinations}
    ]
  ];
  failure = FirstCase[sourceExpression, item_Failure :> item, None, Infinity];
  If[FailureQ[failure], Return[failure, Module]];
  sourceExpression = ibpSourceCanonicalizeWithOuterMomenta[
    sourceExpression, outerMomenta
  ];
  If[FailureQ[sourceExpression], Return[sourceExpression, Module]];
  (* An undeclared-i0 denominator's boundary-value weight may cancel only
     after all external-coefficient components have been reassembled. *)
  With[{weights = Lookup[projectionData["BoundaryValueWeights"], "Weight"]},
    If[weights =!= {} &&
        ! FreeQ[sourceExpression, Alternatives @@ weights],
      Return[ibpSourceEvaluationFailure["UndeclaredDistributionDependence"], Module]]];
  boundaryData = Map[
    Function[evaluation,
      <|
        "ConvergenceDomain" -> ibpSourceAnalyticCondition[
          evaluation[[2, "ConvergenceDomain"]], outerRules
        ],
        "KinematicConditions" -> ibpSourceAnalyticCondition[
          evaluation[[2, "KinematicConditions"]], outerRules
        ],
        "AnalyticContinuation" -> evaluation[[2, "AnalyticContinuation"]]
      |>
    ],
    evaluatedObjects
  ];
  failure = FirstCase[boundaryData, item_Failure :> item, None, Infinity];
  If[FailureQ[failure], Return[failure, Module]];
  <|
    "SourceIntegratedExpression" -> sourceExpression,
    "AnalyticDomain" -> DeleteDuplicates[boundaryData],
    "OuterMomenta" -> outerMomenta
  |>
];

AssembleIBPSourceEvaluation[
  projection_IBPFamilyProjectionIR,
  reductions_List,
  evaluations_List
] := Module[{data, result},
  data = ibpSourceEvaluationData[projection, reductions, evaluations];
  If[
    FailureQ[data],
    data,
    result = IBPSourceEvaluationIR[
      {projection[[1,1]], "IBPSourceEvaluation"},
      data
    ];
    ValidateIBPSourceEvaluationIR[result]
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

ibpSourceEvaluationConditionList[value_] := DeleteCases[
  DeleteDuplicates@FixedPoint[
    Flatten[Replace[#, condition_And :> List @@ condition, {1}], 1] &,
    If[ListQ[value], value, {value}]
  ],
  True
];

ibpSourceEvaluationContextAdditions[
  source_IBPSourceEvaluationIR
] := Module[{domains, conditions, branches, bound},
  domains = source[[2, "AnalyticDomain"]];
  conditions = DeleteDuplicates@Flatten[
    ibpSourceEvaluationConditionList /@
      Lookup[domains, "KinematicConditions", {}],
    1
  ];
  (* Kinematic charts of masters use variables bound by the source integral.
     They remain in AnalyticDomain, not as free conditions on the final Bare
     value. The actual integration domains/support come from the source. *)
  bound = Join[source[[2, "OuterMomenta"]], Flatten@Cases[
    source[[2, "SourceIntegratedExpression"]], IRDeclaredIntegral[v_, _, _, _] :> v,
    {0, Infinity}]];
  conditions = Select[conditions, FreeQ[#, Alternatives @@ bound] &];
  branches = DeleteDuplicates@Lookup[domains, "AnalyticContinuation", {}];
  <|
    "Conditions" -> conditions,
    "BranchConventions" -> branches
  |>
];

ibpSourceRemainingIntegralData[input_Association] := Module[
  {outer, remaining},
  outer = Select[
    input["Integration"]["Variables"],
    Lookup[#, "Role", None] === "Outer" &
  ];
  remaining = KeyDrop[
    input,
    {"Expression", "Sources", "SourceBinding", "CalculationTarget",
      "AnalyticContext"}
  ];
  Join[
    remaining,
    <|
      "Integration" -> Join[
        input["Integration"],
        <|"Variables" -> outer|>
      ]
    |>
  ]
];

ibpSourceEvaluationRemainder[
  projection_IBPFamilyProjectionIR,
  reductions_List,
  masterResults_List,
  input_Association
] := Module[{remainder},
  remainder = IBPSourceEvaluationRemainderIR[
    {projection[[1, 1]], "IBPSourceEvaluationRemainder"},
    <|
      "Projection" -> projection,
      "Reductions" -> reductions,
      "MasterResults" -> masterResults,
      "RemainingIntegralData" -> ibpSourceRemainingIntegralData[input]
    |>
  ];
  ValidateIBPSourceEvaluationRemainderIR[remainder]
];

ibpFinishSourceEvaluation[
  projection_IBPFamilyProjectionIR,
  reductions_List,
  masterResults_List,
  remainingData_Association
] := Module[{evaluations, source, expression, additions, outer, subintegrals,
    remaining, momenta, measures},
  If[! AllTrue[masterResults, ListQ],
    Return[ibpSourceEvaluationFailure[
      "CompleteIBPSourceMasterEvaluationsRequired"
    ], Module]
  ];
  evaluations = Flatten[masterResults, 1];
  source = AssembleIBPSourceEvaluation[projection, reductions, evaluations];
  If[FailureQ[source], Return[source, Module]];
  expression = canonicalizeIR[source[[2, "SourceIntegratedExpression"]]];
  If[FailureQ[expression], Return[expression, Module]];
  additions = ibpSourceEvaluationContextAdditions[source];
  outer = remainingData["Integration"]["Variables"];
  momenta = Lookup[outer, "Variable", {}];
  subintegrals = DeleteDuplicates@Cases[expression, _IRDeclaredIntegral, {0, Infinity}];
  (* Scalar measure weights have already entered the reconstructed kernel.
     Only the unperformed differentials belong to its remaining measure. *)
  measures = DeleteDuplicates@Cases[expression,
    t : IRTensor[_, {}, {p_IRMomentum}, properties_Association] /;
      Lookup[properties, "AlgebraRole", None] === "MomentumMeasure" &&
        MemberQ[momenta, p] :> t, {0, Infinity}];
  remaining = Join[remainingData, <|
    "CutCount" -> Length@DeleteDuplicates@Cases[expression, _IROnShellDelta, {0, Infinity}],
    "MomentumBases" -> Map[Select[#, MemberQ[momenta, #[[2]]] &] &,
      remainingData["MomentumBases"]],
    "Integration" -> Join[remainingData["Integration"], <|
      "Measure" -> canonicalizeIRProduct[measures],
      "DeclaredSubintegrals" -> subintegrals|>]|>];
  If[outer === {} && subintegrals === {},
    IntegralReductionValue[expression, additions],
    IntegralReductionRemainder[
      Append[remaining, "Expression" -> expression],
      additions
    ]
  ]
];
