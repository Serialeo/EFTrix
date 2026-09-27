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
          Unique["EFTrix`Private`ibpSourceCanonicalOuter$",{Temporary}]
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

(* Joining already obtained objects checks identity and current coverage,
   not the algebra or source data which their producers already computed. *)
ibpSourceEvaluationReductionRecord[
    problem:IBPReductionProblemIR[problemID_,problemData_Association],
    reduction:IBPReductionResultIR[_,reductionData_Association]] := Module[
  {rules=reductionData["Results"],masters=reductionData["Masters"]},
  If[reductionData["ProblemID"]=!=problemID ||
      reductionData["ProblemSignature"]=!=Hash[problem,"SHA256"],
    Return[ibpSourceEvaluationFailure["IBPReductionProblemMismatch",<|"ProblemID"->problemID|>]]];
  If[!ContainsAll[Join[First/@rules,masters],problemData["Targets"]],
    Return[ibpSourceEvaluationFailure["IBPReductionDoesNotCoverProjectionTargets",<|"ProblemID"->problemID|>]]];
  <|"ProblemID"->problemID,"ProblemSignature"->reductionData["ProblemSignature"],
    "Masters"->masters,"ResultRules"->rules|>
];

ibpSourceEvaluationData[
    projection:IBPFamilyProjectionIR[_,data_Association],
    reductions_List,evaluations_List] := Module[
  {problems=data["Problems"],problemIndex,reductionIndex,records,normalization=data["FamilyMeasure"],
   allMasters,components,used,evaluationIndex,selected,matching,permitted,actual,
   outerRules=data["ExternalKinematics"],outerMomenta,masterRules,sourceExpression,domains,failure},
  If[!AllTrue[reductions,MatchQ[#,_IBPReductionResultIR]&] ||
      !AllTrue[evaluations,MatchQ[#,_FamilyIntegralEvaluationIR]&],
    Return[ibpSourceEvaluationFailure["IBPSourceObjectsRequired"]]];
  If[!DuplicateFreeQ[First/@problems] || !DuplicateFreeQ[(#[[2,"ProblemID"]]&)/@reductions] ||
      Sort[First/@problems]=!=Sort[(#[[2,"ProblemID"]]&)/@reductions],
    Return[ibpSourceEvaluationFailure["IBPMasterReductionProblemCoverageMismatch"]]];
  problemIndex=AssociationThread[First/@problems,problems];
  reductionIndex=AssociationThread[(#[[2,"ProblemID"]]&)/@reductions,reductions];
  records=Table[With[{value=ibpSourceEvaluationReductionRecord[p,reductionIndex[p[[1]]]]},
    If[FailureQ[value],Return[value,Module]];value],{p,problems}];
  If[normalization=!="MinkowskiDMeasure",
    Return[ibpSourceEvaluationFailure["UnsupportedIBPMasterIntegralNormalization"]]];
  allMasters=DeleteDuplicates@Flatten[Lookup[records,"Masters",{}],1];
  components=ibpReducedSourceComponents[data["Components"],Flatten[Lookup[records,"ResultRules",{}],1]];
  used=DeleteDuplicates@Cases[Lookup[components,"IntegralCombination",{}],_IBPIntegralIR,{0,Infinity}];
  If[!ContainsAll[allMasters,used],Return[ibpSourceEvaluationFailure["ProjectionCombinationNotReducedToDeclaredMasters"]]];
  If[!DuplicateFreeQ[ibpSourceEvaluationIntegral/@evaluations],
    Return[ibpSourceEvaluationFailure["DuplicateIBPMasterAnalyticEvaluation"]]];
  evaluationIndex=AssociationThread[ibpSourceEvaluationIntegral/@evaluations,evaluations];
  If[!ContainsAll[Keys[evaluationIndex],used],Return[ibpSourceEvaluationFailure[
    "IncompleteIBPMasterAnalyticEvaluations",<|"MissingMasters"->Complement[used,Keys[evaluationIndex]]|>]]];
  selected=Lookup[evaluationIndex,used];
  Do[
    matching=Lookup[problemIndex,value[[2,"ProblemID"]],None];
    If[matching===None || value[[2,"Normalization"]]=!=normalization ||
        value[[2,"ProblemSignature"]]=!=Hash[matching,"SHA256"],
      Return[ibpSourceEvaluationFailure["IBPMasterAnalyticEvaluationConventionMismatch"],Module]];
    permitted=Union[matching[[2,"Parameters"]],matching[[2,"ExternalMomenta"]],
      analyticExpressionScalarSymbols[matching[[2,"Dimension"]]]];
    actual=analyticExpressionScalarSymbols[Lookup[value[[2]],{"Expression","KinematicConditions","ConvergenceDomain"}]];
    If[!ContainsAll[permitted,actual],Return[ibpSourceEvaluationFailure[
      "IBPMasterAnalyticEvaluationUndeclaredParameters",<|"Undeclared"->Complement[actual,permitted]|>],Module]],
    {value,selected}];
  masterRules=(#[[2,"Integral"]]->ConditionalExpression[#[[2,"Expression"]],
      And@@#[[2,"KinematicConditions"]]]&)/@selected;
  outerMomenta=DeleteDuplicates@Cases[{components,Last/@outerRules},
    IRMomentum[_IRDummyMomentum,_IRAlgebraSpace],{0,Infinity}];
  sourceExpression=loopScalarSum[Table[With[{value=ibpSourceComponentExpression[
      component,component["IntegralCombination"]/.masterRules,outerRules]},
    If[FailureQ[value],Return[value,Module]];value],{component,components}]];
  sourceExpression=ibpSourceCanonicalizeWithOuterMomenta[sourceExpression,outerMomenta];
  If[FailureQ[sourceExpression],Return[sourceExpression]];
  With[{weights=Lookup[data["BoundaryValueWeights"],"Weight"]},
    If[weights=!={} && !FreeQ[sourceExpression,Alternatives@@weights],
      Return[ibpSourceEvaluationFailure["UndeclaredDistributionDependence"]]]];
  domains=Map[Function[value,<|
    "ConvergenceDomain"->ibpSourceAnalyticCondition[value[[2,"ConvergenceDomain"]],outerRules],
    "KinematicConditions"->ibpSourceAnalyticCondition[value[[2,"KinematicConditions"]],outerRules],
    "AnalyticContinuation"->value[[2,"AnalyticContinuation"]]|>],selected];
  failure=FirstCase[domains,_Failure,None,Infinity];If[FailureQ[failure],Return[failure]];
  <|"SourceIntegratedExpression"->sourceExpression,"AnalyticDomain"->DeleteDuplicates[domains],
    "OuterMomenta"->outerMomenta|>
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


ibpSourceEvaluationContextAdditions[
  source_IBPSourceEvaluationIR
] := Module[{domains, conditions, branches, bound},
  domains = source[[2, "AnalyticDomain"]];
  conditions = DeleteDuplicates@Flatten[
    analyticConditionList /@
      Lookup[domains, "KinematicConditions", {}],
    1
  ];
  (* Bound validity conditions have already been attached to the corresponding
     master expression INSIDE each parameter integral by source assembly.
     They also remain in the outer remainder's AnalyticDomain. Only genuinely
     free conditions enter the final parameter context here. *)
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
    {"Expression", "Sources", "SourceBinding", "ContributionKey", "CalculationTarget",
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
    "AnalyticDomain"->source[[2,"AnalyticDomain"]],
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
