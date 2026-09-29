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
  ibpSourceEvaluationRemainder, ibpSourceTruncatedCombination,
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

ibpSourceAnalyticCondition[condition : (True | False), _List] := condition;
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
ibpSourceAnalyticCondition[condition_Inequality, outerRules_List] :=
  ibpSourceAnalyticCondition[
    And @@ (Apply[#[[2]], #[[{1, 3}]]] & /@ Partition[List @@ condition, 3, 2]),
    outerRules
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
    MatchQ[expression, _IRScalar],
      ibpSourceAnalyticExpression[expression[[1]], outerRules],
    Head[expression]===IRDeclaredIntegral,
      converted=ibpSourceAnalyticExpression[expression[[3]],outerRules];
      If[FailureQ[converted],converted,
        IRDeclaredIntegral[expression[[1]],expression[[2]]/.outerRules,converted,
          Map[ibpSourceAnalyticCondition[#,outerRules]&,KeyTake[expression[[4]],{"ConvergenceConditions"}]]~Join~
            KeyDrop[expression[[4]],{"ConvergenceConditions"}]]],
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
    Head[expression] === Piecewise,
      pieces = Map[
        Function[piece,
          {
            ibpSourceAnalyticExpression[piece[[1]], outerRules],
            ibpSourceAnalyticCondition[piece[[2]], outerRules]
          }
        ],
        expression[[1]]
      ];
      default = If[Length[expression]===2,
        ibpSourceAnalyticExpression[expression[[2]], outerRules],IRScalar[0]];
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
  canonical = canonicalizeIR[alphaRenameAlgebraIR[canonicalizeIR[expression /. forward]]];
  If[FailureQ[canonical], canonical, canonical /. backward]
];

ibpSourceComponentExpression[
  component_Association, scalar_, outerRules_List : {}
] := Module[
  {
    expression,
    binding, integral, factors, inside, outside
  },
  expression = If[
    FreeQ[scalar, _IBPIntegralIR],
    ibpSourceAnalyticExpression[scalar, outerRules],
    If[analyticScalarStructureQ[scalar], IRScalar[scalar], scalar]
  ];
  If[FailureQ[expression], Return[expression, Module]];
  binding = component["ParameterIntegral"];
  factors=If[Head[component["ExternalFactor"]]===IRProduct,
    component["ExternalFactor"][[1]],{component["ExternalFactor"]}];
  inside=If[AssociationQ[binding],Select[factors,!FreeQ[#,Alternatives@@binding["Variables"]]&],{}];
  outside=Fold[loopScalarRemoveFactorOnce,factors,inside];
  If[AssociationQ[binding],
    integral = IRDeclaredIntegral[
      binding["Variables"], binding["Domains"],loopScalarProduct[Append[inside,expression]],
      binding["Properties"]
    ];
    expression = integral
  ];
  loopScalarProduct[Append[outside,expression]]
];

ibpSourceEvaluationIntegral[
  FamilyIntegralEvaluationIR[_, data_Association]
] := Lookup[data, "Integral", Missing["NotSpecified"]];

(* These records consume the current upstream reduction directly. *)
ibpSourceEvaluationReductionRecord[
    IBPReductionProblemIR[problemID_,_Association],
    IBPReductionResultIR[_,reductionData_Association]] :=
  <|"ProblemID"->problemID,
    "Masters"->reductionData["Masters"],"ResultRules"->reductionData["Results"]|>;

(* With declared regulator expansions every master value is a truncated
   Laurent polynomial. Each component combination is formed with the
   truncation bookkeeping of RegulatorExpansion, so the source reports the
   order through which it is exact. *)
ibpSourceTruncatedCombination[combination_,values_Association,entries_List] := Module[
  {masters=Keys[values],rules,terms},
  rules=CoefficientRules[combination,masters];
  terms=Map[Function[rule,regulatorExpansionTimes[Prepend[
      Flatten@MapThread[ConstantArray[values[#1],#2]&,{masters,First[rule]}],
      <|"Expression"->Last[rule],
        "Expansion"->Association[#["Variable"]->Infinity&/@entries]|>],entries]],rules];
  If[MemberQ[terms,None],None,regulatorExpansionPlus[terms,entries]]
];

ibpSourceEvaluationData[
    projection:IBPFamilyProjectionIR[_,data_Association],
    reductions_List,evaluations_List,entries_List] := Module[
  {problems=data["Problems"],reductionIndex,records,
   components,used,evaluationIndex,selected,
   outerRules=data["ExternalKinematics"],outerMomenta,masterRules,sourceExpression,domains,failure,
   values,conditions,combinations,orders},
  reductionIndex=AssociationThread[(#[[2,"ProblemID"]]&)/@reductions,reductions];
  records=ibpSourceEvaluationReductionRecord[#,reductionIndex[#[[1]]]]&/@problems;
  components=ibpReducedSourceComponents[data["Components"],Flatten[Lookup[records,"ResultRules",{}],1]];
  used=DeleteDuplicates@Cases[Lookup[components,"IntegralCombination",{}],_IBPIntegralIR,{0,Infinity}];
  evaluationIndex=AssociationThread[ibpSourceEvaluationIntegral/@evaluations,evaluations];
  selected=Lookup[evaluationIndex,used];
  (* Master values already belong to the mapped source basis. Carry their
     actual conditions into the outer integral. *)
  masterRules=(#[[2,"Integral"]]->ConditionalExpression[#[[2,"Expression"]],
      And@@#[[2,"KinematicConditions"]]]&)/@selected;
  outerMomenta=DeleteDuplicates@Cases[{components,Last/@outerRules},
    IRMomentum[_IRDummyMomentum,_IRAlgebraSpace],{0,Infinity}];
  If[entries==={},
    combinations=(#["IntegralCombination"]/.masterRules&)/@components;orders=<||>,
    values=Association[(#[[2,"Integral"]]-><|"Expression"->wolframScalarNative[#[[2,"Expression"]]],
      "Expansion"->#[[2,"Expansion"]]|>&)/@selected];
    conditions=Association[(#[[2,"Integral"]]->And@@#[[2,"KinematicConditions"]]&)/@selected];
    (* Regulator-dependent scalar external factors that do not depend on any
       outer or bound variable are exact factors of the truncated combination,
       so their poles enter its order. Outer-dependent ones stay outside. *)
    {components,combinations}=If[components==={},{{},{}},Transpose@Table[Module[{present,factors,bound,movable,scalar,truncated},
      present=Select[Keys[values],!FreeQ[component["IntegralCombination"],#]&];
      factors=If[Head[component["ExternalFactor"]]===IRProduct,
        component["ExternalFactor"][[1]],{component["ExternalFactor"]}];
      bound=Join[First/@outerRules,If[AssociationQ[component["ParameterIntegral"]],
        component["ParameterIntegral"]["Variables"],{}]];
      movable=Select[factors,Function[f,With[{n=wolframScalarNative[f]},
        !FreeQ[n,Alternatives@@Lookup[entries,"Regulator"]] && completedFamilyIntegralExpressionQ[n] &&
        FreeQ[n,Alternatives@@Join[bound,{_IRMomentum,_IRDummyMomentum}]]]]];
      scalar=Times@@(wolframScalarNative/@movable);
      truncated=ibpSourceTruncatedCombination[scalar component["IntegralCombination"],
        KeyTake[values,present],entries];
      If[truncated===None,Return[ibpSourceEvaluationFailure["RegulatorExpansionUnavailable",<||>],Module]];
      {Append[component,"ExternalFactor"->
        canonicalizeIRProduct[Fold[loopScalarRemoveFactorOnce,factors,movable]]],truncated}],
      {component,components}]];
    orders=If[combinations==={},Association[#["Variable"]->Infinity&/@entries],
      regulatorExpansionPlus[combinations,entries]["Expansion"]];
    combinations=MapThread[Function[{component,truncated},ConditionalExpression[truncated["Expression"],
      And@@Lookup[conditions,Select[Keys[values],!FreeQ[component["IntegralCombination"],#]&]]]],
      {components,combinations}]];
  sourceExpression=loopScalarSum[MapThread[Function[{component,combination},With[{value=ibpSourceComponentExpression[
      component,combination,outerRules]},
    If[FailureQ[value],Return[value,Module]];value]],{components,combinations}]];
  sourceExpression=ibpSourceCanonicalizeWithOuterMomenta[sourceExpression,outerMomenta];
  If[FailureQ[sourceExpression],Return[sourceExpression]];
  domains=Map[Function[value,<|
    "ConvergenceDomain"->ibpSourceAnalyticCondition[value[[2,"ConvergenceDomain"]],outerRules],
    "KinematicConditions"->ibpSourceAnalyticCondition[value[[2,"KinematicConditions"]],outerRules],
    "AnalyticContinuation"->value[[2,"AnalyticContinuation"]]|>],selected];
  failure=FirstCase[domains,_Failure,None,Infinity];If[FailureQ[failure],Return[failure]];
  <|"SourceIntegratedExpression"->sourceExpression,"AnalyticDomain"->DeleteDuplicates[domains],
    "OuterMomenta"->outerMomenta,"Expansion"->orders|>
];

AssembleIBPSourceEvaluation[
  projection_IBPFamilyProjectionIR,
  reductions_List,
  evaluations_List,
  entries_List
] := Module[{data},
  data = ibpSourceEvaluationData[projection, reductions, evaluations, entries];
  If[
    FailureQ[data],
    data,
    IBPSourceEvaluationIR[
      {projection[[1,1]], "IBPSourceEvaluation"},
      data
    ]
  ]
];

AssembleIBPSourceEvaluation[projection_, reductions_, evaluations_, ___] :=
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
  remainder
];

ibpFinishSourceEvaluation[
  projection_IBPFamilyProjectionIR,
  reductions_List,
  masterResults_List,
  remainingData_Association
] := Module[{evaluations, source, expression, additions, outer, subintegrals,
    remaining, momenta, measures, entries, deficit, deeper},
  evaluations = Flatten[masterResults, 1];
  entries = remainingData["Regulators"]["Expansion"];
  source = AssembleIBPSourceEvaluation[projection, reductions, evaluations, entries];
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
  (* A completed source must be exact through the declared orders. A shortfall
     is a request for the same masters at a correspondingly greater depth; the
     completed but too shallow values are recomputed, not extended by guess. *)
  If[outer === {} && subintegrals === {} && entries =!= {},
    deficit = Association[#["Variable"] -> Max[0, #["Order"] - source[[2, "Expansion"]][#["Variable"]]] & /@ entries];
    If[Max[Values[deficit]] > 0,
      deeper = MapThread[Function[{problem, reduction, values},
        IBPMasterEvaluationRemainderIR[{problem[[1]], "IBPMasterEvaluationRemainder"}, <|
          "Problem" -> problem, "Reduction" -> reduction, "Evaluations" -> {},
          "RemainingMasters" -> ibpRequiredMasters[problem, reduction],
          "Normalization" -> projection[[2, "FamilyMeasure"]],
          "KinematicConditions" -> DeleteDuplicates@Flatten[#[[2, "KinematicConditions"]] & /@ values, 1],
          "RegulatorExpansion" -> entries,
          "ExpansionOrders" -> Association[(#[[2, "Integral"]] -> Merge[{#[[2, "Expansion"]], deficit}, Total] &) /@ values]|>]],
        {projection[[2, "Problems"]], reductions, masterResults}];
      Return[IntegralReductionRemainder[IBPSourceEvaluationRemainderIR[
        {projection[[1, 1]], "IBPSourceEvaluationRemainder"}, <|
          "Projection" -> projection, "Reductions" -> reductions, "MasterResults" -> deeper,
          "RemainingIntegralData" -> remainingData|>]], Module]];
    additions = Append[additions, "Expansion" -> source[[2, "Expansion"]]]];
  If[outer === {} && subintegrals === {},
    IntegralReductionValue[expression, additions],
    IntegralReductionRemainder[
      Append[remaining, "Expression" -> expression],
      additions
    ]
  ]
];
