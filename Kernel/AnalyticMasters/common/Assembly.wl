(* Exact source reconstruction after analytic master evaluation. *)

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
  ibpSourceComponentExpression,ibpSourceComponentsExpression,
  ibpSourceEvaluationData,
  ibpAssembleNetSourceEvaluation,
  ibpSourceEvaluationContextAdditions,
  ibpSourceIntegrationData,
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
        canonicalizeIRSum[converted]
      ],
    Head[value] === Times,
      converted = ibpSourceScalarExpression[#, outerRules] & /@ (List @@ value);
      If[AnyTrue[converted, FailureQ],
        SelectFirst[converted, FailureQ],
        canonicalizeIRProduct[converted]
      ],
    Head[value] === Power,
      converted = ibpSourceScalarExpression[#, outerRules] & /@ (List @@ value);
      If[AnyTrue[converted, FailureQ],
        SelectFirst[converted, FailureQ],
        canonicalizeIRPower @@ converted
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
    MemberQ[{KampeDeFeriet,SrivastavaDaoust,GammaNormalizedMeijerG},Head[value]] ||
      With[{head = Head[value]}, Head[head] === Symbol && Context[head] === "System`" &&
        MemberQ[Attributes[head], NumericFunction]],
      arguments = ibpSourceScalarExpression[#, outerRules] & /@ (List @@ value);
      If[! FreeQ[arguments, _Failure], FirstCase[arguments, _Failure, None, Infinity],
        Apply[Head[value], analyticDomainScalar[arguments]]],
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
    FreeQ[expression,_Piecewise] && analyticScalarStructureQ[expression],
      ibpSourceScalarExpression[expression, outerRules],
    MemberQ[{Plus, Times}, Head[expression]],
      converted = ibpSourceAnalyticExpression[#, outerRules] & /@ (List @@ expression);
      If[AnyTrue[converted, FailureQ],
        SelectFirst[converted, FailureQ],
        If[Head[expression] === Plus,
          canonicalizeIRSum[converted], canonicalizeIRProduct[converted]]
      ],
    Head[expression] === Power,
      converted = ibpSourceAnalyticExpression[#, outerRules] & /@ (List @@ expression);
      If[AnyTrue[converted, FailureQ],
        SelectFirst[converted, FailureQ], canonicalizeIRPower @@ converted
      ],
    MatchQ[expression, _IRSum | _IRProduct],
      converted = ibpSourceAnalyticExpression[#, outerRules] & /@ expression[[1]];
      If[AnyTrue[converted, FailureQ],
        SelectFirst[converted, FailureQ],
        If[Head[expression] === IRSum,
          canonicalizeIRSum[converted], canonicalizeIRProduct[converted]]
      ],
    MatchQ[expression, _IRPower],
      converted = ibpSourceAnalyticExpression[#, outerRules] & /@ (List @@ expression);
      If[AnyTrue[converted, FailureQ],
        SelectFirst[converted, FailureQ], canonicalizeIRPower @@ converted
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

(* Combine small coefficients at each complete parameter binding before
   inserting the master values. Independent loop blocks can contribute products
   of masters, so the grouping key is the whole master monomial. *)
ibpSourceComponentsExpression[components_List,masterRules_List,outerRules_List] := Module[
  {masters=First/@masterRules,values=Last/@masterRules,parts,failure},
  parts=Map[Function[component,Module[{terms,binding,factors,inside,outside},
    terms=If[masters==={},{{}->component["IntegralCombination"]},
      CoefficientRules[component["IntegralCombination"],masters]];
    terms=(First[#]->ibpSourceAnalyticExpression[Last[#],outerRules]&)/@terms;
    failure=FirstCase[terms,_Failure,None,Infinity];
    If[FailureQ[failure],Return[failure,Module]];
    binding=component["ParameterIntegral"];
    factors=If[Head[component["ExternalFactor"]]===IRProduct,
      component["ExternalFactor"][[1]],{component["ExternalFactor"]}];
    inside=If[AssociationQ[binding],Select[factors,!FreeQ[#,Alternatives@@binding["Variables"]]&],{}];
    outside=Fold[loopScalarRemoveFactorOnce,factors,inside];
    <|"Binding"->binding,"Outside"->outside,"Inside"->inside,"Terms"->terms|>]],components];
  failure=SelectFirst[parts,FailureQ,None];If[FailureQ[failure],Return[failure]];
  loopScalarSum[Map[Function[group,Module[{binding=First[group]["Binding"],common,terms,body},
    common=Fold[Intersection,Lookup[group,"Outside"]];
    terms=Flatten[Map[Function[part,Map[Function[term,
      First[term]->canonicalizeIRProduct[Join[
        Fold[loopScalarRemoveFactorOnce,part["Outside"],common],
        part["Inside"],{Last[term]}]]],part["Terms"]]],group],1];
    body=loopScalarSum[Map[Function[monomial,
      loopScalarProduct[{canonicalizeIRSum[Last/@monomial],
        loopScalarProduct[MapThread[canonicalizeIRPower[#1,IRScalar[#2]]&,
          {values,First[First[monomial]]}]]}]],GatherBy[terms,First]]];
    loopScalarProduct[Append[common,If[AssociationQ[binding],
      IRDeclaredIntegral[binding["Variables"],binding["Domains"],body,binding["Properties"]],body]]]]],
    GatherBy[parts,#["Binding"]&]]]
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

ibpSourceEvaluationData[
    projection:IBPFamilyProjectionIR[_,data_Association],
    components_List,evaluations_List] := Module[
  {used,evaluationIndex,selected,
   outerRules=data["ExternalKinematics"],outerMomenta,masterRules,sourceExpression,domains,failure},
  used=DeleteDuplicates@Cases[Lookup[components,"IntegralCombination",{}],_IBPIntegralIR,{0,Infinity}];
  evaluationIndex=AssociationThread[ibpSourceEvaluationIntegral/@evaluations,evaluations];
  selected=Lookup[evaluationIndex,used];
  (* Master values already belong to the mapped source basis. Carry their
     actual conditions into the outer integral. *)
  masterRules=(#[[2,"Integral"]]->ibpSourceAnalyticExpression[
      ConditionalExpression[#[[2,"Expression"]],And@@#[[2,"KinematicConditions"]]],outerRules]&)/@selected;
  failure=FirstCase[masterRules,_Failure,None,Infinity];If[FailureQ[failure],Return[failure]];
  outerMomenta=DeleteDuplicates@Cases[{components,Last/@outerRules},
    IRMomentum[_IRDummyMomentum,_IRAlgebraSpace],{0,Infinity}];
  sourceExpression=ibpSourceComponentsExpression[components,masterRules,outerRules];
  If[FailureQ[sourceExpression],Return[sourceExpression]];
  sourceExpression=ibpSourceCanonicalizeWithOuterMomenta[sourceExpression,outerMomenta];
  If[FailureQ[sourceExpression],Return[sourceExpression]];
  domains=Map[Function[value,<|
    "ConvergenceDomain"->ibpSourceAnalyticCondition[value[[2,"ConvergenceDomain"]],outerRules],
    "KinematicConditions"->ibpSourceAnalyticCondition[value[[2,"KinematicConditions"]],outerRules],
    "AnalyticContinuation"->value[[2,"AnalyticContinuation"]]|>],selected];
  failure=FirstCase[domains,_Failure,None,Infinity];If[FailureQ[failure],Return[failure]];
  <|"SourceIntegratedExpression"->sourceExpression,"AnalyticDomain"->DeleteDuplicates[domains],
    "OuterMomenta"->outerMomenta|>
];

ibpAssembleNetSourceEvaluation[
  projection_IBPFamilyProjectionIR,
  evaluations_List
] := Module[{data},
  data = ibpSourceEvaluationData[projection, projection[[2,"Components"]], evaluations];
  If[
    FailureQ[data],
    data,
    IBPSourceEvaluationIR[
      {projection[[1,1]], "IBPSourceEvaluation"},
      data
    ]
  ]
];

AssembleIBPSourceEvaluation[
  projection_IBPFamilyProjectionIR,
  reductions_List,
  evaluations_List
] := Module[{problems=projection[[2,"Problems"]],reductionIndex,records,components,netProjection},
  reductionIndex=AssociationThread[(#[[2,"ProblemID"]]&)/@reductions,reductions];
  records=ibpSourceEvaluationReductionRecord[#,reductionIndex[#[[1]]]]&/@problems;
  components=ibpReducedSourceComponents[projection[[2,"Components"]],
    Flatten[Lookup[records,"ResultRules",{}],1]];
  netProjection=IBPFamilyProjectionIR[projection[[1]],
    Join[projection[[2]],<|"Components"->components|>]];
  ibpAssembleNetSourceEvaluation[netProjection,evaluations]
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

ibpSourceIntegrationData[input_Association] := Module[
  {outer, remaining},
  outer = Select[
    input["Integration"]["Variables"],
    Lookup[#, "Role", None] === "Outer" &
  ];
  remaining = KeyDrop[
    input,
    {"Expression", "Sources", "SourceBinding", "ContributionKey", "RegulatorExpansion",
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

ibpFinishSourceEvaluation[
  projection_IBPFamilyProjectionIR,
  masterResults_List,
  remainingData_Association
] := Module[{evaluations, source, expression, additions, outer, subintegrals,
    remaining, momenta, measures},
  evaluations = Flatten[masterResults, 1];
  source = ibpAssembleNetSourceEvaluation[projection, evaluations];
  If[FailureQ[source], Return[source, Module]];
  expression = canonicalizeIR[source[[2, "SourceIntegratedExpression"]]];
  If[FailureQ[expression], Return[expression, Module]];
  additions = ibpSourceEvaluationContextAdditions[source];
  If[expression===IRScalar[0],Return[IntegralReductionValue[expression,additions],Module]];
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
