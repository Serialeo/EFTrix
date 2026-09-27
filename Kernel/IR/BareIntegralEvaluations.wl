(* Structural validation for already-completed analytic integral evaluations.
   Validation must never rerun an evaluator or reconstruct a completed
   scientific result. Source/evaluation chains are consumed transiently by the
   final collection assembler for coverage checks and are discarded once the
   compact BareMatrixElementIR is built. *)

ClearAll[analyticExpressionScalarSymbols,bareAnalyticExpressionQ,
  bareEvaluationFailure,bareEvaluationSourceBinding,bareAnalyticContext,
  bareMergeAnalyticContexts,bareAnalyticContextQ,bareAnalyticDefinitionsQ,
  ValidateBareIntegralEvaluationIR];

(* Mathematical semantics survive evaluation; source objects and transient calculation records
   do not. Initial convergence strips belong to the derivation, not to the
   physical parameter domain after meromorphic continuation. *)
bareAnalyticContext[tasks_List,definitions_List,conditions_List,branches_List,
    extraParameters_List] := <|
  "Parameters"->DeleteDuplicates@Join[
    Cases[(#[[2,"Parameters","Declarations"]]&)/@tasks,
      p:(_IRScalarParameter|_IRExternalVector):>p,Infinity],extraParameters],
  "Definitions"->DeleteDuplicates[definitions],
  "Conditions"->DeleteCases[DeleteDuplicates[conditions],True],
  "BranchConventions"->DeleteDuplicates[branches]|>;

bareAnalyticDefinitionsQ[definitions_List] :=
  AllTrue[definitions, MatchQ[#, Rule[_Symbol, _]] &] &&
  DuplicateFreeQ[First /@ definitions];
bareAnalyticDefinitionsQ[_] := False;

bareAnalyticContextQ[data_] := AssociationQ[data] &&
  Sort[Keys[data]]===Sort[{"Parameters","Definitions","Conditions","BranchConventions"}] &&
  AllTrue[Values[data],ListQ] &&
  AllTrue[data["Parameters"],MatchQ[#,_IRScalarParameter|_IRExternalVector]&] &&
  bareAnalyticDefinitionsQ[data["Definitions"]] &&
  FreeQ[data,_Missing|_Failure|$Failed|$Aborted] && analyticConditionStructureQ[data["Conditions"]];

(* Read scalar dependencies from mathematical operands, never from names or
   declaration metadata. Context parameters bind symbolic coefficients. *)
analyticExpressionScalarSymbols[IRScalarParameter[_,data_Association]] :=
  analyticExpressionScalarSymbols[data["Expression"]];
analyticExpressionScalarSymbols[_IRMomentum | _IRExternalVector | _IRAlgebraSpace | _IRIndex |
    _IRLightConeDirection | _IRPolePrescription] := {};
analyticExpressionScalarSymbols[IRTensor[_,_List,arguments_List,data_Association]] :=
  Union[Flatten[analyticExpressionScalarSymbols /@ arguments],
    If[KeyExistsQ[data,"Definition"],analyticExpressionScalarSymbols[data["Definition"]],{}]];
analyticExpressionScalarSymbols[IRNCProduct[_,values_List]] := Union@@(analyticExpressionScalarSymbols/@values);
analyticExpressionScalarSymbols[IRTrace[_,body_] | IRMatrixElement[_,_List,body_]] := analyticExpressionScalarSymbols[body];
analyticExpressionScalarSymbols[
    IRDeclaredIntegral[variables_List,domains_List,integrand_,properties_Association]] := Module[
  {bound={},free={}},
  Do[free=Union[free,Complement[analyticExpressionScalarSymbols[domains[[i]]],bound]];
    AppendTo[bound,variables[[i]]],{i,Length[variables]}];
  Union[free,Complement[analyticExpressionScalarSymbols[{integrand,
    Lookup[properties,"VariableDimensions",{}],Lookup[properties,"ConvergenceConditions",{}]}],variables]]
];

analyticExpressionScalarSymbols[HoldPattern[Function[variables_,body_]]] :=
  Complement[analyticExpressionScalarSymbols[body],
    Cases[HoldComplete[variables], symbol_Symbol /;
      Context[Unevaluated[symbol]] =!= "System`" :> Unevaluated[symbol],
      {0,Infinity}]];
analyticExpressionScalarSymbols[HoldPattern[Function[body_]]] := analyticExpressionScalarSymbols[body];
analyticExpressionScalarSymbols[value_Symbol] := If[Context[value] === "System`", {}, {value}];
analyticExpressionScalarSymbols[_?AtomQ] := {};
analyticExpressionScalarSymbols[value_] := Union@@(analyticExpressionScalarSymbols /@ (List@@value));

bareAnalyticExpressionQ[expression_,context_Association] := Module[{declared,definitions},
  If[!completedFamilyIntegralExpressionQ[expression] ||
      !analyticDomainConsistentQ[Join[context["Conditions"],
        {Last[analyticConditionalData[expression]]},
        (First[#]==Last[#]&)/@context["Definitions"]]],Return[False]];
  declared=Union@@(analyticExpressionScalarSymbols /@ context["Parameters"]);
  definitions=context["Definitions"];
  (* Only explicit scalar assignments introduce an additional named value. *)
  declared=Union[declared,Cases[definitions,Rule[left_Symbol,_] :> left]];
  ContainsAll[declared,analyticExpressionScalarSymbols[{expression,context["Conditions"]}]] &&
    AllTrue[definitions,MatchQ[#,Rule[_Symbol,_]] && completedFamilyIntegralExpressionQ[Last[#]] &&
      ContainsAll[declared,analyticExpressionScalarSymbols[Last[#]]] &]
];

bareMergeAnalyticContexts[contexts_List] := Module[{merged,groups,condition},
  If[! AllTrue[contexts,bareAnalyticContextQ],
    Return[bareEvaluationFailure["InvalidBareAnalyticContext"]]];
  merged=AssociationMap[DeleteDuplicates[Flatten[Lookup[contexts,#],1]]&,
    {"Parameters","Definitions","Conditions","BranchConventions"}];
  groups=GatherBy[merged["Parameters"],{Head[#],First[#]}&];
  If[AnyTrue[groups,Length[#]>1&],
    Return[bareEvaluationFailure["ConflictingBareParameterDefinitions"]]];
  If[! bareAnalyticDefinitionsQ[merged["Definitions"]],
    Return[bareEvaluationFailure["ConflictingBareAnalyticDefinitions"]]];
  condition=analyticDomainCondition[merged["Conditions"]];
  If[!analyticDomainConsistentQ[Join[{condition},(First[#]==Last[#]&)/@merged["Definitions"]]],
    Return[bareEvaluationFailure["InconsistentBareAnalyticDomain",
    <|"Conditions"->merged["Conditions"]|>]]];
  Append[merged,"Conditions"->analyticConditionList[condition]]
];

(* A content binding connects a result to this exact input; it is not a
   stored source tree. The evaluator computes the result. *)
bareEvaluationSourceBinding[task_IntegralTaskIR] := <|
  "ID"->task[[1]],"Signature"->Hash[task,"SHA256"]|>;

bareEvaluationFailure[tag_, data_Association : <||>] := Failure[tag, data];

ValidateBareIntegralEvaluationIR[
  object : BareIntegralEvaluationIR[_, data_Association]
] := Module[{target,sources},
  If[
    ! ContainsAll[
      Keys[data],
      {
        "EvaluationKind",
        "Expression",
        "AnalyticContext",
        "BareRegulatorStatus",
        "CalculationTarget"
      }
    ] ||
      ! StringQ[data["EvaluationKind"]] || !bareAnalyticContextQ[data["AnalyticContext"]],
    Return[
      bareEvaluationFailure[
        "IncompleteBareIntegralEvaluationIR"
      ],
      Module
    ]
  ];

  sources=Lookup[data,"Sources",None];
  If[!ListQ[sources] || sources==={} ||
      !AllTrue[sources,AssociationQ[#] && Sort[Keys[#]]==={"ID","Signature"} &&
        IntegerQ[#["Signature"]] && FreeQ[#["ID"],_Missing|_Failure|$Failed|$Aborted]&] ||
      !DuplicateFreeQ[Lookup[sources,"ID"]],
    Return[bareEvaluationFailure["ExplicitBareEvaluationSourceBindingsRequired"],Module]];

  If[
    data["BareRegulatorStatus"] =!= "Retained" ||
      ! bareAnalyticExpressionQ[data["Expression"],data["AnalyticContext"]],
    Return[
      bareEvaluationFailure[
        "CompletedBareAnalyticExpressionRequired"
      ],
      Module
    ]
  ];

  target = data["CalculationTarget"];
  If[
    ! AssociationQ[target] ||
      Lookup[target, "Stage", None] =!= "Bare" ||
      Lookup[target, "Renormalization", Missing["NotSpecified"]] =!= None,
    Return[
      bareEvaluationFailure[
        "BareAnalyticEvaluationTargetRequired"
      ],
      Module
    ]
  ];

  object
];

ValidateBareIntegralEvaluationIR[_] := bareEvaluationFailure[
  "InvalidBareIntegralEvaluationIR"
];
