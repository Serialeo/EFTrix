(* Structural validation for already-completed analytic integral evaluations.
   Validation must never rerun an evaluator or reconstruct a completed
   scientific result. Source/evaluation chains are consumed transiently by the
   final collection assembler for coverage checks and are discarded once the
   compact BareMatrixElementIR is built. *)

ClearAll[bareEvaluationFailure,bareEvaluationSourceBinding,bareAnalyticContext,
  bareMergeAnalyticContexts,bareAnalyticContextQ,ValidateBareIntegralEvaluationIR];

(* Mathematical semantics survive evaluation; source objects and proof histories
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

bareAnalyticContextQ[data_] := AssociationQ[data] &&
  Sort[Keys[data]]===Sort[{"Parameters","Definitions","Conditions","BranchConventions"}] &&
  AllTrue[Values[data],ListQ] &&
  AllTrue[data["Parameters"],MatchQ[#,_IRScalarParameter|_IRExternalVector]&] &&
  FreeQ[data,_Missing|_Failure|$Failed|$Aborted] && FreeQ[data["Conditions"],False];

bareMergeAnalyticContexts[contexts_List] := Module[{merged,groups},
  merged=AssociationMap[DeleteDuplicates[Flatten[Lookup[contexts,#],1]]&,
    {"Parameters","Definitions","Conditions","BranchConventions"}];
  groups=GatherBy[merged["Parameters"],{Head[#],First[#]}&];
  If[AnyTrue[groups,Length[#]>1&],
    Return[bareEvaluationFailure["ConflictingBareParameterDefinitions"]]];
  merged
];

(* A content binding connects a result to this exact input; it is not a
   mathematical proof or a stored source tree. The evaluator proves its result. *)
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
      ! completedAnalyticExpressionQ[data["Expression"]],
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
