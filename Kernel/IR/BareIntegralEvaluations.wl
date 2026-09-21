(* Structural validation for already-completed analytic integral evaluations.
   Validation must never rerun an evaluator or reconstruct a completed
   scientific result. Source/evaluation chains are consumed transiently by the
   final collection assembler for coverage checks and are discarded once the
   compact BareMatrixElementIR is built. *)

ClearAll[bareEvaluationFailure,bareEvaluationSourceBinding,ValidateBareIntegralEvaluationIR];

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
        "BareRegulatorStatus",
        "CalculationTarget"
      }
    ] ||
      ! StringQ[data["EvaluationKind"]],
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
