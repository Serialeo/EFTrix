(* Structural validation for source results assembled from exact family reductions and already evaluated masters. *)
ClearAll[
  ibpSourceEvaluationFailure,
  ibpSourceEvaluationBoundExpression,
  ValidateIBPSourceEvaluationIR
];
ibpSourceEvaluationFailure[tag_,data_Association:<||>] := Failure[tag,data];

(* Outer integration momenta are bound by the source's remaining integral,
   whereas the final Bare expression grammar rejects a free dummy momentum.
   Replace only the explicitly recorded bound objects for structural checks;
   this does not change the stored covariant expression. *)
ibpSourceEvaluationBoundExpression[expression_, outerMomenta_List] := Module[
  {rules},
  rules = Map[
    Function[momentum,
      momentum -> IRMomentum[
        IRExternalMomentum[
          Unique["EFTrix`Private`ibpSourceOuter$"]
        ],
        momentum[[2]]
      ]
    ],
    outerMomenta
  ];
  expression /. rules
];

ValidateIBPSourceEvaluationIR[
  object:IBPSourceEvaluationIR[id_,data_Association]
] := Module[
  {required, expression, domains, outerMomenta, usedOuterMomenta, bound},
  required={
    "SourceIntegratedExpression","AnalyticDomain","OuterMomenta"
  };
  If[
    Sort[Keys[data]]=!=Sort[required],
    Return[
      ibpSourceEvaluationFailure[
        "InvalidIBPSourceEvaluationIRData",
        <|
          "MissingKeys"->Complement[required,Keys[data]],
          "UnknownKeys"->Complement[Keys[data],required]
        |>
      ],
      Module
    ]
  ];
  expression=data["SourceIntegratedExpression"];
  domains=data["AnalyticDomain"];
  outerMomenta=data["OuterMomenta"];
  usedOuterMomenta=DeleteDuplicates@Cases[
    {expression,domains},
    IRMomentum[_IRDummyMomentum,_IRAlgebraSpace],
    {0,Infinity}
  ];
  bound=ibpSourceEvaluationBoundExpression[{expression,domains},outerMomenta];
  If[
    !MatchQ[id,{_,"IBPSourceEvaluation"}] ||
      !ibpReductionExplicitQ[id] ||
      !ListQ[domains] ||
      !AllTrue[domains,AssociationQ[#] &&
        Sort[Keys[#]]===Sort[{"ConvergenceDomain","KinematicConditions","AnalyticContinuation"}] &] ||
      !ListQ[outerMomenta] ||
      !DuplicateFreeQ[outerMomenta] ||
      !AllTrue[outerMomenta,
        MatchQ[#,IRMomentum[_IRDummyMomentum,_IRAlgebraSpace]]&] ||
      !ContainsAll[outerMomenta,usedOuterMomenta] ||
      !analyticExpressionStructureQ[First[bound]] ||
      !AllTrue[
        Last[bound],
        analyticConditionStructureQ[#1["ConvergenceDomain"]] &&
          analyticConditionStructureQ[#1["KinematicConditions"]] &&
          StringQ[#1["AnalyticContinuation"]] &&
          StringTrim[#1["AnalyticContinuation"]] =!= "" &
      ] ||
      !FreeQ[data,_Failure|$Failed|$Aborted],
    Return[
      ibpSourceEvaluationFailure[
        "InconsistentIBPSourceEvaluationIR"
      ],
      Module
    ]
  ];
  object
];

ValidateIBPSourceEvaluationIR[_] :=
  ibpSourceEvaluationFailure[
    "InvalidIBPSourceEvaluationIR"
  ];
