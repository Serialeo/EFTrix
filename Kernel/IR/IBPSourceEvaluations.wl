(* Structural validation for source results assembled from exact family reductions and already evaluated masters. *)
ClearAll[
  ibpSourceEvaluationFailure,
  ibpSourceEvaluationConstraintQ,
  ibpSourceEvaluationBoundExpression,
  ValidateIBPSourceEvaluationIR
];
ibpSourceEvaluationFailure[tag_,data_Association:<||>] := Failure[tag,data];

(* Projection deltas belong to the remaining momentum integral. Check their
   actual scalar/vector operands without admitting this unevaluated measure
   into the completed-expression grammar. *)
ibpSourceEvaluationConstraintQ[
  IRCutStateConstraintDelta[_, projection_, target_, momenta_List]
] := Module[{space, targetQ},
  Switch[projection,
    CutStateLightConeProjection[_IRMomentum],
      space = projection[[1, 2]];
      targetQ = analyticExpressionStructureQ[target] &&
        ! lorentzVectorQ[target];
      If[! analyticExpressionStructureQ[projection[[1]]], Return[False]],
    CutStateTransverseProjection[_IRAlgebraSpace],
      space = Lookup[projection[[1, 2]], "ParentSpace", projection[[1]]];
      targetQ = MemberQ[{0, IRScalar[0]}, target] ||
        (analyticExpressionStructureQ[target] && lorentzVectorQ[target] &&
          lorentzVectorCompatibleQ[target, projection[[1]]]),
    _, Return[False]
  ];
  MatchQ[space, _IRAlgebraSpace] && TrueQ[targetQ] && momenta =!= {} &&
    AllTrue[momenta, analyticExpressionStructureQ[#] && lorentzVectorQ[#] &&
      lorentzVectorCompatibleQ[#, space] &]
];
ibpSourceEvaluationConstraintQ[_] := False;

(* Outer integration momenta are bound by the source's remaining integral,
   whereas the final Bare expression grammar rejects a free dummy momentum.
   Replace only explicitly recorded bound objects for structural checks.
   Their unperformed momentum measures are legal in this source remainder,
   but must never become legal in the completed Bare grammar. Represent a
   well-formed measure of a recorded outer momentum by a scalar only in this
   temporary check; the stored covariant expression keeps the whole measure. *)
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
  (expression /. (IRTensor[_, {}, {momentum_IRMomentum}, properties_Association] /;
      Lookup[properties, "AlgebraRole", None] === "MomentumMeasure" &&
      MemberQ[outerMomenta, momentum] &&
      MatchQ[momentum[[2]], _IRAlgebraSpace] &&
      Lookup[properties, "MomentumSpace", None] === momentum[[2]] &&
      analyticScalarStructureQ[Lookup[properties, "Dimension", None]]) :>
        IRScalar[1]) /. rules /.
    constraint_IRCutStateConstraintDelta /;
      ibpSourceEvaluationConstraintQ[constraint] :> IRScalar[1]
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
