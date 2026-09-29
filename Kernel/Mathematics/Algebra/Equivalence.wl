(* Internal symbolic equivalence helper for structural IR validation.  It uses
   only declared algebra structure and never executes an integral or consults
   process/example-specific results. *)

ClearAll[
  equivalenceSimplifyScalars,
  equivalenceFreeIndexSignature,
  equivalenceNormalizeAlgebra,
  AlgebraEquivalentQ
];

equivalenceSimplifyScalars[IRScalar[value_], assumptions_] :=
  IRScalar[FullSimplify[value, assumptions]];

(* Evaluate support only when its argument has a strictly established sign.
   At zero or without a resolved sign the distribution stays explicit. *)
equivalenceSimplifyScalars[IRTheta[argument_], assumptions_] := Module[
  {value = equivalenceSimplifyScalars[argument, assumptions]},
  If[! MatchQ[value, IRScalar[_]], Return[IRTheta[value], Module]];
  Which[
    TrueQ[FullSimplify[value[[1]] > 0, assumptions]], IRScalar[1],
    TrueQ[FullSimplify[value[[1]] < 0, assumptions]], IRScalar[0],
    True, IRTheta[value]
  ]
];

equivalenceSimplifyScalars[expression_, assumptions_] :=
  algebraMapChildren[
    equivalenceSimplifyScalars[#, assumptions] &,
    expression
  ];

equivalenceFreeIndexSignature[expression_] := SortBy[
  DeleteDuplicates@Cases[
    expression,
    index : IRIndex[_, _, _, _IRFreeIndexOwner] :> index,
    Infinity
  ],
  ToString[FullForm[#], InputForm] &
];

equivalenceNormalizeAlgebra[expression_, assumptions_] := Module[
  {resolved, simplified, reduced, canonical},
  If[! FreeQ[expression, _Failure | $Failed | _Missing],
    Return[Failure[
      "InvalidAlgebraEquivalenceInput",
      <|"Expression" -> expression|>
    ], Module]
  ];
  resolved = resolveAlgebraIRBindings[expression];
  If[FailureQ[resolved], Return[resolved, Module]];
  simplified = equivalenceSimplifyScalars[resolved, assumptions];
  reduced = ReduceAlgebraIR[simplified];
  If[FailureQ[reduced], Return[reduced, Module]];
  (* Normalize and validate without distributing unrelated sums.  Structural
     equality of these exact normal forms is already sufficient for exact equality;
     expansion is reserved for an unresolved difference, not both inputs. *)
  canonical = CanonicalizeAlgebraIR[reduced];
  If[FailureQ[canonical], Return[canonical, Module]];
  canonical = equivalenceSimplifyScalars[canonical, assumptions];
  CanonicalizeAlgebraIR[canonical]
];

AlgebraEquivalentQ[left_, right_, assumptions_ : True] := Module[
  {leftNormal, rightNormal, difference, expanded},
  (* Even identical inputs must first pass binding/contraction validation.
     In particular Failure, unresolved bindings and invalid wires cannot be
     certified by a raw SameQ shortcut. *)
  leftNormal = equivalenceNormalizeAlgebra[left, assumptions];
  If[FailureQ[leftNormal], Return[leftNormal, Module]];
  rightNormal = equivalenceNormalizeAlgebra[right, assumptions];
  If[FailureQ[rightNormal], Return[rightNormal, Module]];
  If[
    equivalenceFreeIndexSignature[leftNormal] =!=
      equivalenceFreeIndexSignature[rightNormal],
    Return[False, Module]
  ];
  If[SameQ[leftNormal, rightNormal], Return[True, Module]];
  difference = equivalenceNormalizeAlgebra[
    IRSum[{
      leftNormal,
      IRProduct[{IRScalar[-1], rightNormal}]
    }],
    assumptions
  ];
  If[FailureQ[difference], Return[difference, Module]];
  If[SameQ[difference, IRScalar[0]], Return[True, Module]];
  (* A nonzero factored residual is not enough to establish inequality. Use the
     exact distributive identity for unresolved cases, but only expand this
     residual after identical terms have cancelled. No division, branch
     change, distribution cancellation or numerical sampling is used. *)
  expanded = Catch[algebraExpandProducts[difference], algebraFailureTag];
  If[FailureQ[expanded], Return[expanded, Module]];
  difference = equivalenceNormalizeAlgebra[expanded, assumptions];
  If[FailureQ[difference], Return[difference, Module]];
  TrueQ[difference === IRScalar[0]]
];

