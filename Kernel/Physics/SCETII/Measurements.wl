(* Representation matrices acting on the two sides of a cut, before the trace. *)
scetIICutColorMatrix[indices_Association, a_] := Module[{pairs, t, anti, space, matrix, name},
  pairs = Select[Transpose[{Lookup[indices, "T", {}], Lookup[indices, "AntiT", {}]}],
    Function[pair, MatchQ[First[pair], CutParticleIndex[_, _, _, _, _]] &&
      MemberQ[{SCETIIColorFundamentalSpace, SCETIIColorAdjointSpace}, First[pair][[4]]]]];
  If[Length[pairs] =!= 1, Return[Failure["AmbiguousColorIndex", <|"Indices" -> indices|>]]];
  {t, anti} = First[pairs]; space = t[[4]];
  If[space === SCETIIColorAdjointSpace,
    name = "ColorAdjointDelta";
    (* Matrix element <AntiT|T^a|T>: bra is the row, ket the column. *)
    matrix = IRProduct[{IRScalar[-I], scetIIColorStructureConstant[a, anti, t]}],
    name = "ColorFundamentalDelta";
    matrix = Switch[t[[5]],
      "Up", scetIIColorGenerator[a, anti, t],
      "Down", IRProduct[{IRScalar[-1], scetIIColorGenerator[a, t, anti]}],
      _, Failure["UnknownDualRepresentation", <|"Index" -> t|>]
    ]
  ];
  If[! FreeQ[matrix, _Failure], Return[matrix]];
  IRCutStateMatrix[name, {t, anti}, matrix]
];
SCETIIColorChargePairOperator[left_Association, right_Association] := Module[
  {owner, a, b, matrices},
  owner = IRLocalIndexOwner[{"ColorChargePair", left, right}];
  a = IRIndex[{"ChargeAdjoint", "Left"}, SCETIIColorAdjointSpace, "Up", owner];
  b = IRIndex[{"ChargeAdjoint", "Right"}, SCETIIColorAdjointSpace, "Down", owner];
  matrices = {scetIICutColorMatrix[left, a], scetIICutColorMatrix[right, b]};
  If[! FreeQ[matrices, _Failure], Return[Failure["ColorChargePairFailed", <|"Matrices" -> matrices|>]]];
  IRCutStateOperator[matrices, IRScalar[1], {IRIndexBinding[a, b]}]
];

