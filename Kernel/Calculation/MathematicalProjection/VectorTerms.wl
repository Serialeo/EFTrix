(* Physical vector-term decomposition before mathematical projection. *)

ClearAll[physicalCombineVectorTerms, physicalVectorTerms];

physicalCombineVectorTerms[terms_List] := Module[{groups},
  groups = GatherBy[terms, First];
  DeleteCases[
    ({#[[1, 1]], Expand[Total[#[[All, 2]]]]} &) /@ groups,
    {_, 0}
  ]
];

physicalVectorTerms[expression_, loop_] := Module[
  {factors, vectorPositions, scalar, converted, nested},
  Which[
    SameQ[expression, IRScalar[0]], {},
    MatchQ[expression, _IRMomentum | _IRExternalVector], {{expression, 1}},
    MatchQ[expression, IRSum[_List]],
      nested = physicalVectorTerms[#, loop] & /@ expression[[1]];
      If[AnyTrue[nested, FailureQ], SelectFirst[nested, FailureQ],
        physicalCombineVectorTerms[Flatten[nested, 1]]],
    MatchQ[expression, IRProduct[_List]],
      factors = expression[[1]];
      vectorPositions = Select[Range[Length[factors]], ! FreeQ[factors[[#]], _IRMomentum | _IRExternalVector] &];
      If[Length[vectorPositions] =!= 1,
        Return[Failure[
          "IBPProjectionNonlinearMomentumExpression",
          <|"Expression" -> HoldForm[expression]|>
        ]]
      ];
      scalar = canonicalizeIRProduct[Delete[factors, First[vectorPositions]]];
      scalar = Quiet@Check[ReduceAlgebraIR[scalar], scalar];
      converted = coefficientDomainToOrdinary[scalar];
      If[MissingQ[converted],
        Return[Failure[
          "IBPProjectionMomentumCoefficientUnsupported",
          <|"Coefficient" -> scalar|>
        ]]
      ];
      nested = physicalVectorTerms[factors[[First[vectorPositions]]], loop];
      If[FailureQ[nested], nested,
        physicalCombineVectorTerms[({#[[1]], Expand[converted #[[2]]]} &) /@ nested]],
    True,
      Failure[
        "IBPProjectionLinearMomentumExpressionRequired",
        <|"Expression" -> HoldForm[expression]|>
      ]
  ]
];
