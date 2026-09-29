(* Generic linear algebra on cut-state kernels and measurement operators. *)
(* Explicit linear operators on cut-state sums. No process or detector IDs. *)
ClearAll[ApplyCutStateMeasurement, cutMeasurementExpand, cutMeasurementTerms,
  cutMeasurementTerm, cutMeasurementMatrixMatchQ];

cutMeasurementExpand[expr_] := FixedPoint[
  ReplaceAll[t : IRTensor[_, _List, _List, m_Association] /;
      Lookup[m, "Role", None] === "Measurement" && KeyExistsQ[m, "Definition"] :>
    m["Definition"]], expr];
cutMeasurementTerms[IRSum[terms_List]] := Flatten[cutMeasurementTerms /@ terms, 1];
cutMeasurementTerms[IRProduct[factors_List]] :=
  Flatten[Map[Function[tuple, {IRProduct[tuple]}], Tuples[cutMeasurementTerms /@ factors]], 1];
cutMeasurementTerms[expr_] := {expr};
cutMeasurementMatrixMatchQ[t_, IRCutStateMatrix[name_, indices_List, _]] :=
  MatchQ[t, IRTensor[name, indices, {}, _Association]];

cutMeasurementTerm[kernels_List, term_] := Module[
  {factors, operators, matrices, bindings, weights, modified = kernels, count, key},
  factors = If[Head[term] === IRProduct, flattenIRProductFactors[term[[1]]], {term}];
  operators = Cases[factors, _IRCutStateOperator];
  If[operators === {}, Return[IRProduct[Join[kernels, {term}]]]];
  If[! AllTrue[operators, MatchQ[#, IRCutStateOperator[_List, _, _List]] &],
    Return[Failure["InvalidCutStateOperator", <|"Source" -> term|>]]];
  matrices = Flatten[operators[[All, 1]], 1];
  bindings = Flatten[operators[[All, 3]], 1];
  If[! AllTrue[matrices, MatchQ[#, IRCutStateMatrix[_String, _List, _]] &] ||
      ! DuplicateFreeQ[(#[[{1, 2}]] &) /@ matrices],
    Return[Failure["AmbiguousCutStateOperator", <|"Matrices" -> matrices|>]]];
  modified = Fold[Function[{current, matrix},
    If[FailureQ[current], current,
      With[{matches = Count[current, t_IRTensor /; cutMeasurementMatrixMatchQ[t, matrix], Infinity]},
        If[matches =!= 1,
          Failure["CutStateIdentityMatch", <|"ExpectedMatches" -> 1,
            "ActualMatches" -> matches, "Matrix" -> matrix|>],
          current /. t_IRTensor /; cutMeasurementMatrixMatchQ[t, matrix] :> matrix[[3]]
        ]
      ]
    ]
  ], kernels, matrices];
  If[FailureQ[modified], Return[modified]];
  weights = Join[DeleteCases[factors, _IRCutStateOperator], operators[[All, 2]]];
  IRBoundExpression[IRProduct[Join[modified, weights]], bindings]
];

ApplyCutStateMeasurement[kernels_List, measurement_] := Module[{terms, result},
  terms = cutMeasurementTerms[cutMeasurementExpand[measurement]];
  result = cutMeasurementTerm[kernels, #] & /@ terms;
  If[! FreeQ[result, _Failure | $Failed | _UndefinedMeasurement],
    Failure["CutStateMeasurementFailed", <|"Terms" -> result|>], IRSum[result]]
];
