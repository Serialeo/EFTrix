(* Regulator expansion of completed values at the boundary that produces them.

   A value is an IR expression: a sum of products. In every product the
   factors that depend on a declared regulator are expanded together; the
   others (kinematic supports, tensors, parameters) are kept. All products of
   all values of one call go to the analytic backend as a single batch, where
   hypergeometric functions are expanded in their parameters by HypExp. A
   product that is not a finite Laurent series in the declared variables leaves
   its whole value unexpanded (None); no value is partially expanded. *)
ClearAll[integralExpansionTerms, integralExpandValues];

(* {kept factors, native regulator-dependent product} for each term. *)
integralExpansionTerms[expression_, entries_List] := Module[{regulators, terms},
  (* An expanded value depends on the expansion variables, an exact one on
     the regulators; both belong to the expanded part. *)
  regulators = DeleteDuplicates@Join[Lookup[entries, "Regulator"], Lookup[entries, "Variable"]];
  terms = If[Head[expression] === IRSum, expression[[1]], {expression}];
  Map[Function[term, Module[{factors, dependent},
    factors = If[Head[term] === IRProduct, term[[1]], {term}];
    dependent = Select[factors, ! FreeQ[wolframScalarNative[#], Alternatives @@ regulators] &];
    {Fold[loopScalarRemoveFactorOnce, factors, dependent],
      wolframScalarNative[IRProduct[dependent]]}]], terms]
];

(* values: {expression, orders} pairs with orders <|variable -> order|>.
   Returns <|"Expression", "Expansion"|> or None for each value. *)
integralExpandValues[values_List, entries_List, backend_] := Module[
  {split, items, results, position = 0},
  If[values === {}, Return[{}]];
  split = integralExpansionTerms[First[#], entries] & /@ values;
  items = Flatten[MapThread[Function[{terms, orders},
    <|"Expression" -> Last[#], "Entries" -> entries, "Orders" -> orders|> & /@ terms],
    {split, Last /@ values}], 1];
  results = wolframAnalyticBatch[Join[<|"Operation" -> "RegulatorExpansion"|>, #] & /@ items, backend];
  If[FailureQ[results], Return[results]];
  MapThread[Function[{terms, orders}, Module[{expanded},
    expanded = results[[position + Range[Length[terms]]]]; position += Length[terms];
    If[MemberQ[expanded, None], None,
      <|"Expression" -> canonicalizeIR[IRSum[MapThread[
          canonicalizeIRProduct[Append[First[#1], IRScalar[#2["Expression"]]]] &, {terms, expanded}]]],
        "Expansion" -> orders|>]]], {split, Last /@ values}]
];
