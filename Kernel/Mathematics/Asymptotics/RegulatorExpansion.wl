(* Ordered regulator expansion of a scalar expression.

   The request declares an ordered list of expansion entries. Each entry has
   a regulator symbol, an expansion variable v, the substitution
   regulator -> a + b v and an integer target order. The first variable is
   expanded first at fixed later variables; each coefficient is then expanded
   in the next variable. The result is an explicit Laurent polynomial in the
   variables, exact through the requested order of every variable.

   Coefficients may depend on later variables in a way that deepens their
   poles (e.g. 1/(v1+v2) expanded in v1 first), so the leading power of a
   later variable is read only after the earlier expansions. An expression
   that is not a finite Laurent series in a variable (a logarithm or a
   non-integer power of it) is not expandable: None.

   Hypergeometric functions whose parameters depend on the variable are never
   given to Series, which neither expands them in their parameters nor stops
   quickly. They are expanded only by the supplied special expansion
   special[h, v, n] (exact through v^n, or None); without it the expression is
   not expandable here. The order each needs is the requested order minus the
   leading power of its cofactor, read with every such function replaced by an
   independent symbol: independent symbols create no cancellation, so this
   order is never too small.

   A value may be piecewise in the kinematics. A Piecewise or
   ConditionalExpression whose conditions do not involve the variable is
   expanded branch by branch; the conditions move into the coefficients, so the
   result is still a Laurent polynomial in the variable. Conditions that do
   involve it make the expression not expandable. *)

ClearAll[regulatorExpansionSubstitute, regulatorExpansionSpecialQ, regulatorExpansionPiecewiseQ,
  regulatorExpansionPiecewise, regulatorExpansionSeries,
  regulatorExpansionCoefficients, regulatorExpansion, regulatorExpansionValuation,
  regulatorExpansionLeadingPowers, regulatorExpansionLeadingBound,
  regulatorExpansionTimes, regulatorExpansionPlus];

regulatorExpansionSubstitute[expression_, entries_List] :=
  expression /. (Lookup[entries, "Substitution", {}]);

regulatorExpansionSpecialQ[function_, variable_Symbol] :=
  MatchQ[function, (Hypergeometric0F1 | Hypergeometric0F1Regularized | Hypergeometric1F1 |
      Hypergeometric1F1Regularized | Hypergeometric2F1 | Hypergeometric2F1Regularized |
      HypergeometricPFQ | HypergeometricPFQRegularized)[__]] && ! FreeQ[function, variable];

regulatorExpansionPiecewiseQ[function_, variable_Symbol] :=
  Head[function] === Piecewise && ! FreeQ[function, variable];

(* Laurent polynomial of a piecewise value, exact through order. *)
regulatorExpansionPiecewise[function_Piecewise, variable_Symbol, order_Integer, special_] := Module[
  {branches, values, low},
  branches = Append[function[[1]], {If[Length[function] === 2, function[[2]], 0], True}];
  If[! FreeQ[branches[[All, 2]], variable], Return[None]];
  values = regulatorExpansionSeries[#, variable, order, special] & /@ branches[[All, 1]];
  If[MemberQ[values, None], Return[None]];
  low = Min[values[[All, 1]]];
  Sum[variable^k Piecewise[Most@MapThread[{Lookup[AssociationThread[
        #1[[1]] + Range[0, Length[#1[[2]]] - 1], #1[[2]]], k, 0], #2} &, {values, branches[[All, 2]]}],
      Lookup[AssociationThread[Last[values][[1]] + Range[0, Length[Last[values][[2]]] - 1],
        Last[values][[2]]], k, 0]], {k, low, order}]
];

(* {leading power, coefficient list} of one variable, exact through order. *)
regulatorExpansionSeries[expression_, variable_Symbol, order_Integer, special_] := Module[
  {functions, symbols, placed, expanded, series, conditions, data},
  If[FreeQ[expression, variable], Return[{0, {expression}}]];
  If[! FreeQ[expression, ConditionalExpression],
    conditions = Cases[expression, ConditionalExpression[_, c_] :> c, {0, Infinity}];
    If[! FreeQ[conditions, variable], Return[None]];
    data = regulatorExpansionSeries[expression //. ConditionalExpression[a_, _] :> a,
      variable, order, special];
    Return[If[data === None, None, {data[[1]], If[identicallyZeroQ[#], 0,
      ConditionalExpression[#, And @@ conditions]] & /@ data[[2]]}]]];
  functions = DeleteDuplicates@Cases[expression,
    f_ /; regulatorExpansionSpecialQ[f, variable] || regulatorExpansionPiecewiseQ[f, variable],
    {0, Infinity}];
  If[functions =!= {},
    If[special === None && AnyTrue[functions, regulatorExpansionSpecialQ[#, variable] &], Return[None]];
    symbols = Table[Unique["regulatorSpecial$", {Temporary}], Length[functions]];
    placed = expression /. Thread[functions -> symbols];
    expanded = Table[Module[{cofactor},
      cofactor = regulatorExpansionSeries[D[placed, symbols[[k]]], variable, order, special];
      If[cofactor === None, Return[None, Module]];
      If[Head[functions[[k]]] === Piecewise,
        regulatorExpansionPiecewise[functions[[k]], variable, order - cofactor[[1]], special],
        special[functions[[k]], variable, Max[0, order - cofactor[[1]]]]]],
      {k, Length[functions]}];
    If[MemberQ[expanded, None], Return[None]];
    Return[regulatorExpansionSeries[placed /. Thread[symbols -> expanded], variable, order, None]]];
  series = Quiet@Check[Series[expression, {variable, 0, order}], $Failed];
  If[series === $Failed, Return[None]];
  If[Head[series] =!= SeriesData,
    Return[If[FreeQ[series, variable], {0, {series}}, None]]];
  If[series[[2]] =!= 0 || series[[6]] =!= 1 || ! FreeQ[series[[3]], variable],
    Return[None]];
  {series[[4]], series[[3]]}
];

(* All Laurent terms {powers, coefficient}, earlier variables first. *)
regulatorExpansionCoefficients[expression_, variables_List, orders_List, special_] := Module[
  {terms = {{{}, expression}}, data},
  Do[
    terms = Flatten[Map[Function[term,
      data = regulatorExpansionSeries[term[[2]], variables[[i]], orders[[i]], special];
      If[data === None, Return[None, Module]];
      MapIndexed[{Append[term[[1]], data[[1]] + First[#2] - 1], #1} &, data[[2]]]],
      terms], 1],
    {i, Length[variables]}];
  DeleteCases[terms, {_, c_} /; identicallyZeroQ[c]]
];

(* orders: <|variable -> order|> for every entry. *)
regulatorExpansion[expression_, entries_List, orders_Association, special_ : None] := Module[
  {variables = Lookup[entries, "Variable", {}], terms},
  If[! ContainsAll[Keys[orders], variables], Return[None]];
  terms = regulatorExpansionCoefficients[regulatorExpansionSubstitute[expression, entries],
    variables, Lookup[orders, variables], special];
  If[terms === None, Return[None]];
  <|"Expression" -> Total[Map[#[[2]] Times @@ (variables^#[[1]]) &, terms]],
    "Expansion" -> KeyTake[orders, variables]|>
];

(* Valuation of a rational function at v = 0: lowest power of the numerator
   minus lowest power of the denominator. *)
regulatorExpansionValuation[{numerator_, denominator_}, variable_Symbol] :=
  Module[{low},
    low[p_] := First@FirstPosition[CoefficientList[p, variable], c_ /; ! identicallyZeroQ[c],
      {1}, {1}, Heads -> False] - 1;
    low[numerator] - low[denominator]];

(* Leading powers of a coefficient, given the orders to which the earlier
   variables are expanded. <||> means the coefficient vanishes through them. *)
regulatorExpansionLeadingPowers[expression_, entries_List, orders_Association, special_ : None] := Module[
  {variables = Lookup[entries, "Variable", {}], substituted, rational, terms},
  substituted = regulatorExpansionSubstitute[expression, entries];
  If[identicallyZeroQ[substituted], Return[<||>]];
  (* A rational function whose later variables do not couple to earlier ones
     has the same valuation in every earlier coefficient. *)
  rational = Through[{Numerator, Denominator}[Together[substituted]]];
  If[AllTrue[rational, PolynomialQ[#, variables] &] &&
      AllTrue[Range[Length[variables]], Function[i,
        AllTrue[Take[variables, i - 1], Function[v,
          FreeQ[rational, v] || FreeQ[rational, variables[[i]]]]]]],
    Return[AssociationThread[variables,
      regulatorExpansionValuation[rational, #] & /@ variables]]];
  terms = regulatorExpansionCoefficients[substituted, variables, Lookup[orders, variables], special];
  If[terms === None, Return[None]];
  If[terms === {}, Return[<||>]];
  AssociationThread[variables, Min /@ Transpose[terms[[All, 1]]]]
];

(* Truncation bookkeeping. A value is <|"Expression", "Expansion"|>, exact
   through Expansion[v] in every expansion variable (Infinity: exact). A
   product is exact through min over factors i of (o_i + sum of the other
   factors' leading powers); a sum through the minimum order. Lower bounds of
   leading powers only lower the reported orders, so they are safe: a value
   that vanishes through its order o has leading power at least o + 1. *)
regulatorExpansionLeadingBound[value_Association, entries_List, special_ : None] := Module[
  {variables = Lookup[entries, "Variable", {}], identity, orders, leading},
  identity = Map[Append[#, "Substitution" -> (#["Variable"] -> #["Variable"])] &, entries];
  orders = Map[If[# === Infinity, 0, #] &, KeyTake[value["Expansion"], variables]];
  leading = regulatorExpansionLeadingPowers[value["Expression"], identity, orders, special];
  Which[leading === None, None,
    leading === <||>, Association[# -> orders[#] + 1 & /@ variables],
    True, leading]
];

regulatorExpansionTimes[values_List, entries_List, special_ : None] := Module[
  {variables = Lookup[entries, "Variable", {}], leading, orders, product, finite},
  leading = regulatorExpansionLeadingBound[#, entries, special] & /@ values;
  If[MemberQ[leading, None], Return[None]];
  orders = Association@Table[v -> Min@Table[
      values[[i]]["Expansion"][v] + Total[Delete[leading[[All, Key[v]]], i]],
      {i, Length[values]}], {v, variables}];
  product = Times @@ Lookup[values, "Expression"];
  finite = Select[entries, orders[#["Variable"]] =!= Infinity &];
  If[finite === {}, Return[<|"Expression" -> product, "Expansion" -> orders|>]];
  product = regulatorExpansion[product,
    Map[Append[#, "Substitution" -> (#["Variable"] -> #["Variable"])] &, finite],
    KeyTake[orders, Lookup[finite, "Variable"]], special];
  If[product === None, None, <|"Expression" -> product["Expression"], "Expansion" -> orders|>]
];

regulatorExpansionPlus[values_List, entries_List] := Module[
  {variables = Lookup[entries, "Variable", {}]},
  <|"Expression" -> Total[Lookup[values, "Expression"]],
    "Expansion" -> Association@Table[v -> Min[#["Expansion"][v] & /@ values], {v, variables}]|>
];
