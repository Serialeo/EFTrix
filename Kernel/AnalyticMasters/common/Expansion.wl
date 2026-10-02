(* Shared final regulator expansion. No master-level truncation. *)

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
   not expandable here. All occurrences, including repeated factors, enter
   the same polynomial before expansion. The Laurent leading bounds of each
   factor determine the depth needed by its partners. No master is truncated
   before multiplication by its complete source coefficient.


   A value may be piecewise in the kinematics. A Piecewise or
   ConditionalExpression whose conditions do not involve the variable is
   expanded branch by branch; the conditions move into the coefficients, so the
   result is still a Laurent polynomial in the variable. Conditions that do
   involve it make the expression not expandable. *)

ClearAll[regulatorExpansionSubstitute,regulatorExpansionSpecialQ,
  regulatorExpansionPiecewise,regulatorExpansionNativeSeries,
  regulatorExpansionSeries,regulatorExpansionCoefficients,regulatorExpansion];

regulatorExpansionSubstitute[expression_, entries_List] :=
  expression /. (Lookup[entries, "Substitution", {}]);

regulatorExpansionSpecialQ[function_, variable_Symbol] :=
  MatchQ[function, (Hypergeometric0F1 | Hypergeometric0F1Regularized | Hypergeometric1F1 |
      Hypergeometric1F1Regularized | Hypergeometric2F1 | Hypergeometric2F1Regularized |
      HypergeometricPFQ | HypergeometricPFQRegularized)[__]] && ! FreeQ[function, variable];

(* Expand the WHOLE expression in each branch. Replacing an isolated
   Piecewise factor by its truncated series would miss its own poles when
   that factor occurs more than once in a product. *)
regulatorExpansionPiecewise[expression_,function_Piecewise,variable_Symbol,
    order_Integer,special_] := Module[{branches,values,low,coefficient},
  branches=Append[function[[1]],{If[Length[function]===2,function[[2]],0],True}];
  If[!FreeQ[branches[[All,2]],variable],Return[None]];
  values=regulatorExpansionSeries[expression/.function->#,variable,order,special]&/@branches[[All,1]];
  If[MemberQ[values,None],Return[None]];
  low=Min[values[[All,1]]];
  coefficient[data_,k_] := With[{i=k-data[[1]]+1},
    If[1<=i<=Length[data[[2]]],data[[2,i]],0]];
  {low,Table[Piecewise[Most@MapThread[{coefficient[#1,k],#2}&,
    {values,branches[[All,2]]}],coefficient[Last[values],k]],{k,low,order}]}
];

regulatorExpansionNativeSeries[expression_,variable_Symbol,order_Integer] := Module[{series},
  If[FreeQ[expression,variable],Return[If[order<0,{order+1,{}},{0,{expression}}]]];
  series=Quiet@Check[Series[expression,{variable,0,order}],$Failed];
  If[series===$Failed,Return[None]];
  If[Head[series]=!=SeriesData,
    Return[If[FreeQ[series,variable],If[order<0,{order+1,{}},{0,{series}}],None]]];
  If[series[[2]]=!=0 || series[[6]]=!=1 || !FreeQ[series[[3]],variable|_Derivative|_Series],Return[None]];
  {series[[4]],series[[3]]}
];

(* {leading power, coefficient list}, exact through the requested order.
   A factor vanishing through order zero has leading power at least one;
   this lower bound safely overestimates the required expansion depth. *)
regulatorExpansionSeries[expression_,variable_Symbol,order_Integer,special_] := Module[
  {piece,conditional,data,functions,symbols,placed,monomials,leading,depths,
   baseline,coefficient,required,expanded},
  piece=FirstCase[expression,_Piecewise,None,{0,Infinity}];
  If[piece=!=None,Return[regulatorExpansionPiecewise[expression,piece,variable,order,special]]];
  conditional=FirstCase[expression,_ConditionalExpression,None,{0,Infinity}];
  If[conditional=!=None,
    If[!FreeQ[conditional[[2]],variable],Return[None]];
    data=regulatorExpansionSeries[expression/.conditional->conditional[[1]],variable,order,special];
    Return[If[data===None,None,{data[[1]],
      If[identicallyZeroQ[#],0,ConditionalExpression[#,conditional[[2]]]]&/@data[[2]]}]]];
  functions=DeleteDuplicates@Cases[expression,f_/;regulatorExpansionSpecialQ[f,variable],{0,Infinity}];
  If[functions==={},Return[regulatorExpansionNativeSeries[expression,variable,order]]];
  If[special===None,Return[None]];
  symbols=Table[Unique["regulatorSpecial$",{Temporary}],Length[functions]];
  placed=expression/.Thread[functions->symbols];
  If[!PolynomialQ[placed,symbols],Return[None]];
  baseline=special[#,variable,0]&/@functions;
  If[MemberQ[baseline,None],Return[None]];
  data=regulatorExpansionNativeSeries[#,variable,0]&/@baseline;
  If[MemberQ[data,None],Return[None]];
  leading=If[#[[2]]==={},1,#[[1]]]&/@data;
  depths=ConstantArray[0,Length[functions]];
  monomials=CoefficientRules[placed,symbols];
  Do[
    coefficient=regulatorExpansionNativeSeries[Last[monomial],variable,0];
    If[coefficient===None,Return[None,Module]];
    coefficient=If[coefficient[[2]]==={},1,coefficient[[1]]];
    Do[If[First[monomial][[k]]===0,Continue[]];
      required=order-coefficient-First[monomial].leading+leading[[k]];
      depths[[k]]=Max[depths[[k]],required],{k,Length[functions]}],{monomial,monomials}];
  expanded=MapThread[If[#2===0,#3,special[#1,variable,#2]]&,{functions,depths,baseline}];
  If[MemberQ[expanded,None],Return[None]];
  regulatorExpansionNativeSeries[placed/.Thread[symbols->expanded],variable,order]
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

(* Expansion of hypergeometric functions in their parameters is done by
   HypExp; any HPL it leaves is written as a PolyLogTools G function, the
   convention of the expression grammar. A function whose argument depends on
   the expansion variable, or one HypExp does not expand, is not expandable
   here. The packages are those the request declares. *)
expansionPackagesLoaded[names_List] := Module[{packages=request["Packages"]},
  If[!SubsetQ[Keys[packages],names],Return[False]];
  Block[{$Context="Global`",$ContextPath={"Global`","System`"}},
    If[MemberQ[names,"HypExp"] && !MemberQ[$Packages,"HypExp`"],
      Global`$HPLPath=DirectoryName[packages["HPL"]];
      Global`$HypExpPath=DirectoryName[packages["HypExp"]];
      PrependTo[$Path,DirectoryName[packages["HPL"]]];
      Block[{Print},Quiet[Get[packages["HPL"]];Get[packages["HypExp"]]]]];
    If[MemberQ[names,"PolyLogTools"] && !MemberQ[$Packages,"PolyLogTools`"],
      Global`$PolyLogPath=DirectoryName[packages["PolyLogTools"]];
      Block[{Print},Quiet[Get[packages["PolyLogTools"]]]]]];
  AllTrue[names,MemberQ[$Packages,#<>"`"]&]
];

(* The same function recurs across branches and values of one request; it is
   expanded once per request. Nothing outlives the process. *)
hypergeometricExpansions=<||>;
hypergeometricExpansion[function_,variable_Symbol,order_Integer] := Lookup[hypergeometricExpansions,
  Key[{function,variable,order}],
  hypergeometricExpansions[{function,variable,order}]=hypergeometricExpansionOnce[function,variable,order]];
hypergeometricExpansionOnce[function_,variable_Symbol,order_Integer] := Module[{value,argument},
  If[!FreeQ[Last[function],variable] || !expansionPackagesLoaded[{"HPL","HypExp"}],Return[None]];
  (* HypExp expands in the parameters; the argument is an opaque symbol. *)
  argument=Unique["hypergeometricArgument$",{Temporary}];
  value=Quiet@Check[HypExp`HypExp[ReplacePart[function,-1->argument],variable,order],$Failed];
  value=value/.argument->Last[function];
  If[value===$Failed || !FreeQ[value,HypExp`$HypExpFailed|HypExp`HypExp] ||
      !FreeQ[value,f_/;regulatorExpansionSpecialQ[f,variable]],Return[None]];
  value=Normal[value];
  If[!FreeQ[value,HPL`HPL],
    If[!expansionPackagesLoaded[{"HPL","PolyLogTools"}],Return[None]];
    value=PolyLogTools`HPLToG[value]];
  value
];


(* A completed exact value is expanded at the boundary that produces it, to
   the declared orders of its calculation target. A value already carrying
   its expansion is kept; one the backend cannot expand stays exact and is
   reported by Bare assembly. *)
integralReductionExpandValue[result:IntegralReductionValue[expression_,additions_Association],
    context_Association,origin_Association] := Module[{entries,expanded},
  entries=Lookup[origin,"RegulatorExpansion",{}];
  If[entries==={} || KeyExistsQ[additions,"Expansion"] || AssociationQ[expression] ||
      !KeyExistsQ[context,"AnalyticBackend"],Return[result]];
  expanded=integralExpandValues[{{expression,Association[#["Variable"]->#["Order"]&/@entries]}},
    entries,context["AnalyticBackend"]];
  Which[FailureQ[expanded],expanded,First[expanded]===None,result,
    True,IntegralReductionValue[First[expanded]["Expression"],
      Append[additions,"Expansion"->First[expanded]["Expansion"]]]]
];
integralReductionExpandValue[result_,_Association,_Association] := result;

