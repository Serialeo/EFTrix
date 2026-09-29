(* Mellin-Barnes representation of a generalized Euler integral

     (1/2 Pi i) Int ds M^-s  Int_lo^hi da  Int_{R+^n} dxi delta(1 - xi_n) f(xi, a; s)

   where f is homogeneous of degree -n in the projective variables xi (the
   Cheng-Wu choice xi_n = 1), a is an optional fraction on (lo, hi) mapped to
   t in (0, Infinity) by a = lo + (hi - lo) t/(1+t), and s is an optional
   Mellin variable with positive scale M. f is a product of powers of
   rational functions; every polynomial factor is positive on the domain.

   Each polynomial with r terms is split into monomials with r-1 Barnes
   variables; the positive-axis integrals of the resulting monomials fix one
   Barnes variable each (Mellin inversion), with Jacobian 1/|det|. The result
   is the list of remaining variables, their scales and the Gamma arguments,
   in the format of the MB evaluators. A straight contour exists where all
   numerator arguments have positive real part; that region of the symbolic
   exponents is returned as the convergence domain. None: not of this form. *)

ClearAll[eulerFactorStructure, eulerMellinBarnes, eulerMellinBarnesDimension,
  eulerMellinBarnesAddFactor, eulerMellinBarnesIntegrate, eulerMellinBarnesCancel, eulerMellinBarnesLemmas,
  eulerMellinBarnesChengWu, eulerMellinBarnesContourDomain];

(* {{constant, exponent}..}, x-exponents, {{polynomial, exponent}..}} of a
   positive product. Constants keep their exponents, which may contain the
   Mellin variable. *)
eulerFactorStructure[expression_, variables_List, assumptions_] := Module[
  {factors, constants = {}, exponents = ConstantArray[0, Length[variables]], polynomials = <||>,
   base, power, parts, sign},
  factors = If[Head[expression] === Times, List @@ expression, {expression}];
  Do[
    {base, power} = If[Head[factor] === Power, List @@ factor, {factor, 1}];
    If[FreeQ[base, Alternatives @@ variables], AppendTo[constants, {base, power}]; Continue[]];
    If[! FreeQ[power, Alternatives @@ variables], Return[None, Module]];
    parts = Join[FactorList[Numerator[Together[base]]], {#[[1]], -#[[2]]} & /@ FactorList[Denominator[Together[base]]]];
    Module[{c = Together[base]},
      Do[Which[
          FreeQ[p[[1]], Alternatives @@ variables], Null,
          MatchQ[p[[1]], Alternatives @@ variables], exponents[[First@FirstPosition[variables, p[[1]]]]] += p[[2]] power;
            c = c/p[[1]]^p[[2]],
          True,
            If[! PolynomialQ[p[[1]], variables], Return[None, Module]];
            (* normalize each polynomial to positive coefficients *)
            sign = Which[
              AllTrue[Last /@ CoefficientRules[p[[1]], variables], TrueQ[Simplify[# > 0, assumptions]] &], 1,
              AllTrue[Last /@ CoefficientRules[p[[1]], variables], TrueQ[Simplify[# < 0, assumptions]] &], -1,
              True, Return[None, Module]];
            polynomials[Expand[sign p[[1]]]] = Lookup[polynomials, Key[Expand[sign p[[1]]]], 0] + p[[2]] power;
            c = c/(sign p[[1]])^p[[2]]], {p, parts}];
      c = Together[c];
      If[! FreeQ[c, Alternatives @@ variables], Return[None, Module]];
      If[! TrueQ[Simplify[c > 0, assumptions]], Return[None, Module]];
      AppendTo[constants, {c, power}]],
    {factor, factors}];
  {constants, exponents, Select[Normal[polynomials], #[[2]] =!= 0 &]}
];

(* The Cheng-Wu variable is free: every choice gives the same integral, and
   the one with the fewest Barnes variables is kept. *)
eulerMellinBarnes[data_Association] := Module[{candidates},
  candidates = Select[Table[eulerMellinBarnesChengWu[Join[data,
      <|"Projective" -> RotateLeft[data["Projective"], r]|>]], {r, 0, Length[data["Projective"]] - 1}], AssociationQ];
  If[candidates === {}, None, First@SortBy[candidates, Length[#["Variables"]] &]]
];

(* Only contour coordinates are real integration variables. Replace real
   and imaginary parts of external parameters during real elimination so
   Resolve does not silently restrict those parameters to the real axis. *)
eulerMellinBarnesContourDomain[arguments_List,variables_List,conditions_] := Module[
  {contour,domain,parts,parameters,rules},
  contour=Table[Unique["EFTrix`Private`contour$",{Temporary}],Length[variables]];
  domain=Refine[(conditions && And@@Thread[(Re /@ arguments)>0])/.
    Thread[variables->contour],Element[contour,Reals]];
  parts=DeleteDuplicates@Cases[domain,_Re|_Im,Infinity];
  parameters=Table[Unique["EFTrix`Private`realParameter$",{Temporary}],Length[parts]];
  rules=Thread[parts->parameters];
  domain=domain/.rules;
  domain=If[contour==={},Reduce[domain,Reals],
    Resolve[Exists[Evaluate[contour],domain],Reals]];
  domain/.Thread[parameters->parts]
];

eulerMellinBarnesChengWu[data_Association] := Module[
  {xi = data["Projective"], fraction = data["Fraction"], mellin = data["Mellin"], assumptions = data["Assumptions"],
   integrand, variables, t, structure, constant, exponents, polynomials, z = {}, numerator = {}, denominator = {},
   remaining, scales, prefactor, domain, best,
   terms, split, sVariable, positive, factors, kept},
  sVariable = If[mellin === None, None, mellin["Variable"]];
  integrand = data["Prefactor"] data["Integrand"] /. Last[xi] -> 1;
  variables = Most[xi];
  If[fraction =!= None,
    t = Unique["EFTrix`Private`eulerFraction$", {Temporary}];
    integrand = (integrand /. First[fraction] -> fraction[[2]] + (fraction[[3]] - fraction[[2]]) t/(1 + t)) *
      (fraction[[3]] - fraction[[2]])/(1 + t)^2;
    AppendTo[variables, t];
    assumptions = assumptions /. First[fraction] -> fraction[[2]] + (fraction[[3]] - fraction[[2]]) t/(1 + t)];
  positive = assumptions && And @@ Thread[variables > 0];
  (* Gamma functions of the Mellin variable stay as Gamma arguments. *)
  factors = If[Head[integrand] === Times, List @@ integrand, {integrand}]; kept = {};
  Do[Which[
      sVariable === None, AppendTo[kept, f],
      MatchQ[f, Gamma[a_] /; ! FreeQ[a, sVariable]], AppendTo[numerator, First[f]],
      MatchQ[f, Power[Gamma[a_], k_Integer] /; ! FreeQ[a, sVariable]],
        If[f[[2]] > 0, numerator = Join[numerator, ConstantArray[f[[1, 1]], f[[2]]]],
          denominator = Join[denominator, ConstantArray[f[[1, 1]], -f[[2]]]]],
      ! FreeQ[f, Gamma[a_] /; ! FreeQ[a, sVariable]], Return[None, Module],
      True, AppendTo[kept, f]], {f, factors}];
  integrand = Times @@ kept;
  structure = eulerFactorStructure[integrand, variables, positive];
  If[structure === None, Return[None]];
  {constant, exponents, polynomials} = structure;
  (* integrate the affine variables one at a time in the order giving the
     fewest Barnes variables *)
  best = None;
  Do[Module[{state = eulerMellinBarnesIntegrate[order, <|"Factors" -> polynomials,
        "Exponents" -> AssociationThread[variables, exponents],
        "Scale" -> If[sVariable === None, constant, Append[constant, {mellin["Scale"], -sVariable}]],
        "Numerator" -> numerator, "Denominator" -> denominator,
        "ConvergenceConditions" -> data["ConvergenceConditions"],
        "Variables" -> If[sVariable === None, {}, {sVariable}]|>, positive]},
      If[AssociationQ[state] && (best === None || Length[state["Variables"]] < Length[best["Variables"]]),
        best = state]],
    {order, Permutations[variables]}];
  If[best === None, Return[None]];
  best = eulerMellinBarnesCancel[best];
  domain = eulerMellinBarnesContourDomain[best["Numerator"],best["Variables"],
    best["ConvergenceConditions"]];
  If[domain === False, Return[None]];
  best = eulerMellinBarnesLemmas[best];
  remaining = best["Variables"];
  (* a constant raised to a Barnes variable must be positive *)
  If[! AllTrue[best["Scale"], FreeQ[#[[2]], Alternatives @@ remaining] ||
      TrueQ[Simplify[#[[1]] > 0, positive]] &], Return[None]];
  (* scales: the positive constants raised to the remaining variables *)
  scales = Table[Times @@ (#[[1]]^Coefficient[#[[2]], v] & /@ best["Scale"]), {v, remaining}];
  prefactor = Times @@ (#[[1]]^(#[[2]] /. Thread[remaining -> 0]) & /@ best["Scale"]);
  <|"Prefactor" -> prefactor, "Variables" -> remaining, "Scales" -> scales,
    "Numerator" -> Together[best["Numerator"]], "Denominator" -> Together[best["Denominator"]],
    "Conditions" -> domain|>
];

(* Add p^e: constants go to the scale, variable monomials to the exponents,
   irreducible polynomials (normalized to positive coefficients) to the factors. *)
eulerMellinBarnesAddFactor[state_Association, p_, e_, variables_List, assumptions_] := Module[
  {result = state, normalized = {}, monomial = 1, sign, q, c},
  Do[Which[
      FreeQ[f[[1]], Alternatives @@ variables], Null,
      MemberQ[variables, f[[1]]],
        result[["Exponents", Key[f[[1]]]]] = result[["Exponents", Key[f[[1]]]]] + f[[2]] e;
        monomial = monomial f[[1]]^f[[2]],
      True,
        sign = Which[
          AllTrue[Last /@ CoefficientRules[f[[1]], variables], TrueQ[Simplify[# > 0, assumptions]] &], 1,
          AllTrue[Last /@ CoefficientRules[f[[1]], variables], TrueQ[Simplify[# < 0, assumptions]] &], -1,
          True, Return[None, Module]];
        q = Expand[sign f[[1]]];
        AppendTo[normalized, {q, f[[2]]}]],
    {f, FactorList[p]}];
  (* the remaining constant of a positive factor is positive *)
  c = Together[p/(monomial Times @@ (#[[1]]^#[[2]] & /@ normalized))];
  If[! FreeQ[c, Alternatives @@ variables] || ! TrueQ[Simplify[c > 0, assumptions]], Return[None]];
  If[c =!= 1, result["Scale"] = Append[result["Scale"], {c, e}]];
  Do[result["Factors"] = If[MemberQ[First /@ result["Factors"], n[[1]]],
      Map[If[First[#] === n[[1]], {n[[1]], Last[#] + n[[2]] e}, #] &, result["Factors"]],
      Append[result["Factors"], {n[[1]], n[[2]] e}]], {n, normalized}];
  result
];

(* Integrate the variables in the given order. For x: the factors depending
   on x are written as polynomials in x; one binomial is integrated by the
   Beta formula and every other factor is split only into its x-degree terms.
   Without a binomial the x-monomial fixes one Barnes variable (Mellin
   inversion). Coefficients become factors of the remaining variables. *)
eulerMellinBarnesIntegrate[order_List, initial_Association, assumptions_] := Module[
  {state = initial, x, rest, dependent, terms, base, w, split, alpha, k, p0, p1, eb, d0, pivot, coefficient, rule},
  Do[
    x = order[[i]]; rest = Drop[order, i];
    dependent = Select[state["Factors"], ! FreeQ[First[#], x] &];
    state["Factors"] = Select[state["Factors"], FreeQ[First[#], x] &];
    If[AnyTrue[dependent, IntegerQ[Last[#]] && Last[#] >= 0 &], Return[None, Module]];
    terms = Map[Function[f, Select[Transpose[{Range[0, Exponent[First[f], x]], CoefficientList[First[f], x]}],
      #[[2]] =!= 0 &]], dependent];
    base = FirstPosition[terms, t_ /; Length[t] === 2, None, {1}, Heads -> False];
    base = If[base === None, None, First[base]];
    w = state["Exponents"][x];
    Do[If[j === base, Continue[]];
      With[{t = terms[[j]], e = dependent[[j, 2]]},
        If[Length[t] === 1,
          w += t[[1, 1]] e;
          state = eulerMellinBarnesAddFactor[state, t[[1, 2]], e, rest, assumptions],
          split = Table[Unique["EFTrix`Private`barnes$", {Temporary}], Length[t] - 1];
          state["Variables"] = Join[state["Variables"], split];
          state["Numerator"] = Join[state["Numerator"], -split, {-e + Total[split]}];
          state["Denominator"] = Append[state["Denominator"], -e];
          w += t[[1, 1]] (e - Total[split]) + Total[MapThread[#1 #2 &, {split, First /@ Rest[t]}]];
          state = eulerMellinBarnesAddFactor[state, t[[1, 2]], e - Total[split], rest, assumptions];
          Do[If[AssociationQ[state], state = eulerMellinBarnesAddFactor[state, t[[m + 1, 2]], split[[m]], rest, assumptions]],
            {m, Length[split]}]]];
      If[state === None, Return[None, Module]],
      {j, Length[dependent]}];
    If[base =!= None,
      {d0, p0} = terms[[base, 1]]; p1 = terms[[base, 2, 2]]; k = terms[[base, 2, 1]] - d0; eb = dependent[[base, 2]];
      alpha = w + d0 eb + 1;
      state["Numerator"] = Join[state["Numerator"], {alpha/k, -eb - alpha/k}];
      state["Denominator"] = Append[state["Denominator"], -eb];
      state["Scale"] = Append[state["Scale"], {1/k, 1}];
      state = eulerMellinBarnesAddFactor[state, p0, alpha/k + eb, rest, assumptions];
      If[state === None, Return[None, Module]];
      state = eulerMellinBarnesAddFactor[state, p1, -alpha/k, rest, assumptions],
      (* monomial in x: w + 1 = 0 fixes one Barnes variable *)
      pivot = SelectFirst[SortBy[state["Variables"], Abs[Coefficient[w, #]] =!= 1 &], Coefficient[w, #] =!= 0 &, None];
      If[pivot === None, Return[None, Module]];
      coefficient = Coefficient[w, pivot];
      rule = First@Solve[w + 1 == 0, pivot];
      state["Variables"] = DeleteCases[state["Variables"], pivot];
      state = Map[# /. rule &, KeyDrop[state, "Variables"]] ~Join~ KeyTake[state, "Variables"];
      state["Scale"] = Append[state["Scale"], {1/Abs[coefficient], 1}]];
    If[state === None, Return[None, Module]];
    state["Exponents"] = KeyDrop[state["Exponents"], x],
    {i, Length[order]}];
  If[state["Factors"] =!= {}, Return[None]];
  state
];

(* Exact reductions of the Barnes integrand: equal numerator and denominator
   Gamma functions cancel; a variable with unit scale whose Gamma functions
   have the form of the first or second Barnes lemma is integrated. *)
eulerMellinBarnesCancel[state_Association] := Module[{num = Together /@ state["Numerator"],
    den = Together /@ state["Denominator"], common},
  common = Intersection[num, den];
  Do[While[MemberQ[num, g] && MemberQ[den, g],
      num = Delete[num, First@FirstPosition[num, g]]; den = Delete[den, First@FirstPosition[den, g]]], {g, common}];
  Join[state, <|"Numerator" -> num, "Denominator" -> den|>]
];

eulerMellinBarnesLemmas[initial_Association] := Module[{state = eulerMellinBarnesCancel[initial], changed = True,
    unit, z, num, den, plus, minus, rest, a, b, c, d, e},
  While[changed, changed = False;
    unit = Select[state["Variables"], Function[v,
      Together[PowerExpand[Times @@ (#[[1]]^Coefficient[#[[2]], v] & /@ state["Scale"])]] === 1]];
    Do[
      num = Select[state["Numerator"], ! FreeQ[#, z] &];
      den = Select[state["Denominator"], ! FreeQ[#, z] &];
      plus = Select[num, Coefficient[#, z] === 1 &]; minus = Select[num, Coefficient[#, z] === -1 &];
      If[Length[plus] + Length[minus] =!= Length[num], Continue[]];
      rest = Function[{list, items}, Fold[Delete[#1, First@FirstPosition[#1, #2]] &, list, items]];
      Which[
        (* first lemma *)
        Length[plus] === 2 && Length[minus] === 2 && den === {},
          {a, b} = plus /. z -> 0; {c, d} = minus /. z -> 0;
          state["Numerator"] = Join[rest[state["Numerator"], num], {a + c, a + d, b + c, b + d}];
          state["Denominator"] = Append[state["Denominator"], a + b + c + d],
        (* second lemma, both orientations *)
        Length[den] === 1 && Length[num] === 5 &&
            ((Length[plus] === 3 && Coefficient[First[den], z] === 1) ||
             (Length[minus] === 3 && Coefficient[First[den], z] === -1)) &&
            Together[First[den] - Total[plus] - Total[minus]] === 0,
          If[Length[minus] === 3, {plus, minus} = {minus, plus} /. z -> -z];
          {a, b, c} = plus /. z -> 0; {d, e} = minus /. z -> 0;
          state["Numerator"] = Join[rest[state["Numerator"], num], {a + d, a + e, b + d, b + e, c + d, c + e}];
          state["Denominator"] = Join[rest[state["Denominator"], den], {a + b + d + e, a + c + d + e, b + c + d + e}],
        True, Continue[]];
      state["Variables"] = DeleteCases[state["Variables"], z];
      state["Scale"] = Select[state["Scale"], FreeQ[#[[2]], z] &];
      state = eulerMellinBarnesCancel[state]; changed = True; Break[],
      {z, unit}]];
  state
];

eulerMellinBarnesDimension[data_Association] := Length[data["Variables"]];
