(* Mellin-Barnes representation of a generalized Euler integral

     (1/2 Pi i) Int ds M^-s  Int_lo^hi da  Int_{R+^n} dxi delta(1 - xi_n) f(xi, a; s)

   where f is homogeneous of degree -n in the projective variables xi (the
   Cheng-Wu choice xi_n = 1), a is an optional fraction on (lo, hi) mapped to
   t in (0, Infinity) by a = lo + (hi - lo) t/(1+t), and s is an optional
   Mellin variable with positive scale M. f is a product of powers of
   rational functions; every polynomial factor is positive on the domain.

   One-axis linear kernels close by the Gauss-Barnes identity on their Euler
   convergence domain. General polynomials with r terms introduce r-1 Barnes
   variables; positive-axis monomials fix one variable each by Mellin
   inversion, with Jacobian 1/|det|. The result lists the remaining variables,
   scales and Gamma arguments. For an open Barnes contour its convergence
   domain requires positive real parts of the numerator arguments.
   None: not of this form. *)

ClearAll[eulerFactorStructure, eulerMellinBarnes, eulerMellinBarnesDimension,
  eulerMellinBarnesAddFactor, eulerMellinBarnesIntegrate, eulerMellinBarnesCancel, eulerMellinBarnesLemmas,
  eulerMellinBarnesChengWu, eulerMellinBarnesContourDomain, eulerMellinBarnesGauss,
  eulerMellinBarnesDirichlet];

(* A simplex monomial with one affine causal-power factor. Equal affine
   coefficients merge by Dirichlet convolution; zero coefficients integrate
   by Beta. At most two nonzero coefficient groups leave one Gauss-Barnes
   block (DLMF 15.6.1, 15.6.7). A negative factor has phase exp(-i eta pi h).
   A crossing uses a positive base: the default Gauss value is the lower
   argument boundary for eta=+1, and conjugated parameters give the upper
   boundary for eta=-1 without conjugating the virtual Gaussian.
   This is meromorphic in the powers, including positive integer h;
   do not split the crossing into two singular Beta terms at h=1. *)
eulerMellinBarnesDirichlet[weights_List,coefficients_List,power_,assumptions_,
    convergence_,prescription_Integer] := Module[
  {groups,nonzero,zero,groupWeights,groupCoefficients,base,other,t,total,
   positiveTotal,domain,value,argument,gauss,phase=1},
  total=Together[Total[weights]];
  domain=convergence&&And@@Thread[(Re/@weights)>0];
  If[coefficients==={},
    value=Times@@(Gamma/@weights)/Gamma[total],
    groups=GatherBy[Range[Length[weights]],Together[coefficients[[#]]]&];
    zero=Select[groups,Together[coefficients[[First[#]]]]===0&];
    nonzero=Complement[groups,zero];
    If[!MemberQ[{1,2},Length[nonzero]],Return[None]];
    groupWeights=Together[Total[weights[[#]]]]&/@nonzero;
    groupCoefficients=coefficients[[First[#]]]&/@nonzero;
    If[!TrueQ[Simplify[Element[groupCoefficients,Reals],assumptions]],Return[None]];
    (* Negating an everywhere negative factor leaves a positive kernel
       with its own causal phase, independent of the quadratic loop. *)
    If[AllTrue[groupCoefficients,TrueQ[Simplify[#<0,assumptions]]&],
      groupCoefficients=-groupCoefficients;phase=Exp[-I prescription Pi power]];
    base=SelectFirst[Range[Length[nonzero]],
      TrueQ[Simplify[groupCoefficients[[#]]>0,assumptions]]&,None];
    If[base===None,Return[None]];
    positiveTotal=Together[Total[groupWeights]];
    If[zero=!={},domain=domain&&Re[positiveTotal-power]>0];
    value=phase Times@@(Gamma/@weights) * groupCoefficients[[base]]^-power;
    If[Length[nonzero]===1,
      value*=If[zero==={},1/Gamma[total],
        Gamma[Together[positiveTotal-power]]/(Gamma[positiveTotal] Gamma[Together[total-power]])],
      other=First@Complement[Range[2],{base}];t=groupWeights[[other]];
      argument=Together[1-groupCoefficients[[other]]/groupCoefficients[[base]]];
      gauss=If[prescription===-1 && !TrueQ[Simplify[argument<1,assumptions]],
        Conjugate[Hypergeometric2F1Regularized[Conjugate[power],Conjugate[t],
          Conjugate[positiveTotal],argument]],
        Hypergeometric2F1Regularized[power,t,positiveTotal,argument]];
      value*=gauss;
      If[zero=!={},value*=Gamma[Together[positiveTotal-power]]/Gamma[Together[total-power]]]]];
  <|"Prefactor"->value,"Variables"->{},"Scales"->{},"Numerator"->{},
    "Denominator"->{},"Conditions"->domain,"ValueConditions"->True|>
];

(* {{constant, exponent}..}, x-exponents, {{polynomial, exponent}..}} of a
   product with positive variable-dependent factors. Constant phases keep
   their exponents, which may contain the external Mellin variable. *)
eulerFactorStructure[expression_, variables_List, assumptions_] := Module[
  {factors, constants = {}, exponents = ConstantArray[0, Length[variables]], polynomials = <||>,
   base, power, parts, sign,factor,p},
  factors = If[Head[expression] === Times, List @@ expression, {expression}];
  Do[
    {base, power} = If[Head[factor] === Power, List @@ factor, {factor, 1}];
    If[! FreeQ[power, Alternatives @@ variables], Return[None, Module]];
    If[FreeQ[base, Alternatives @@ variables], AppendTo[constants, {base, power}]; Continue[]];
    parts = Join[FactorList[Numerator[Together[base]]], {#[[1]], -#[[2]]} & /@ FactorList[Denominator[Together[base]]]];
    If[Module[{c = Together[base]},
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
      (* The remaining factor is independent of the positive variables.
         For P>0, (c P)^e=c^e P^e on the principal branch, even when c
         is signed or complex. Its phase stays in the prefactor. *)
      AppendTo[constants, {c, power}]] === None, Return[None, Module]],
      {factor, factors}];
  {constants, exponents, Select[Normal[polynomials], #[[2]] =!= 0 &]}
];

(* One positive-axis monomial and one or two positive linear factors have
   a closed Gauss-Barnes identity. With x=(p/q)t/(1-t),

     Int_0^Infinity x^(a-1) (p+qx)^(-b) (r+sx)^(-c) dx
       = p^(a-b) q^(-a) r^(-c) Gamma[a] Gamma[b+c-a]/Gamma[b+c]
         Hypergeometric2F1[a,c,b+c,1-sp/(qr)].

   This is the four-Gamma Barnes identity continued in its parameters
   (DLMF 15.6.1 and 15.6.7).
   Close it before introducing straight-contour restrictions: the Euler
   domain is Re[a]>0, Re[b+c-a]>0, also when b or c is negative.
   The positive coefficients put the Gauss argument below 1, including
   the whole negative real axis. Zero remaining Barnes variables mean
   that this block is already closed, as for the Barnes lemmas below. *)
eulerMellinBarnesGauss[structure_List, variable_, convergence_, valueConditions_] := Module[
  {constants=structure[[1]], factors=structure[[3]], a=Together[First[structure[[2]]]+1],
   b,c=0,p,q,r=1,s=0,total,domain,value},
  {p,q}=Coefficient[factors[[1,1]],variable,#]&/@{0,1};
  b=-factors[[1,2]];
  If[Length[factors]===2,
    {r,s}=Coefficient[factors[[2,1]],variable,#]&/@{0,1};c=-factors[[2,2]]];
  total=Together[b+c];
  domain=eulerMellinBarnesContourDomain[{a,Together[total-a]},{},convergence];
  If[domain===False,Return[None]];
  value=(Times@@(#[[1]]^#[[2]]&/@constants)) p^(a-b) q^(-a) r^(-c) *
    Gamma[a] Gamma[Together[total-a]];
  (* Keep 2F1/Gamma[total] together across nonpositive integer lower
     parameters; separately evaluating the factors can create 0 Infinity. *)
  value*=If[Length[factors]===2,
    Hypergeometric2F1Regularized[a,c,total,Together[1-s p/(q r)]],1/Gamma[total]];
  <|"Prefactor"->value,"Variables"->{},"Scales"->{},"Numerator"->{},
    "Denominator"->{},"Conditions"->domain,"ValueConditions"->valueConditions|>
];

(* The Cheng-Wu variable is free: every choice gives the same integral, and
   the one with the fewest Barnes variables is kept. *)
eulerMellinBarnes[data_Association] := Module[{candidates,r},
  If[data["Projective"]==={},Return[eulerMellinBarnesChengWu[data]]];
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
  domain=If[contour==={},Reduce[domain,{},Reals],
    Resolve[Exists[Evaluate[contour],domain],Reals]];
  domain/.Thread[parameters->parts]
];

eulerMellinBarnesChengWu[data_Association] := Module[
  {xi = data["Projective"], fraction = data["Fraction"], mellin = data["Mellin"], assumptions = data["Assumptions"],
   integrand, variables, t, structure, constant, exponents, polynomials, z = {}, numerator = {}, denominator = {},
   remaining, scales, prefactor, domain, best,
   terms, split, sVariable, positive, factors, kept,f,r,m,order,v},
  sVariable = If[mellin === None, None, mellin["Variable"]];
  integrand = data["Prefactor"] data["Integrand"];
  If[xi=!={},integrand=integrand/.Last[xi]->1];
  variables = If[xi==={},{},Most[xi]];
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
  (* The kernel shape chooses its identity before general polynomial
     splitting; no second solver is tried for an admitted Gauss block. *)
  If[sVariable===None && Length[variables]===1 && MemberQ[{1,2},Length[polynomials]] &&
      AllTrue[polynomials,Exponent[First[#],First[variables]]===1 &&
        TrueQ[Simplify[Coefficient[First[#],First[variables],0]>0,positive]] &&
        TrueQ[Simplify[Coefficient[First[#],First[variables],1]>0,positive]]&],
    Return[eulerMellinBarnesGauss[structure,First[variables],data["ConvergenceConditions"],
      Lookup[data,"ValueConditions",True]]]];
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
  (* A principal power may be combined only on its stated positive chart.
     Check this before any Barnes variable, and its scale, disappears. *)
  If[! AllTrue[best["Scale"], FreeQ[#[[2]], Alternatives @@ best["Variables"]] ||
      TrueQ[Simplify[#[[1]] > 0, positive]] &], Return[None]];
  best = eulerMellinBarnesLemmas[best,positive];
  remaining = best["Variables"];
  (* a constant raised to a Barnes variable must be positive *)
  If[! AllTrue[best["Scale"], FreeQ[#[[2]], Alternatives @@ remaining] ||
      TrueQ[Simplify[#[[1]] > 0, positive]] &], Return[None]];
  (* scales: the positive constants raised to the remaining variables *)
  scales = Table[Times @@ (#[[1]]^Coefficient[#[[2]], v] & /@ best["Scale"]), {v, remaining}];
  prefactor = Times @@ (#[[1]]^(#[[2]] /. Thread[remaining -> 0]) & /@ best["Scale"]);
  <|"Prefactor" -> prefactor, "Variables" -> remaining, "Scales" -> scales,
    "Numerator" -> Together[best["Numerator"]], "Denominator" -> Together[best["Denominator"]],
    (* A closed Gamma block is a meromorphic function of its exponents.
       Keep the initial contour domain as derivation data, not a restriction
       on that continued value. Physical support belongs to the sector. *)
    "Conditions" -> domain, "ValueConditions" -> Lookup[data,"ValueConditions",True]&&
      If[remaining==={},True,domain]|>
];

(* Add p^e: constants go to the scale, variable monomials to the exponents,
   irreducible polynomials (normalized to positive coefficients) to the factors. *)
eulerMellinBarnesAddFactor[state_Association, p_, e_, variables_List, assumptions_] := Module[
  {result = state, normalized = {}, monomial = 1, sign, q, c,f,n},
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
  {state = initial, x, rest, dependent, terms, base, w, split, alpha, k, p0, p1, eb, d0, pivot, coefficient, rule,i,j,m},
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
    den = Together /@ state["Denominator"], common,g},
  common = Intersection[num, den];
  Do[While[MemberQ[num, g] && MemberQ[den, g],
      num = Delete[num, First@FirstPosition[num, g]]; den = Delete[den, First@FirstPosition[den, g]]], {g, common}];
  Join[state, <|"Numerator" -> num, "Denominator" -> den|>]
];

eulerMellinBarnesLemmas[initial_Association,assumptions_:True] := Module[{state = eulerMellinBarnesCancel[initial], changed = True,
    unit, z, num, den, plus, minus, rest, a, b, c, d, e},
  While[changed, changed = False;
    unit = Select[state["Variables"], Function[v,
      AllTrue[Select[state["Scale"],!FreeQ[#[[2]],v]&],
        TrueQ[Simplify[#[[1]]>0,Assumptions->assumptions]]&] &&
      TrueQ[Simplify[Times @@ (#[[1]]^Coefficient[#[[2]], v] & /@ state["Scale"]),
        Assumptions->assumptions]===1]]];
    Do[
      num = Select[state["Numerator"], ! FreeQ[#, z] &];
      den = Select[state["Denominator"], ! FreeQ[#, z] &];
      If[!AllTrue[Join[num,den],FreeQ[#-Coefficient[#,z] z,z]&],Continue[]];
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
      state["Scale"] = Select[(# /. z -> 0) & /@ state["Scale"], #[[2]] =!= 0 &];
      state = eulerMellinBarnesCancel[state]; changed = True; Break[],
      {z, unit}]];
  state
];

eulerMellinBarnesDimension[data_Association] := Length[data["Variables"]];
