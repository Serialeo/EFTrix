(* Phase-space integral over one light-cone plus coordinate x and one
   d-dimensional transverse vector p, the chart of an on-shell cut state after
   its constraints are solved.  All contributions on the same chart (the same
   coordinates, dimension and plus-coordinate range) are summed first; the sum
   is then integrated exactly.

   Transverse integral.  With the transverse metric eps (p.p = eps |p|^2,
   b.p = eps b_E.p_E for an external transverse vector b),
     Integral d^d p |p|^(2a) Exp[I s b_E.p_E]
       = Pi^(d/2) 2^(2a+d) Gamma[a+d/2]/Gamma[-a] (s^2 |b|^2)^(-a-d/2),
   continued meromorphically in a and d; powers of b.p follow by
   differentiation in s.  A term without a transverse phase is scaleless and
   vanishes.

   Plus integral.  On 0 < x < U,
     Integral dx x^al (U-x)^be = U^(al+be+1) Gamma[al+1] Gamma[be+1]/Gamma[al+be+2];
   on 0 < x a pure power is scaleless and vanishes.

   Linear exponent.  When the exponent is a linear form in the cut momentum,
   Exp[I k.z] with x = n.k, p.p = -x nbar.k and Im z in the forward cone, the
   integral is covariant: dx d^d p = 2 x d^D k delta+(k^2) and
     Integral d^D k delta+(k^2) Exp[I k.z]
       = 2^(d-1) Pi^(d/2) Gamma[d/2] (-z^2)^(-d/2),  D = d + 2,
   with -z^2 = 4 c1 c2 - z_perp^2, c1 = -I nbar.z/2, c2 = -I n.z/2.  A power
   (n.k)^m acts as (-D[#, c1])^m for m >= 0 and as m-fold Integral_c1^Infinity
   for m < 0 (Schwinger parameters shift z); likewise nbar.k with c2 and b.k
   with -I D[#, t].

   Charts.  Solving the constraints leaves one cut particle free; which one
   depends on the source.  Every source is written in the chart of the
   canonical particle (first by field), using the exact solved coordinates of
   that particle, so that contributions at the same physical kinematics are
   added pointwise.  Numeric bases with symbolic exponents are written as
   products of prime powers so that common factors are recognized exactly. *)

ClearAll[lightConePhaseSpacePrepare, lightConePhaseSpaceDomain, lightConePhaseSpaceEvaluate,
  lightConePhaseSpaceOrdinary, lightConePhaseSpacePair, lightConePhaseSpaceSquare,
  lightConePhaseSpaceProjection, lightConePhaseSpaceNorm, lightConePhaseSpaceUpper,
  lightConePhaseSpaceTransverse, lightConePhaseSpacePlus, lightConePhaseSpaceIR,
  lightConePhaseSpaceNormal, lightConePhaseSpaceCanonical, lightConePhaseSpaceCovariant,
  lightConePhaseSpaceValue, lightConePhaseSpaceTag];

lightConePhaseSpaceNormal[e_] := e //. {
  Power[b_?NumericQ, x_] /; ! NumericQ[x] && Expand[x] =!= x :> Power[b, Expand[x]],
  Power[b_Times, x_] /; ! NumericQ[x] && AllTrue[List @@ b, NumericQ[#] && TrueQ[# > 0] &] :>
    Times @@ (Power[#, x] & /@ List @@ b),
  Power[b : (_Integer | _Rational), x_] /; ! NumericQ[x] && b > 0 && FactorInteger[b] =!= {{b, 1}} :>
    Times @@ (Power[#[[1]], #[[2]] x] & /@ FactorInteger[b]),
  Power[b_?NumericQ, x_Plus] /; ! NumericQ[x] :> Times @@ (Power[b, #] & /@ List @@ x)};

(* The kernel in the chart of the canonical particle: when that particle was
   eliminated with x_c = al + be x and p_c = si p (be, si = +-1) on the same
   range, substitute x -> (x - al)/be and b.p -> si b.p (unit Jacobian). *)
lightConePhaseSpaceCanonical[kernel_, input_Association, x_, p_, space_, upper_] := Module[
  {records, fields, canonical, plusSolution, transverseSolution, al, be, si, pb},
  records = input["Integration"]["OnShellParameterization"];
  fields = input["CutEdgeFields"];
  canonical = First[SortBy[records, {ToString[Lookup[fields, Key[#["EdgeID"]], ""]], Boole[TrueQ[#["PlusEliminatedQ"]]]} &]];
  If[! TrueQ[canonical["PlusEliminatedQ"]], Return[kernel]];
  plusSolution = Expand[lightConePhaseSpaceOrdinary[canonical["PlusSolution"], p, space]];
  be = Coefficient[plusSolution, x]; al = Expand[plusSolution - be x];
  transverseSolution = Catch[lorentzVectorTerms[canonical["TransverseSolution"], p[[2]]], algebraFailureTag];
  If[FailureQ[transverseSolution] || Length[transverseSolution] =!= 1 || transverseSolution[[1, 2]] =!= p,
    Return[kernel]];
  si = coefficientDomainToOrdinary[transverseSolution[[1, 1]]];
  If[! MemberQ[{1, -1}, be] || ! MemberQ[{1, -1}, si] || ! FreeQ[al, x] ||
      ! (be === 1 && al === 0 || be === -1 && TrueQ[Simplify[al == upper]]), Return[kernel]];
  kernel /. {x -> (x - al)/be,
    lightConePhaseSpaceProjection[v_, p] :> si lightConePhaseSpaceProjection[v, p]}
];

DefineIntegralReduction["LightConePhaseSpace", <|
  "Structure" -> <|"CoordinateKinds" -> {"Plus", "Transverse"}|>,
  "Priority" -> 60,
  "Prepare" -> lightConePhaseSpacePrepare,
  "Summation" -> lightConePhaseSpaceDomain,
  "Evaluate" -> lightConePhaseSpaceEvaluate
|>];

(* Ordinary scalar form of an IR scalar on the chart.  p.p and b.p become the
   atoms lightConePhaseSpaceSquare[p] and lightConePhaseSpaceProjection[b, p];
   |b|^2 is lightConePhaseSpaceNorm[b].  A node outside this scalar algebra
   throws. *)
lightConePhaseSpaceOrdinary[e_, p_, transverse_] := Module[{conv, pair},
  pair[s_, a_, b_] := Module[{ta, tb},
    ta = Catch[lorentzVectorTerms[a, s], algebraFailureTag];
    tb = Catch[lorentzVectorTerms[b, s], algebraFailureTag];
    If[FailureQ[ta] || FailureQ[tb], Throw[None, lightConePhaseSpaceTag]];
    Total[Flatten[Table[conv[l[[1]]] conv[r[[1]]] lightConePhaseSpacePair[s, l[[2]], r[[2]], p, transverse],
      {l, ta}, {r, tb}]]]];
  conv[x_] := Which[
    NumericQ[x] || MatchQ[x, _Symbol | _IRPhaseSpacePlus], x,
    MatchQ[x, IRScalar[_]], x[[1]],
    MatchQ[x, IRSum[_List] | _Plus], Total[conv /@ List @@ If[Head[x] === IRSum, x[[1]], x]],
    MatchQ[x, IRProduct[_List] | _Times], Times @@ (conv /@ List @@ If[Head[x] === IRProduct, x[[1]], x]),
    MatchQ[x, IRPower[_, _] | _Power], conv[x[[1]]]^conv[x[[2]]],
    MatchQ[x, IRExp[_]], Exp[conv[x[[1]]]],
    MatchQ[x, IRScalarProduct[_IRAlgebraSpace, _, _]], pair[x[[1]], x[[2]], x[[3]]],
    MatchQ[x, IRTensor["EikonalLinearDenominator", {}, {_, _, _IRPolePrescription}, _Association]],
      pair[Lookup[x[[4]], "TensorSpace"], x[[3, 1]], x[[3, 2]]],
    MatchQ[x, IRTensor["EikonalScalarDenominator", {}, {_, _IRPolePrescription}, _Association]],
      conv[x[[3, 1]]],
    MatchQ[x, IRPropagatorDenominator[_, _, _Integer, _IRPolePrescription]],
      (pair[FirstCase[x[[1]], IRMomentum[_, s_IRAlgebraSpace] :> s, None, {0, Infinity}], x[[1]], x[[1]]] -
        conv[x[[2]]]^2)^(-x[[3]]),
    MatchQ[x, IRScalarPropagatorDenominator[_, _Integer, _IRPolePrescription]], conv[x[[1]]]^(-x[[2]]),
    True, Throw[None, lightConePhaseSpaceTag]];
  conv[e]
];

(* Products of the chart primitives: the transverse coordinate p and external
   transverse vectors are orthogonal to the light-cone directions. *)
lightConePhaseSpacePair[s_, a_, b_, p_, transverse_] := Which[
  a === p && b === p, lightConePhaseSpaceSquare[p],
  a === p && MatchQ[b, IRExternalVector[_, transverse, _]], lightConePhaseSpaceProjection[b, p],
  b === p && MatchQ[a, IRExternalVector[_, transverse, _]], lightConePhaseSpaceProjection[a, p],
  (a === p || MatchQ[a, IRExternalVector[_, transverse, _]]) &&
    MatchQ[b, IRMomentum[_IRLightConeDirection, _]], 0,
  (b === p || MatchQ[b, IRExternalVector[_, transverse, _]]) &&
    MatchQ[a, IRMomentum[_IRLightConeDirection, _]], 0,
  MatchQ[a, IRExternalVector[_, transverse, _]] && a === b, lightConePhaseSpaceNorm[a] /
    coefficientDomainToOrdinary[algebraSpaceData[transverse]["EuclideanNormFactor"]],
  MatchQ[{a, b}, {IRMomentum[_IRLightConeDirection, _], IRMomentum[_IRLightConeDirection, _]}],
    With[{r = Catch[lorentzBasisProduct[s, a, b], algebraFailureTag]},
      If[FailureQ[r], Throw[None, lightConePhaseSpaceTag], coefficientDomainToOrdinary[r]]],
  True, Throw[None, lightConePhaseSpaceTag]
];

(* The upper end U of 0 < x < U from a support theta(U - x), or Infinity. *)
lightConePhaseSpaceUpper[thetas_List, x_, assumptions_] := Module[{uppers},
  uppers = Map[Function[arg,
    Which[
      FreeQ[arg, x], If[TrueQ[Simplify[arg > 0, assumptions]], Nothing, Throw[None, lightConePhaseSpaceTag]],
      Coefficient[arg, x] === -1 && FreeQ[arg + x, x], Expand[arg + x],
      True, Throw[None, lightConePhaseSpaceTag]]], thetas];
  Switch[DeleteDuplicates[uppers], {}, Infinity, {_}, First[uppers], _, Throw[None, lightConePhaseSpaceTag]]
];

lightConePhaseSpacePrepare[input_Association, context_Association] := Catch[Module[
  {variables, plus, transverse, x, p, d, space, assumptions, thetas, upper, kernel},
  variables = input["Integration"]["Variables"];
  plus = Select[variables, #["Role"] === "Plus" &];
  transverse = Select[variables, #["Role"] === "Transverse" &];
  If[Length[plus] =!= 1 || Length[transverse] =!= 1 || plus[[1, "Domain"]] =!= "Positive" ||
      input["Integration"]["DeclaredSubintegrals"] =!= {} || input["ResidualConstraints"] =!= {},
    Return[None, Module]];
  x = plus[[1, "Variable"]]; p = transverse[[1, "Variable"]];
  d = coefficientDomainToOrdinary[transverse[[1, "Dimension"]]];
  space = FirstCase[input["Expression"], IRExternalVector[_, s_IRAlgebraSpace, _] :> s, None, Infinity];
  assumptions = And @@ Flatten[{input["Assumptions"]}];
  thetas = DeleteDuplicates@Cases[{input["Integration"]["SupportFactors"], input["Expression"]},
    IRTheta[arg_] :> Expand[lightConePhaseSpaceOrdinary[arg, p, space]], Infinity];
  upper = lightConePhaseSpaceUpper[thetas, x, assumptions];
  kernel = lightConePhaseSpaceOrdinary[input["Expression"] /. _IRTheta -> IRScalar[1], p, space];
  kernel = lightConePhaseSpaceNormal[lightConePhaseSpaceCanonical[kernel, input, x, p, space, upper]];
  <|"Domain" -> {plus, transverse, upper},
    "SquaredDistance" -> Lookup[context, "SquaredDistance", None],
    "X" -> x, "P" -> p, "Dimension" -> d, "Upper" -> upper, "Space" -> space,
    "Assumptions" -> assumptions, "Kernel" -> kernel|>
], lightConePhaseSpaceTag];

lightConePhaseSpaceDomain[prepared_Association] := prepared["Domain"];

(* d-dimensional transverse Fourier integral of one monomial term. *)
lightConePhaseSpaceTransverse[coefficient_, a_, m_, t_, d_, eps_, bNorm_] := Module[{s, g},
  If[TrueQ[t === 0], Return[0]];
  g = Pi^(d/2) 2^(2 a + d) Gamma[a + d/2]/Gamma[-a] (s^2 bNorm)^(-a - d/2);
  coefficient eps^(a + m) ((-I)^m D[g, {s, m}] /. s -> eps t)
];

(* Exact plus integral of C x^al (U-x)^be on (0,U), or of C x^al on (0,Infinity). *)
lightConePhaseSpacePlus[f_Plus, x_, upper_, assumptions_] :=
  Total[lightConePhaseSpacePlus[#, x, upper, assumptions] & /@ List @@ f];
lightConePhaseSpacePlus[f_, x_, upper_, assumptions_] /; Head[Expand[f]] === Plus :=
  lightConePhaseSpacePlus[Expand[f], x, upper, assumptions];
lightConePhaseSpacePlus[f_, x_, upper_, assumptions_] := Module[{r, al, be, c},
  If[TrueQ[f === 0], Return[0]];
  If[upper === Infinity,
    r = Together[x D[f, x]/f];
    If[FreeQ[r, x], Return[0], Throw[Failure["LightConePlusIntegrandForm", <||>], lightConePhaseSpaceTag]]];
  r = Together[x (upper - x) D[f, x]/f];
  If[! PolynomialQ[r, x] || Exponent[r, x] > 1,
    Throw[Failure["LightConePlusIntegrandForm", <||>], lightConePhaseSpaceTag]];
  al = Together[(r /. x -> 0)/upper];
  be = Together[-Coefficient[r, x] - al];
  c = Simplify[PowerExpand[f x^-al (upper - x)^-be, Assumptions -> 0 < x < upper && assumptions]];
  If[! FreeQ[c, x], Throw[Failure["LightConePlusIntegrandForm", <||>], lightConePhaseSpaceTag]];
  c upper^(al + be + 1) Gamma[al + 1] Gamma[be + 1]/Gamma[al + be + 2]
];

(* On-shell Fourier integral of R(x, p.p, b.p) Exp[I k.z]; R is a sum of
   monomials in n.k = x, nbar.k = -p.p/x and b.k. *)
lightConePhaseSpaceCovariant[r_, x_, pp_, pb_, c1_, c2_, t_, d_, eps_, bNorm_, assumptions_] := Module[
  {num, den, ex, eq, rules, u1, u2, s, u, base, op},
  num = Numerator[Together[r]]; den = Denominator[Together[r]];
  ex = Exponent[den, x]; eq = Exponent[den, pp];
  If[! FreeQ[Together[den/(x^ex pp^eq)], x | pp | pb],
    Throw[Failure["LightConeExponentForm", <||>], lightConePhaseSpaceTag]];
  base = 2^(d - 1) Pi^(d/2) Gamma[d/2] (4 u1 u2 - eps s^2 bNorm)^(-d/2);
  op[g_, c_, m_] := If[m >= 0, (-1)^m D[g, {c, m}],
    Nest[Integrate[# /. c -> u, {u, c, Infinity}, GenerateConditions -> False,
      Assumptions -> u1 > 0 && u2 > 0 && bNorm > 0 && d > 2] &, g, -m]];
  rules = CoefficientRules[num, {x, pp, pb}];
  Total[Function[rule, Module[{e1 = rule[[1, 1]] - ex, e2 = rule[[1, 2]] - eq, e3 = rule[[1, 3]]},
      rule[[2]]/(den/(x^ex pp^eq)) (-1)^e2 (-I)^e3 D[op[op[base, u1, e1 + e2], u2, e2], {s, e3}]]] /@ rules] /.
    {u1 -> c1, u2 -> c2, s -> t}
];

(* IR form of an ordinary result sum c_k |b|^(2 e_k), or, with a declared
   squared distance, the result in that parameter. *)
lightConePhaseSpaceValue[value_, b_, bNorm_, eps_, None] :=
  {lightConePhaseSpaceIR[value, b, bNorm, eps]};
lightConePhaseSpaceValue[value_, b_, bNorm_, eps_, distance_IntegralSquaredDistance] :=
  {IRScalar[Simplify[value /. bNorm -> distance[[1, "SquaredDistance"]]]],
    <|"Parameters" -> {distance[[1, "DistanceParameter"]]}|>};

(* IR form of an ordinary result sum c_k |b|^(2 e_k). *)
lightConePhaseSpaceIR[value_, b_, bNorm_, eps_] := Module[{terms, groups},
  terms = If[Head[value] === Plus, List @@ value, {value}];
  groups = GatherBy[{# /. bNorm -> 1, Exponent[#, bNorm]} & /@ terms, Last];
  canonicalizeIR@IRSum[Map[Function[group, With[{e = group[[1, 2]], c = Simplify[Total[group[[All, 1]]]]},
    If[e === 0 || b === None, IRScalar[c],
      IRProduct[{IRScalar[c], IRPower[IRProduct[{IRScalar[eps], IRScalarProduct[b[[2]], b, b]}], IRScalar[e]]}]]]],
    groups]]
];

lightConePhaseSpaceEvaluate[preparedList_List] := Catch[Module[
  {first, x, p, d, upper, space, assumptions, kernel, eps, b, bNorm, pp, pb, terms, groups, value},
  first = First[preparedList];
  {x, p, d, upper, space, assumptions} = Lookup[first, {"X", "P", "Dimension", "Upper", "Space", "Assumptions"}];
  kernel = Expand[Total[Lookup[preparedList, "Kernel"]] /. Exp[a_] :> Exp[Expand[a]]];
  eps = If[space === None, 1, coefficientDomainToOrdinary[algebraSpaceData[space]["EuclideanNormFactor"]]];
  b = DeleteDuplicates@Cases[kernel, lightConePhaseSpaceProjection[v_, _] :> v, Infinity];
  If[Length[b] > 1, Throw[Failure["LightConeSingleTransverseExternalRequired", <||>], lightConePhaseSpaceTag]];
  b = If[b === {}, None, First[b]];
  bNorm = If[b === None, 1, lightConePhaseSpaceNorm[b]];
  pp = lightConePhaseSpaceSquare[p];
  pb = If[b === None, Unique["pb"], lightConePhaseSpaceProjection[b, p]];
  terms = If[Head[kernel] === Plus, List @@ kernel, {kernel}];
  (* Group by the exponent (coefficients of x, p.p/x and b.p) and combine each
     group over a common denominator, so that cancellations between
     contributions are exact before the structure is read. *)
  groups = GatherBy[Map[Function[term, Module[{phase, cx, cq, t, rest},
      phase = Expand[Total[Cases[term, Power[E, a_] :> a, {0, 1}]]/I];
      cx = Coefficient[phase, x]; cq = Coefficient[phase, pp]*x; t = Coefficient[phase, pb];
      rest = Expand[phase - cx x - cq pp/x - t pb];
      If[! FreeQ[{cx, cq}, x | pp | pb] || ! FreeQ[t, pp | pb] || ! FreeQ[rest, x | pp | pb],
        Throw[Failure["LightConeExponentForm", <||>], lightConePhaseSpaceTag]];
      {{cx, cq, t}, (term /. Power[E, _] -> 1) Exp[I rest]}]], terms], First];
  value = Total@Map[Function[group, Module[{cx, cq, t, rest, num, den, j, rules},
      {cx, cq, t} = group[[1, 1]];
      rest = Together[Total[group[[All, 2]]]];
      num = Numerator[rest]; den = Denominator[rest];
      If[cx === 0 && cq === 0,
        j = Exponent[den, pp];
        If[! FreeQ[Together[den/pp^j], pp | pb],
          Throw[Failure["LightConeMonomialTransverseDenominatorRequired", <||>], lightConePhaseSpaceTag]];
        rules = CoefficientRules[num, {pp, pb}];
        Total[Function[rule, lightConePhaseSpacePlus[
            lightConePhaseSpaceTransverse[rule[[2]]/(den/pp^j), rule[[1, 1]] - j, rule[[1, 2]], t, d, eps, bNorm],
            x, upper, assumptions]] /@ rules],
        If[upper =!= Infinity || ! FreeQ[t, x], Throw[Failure["LightConeExponentForm", <||>], lightConePhaseSpaceTag]];
        lightConePhaseSpaceCovariant[2 x rest, x, pp, pb, -I cx, I cq, t, d, eps, bNorm, assumptions]]]],
    groups];
  IntegralReductionValue @@ lightConePhaseSpaceValue[Expand[value], b, bNorm, eps, first["SquaredDistance"]]
], lightConePhaseSpaceTag];
