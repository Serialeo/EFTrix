(* Faces of the line-parametric form of a light-cone integrand.

   Parametric form. The loop momenta l_s of one product of records are
   integrated in the Lee-Pomeransky form. Every loop-dependent denominator
   D_e, quadratic or linear in the loop momenta, gets a parameter x_e > 0.
   With sum_e x_e D_e = l.A.l + 2 B.l + C, U = det A and
   F = sum_st adj(A)_st B_s.B_t - U C, the shift l = l' - A^-1 B leaves a
   Gaussian in l' whose second moments are proportional to (A^-1)_st g^munu.
   The numerator is a polynomial in the loop components; with
   delta = -adj(A) B / U, its terms with p contractions and k factors of
   delta carry U^-(p + k) times a polynomial c_pk in x and in the other
   components, homogeneous of degree -p in x together. For a rational
   factor R of the parameters, homogeneous of some degree, the Schwinger and
   Lee-Pomeransky forms of the integral differ only by a constant factor, so
   the loop integral is a sum over p and k of
     Integral[prod_e x_e^(a_e - 1) c_pk U^-(p + k) (U + F)^(-D/2), x_e > 0]
   times constants. Each piece is decided on its own. Parameter e is the one-component momentum lcA[m + e]
   after the m momenta of the records; the loop momenta keep their numbers
   and no longer occur. Leading terms, supports and homogeneity are those of
   the light-cone records, with measure dimensions {1, 1, d_T} for the other
   momenta, {0, 0, 0} for the loop momenta and {1, 0, 0} for a parameter.

   Faces. A face is the leading part of every record under a diagonal
   scaling of the remaining components and the parameters. Its integral is
   zero when the face is homogeneous with a degree that does not vanish
   identically, either under the scaling itself (with invariant exact
   kernels) or under some scaling of its normal space. The test is
   sufficient: a face it does not prove zero is Retained. Every polynomial of
   a face of a face is a partial sum of the same polynomial of the first
   face, so a scaling that proves a face zero proves all of its faces zero. *)

ClearAll[pfLoopAtomOptions, pfMatchings, pfWick, pfMonomialWick, pfParametricPieces, pfPolynomialOrder, pfFaceDecision];

(* The ways one loop atom contributes after the shift l_s = l'_s + delta_s:
   {factor, slots}. An "L" slot is a direction contracted with l'_s; a "Q"
   slot is the transverse product of l'_s and l'_t. *)
pfLoopAtomOptions[atom_, delta_Association, loops_List, normalization_] := Module[
  {dirN, dirNBar, perpOnly, dot, loopQ, s, t},
  dirN = <|"N" -> 0, "NBar" -> normalization, "Perp" -> <||>|>;
  dirNBar = <|"N" -> normalization, "NBar" -> 0, "Perp" -> <||>|>;
  perpOnly[b_] := <|"N" -> 0, "NBar" -> 0, "Perp" -> b["Perp"]|>;
  dot[a_, b_] := lcBDot[a, b, normalization];
  loopQ = MemberQ[loops, #] &;
  Which[
    MatchQ[atom, lcA[_]], s = First[atom]; {{dot[dirN, delta[s]], {}}, {1, {{"L", dirN, s}}}},
    MatchQ[atom, lcC[_]], s = First[atom]; {{dot[dirNBar, delta[s]], {}}, {1, {{"L", dirNBar, s}}}},
    MatchQ[atom, lcG[i_, i_]],
      s = First[atom];
      With[{d = perpOnly[delta[s]]}, {{dot[d, d], {}}, {2, {{"L", d, s}}}, {1, {{"Q", s, s}}}}],
    MatchQ[atom, lcG[_, _]] && loopQ[atom[[1]]] && loopQ[atom[[2]]],
      {s, t} = List @@ atom;
      {{dot[perpOnly[delta[s]], perpOnly[delta[t]]], {}}, {1, {{"L", perpOnly[delta[t]], s}}},
        {1, {{"L", perpOnly[delta[s]], t}}}, {1, {{"Q", s, t}}}},
    MatchQ[atom, lcG[_, _]],
      {s, t} = If[loopQ[atom[[1]]], List @@ atom, Reverse[List @@ atom]];
      With[{dir = <|"N" -> 0, "NBar" -> 0, "Perp" -> <|{"k", t} -> 1|>|>},
        {{dot[dir, delta[s]], {}}, {1, {{"L", dir, s}}}}],
    MatchQ[atom, lcE[_, _]],
      s = atom[[2]];
      With[{dir = <|"N" -> 0, "NBar" -> 0, "Perp" -> <|{"v", atom[[1]]} -> 1|>|>},
        {{dot[dir, delta[s]], {}}, {1, {{"L", dir, s}}}}],
    True, $Failed]
];

(* Perfect matchings of a list of slot ids. *)
pfMatchings[{}] := {{}};
pfMatchings[ids_List] := Join @@ Table[Prepend[#, {First[ids], ids[[k]]}] & /@ pfMatchings[Delete[Rest[ids], k - 1]],
  {k, 2, Length[ids]}];

(* Gaussian moment of a product of slots. Each contracted pair of loops s, t
   contributes kappa[s, t]; a chain of contractions between two L slots is
   their full product, or their transverse product when it runs through
   transverse halves; a closed chain of transverse halves is the trace d_T. *)
pfWick[slots_List, kappa_, normalization_, transverseDimension_] := Module[
  {halves = {}, direction = <||>, loopOf = <||>, other, partner, value, visited, total = 0, perpOnly},
  If[slots === {}, Return[1]];
  perpOnly[b_] := <|"N" -> 0, "NBar" -> 0, "Perp" -> b["Perp"]|>;
  Do[Switch[slots[[i, 1]],
      "L", direction[{"L", i}] = slots[[i, 2]]; loopOf[{"L", i}] = slots[[i, 3]]; AppendTo[halves, {"L", i}],
      "Q", loopOf[{"H", i, 1}] = slots[[i, 2]]; loopOf[{"H", i, 2}] = slots[[i, 3]];
        halves = Join[halves, {{"H", i, 1}, {"H", i, 2}}]], {i, Length[slots]}];
  If[OddQ[Length[halves]], Return[0]];
  other[{"H", i_, k_}] := {"H", i, 3 - k};
  Do[partner = Association[Join[Rule @@@ matching, Rule @@@ (Reverse /@ matching)]];
    visited = <||>;
    value = Times @@ (kappa[loopOf[#[[1]]], loopOf[#[[2]]]] & /@ matching);
    Do[If[! KeyExistsQ[visited, start], Module[{cur, through = False},
        visited[start] = True; cur = partner[start];
        While[cur[[1]] === "H", through = True; visited[cur] = True; cur = other[cur]; visited[cur] = True; cur = partner[cur]];
        visited[cur] = True;
        value *= If[through, lcBDot[perpOnly[direction[start]], perpOnly[direction[cur]], normalization],
          lcBDot[direction[start], direction[cur], normalization]]]],
      {start, Keys[direction]}];
    Do[If[! KeyExistsQ[visited, h], Module[{cur = h},
        While[! KeyExistsQ[visited, cur], visited[cur] = True; cur = other[cur]; visited[cur] = True; cur = partner[cur]]];
        value *= transverseDimension], {h, Select[halves, First[#] === "H" &]}];
    total += value, {matching, pfMatchings[halves]}];
  total
];

pfMonomialWick[atoms_List, delta_Association, loops_List, kappa_, normalization_, transverseDimension_] := Module[
  {options = pfLoopAtomOptions[#, delta, loops, normalization] & /@ atoms},
  If[MemberQ[options, $Failed], Return[$Failed]];
  Total[(Times @@ #[[All, 1]]) pfWick[Join @@ #[[All, 2]], kappa, normalization, transverseDimension] & /@ Tuples[options]]
];

(* The parametric pieces of the records of one product over m momenta: the
   loop denominators D_e, and one list of records per number of
   contractions and of delta factors. Records that do not depend on the loop
   momenta are kept as they are. *)
pfParametricPieces[records_List, loops_List, m_Integer, normalization_, transverseDimension_] := Catch[Module[
  {dependent, outer, loopFactorQ, numerator = 1, denominators = {}, props, powers, forms, n, xs, quadratic, linear,
   constant, u, adj, g, delta, atoms, kappaSymbol, inverseU, wicked, polynomial, scale, pieces = {}, position},
  If[loops === {}, Return[<|"Denominators" -> {}, "Pieces" -> {records}|>, Module]];
  dependent = Select[records, lcDependsQ[#, loops] &];
  outer = Select[records, ! lcDependsQ[#, loops] &];
  loopFactorQ = ! FreeQ[#, x_ /; lcLoopSymbolQ[x, loops]] &;
  Do[Switch[record["Kind"],
      "Denominator",
        If[! IntegerQ[record["Power"]] || record["Power"] <= 0,
          Throw[Failure["UnsupportedLoopDenominatorPower", <|"Factor" -> record["Source"]|>], pfParametricPieces]];
        AppendTo[denominators, {record["Rational"][[1]], record["Power"]}];
        numerator *= record["Rational"][[2]]^record["Power"],
      "Value",
        numerator *= record["Rational"][[1]];
        Do[If[loopFactorQ[factor[[1]]], AppendTo[denominators, factor], numerator /= factor[[1]]^factor[[2]]],
          {factor, FactorList[record["Rational"][[2]]]}],
      _, Throw[Failure["UnsupportedLoopFactor", <|"Kind" -> record["Kind"], "Factor" -> record["Source"]|>],
        pfParametricPieces]],
    {record, dependent}];
  (* One parameter per distinct denominator up to a constant factor. *)
  denominators = Map[Function[d, With[{c = Last[First[CoefficientRules[d[[1]], Variables[d[[1]]]]]]},
    numerator /= c^d[[2]]; {Expand[d[[1]]/c], d[[2]]}]], denominators];
  denominators = {#[[1, 1]], Total[#[[All, 2]]]} & /@ GatherBy[denominators, First];
  props = denominators[[All, 1]]; powers = denominators[[All, 2]];
  forms = lcQuadraticForm[#, loops, normalization] & /@ props;
  If[MemberQ[forms, $Failed], Throw[Failure["NonQuadraticLoopDenominator", <|"Denominators" -> props|>], pfParametricPieces]];
  n = Length[props];
  xs = lcA /@ (m + Range[n]);
  outer = Map[If[#["Kind"] === "VectorDelta", Append[#, "Coefficients" -> Join[#["Coefficients"], ConstantArray[0, n]]], #] &, outer];
  quadratic = Sum[xs[[e]] forms[[e, 1]], {e, n}];
  linear = Table[lcBSum[Table[lcBScale[forms[[e, 2, s]], xs[[e]]], {e, n}]], {s, Length[loops]}];
  constant = Sum[xs[[e]] forms[[e, 3]], {e, n}];
  u = Expand[Det[quadratic]];
  If[u === 0, Throw[Failure["SingularLoopQuadraticForm", <|"Denominators" -> props|>], pfParametricPieces]];
  adj = Expand[Together[u Inverse[quadratic]]];
  g = Expand[u + Sum[adj[[s, t]] lcBDot[linear[[s]], linear[[t]], normalization], {s, Length[loops]}, {t, Length[loops]}] -
    u constant];
  (* delta_s = -(A^-1 B)_s and a contraction of loops s, t is adj_st, up to
     one factor 1/U each, counted by inverseU and kappaSymbol. *)
  delta = AssociationThread[loops, Table[lcBSum[Table[lcBScale[linear[[t]], -adj[[s, t]] inverseU], {t, Length[loops]}]],
    {s, Length[loops]}]];
  position = AssociationThread[loops, Range[Length[loops]]];
  numerator = Together[numerator];
  scale = Denominator[numerator];
  If[loopFactorQ[scale], Throw[Failure["LoopDependentNumeratorDenominator", <|"Denominator" -> scale|>], pfParametricPieces]];
  polynomial = Expand[Numerator[numerator]];
  atoms = Union@Cases[{polynomial}, x_ /; lcLoopSymbolQ[x, loops], {0, Infinity}];
  wicked = Total[Function[rule, rule[[2]] pfMonomialWick[Flatten[MapThread[ConstantArray, {atoms, rule[[1]]}]], delta, loops,
      Function[{s, t}, kappaSymbol adj[[position[s], position[t]]]], normalization, transverseDimension]] /@
    If[atoms === {}, {{{}, polynomial}}, CoefficientRules[polynomial, atoms]]];
  If[! FreeQ[wicked, $Failed], Throw[Failure["UnsupportedLoopNumeratorAtom", <|"Atoms" -> atoms|>], pfParametricPieces]];
  wicked = Expand[wicked Times @@ (xs^(powers - 1))];
  Do[AppendTo[pieces, Join[outer,
      Table[<|"Kind" -> "Theta", "Rational" -> {x, 1}, "Source" -> None|>, {x, xs}],
      {<|"Kind" -> "Value", "Rational" -> {Last[rule], Expand[scale]}, "Source" -> None|>,
        <|"Kind" -> "Power", "Rational" -> {g, 1}, "Exponent" -> -(transverseDimension + 2)/2, "Source" -> None|>},
      If[Total[First[rule]] === 0, {},
        {<|"Kind" -> "Power", "Rational" -> {u, 1}, "Exponent" -> -Total[First[rule]], "Source" -> None|>}]]],
    {rule, If[wicked === 0, {}, CoefficientRules[wicked, {kappaSymbol, inverseU}]]}];
  <|"Denominators" -> props, "Pieces" -> pieces|>
], pfParametricPieces];

(* The lowest order of a polynomial under diagonal weights, None for zero
   and $Failed when it is not a polynomial in the components. *)
pfPolynomialOrder[p_, weights_List] := With[{data = lcPolyMonomialData[p]}, Which[
  data === None || data === $Failed, data,
  ObjectPart[data, 1] === "Constant", 0,
  True, Min[ObjectPart[data, 3] . Replace[ObjectPart[data, 2], {
    lcA[l_] :> ObjectPart[weights, l, 1], lcC[l_] :> ObjectPart[weights, l, 2],
    (lcG | lcGT)[l_, l2_] :> ObjectPart[weights, l, 3] + ObjectPart[weights, l2, 3],
    (lcE | lcET)[_, l_] :> ObjectPart[weights, l, 3]}, {1}]]]];

(* The decision on one face: the leading records under the diagonal weights
   of all momenta and parameters, then their homogeneity. Without weights
   the face is the parametric form itself. The degree along the weights
   themselves needs only the lowest orders of the values, so their leading
   polynomials are formed only when that degree does not decide. *)
pfFaceDecision[records_List, weights_List, dimensions_List, transverseDimension_, lead_] := Module[
  {m = Length[weights], order, quick, full, maps, rules, power, scaling},
  If[AllTrue[Flatten[weights], # === 0 &],
    scaling = lcHomogeneousScaling[records, m, transverseDimension, dimensions];
    Return[If[scaling === None, <|"Outcome" -> "Retained"|>, <|"Outcome" -> "Scaleless", "Scaling" -> "Normal"|>]]];
  maps = lcScalingMaps[IdentityMatrix[m], weights];
  rules = lcScalingRules[m, maps];
  order = Function[{record, r, mp, d}, If[record["Kind"] =!= "Value", lead[record, r, mp, d],
    With[{o = pfPolynomialOrder[#, weights] & /@ record["Rational"]},
      Which[
        MemberQ[o, $Failed], lead[record, r, mp, d],
        ObjectPart[o, 1] === None, "Vanishing",
        True, {ObjectPart[o, 1] - ObjectPart[o, 2], record}]]]];
  quick = lcRegionLeading[records, IdentityMatrix[m], weights, transverseDimension, order];
  If[FailureQ[quick] || quick["Outcome"] === "EmptySupport", Return[quick]];
  power = Together[quick["Power"]];
  If[power =!= 0 && AllTrue[quick["Records"], lcExactKernelInvariantQ[#, rules, maps] &],
    Return[<|"Outcome" -> "Scaleless", "Scaling" -> "Face"|>]];
  full = lcRegionLeading[records, IdentityMatrix[m], weights, transverseDimension, lead];
  If[FailureQ[full] || full["Outcome"] === "EmptySupport", Return[full]];
  scaling = lcHomogeneousScaling[full["Records"], m, transverseDimension, dimensions];
  If[scaling === None, <|"Outcome" -> "Retained"|>, <|"Outcome" -> "Scaleless", "Scaling" -> "Normal"|>]
];
