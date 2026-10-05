(* Light-cone component form of a momentum-space integrand, its leading term
   in a region of linearly rescaled integration momenta, and its exact
   homogeneity. This module knows only a declared null basis
   {n, nbar, n.nbar = N, transverse space}; it has no model, mode or region
   label.

   Components. For integration momenta k_j the ordinary symbols are
     lcA[j]=n.k_j, lcC[j]=nbar.k_j, lcG[i,j]=k_i.k_j-(lcA[i]lcC[j]+lcC[i]lcA[j])/N,
     lcE[v,j]=v.k_j for a fixed transverse vector v,
   and lcGT, lcET for the same products in the transverse space. Products of
   fixed vectors are fixed symbols. Each top-level factor of an integrand
   becomes one record: a rational value, a denominator with its pole
   prescription, a symbolic power, an exponential, a scalar or transverse
   delta, a positive-energy theta on its own mass shell (theta(n.K) there),
   a measure, a constant, or an unknown factor that is kept unchanged.

   Scaling. A region scaling is k -> M^-1 Lambda M k, with Lambda diagonal
   per component (+, -, transverse) in the basis q = M k. The leading term of
   a record is computed by exact Laurent-polynomial arithmetic in lambda, so
   cancelling leading terms are resolved. Measures are replaced by the
   Jacobian of the whole map, sum_l (w+ + w- + d_T wT)_l.

   A leading term whose positive-energy conditions theta(n.K) cannot hold
   together, or whose delta argument tends to a nonzero constant, has an
   empty support.

   Homogeneity. Delta constraints linear in one component are first
   integrated out on their support. An integrand whose remaining records are
   each exactly homogeneous under some weights u (for every component of its
   own basis) has total degree linear in u. If a weight vector satisfying all
   homogeneity conditions has a degree that does not vanish identically, the
   integral over the full momentum space equals lambda^degree times itself
   and is zero (scaleless). The test is sufficient, never necessary: a record
   that is not homogeneous only removes candidate weights. *)

ClearAll[lcSystem, lcLinear, lcElementaryDot, lcDot, lcConstantQ, lcConstant, lcValue,
  lcRational, lcTerms, lcRecord, lcRecords, lcSymbolQ, lcMomentaIn, lcSubstitute,
  lcTransverseRules, lcEliminate, lcChangeBasis,
  lcScalingMaps, lcScalingRules, lcLowest, lcLeadingPolynomial, lcLeadingRational,
  lcLeadingRecord, lcThetaSupportQ, lcGordan, lcRegionLeading, lcMonomialWeight, lcPolynomialWeight,
  lcHomogeneousScaling, lcSupportReduction, lcLoopSymbolQ, lcDependsQ, lcQuadraticForm,
  lcPerpDot, lcBDot, lcBSum, lcBScale, lcLeePomeransky, lcFeynman, lcScalelessSubintegral, lcOrdinaryIR, lcRationalIR, lcSymbolIR, lcRecordIR, lcTermIR,
  lcLambda, lcA, lcC, lcG, lcE, lcGT, lcET, lcX, lcXT, lcK];

lcSystem[basis_Association, momenta_List, transverseDimension_] := <|
  "N" -> lcConstant[basis["Normalization"]],
  "NVector" -> basis["ProjectionDirection"], "NBarVector" -> basis["ConjugateDirection"],
  "Space" -> basis["MomentumSpace"], "Transverse" -> basis["TransverseSpace"],
  "Momenta" -> momenta, "Index" -> AssociationThread[momenta -> Range[Length[momenta]]],
  "TransverseDimension" -> transverseDimension|>;

(* A momentum-space vector as coefficients of integration momenta j, of n,
   of nbar and of fixed transverse vectors {"Vector", v}. *)
lcLinear[sys_Association, x_] := Module[{parts, scalar, vectors},
  Which[
    KeyExistsQ[sys["Index"], x], <|sys["Index"][x] -> 1|>,
    x === sys["NVector"], <|"N" -> 1|>,
    x === sys["NBarVector"], <|"NBar" -> 1|>,
    MatchQ[x, IRExternalVector[_, _, ___]] && x[[2]] === sys["Transverse"], <|{"Vector", x} -> 1|>,
    x === IRScalar[0], <||>,
    MatchQ[x, IRSum[_List]],
      parts = lcLinear[sys, #] & /@ x[[1]];
      If[MemberQ[parts, $Failed], $Failed, DeleteCases[Merge[parts, Total], 0]],
    MatchQ[x, IRProduct[_List]],
      vectors = Select[x[[1]], ! MatchQ[#, IRScalar[_]] &];
      If[Length[vectors] =!= 1, Return[$Failed, Module]];
      scalar = Times @@ Cases[x[[1]], IRScalar[c_] :> c];
      If[! FreeQ[scalar, Alternatives @@ sys["Momenta"]], Return[$Failed, Module]];
      parts = lcLinear[sys, First[vectors]];
      If[parts === $Failed, $Failed, DeleteCases[scalar # & /@ parts, 0]],
    MatchQ[x, IRPositionDifference[_, _]],
      parts = lcLinear[sys, #] & /@ List @@ x;
      If[MemberQ[parts, $Failed], $Failed,
        DeleteCases[Merge[{parts[[1]], -# & /@ parts[[2]]}, Total], 0]],
    True, $Failed]
];

lcElementaryDot[sys_, "Lorentz", u_Integer, v_Integer] :=
  (lcA[u] lcC[v] + lcC[u] lcA[v])/sys["N"] + lcG @@ Sort[{u, v}];
lcElementaryDot[sys_, "Transverse", u_Integer, v_Integer] := lcGT @@ Sort[{u, v}];
lcElementaryDot[sys_, kind_, u_, v_Integer] := lcElementaryDot[sys, kind, v, u];
lcElementaryDot[sys_, "Lorentz", j_Integer, "N"] := lcA[j];
lcElementaryDot[sys_, "Lorentz", j_Integer, "NBar"] := lcC[j];
lcElementaryDot[sys_, "Lorentz", j_Integer, {"Vector", v_}] := lcE[v, j];
lcElementaryDot[sys_, "Transverse", j_Integer, "N" | "NBar"] := 0;
lcElementaryDot[sys_, "Transverse", j_Integer, {"Vector", v_}] := lcET[v, j];
lcElementaryDot[sys_, "Lorentz", "N", "NBar"] := sys["N"];
lcElementaryDot[sys_, "Lorentz", "NBar", "N"] := sys["N"];
lcElementaryDot[sys_, _, "N" | "NBar", "N" | "NBar"] := 0;
lcElementaryDot[sys_, _, "N" | "NBar", {"Vector", _}] := 0;
lcElementaryDot[sys_, _, {"Vector", _}, "N" | "NBar"] := 0;
lcElementaryDot[sys_, "Lorentz", {"Vector", v_}, {"Vector", w_}] := lcX @@ Sort[{v, w}];
lcElementaryDot[sys_, "Transverse", {"Vector", v_}, {"Vector", w_}] := lcXT @@ Sort[{v, w}];

lcDot[sys_Association, space_, x_, y_] := Module[{kind, lx, ly},
  kind = Which[space === sys["Space"], "Lorentz", space === sys["Transverse"], "Transverse", True, None];
  If[kind === None, Return[$Failed]];
  lx = lcLinear[sys, x]; ly = lcLinear[sys, y];
  If[lx === $Failed || ly === $Failed, Return[$Failed]];
  Total[Flatten[Table[lx[u] ly[v] lcElementaryDot[sys, kind, u, v], {u, Keys[lx]}, {v, Keys[ly]}]]]
];

lcConstantQ[sys_Association, e_] := FreeQ[e, Alternatives @@ sys["Momenta"]];

lcConstant[IRScalar[v_]] := v;
lcConstant[IRSum[l_List]] := Total[lcConstant /@ l];
lcConstant[IRProduct[l_List]] := Times @@ (lcConstant /@ l);
lcConstant[IRPower[b_, e_]] := lcConstant[b]^lcConstant[e];
lcConstant[e_] := If[FreeQ[e, s_Symbol /; Context[s] === "EFTrix`" && StringStartsQ[SymbolName[s], "IR"]], e, lcK[e]];

lcValue[sys_Association, e_] := Module[{parts, base},
  Which[
    lcConstantQ[sys, e], lcConstant[e],
    MatchQ[e, IRScalarProduct[_, _, _]], lcDot[sys, e[[1]], e[[2]], e[[3]]],
    MatchQ[e, IRSum[_List] | IRProduct[_List]],
      parts = lcValue[sys, #] & /@ e[[1]];
      If[MemberQ[parts, $Failed], $Failed, If[Head[e] === IRSum, Total[parts], Times @@ parts]],
    MatchQ[e, IRPower[_, IRScalar[_Integer] | _Integer]],
      base = lcValue[sys, e[[1]]];
      If[base === $Failed, $Failed, base^Replace[e[[2]], IRScalar[n_] :> n]],
    True, $Failed]
];

lcRational[value_] := With[{t = Together[value]}, {Expand[Numerator[t]], Expand[Denominator[t]]}];

(* The integrand as a sum of products. A sum is distributed only when it is
   not one ordinary rational value, so polynomial numerators stay whole. *)
lcTerms[sys_Association, e_] := Which[
  MatchQ[e, IRSum[_List]] && lcValue[sys, e] === $Failed, Join @@ (lcTerms[sys, #] & /@ e[[1]]),
  MatchQ[e, IRProduct[_List]], Join @@@ Tuples[lcTerms[sys, #] & /@ e[[1]]],
  True, {{e}}
];

lcSymbolQ[x_] := MatchQ[x, _lcA | _lcC | _lcG | _lcE | _lcGT | _lcET];
lcMomentaIn[sys_Association, e_] := Sort@DeleteDuplicates@Cases[e,
  k_ /; KeyExistsQ[sys["Index"], k] :> sys["Index"][k], {0, Infinity}, Heads -> True];

lcRecord[sys_Association, f_] := Module[{value, base, exponent, combination},
  Which[
    lcConstantQ[sys, f], <|"Kind" -> "Constant", "Source" -> f|>,
    MatchQ[f, IRTensor["DifferentialMomentumMeasure", _, {_}, _]], <|"Kind" -> "Measure", "Source" -> f|>,
    MatchQ[f, IRPropagatorDenominator[_, _, _Integer, _IRPolePrescription]],
      value = lcValue[sys, IRSum[{IRScalarProduct[sys["Space"], f[[1]], f[[1]]],
        IRProduct[{IRScalar[-1], IRPower[f[[2]], IRScalar[2]]}]}]];
      If[value === $Failed, lcRecord[sys, None, f],
        <|"Kind" -> "Denominator", "Rational" -> lcRational[value], "Power" -> f[[3]],
          "Prescription" -> f[[4]], "Source" -> f|>],
    MatchQ[f, IRPower[IRPropagatorDenominator[_, _, _Integer, _IRPolePrescription] |
        IRScalarPropagatorDenominator[_, _Integer, _IRPolePrescription], IRScalar[_Integer] | _Integer]],
      With[{record = lcRecord[sys, f[[1]]], n = Replace[f[[2]], IRScalar[e_] :> e]},
        If[record["Kind"] === "Denominator", Append[record, {"Power" -> n record["Power"], "Source" -> f}],
          lcRecord[sys, None, f]]],
    MatchQ[f, IRScalarPropagatorDenominator[_, _Integer, _IRPolePrescription]],
      value = lcValue[sys, f[[1]]];
      If[value === $Failed, lcRecord[sys, None, f],
        <|"Kind" -> "Denominator", "Rational" -> lcRational[value], "Power" -> f[[2]],
          "Prescription" -> f[[3]], "Source" -> f|>],
    MatchQ[f, IRPower[IRTensor["EikonalLinearDenominator", _, {_, _, _IRPolePrescription}, _],
        IRScalar[_Integer] | _Integer]],
      value = lcDot[sys, sys["Space"], f[[1, 3, 1]], f[[1, 3, 2]]];
      If[value === $Failed, lcRecord[sys, None, f],
        <|"Kind" -> "Denominator", "Rational" -> lcRational[value],
          "Power" -> -Replace[f[[2]], IRScalar[n_] :> n], "Prescription" -> f[[1, 3, 3]], "Source" -> f|>],
    MatchQ[f, IRExp[_]],
      value = lcValue[sys, f[[1]]];
      If[value === $Failed, lcRecord[sys, None, f],
        <|"Kind" -> "Exp", "Rational" -> lcRational[value], "Source" -> f|>],
    MatchQ[f, IROnShellDelta[_, _]],
      value = lcValue[sys, IRSum[{IRScalarProduct[sys["Space"], f[[1]], f[[1]]],
        IRProduct[{IRScalar[-1], IRPower[f[[2]], IRScalar[2]]}]}]];
      If[value === $Failed, lcRecord[sys, None, f],
        <|"Kind" -> "Delta", "Rational" -> lcRational[value], "Shell" -> f[[1]], "Source" -> f|>],
    MatchQ[f, IRPositiveEnergyTheta[_]], <|"Kind" -> "Theta", "Momentum" -> f[[1]], "Source" -> f|>,
    MatchQ[f, IRCutStateConstraintDelta[_, CutStateLightConeProjection[_], _, _List]],
      value = lcValue[sys, IRSum[Prepend[
        IRProduct[{IRScalar[-1], IRScalarProduct[sys["Space"], f[[2, 1]], #]}] & /@ f[[4]], f[[3]]]]];
      If[value === $Failed, lcRecord[sys, None, f],
        <|"Kind" -> "Delta", "Rational" -> lcRational[value], "Source" -> f|>],
    MatchQ[f, IRCutStateConstraintDelta[_, CutStateTransverseProjection[_], 0 | IRScalar[0], _List]],
      combination = lcLinear[sys, IRSum[f[[4]]]];
      If[combination === $Failed || ! AllTrue[Keys[combination], IntegerQ], lcRecord[sys, None, f],
        <|"Kind" -> "VectorDelta",
          "Coefficients" -> Table[Lookup[combination, j, 0], {j, Length[sys["Momenta"]]}],
          "Source" -> f|>],
    MatchQ[f, IRDelta[_]],
      value = lcValue[sys, f[[1]]];
      If[value === $Failed, lcRecord[sys, None, f],
        <|"Kind" -> "Delta", "Rational" -> lcRational[value], "Source" -> f|>],
    MatchQ[f, IRPower[_, _]] && lcConstantQ[sys, f[[2]]],
      base = lcValue[sys, f[[1]]]; exponent = lcConstant[f[[2]]];
      Which[
        base === $Failed, lcRecord[sys, None, f],
        IntegerQ[exponent], <|"Kind" -> "Value", "Rational" -> lcRational[base^exponent], "Source" -> f|>,
        True, <|"Kind" -> "Power", "Rational" -> lcRational[base], "Exponent" -> exponent, "Source" -> f|>],
    True,
      value = lcValue[sys, f];
      If[value === $Failed, lcRecord[sys, None, f],
        <|"Kind" -> "Value", "Rational" -> lcRational[value], "Source" -> f|>]
  ]
];
lcRecord[sys_Association, None, f_] :=
  <|"Kind" -> "Unknown", "Momenta" -> lcMomentaIn[sys, f], "Source" -> f|>;

(* The records of one product of factors. A positive-energy theta of a
   momentum on its own massless shell is theta(n.K): on that shell n.K and
   nbar.K have one sign. *)
lcRecords[sys_Association, factors_List] := Module[{records, shells},
  records = lcRecord[sys, #] & /@ factors;
  shells = Cases[records, r_ /; KeyExistsQ[r, "Shell"] && MatchQ[r["Source"], IROnShellDelta[_, 0 | IRScalar[0]]] :> r["Shell"]];
  Map[Function[record, If[record["Kind"] =!= "Theta", record,
    If[MemberQ[shells, record["Momentum"]],
      <|"Kind" -> "Theta", "Rational" -> lcRational[lcDot[sys, sys["Space"], sys["NVector"], record["Momentum"]]],
        "Source" -> record["Source"]|>,
      lcRecord[sys, None, record["Source"]]]]], records]
];

(* {A+, A-, AT}: the component maps of k -> M^-1 Lambda M k. *)
lcScalingMaps[matrix_?MatrixQ, weights_List] := With[{inverse = Inverse[matrix]},
  Table[inverse . DiagonalMatrix[lcLambda^weights[[All, c]]] . matrix, {c, 3}]];

lcScalingRules[m_Integer, {ap_, am_, at_}] := Join[
  Table[lcA[j] -> Sum[ap[[j, l]] lcA[l], {l, m}], {j, m}],
  Table[lcC[j] -> Sum[am[[j, l]] lcC[l], {l, m}], {j, m}],
  {lcG[i_, j_] :> Sum[at[[i, l]] at[[j, l2]] lcG @@ Sort[{l, l2}], {l, m}, {l2, m}],
   lcGT[i_, j_] :> Sum[at[[i, l]] at[[j, l2]] lcGT @@ Sort[{l, l2}], {l, m}, {l2, m}],
   lcE[v_, j_] :> Sum[at[[j, l]] lcE[v, l], {l, m}],
   lcET[v_, j_] :> Sum[at[[j, l]] lcET[v, l], {l, m}]}];

lcLowest[p_] := Min[Exponent[p, lcLambda, List]];

(* The leading Laurent coefficient of an expanded polynomial in lambda. *)
lcLeadingPolynomial[p_, rules_] := Module[{scaled = Expand[p /. rules], e},
  If[scaled === 0, Return[None]];
  e = lcLowest[scaled];
  {e, Expand[Coefficient[scaled, lcLambda, e]]}
];

lcLeadingRational[{num_, den_}, rules_] := Module[{n, d},
  n = lcLeadingPolynomial[num, rules];
  If[n === None, Return[None]];
  d = lcLeadingPolynomial[den, rules];
  {n[[1]] - d[[1]], {n[[2]], d[[2]]}}
];

(* The leading term of one record. "Empty" marks a delta whose leading
   argument is a nonzero constant; "Essential" an exponential whose argument
   grows as a negative power. A theta whose leading argument is a constant
   cannot be decided and is returned as a failure. *)
lcLeadingRecord[record_Association, rules_, maps_, transverseDimension_] := Module[
  {lead, coefficients, e, kind = record["Kind"], fixed},
  Switch[kind,
    "Constant" | "Measure", {0, record},
    "Value",
      lead = lcLeadingRational[record["Rational"], rules];
      If[lead === None, "Vanishing", {lead[[1]], Append[record, "Rational" -> lead[[2]]]}],
    "Denominator",
      lead = lcLeadingRational[record["Rational"], rules];
      If[lead === None, Failure["SingularRegionDenominator", <|"Factor" -> record["Source"]|>],
        {-record["Power"] lead[[1]], Append[record, "Rational" -> lead[[2]]]}],
    "Power",
      lead = lcLeadingRational[record["Rational"], rules];
      If[lead === None, Failure["SingularRegionPowerBase", <|"Factor" -> record["Source"]|>],
        {record["Exponent"] lead[[1]], Append[record, "Rational" -> lead[[2]]]}],
    "Exp",
      lead = lcLeadingRational[record["Rational"], rules];
      Which[
        lead === None, {0, <|"Kind" -> "Constant", "Source" -> IRScalar[1]|>},
        lead[[1]] > 0, {0, <|"Kind" -> "Constant", "Source" -> IRScalar[1]|>},
        lead[[1]] == 0, {0, Append[record, "Rational" -> lead[[2]]]},
        True, "Essential"],
    "Delta",
      lead = lcLeadingRational[record["Rational"], rules];
      Which[
        lead === None, Failure["VanishingRegionDeltaArgument", <|"Factor" -> record["Source"]|>],
        FreeQ[lead[[2]], _?lcSymbolQ], "Empty",
        True, {-lead[[1]], Append[record, "Rational" -> lead[[2]]]}],
    "VectorDelta",
      coefficients = Expand[record["Coefficients"] . maps[[3]]];
      e = Min[lcLowest /@ DeleteCases[coefficients, 0]];
      {-transverseDimension e, Append[record, "Coefficients" -> (Coefficient[#, lcLambda, e] & /@ coefficients)]},
    "Theta",
      lead = lcLeadingRational[record["Rational"], rules];
      If[lead === None || FreeQ[lead[[2]], _?lcSymbolQ],
        Failure["UndecidedRegionTheta", <|"Factor" -> record["Source"]|>],
        {0, Append[record, "Rational" -> lead[[2]]]}],
    "Unknown",
      fixed = AllTrue[record["Momenta"], Function[j, AllTrue[maps, #[[j]] === UnitVector[Length[#], j] &]]];
      If[fixed, {0, record}, Failure["UnexpandedRegionFactor", <|"Factor" -> record["Source"]|>]]
  ]
];

(* Whether the leading positive-energy conditions theta(L_i) > 0 with
   homogeneous linear L_i in the n.k components can hold together. By Gordan's
   theorem they cannot iff a nonnegative, nonzero combination of the L_i
   vanishes. Conditions of another form are not used. *)
lcThetaSupportQ[forms_List] := Module[{linear, variables, coefficients, y},
  linear = Select[Expand[forms], Function[f, Module[{v = Union[Cases[f, _lcA | _lcC, {0, Infinity}]]},
    v =!= {} && FreeQ[f, s_?lcSymbolQ /; ! MatchQ[s, _lcA | _lcC]] && PolynomialQ[f, v] &&
      Max[Exponent[f, v]] === 1 && (f /. Thread[v -> 0]) === 0 &&
      AllTrue[Coefficient[f, #] & /@ v, NumericQ]]]];
  If[Length[linear] < 2, Return[True]];
  variables = Union[Cases[linear, _lcA | _lcC, {0, Infinity}]];
  coefficients = Table[Coefficient[f, v], {f, linear}, {v, variables}];
  y = Array[lcGordan, Length[linear]];
  FindInstance[And @@ Thread[y >= 0] && Total[y] == 1 && And @@ Thread[y . coefficients == 0], y] === {}
];

(* The leading term of a whole term under one region scaling, evaluated in
   two passes. The first pass evaluates every record whose power can depend on
   symbols (powers and the Jacobian), the deltas and the exponentials; the
   rational records only shift the power by integers and are expanded in the
   second pass, when the caller asks for them. *)
lcRegionLeading[records_List, matrix_?MatrixQ, weights_List, transverseDimension_, complete_:True] := Module[
  {maps, rules, m = Length[matrix], cheap, costly, results, jacobian, essential, power, leading},
  maps = lcScalingMaps[matrix, weights];
  rules = lcScalingRules[m, maps];
  jacobian = Total[weights[[All, 1]] + weights[[All, 2]] + transverseDimension weights[[All, 3]]];
  cheap = Select[Range[Length[records]], ! MemberQ[{"Value", "Denominator"}, records[[#, "Kind"]]] &];
  costly = Complement[Range[Length[records]], cheap];
  results = Association[# -> lcLeadingRecord[records[[#]], rules, maps, transverseDimension] & /@ cheap];
  If[AnyTrue[results, FailureQ], Return[SelectFirst[Values[results], FailureQ]]];
  If[MemberQ[results, "Empty" | "Vanishing"], Return[<|"Outcome" -> "EmptySupport"|>]];
  If[! lcThetaSupportQ[Cases[Values[results], {_, r_Association /; r["Kind"] === "Theta"} :>
      r["Rational"][[1]]/r["Rational"][[2]]]], Return[<|"Outcome" -> "EmptySupport"|>]];
  essential = Keys[Select[results, # === "Essential" &]];
  power = jacobian + Total[First /@ Values[KeyDrop[results, essential]]];
  If[essential =!= {} || ! TrueQ[complete],
    Return[<|"Outcome" -> "Partial", "SymbolicPower" -> power,
      "Essential" -> (records[[#, "Source"]] & /@ essential)|>]];
  Do[results[i] = lcLeadingRecord[records[[i]], rules, maps, transverseDimension], {i, costly}];
  If[AnyTrue[results, FailureQ], Return[SelectFirst[Values[results], FailureQ]]];
  If[MemberQ[results, "Vanishing"], Return[<|"Outcome" -> "EmptySupport"|>]];
  leading = Values[KeySort[results]];
  <|"Outcome" -> "Leading", "Power" -> jacobian + Total[First /@ leading], "Records" -> (Last /@ leading)|>
];

(* Records in the basis q = M k. The component symbols keep their heads and
   now refer to the q momenta. *)
lcChangeBasis[records_List, matrix_?MatrixQ] := Module[{inverse = Inverse[matrix], rules},
  rules = lcScalingRules[Length[matrix], {inverse, inverse, inverse}];
  Map[Function[record, Switch[record["Kind"],
    "VectorDelta", Append[record, "Coefficients" -> record["Coefficients"] . inverse],
    "Unknown", Append[record, "Momenta" -> Union @@ (Flatten[Position[inverse[[#]], x_ /; x =!= 0, {1},
      Heads -> False]] & /@ record["Momenta"])],
    _, lcSubstitute[{record}, rules][[1]]]], records]
];

lcSubstitute[records_List, rules_] := Map[If[KeyExistsQ[#, "Rational"],
  Append[#, "Rational" -> lcRational[(#["Rational"][[1]] /. rules)/(#["Rational"][[2]] /. rules)]], #] &, records];

(* k_j0 transverse = sum_j r_j k_j transverse, on the support of a transverse delta. *)
lcTransverseRules[j0_Integer, r_Association] := With[{others = Keys[r]}, {
  (h : lcG | lcGT)[j0, j0] :> Sum[r[j] r[l] h @@ Sort[{j, l}], {j, others}, {l, others}],
  (h : lcG | lcGT)[a_, b_] /; a === j0 || b === j0 :>
    With[{i = If[a === j0, b, a]}, Sum[r[j] h @@ Sort[{j, i}], {j, others}]],
  (h : lcE | lcET)[v_, j0] :> Sum[r[j] h[v, j], {j, others}]}];

(* Delta constraints linear in one component with a constant coefficient are
   integrated out: the component is replaced on the support in every other
   record, and that delta and that component integration both disappear,
   leaving a constant Jacobian. Components of momenta in unknown records are
   not replaced. Returns {records, eliminated {component, momentum}}, with
   components 1 (n.k), 2 (nbar.k) and 3 (transverse k). *)
lcEliminate[records_List] := Module[
  {current = records, eliminated = {}, blocked, found, record, p, symbol, c, j0, r},
  blocked = Union @@ Lookup[Select[records, #["Kind"] === "Unknown" &], "Momenta", {}];
  While[True,
    found = None;
    Do[record = current[[i]];
      Which[
        record["Kind"] === "Delta" && FreeQ[record["Rational"][[2]], _?lcSymbolQ],
          p = record["Rational"][[1]];
          symbol = SelectFirst[Union[Cases[p, _lcA | _lcC, {0, Infinity}]],
            ! MemberQ[blocked, First[#]] && Exponent[p, #] === 1 && FreeQ[D[p, #], _?lcSymbolQ] &, None];
          If[symbol =!= None, found = {i, symbol}; Break[]],
        record["Kind"] === "VectorDelta",
          c = record["Coefficients"];
          j0 = SelectFirst[Range[Length[c]], c[[#]] =!= 0 && NumericQ[c[[#]]] && ! MemberQ[blocked, #] &, None];
          If[j0 =!= None, found = {i, j0}; Break[]]],
      {i, Length[current]}];
    If[found === None, Break[]];
    record = current[[found[[1]]]];
    current = Delete[current, found[[1]]];
    If[record["Kind"] === "Delta",
      symbol = found[[2]]; p = record["Rational"][[1]];
      current = lcSubstitute[current, {symbol -> Expand[symbol - p/D[p, symbol]]}];
      AppendTo[eliminated, {If[Head[symbol] === lcA, 1, 2], First[symbol]}],
      j0 = found[[2]]; c = record["Coefficients"];
      r = Association[# -> -c[[#]]/c[[j0]] & /@ DeleteCases[Range[Length[c]], j0]];
      current = lcSubstitute[current, lcTransverseRules[j0, r]];
      current = Map[If[#["Kind"] =!= "VectorDelta", #, With[{v = #["Coefficients"]},
        Append[#, "Coefficients" -> ReplacePart[v + v[[j0]] Lookup[r, Range[Length[v]], 0], j0 -> 0]]]] &, current];
      AppendTo[eliminated, {3, j0}]]];
  {current, eliminated}
];

lcMonomialWeight[exponents_List, variables_List, u_] := Total[MapThread[#1 Replace[#2, {
    lcA[l_] :> u[l, 1], lcC[l_] :> u[l, 2],
    (lcG | lcGT)[l_, l2_] :> u[l, 3] + u[l2, 3], (lcE | lcET)[_, l_] :> u[l, 3]}] &,
  {exponents, variables}]];

(* {weight, equations} of a polynomial: every monomial carries one weight. *)
lcPolynomialWeight[p_, u_] := Module[{q = Expand[p], variables, monomials, weights},
  If[q === 0, Return[{0, {}}]];
  variables = Union[Cases[q, _?lcSymbolQ, {0, Infinity}]];
  If[variables === {}, Return[{0, {}}]];
  monomials = Keys[CoefficientRules[q, variables]];
  weights = lcMonomialWeight[#, variables, u] & /@ monomials;
  {First[weights], (# - First[weights] == 0) & /@ Rest[weights]}
];

(* A scaling of the m momenta of the records' own basis under which the
   term, after its linear constraints are integrated out, is exactly
   homogeneous with a degree that does not vanish identically; or None. *)
lcHomogeneousScaling[records_List, m_Integer, transverseDimension_] := Module[
  {reduced, eliminated, u, unknowns, equations = {}, degree, add, rational, nonzero, system, null,
   degrees, found},
  {reduced, eliminated} = lcEliminate[records];
  unknowns = Flatten[Table[u[l, c], {l, m}, {c, 3}]];
  add[e_List] := (equations = Join[equations, e]);
  rational[{num_, den_}] := Module[{n = lcPolynomialWeight[num, u], d = lcPolynomialWeight[den, u]},
    add[n[[2]]]; add[d[[2]]]; n[[1]] - d[[1]]];
  degree = Total[Table[{1, 1, transverseDimension}[[c]] u[l, c], {l, m}, {c, 3}], 2] -
    Total[({1, 1, transverseDimension}[[#[[1]]]] u[#[[2]], #[[1]]]) & /@ eliminated];
  Do[Switch[record["Kind"],
      "Constant" | "Measure", Null,
      "Value", degree += rational[record["Rational"]],
      "Theta", rational[record["Rational"]],
      "Denominator", degree += -record["Power"] rational[record["Rational"]],
      "Power", degree += record["Exponent"] rational[record["Rational"]],
      "Exp", add[{rational[record["Rational"]] == 0}],
      "Delta", degree += -rational[record["Rational"]],
      "VectorDelta",
        nonzero = Flatten[Position[record["Coefficients"], x_ /; x =!= 0, {1}, Heads -> False]];
        If[nonzero =!= {},
          add[(u[#, 3] - u[First[nonzero], 3] == 0) & /@ Rest[nonzero]];
          degree += -transverseDimension u[First[nonzero], 3]],
      "Unknown", add[Flatten[Table[u[l, c] == 0, {l, record["Momenta"]}, {c, 3}]]]],
    {record, reduced}];
  equations = DeleteCases[equations, True];
  system = If[equations === {}, ConstantArray[0, {1, Length[unknowns]}],
    Normal[CoefficientArrays[equations /. Equal[a_, b_] :> a - b, unknowns][[2]]]];
  null = NullSpace[system];
  degrees = Together[degree /. Thread[unknowns -> #]] & /@ null;
  found = SelectFirst[Range[Length[null]], degrees[[#]] =!= 0 &, None];
  If[found === None, None, <|"Weights" -> Partition[null[[found]], 3], "Degree" -> degrees[[found]]|>]
];

(* Scaleless loop subintegrals (Lee-Pomeransky). With every other momentum
   fixed on the support of its constraints, the integral over a set S of loop
   momenta is a Feynman integral of the S-dependent denominators; numerators
   do not change its sector. For sum_i x_i D_i = l.A.l + 2 B.l + C its
   Lee-Pomeransky polynomial is G = U + F with U = det A and
   F = sum adj(A)_st B_s.B_t - U C, keeping the monomials whose coefficients do
   not vanish on the support of the deltas. If every monomial of G has the
   same weighted degree c != 0 under weights w of the x_i, rescaling
   x_i -> lambda^w_i x_i
   multiplies every integral of the sector by lambda^(w.nu - c D/2): the sector
   is zero. A singular A for all x leaves directions of S on which no
   quadratic denominator depends; the subintegral is then scaleless as well. *)

(* The relations that hold on the support of the deltas: each scalar delta
   argument vanishes, and a transverse delta of sum_j c_j k_j makes every
   product of that sum with a momentum or a fixed vector vanish. A
   coefficient vanishes on the support when it lies in the ideal of these
   relations, independently of any order of substitution. *)
lcSupportReduction[records_List] := Module[{relations, vectors, variables, basis},
  vectors = Union[Cases[records, (lcE | lcET)[v_, _] :> v, Infinity]];
  relations = Join[
    Cases[records, r_Association /; r["Kind"] === "Delta" && FreeQ[r["Rational"][[2]], _?lcSymbolQ] :>
      r["Rational"][[1]]],
    Flatten[Cases[records, r_Association /; r["Kind"] === "VectorDelta" :> With[{c = r["Coefficients"]},
      Join[Table[Sum[c[[j]] lcG @@ Sort[{j, i}], {j, Length[c]}], {i, Length[c]}],
        Table[Sum[c[[j]] lcE[v, j], {j, Length[c]}], {v, vectors}]]]]]];
  relations = DeleteCases[Expand[relations], 0];
  If[relations === {}, Return[Function[x, Expand[x]]]];
  variables = Union[Cases[relations, _?lcSymbolQ, Infinity]];
  basis = GroebnerBasis[relations, variables, CoefficientDomain -> RationalFunctions];
  With[{b = basis, v = variables},
    Function[x, Together[PolynomialReduce[Expand[x], b, Union[v, Cases[x, _?lcSymbolQ, Infinity]],
      CoefficientDomain -> RationalFunctions][[2]]]]]
];

lcLoopSymbolQ[x_, loops_List] := MatchQ[x, (lcA | lcC)[j_] /; MemberQ[loops, j]] ||
  MatchQ[x, (lcE | lcET)[_, j_] /; MemberQ[loops, j]] ||
  MatchQ[x, (lcG | lcGT)[i_, j_] /; MemberQ[loops, i] || MemberQ[loops, j]];

lcDependsQ[record_Association, loops_List] := Switch[record["Kind"],
  "Constant" | "Measure", False,
  "VectorDelta", AnyTrue[loops, record["Coefficients"][[#]] =!= 0 &],
  "Unknown", IntersectingQ[record["Momenta"], loops],
  _, ! FreeQ[record["Rational"], x_ /; lcLoopSymbolQ[x, loops]]];

(* {A, B, C} of a polynomial in the loop momenta, with
   B_s = <|"N" -> n.B_s, "NBar" -> nbar.B_s, "Perp" -> coefficients of k_j and fixed v|>,
   or $Failed when it is not of the Lorentz-covariant quadratic form. *)
lcQuadraticForm[p_, loops_List, normalization_] := Module[
  {tau, scaled, quad, lin, quadratic, expected, linear, rest},
  If[! FreeQ[p, x : (lcGT | lcET)[___] /; lcLoopSymbolQ[x, loops]], Return[$Failed]];
  scaled = Expand[p /. {x : (lcA | lcC)[j_] /; MemberQ[loops, j] :> tau x,
    x : lcE[_, j_] /; MemberQ[loops, j] :> tau x,
    x : lcG[i_, j_] :> tau^Boole[MemberQ[loops, i]] tau^Boole[MemberQ[loops, j]] x}];
  If[Exponent[scaled, tau] > 2, Return[$Failed]];
  quad = Coefficient[scaled, tau, 2]; lin = Coefficient[scaled, tau, 1];
  quadratic = Table[If[s === t, Coefficient[quad, lcG[s, s]], Coefficient[quad, lcG @@ Sort[{s, t}]]/2], {s, loops}, {t, loops}];
  If[! FreeQ[quadratic, _?lcSymbolQ], Return[$Failed]];
  expected = Sum[quadratic[[i, j]] ((lcA[loops[[i]]] lcC[loops[[j]]] + lcC[loops[[i]]] lcA[loops[[j]]])/normalization +
    lcG @@ Sort[{loops[[i]], loops[[j]]}]), {i, Length[loops]}, {j, Length[loops]}];
  If[Expand[quad - expected] =!= 0, Return[$Failed]];
  linear = Table[<|"N" -> normalization Coefficient[lin, lcC[s]]/2, "NBar" -> normalization Coefficient[lin, lcA[s]]/2,
    "Perp" -> DeleteCases[Join[
      Association[Cases[Union[Cases[lin, lcG[i_, j_] /; MemberQ[{i, j}, s], {0, Infinity}]],
        g : lcG[i_, j_] :> ({"k", If[i === s, j, i]} -> Coefficient[lin, g]/2)]],
      Association[Cases[Union[Cases[lin, lcE[_, s], {0, Infinity}]],
        e : lcE[v_, _] :> ({"v", v} -> Coefficient[lin, e]/2)]]], 0]|>, {s, loops}];
  rest = lin - Sum[With[{b = linear[[i]], s = loops[[i]]},
    2 (b["NBar"] lcA[s] + b["N"] lcC[s])/normalization +
      2 Total[KeyValueMap[#2 If[#1[[1]] === "k", lcG @@ Sort[{s, #1[[2]]}], lcE[#1[[2]], s]] &, b["Perp"]]]],
    {i, Length[loops]}];
  If[Expand[rest] =!= 0 || ! FreeQ[linear, x_ /; lcLoopSymbolQ[x, loops]], Return[$Failed]];
  {quadratic, linear, Coefficient[scaled, tau, 0]}
];

lcPerpDot[{"k", i_}, {"k", j_}] := lcG @@ Sort[{i, j}];
lcPerpDot[{"k", j_}, {"v", v_}] := lcE[v, j];
lcPerpDot[{"v", v_}, {"k", j_}] := lcE[v, j];
lcPerpDot[{"v", v_}, {"v", w_}] := lcX @@ Sort[{v, w}];
lcBDot[b1_Association, b2_Association, normalization_] := (b1["N"] b2["NBar"] + b1["NBar"] b2["N"])/normalization +
  Total[Flatten[KeyValueMap[Function[{k1, c1}, KeyValueMap[c1 #2 lcPerpDot[k1, #1] &, b2["Perp"]]], b1["Perp"]]]];
lcBSum[bs_List] := <|"N" -> Total[Lookup[bs, "N"]], "NBar" -> Total[Lookup[bs, "NBar"]],
  "Perp" -> Merge[Lookup[bs, "Perp"], Total]|>;
lcBScale[b_Association, x_] := <|"N" -> x b["N"], "NBar" -> x b["NBar"], "Perp" -> (x # & /@ b["Perp"])|>;

lcLeePomeransky[records_List, reduce_, loops_List, normalization_] := Module[
  {dependent, factors = {}, propagators = {}, forms, xs, quadratic, linear, constant, uPolynomial, fPolynomial, gPolynomial, adj, monomials, system, null, found},
  dependent = Select[records, lcDependsQ[#, loops] &];
  Do[Switch[record["Kind"],
      "Denominator", AppendTo[factors, If[record["Power"] > 0, record["Rational"][[1]], record["Rational"][[2]]]],
      "Value", AppendTo[factors, record["Rational"][[2]]],
      "Constant" | "Measure", Null,
      _, Return[None, Module]],
    {record, dependent}];
  (* Every loop-dependent irreducible factor of a denominator is one propagator. *)
  Do[Do[If[! FreeQ[f, x_ /; lcLoopSymbolQ[x, loops]] && NoneTrue[propagators, FreeQ[Together[f/#], _?lcSymbolQ] &],
      AppendTo[propagators, f]], {f, First /@ FactorList[Numerator[Together[factor]]]}], {factor, factors}];
  If[propagators === {}, Return[None]];
  forms = lcQuadraticForm[#, loops, normalization] & /@ propagators;
  If[MemberQ[forms, $Failed], Return[None]];
  xs = Array[lcFeynman, Length[propagators]];
  quadratic = Sum[xs[[i]] forms[[i, 1]], {i, Length[xs]}];
  linear = Table[lcBSum[Table[lcBScale[forms[[i, 2, s]], xs[[i]]], {i, Length[xs]}]], {s, Length[loops]}];
  constant = Sum[xs[[i]] forms[[i, 3]], {i, Length[xs]}];
  uPolynomial = Expand[Det[quadratic]];
  If[uPolynomial === 0, Return[<|"Momenta" -> loops, "Propagators" -> Length[xs], "Degree" -> None|>]];
  adj = Together[Det[quadratic] Inverse[quadratic]];
  fPolynomial = Expand[Sum[adj[[s, t]] lcBDot[linear[[s]], linear[[t]], normalization], {s, Length[loops]}, {t, Length[loops]}] - uPolynomial constant];
  gPolynomial = Expand[uPolynomial + fPolynomial];
  (* Only monomials whose coefficients do not vanish on the support. *)
  monomials = Keys[Select[Association[CoefficientRules[gPolynomial, xs]], reduce[#] =!= 0 &]];
  If[monomials === {}, Return[None]];
  system = Append[#, -1] & /@ monomials;
  null = NullSpace[system];
  found = SelectFirst[null, Last[#] =!= 0 &, None];
  If[found === None, None,
    <|"Momenta" -> loops, "Propagators" -> Length[xs], "Weights" -> Most[found]/Last[found], "Degree" -> 1|>]
];

(* The first set of loop momenta whose subintegral is scaleless, or None. *)
lcScalelessSubintegral[records_List, loops_List, normalization_] := Module[{reduce},
  If[loops === {}, Return[None]];
  reduce = lcSupportReduction[records];
  Catch[Do[With[{found = lcLeePomeransky[records, reduce, subset, normalization]},
      If[AssociationQ[found], Throw[found, lcScalelessSubintegral]]],
    {subset, Subsets[loops, {1, Length[loops]}]}]; None, lcScalelessSubintegral]
];

(* Inverse map of components to IR, used when a leading term must be handed on. *)
lcSymbolIR[sys_Association, x_] := Module[{k = sys["Momenta"], dot, n = sys["NVector"], nb = sys["NBarVector"], s = sys["Space"]},
  dot[a_, b_] := IRScalarProduct[s, a, b];
  Replace[x, {
    lcA[j_] :> dot[n, k[[j]]], lcC[j_] :> dot[nb, k[[j]]],
    lcG[i_, j_] :> IRSum[{dot[k[[i]], k[[j]]],
      IRProduct[{IRScalar[-1/sys["N"]], dot[n, k[[i]]], dot[nb, k[[j]]]}],
      IRProduct[{IRScalar[-1/sys["N"]], dot[nb, k[[i]]], dot[n, k[[j]]]}]}],
    lcE[v_, j_] :> dot[v, k[[j]]],
    lcGT[i_, j_] :> IRScalarProduct[sys["Transverse"], k[[i]], k[[j]]],
    lcET[v_, j_] :> IRScalarProduct[sys["Transverse"], v, k[[j]]],
    lcX[v_, w_] :> dot[v, w], lcXT[v_, w_] :> IRScalarProduct[sys["Transverse"], v, w]}]
];

lcOrdinaryIR[sys_, x_] := Which[
  FreeQ[x, _?lcSymbolQ | _lcX | _lcXT | _lcK], IRScalar[x],
  MatchQ[x, _lcK], x[[1]],
  lcSymbolQ[x] || MatchQ[x, _lcX | _lcXT], lcSymbolIR[sys, x],
  Head[x] === Plus, IRSum[lcOrdinaryIR[sys, #] & /@ List @@ x],
  Head[x] === Times, IRProduct[lcOrdinaryIR[sys, #] & /@ List @@ x],
  Head[x] === Power, IRPower[lcOrdinaryIR[sys, x[[1]]], lcOrdinaryIR[sys, x[[2]]]],
  True, Failure["UnrepresentableRegionValue", <|"Value" -> x|>]
];

lcRationalIR[sys_, {num_, den_}] := lcOrdinaryIR[sys, Together[num/den]];

(* A leading record as an IR factor; an unchanged record keeps its source. *)
lcRecordIR[sys_Association, original_Association, record_Association] := Module[{value, coefficients},
  If[record === original, Return[record["Source"]]];
  Switch[record["Kind"],
    "Constant" | "Measure" | "Unknown", record["Source"],
    "Value", lcRationalIR[sys, record["Rational"]],
    "Denominator", IRScalarPropagatorDenominator[lcRationalIR[sys, record["Rational"]], record["Power"], record["Prescription"]],
    "Power", IRPower[lcRationalIR[sys, record["Rational"]], IRScalar[record["Exponent"]]],
    "Exp", IRExp[lcRationalIR[sys, record["Rational"]]],
    "Delta", IRDelta[lcRationalIR[sys, record["Rational"]]],
    "Theta", IRTheta[lcRationalIR[sys, record["Rational"]]],
    "VectorDelta",
      coefficients = record["Coefficients"];
      If[! AllTrue[DeleteCases[coefficients, 0], # === 1 &] ||
          ! MatchQ[record["Source"], IRCutStateConstraintDelta[_, _CutStateTransverseProjection, _, _List]],
        Failure["UnrepresentableRegionTransverseDelta", <|"Coefficients" -> coefficients|>],
        ReplacePart[record["Source"], 4 -> Pick[sys["Momenta"], coefficients, 1]]]
  ]
];

lcTermIR[sys_Association, originals_List, records_List, coefficient_] := Module[{factors},
  factors = MapThread[lcRecordIR[sys, #1, #2] &, {originals, records}];
  If[AnyTrue[factors, FailureQ], SelectFirst[factors, FailureQ],
    canonicalizeIR[IRProduct[Prepend[factors, IRScalar[coefficient]]]]]
];
