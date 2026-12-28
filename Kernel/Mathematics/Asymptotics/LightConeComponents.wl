(* Light-cone component form of a momentum-space integrand, its leading term
   in a region of linearly rescaled integration momenta, and its exact
   homogeneity. This module knows only a declared null basis
   {n, nbar, n.nbar = N, transverse space}; it has no model, mode or region
   label.

   Components. For integration momenta k_j the ordinary symbols are
     lcA[j]=n.k_j, lcC[j]=nbar.k_j, lcG[i,j]=k_i.k_j-(lcA[i]lcC[j]+lcC[i]lcA[j])/N,
     lcE[v,j]=v_perp.k_j_perp for a fixed vector v,
   and lcGT, lcET for the same products in the transverse space. Products of
   fixed transverse projections are fixed symbols. Each top-level factor of
   an integrand becomes records: a rational value, a denominator with its pole
   prescription, a symbolic power, an exponential, a scalar or transverse
   delta, a scalar theta (including positive energy on its mass shell),
   a measure, a constant, or an unknown factor that is kept unchanged. A full
   vector delta becomes two light-cone deltas and one transverse delta, with
   its coordinate Jacobian.

   Scaling. A region scaling is k -> M^-1 Lambda M k, with Lambda diagonal
   per component (+, -, transverse) in the basis q = M k. The leading term of
   an algebraic record is computed by exact Laurent-polynomial arithmetic in
   lambda, so cancelling leading terms are resolved. Fourier kernels are kept
   exact for the subsequent integral. Measures are replaced by the
   Jacobian of the whole map, sum_l (w+ + w- + d_T wT)_l.

   A leading term whose positive-energy conditions cannot hold
   together, or whose scalar delta argument tends to a nonzero number, has
   empty support. Deltas in external parameters remain distributions.

   Homogeneity. Delta constraints linear in one component are first
   integrated out on their support. An integrand whose remaining records are
   each exactly homogeneous under some weights u (for every component of its
   own basis) has total degree linear in u. If a weight vector satisfying all
   homogeneity conditions has a degree that does not vanish identically, the
   integral over the full momentum space equals lambda^degree times itself
   and is zero (scaleless). The test is sufficient, never necessary: a record
   that is not homogeneous only removes candidate weights. *)

ClearAll[lcSystem, lcLinear, lcFixedComponent, lcElementaryDot, lcDot, lcDotValue, lcConstantQ, lcConstant, lcValue,
  lcValueValue, lcRational, lcRationalValue, lcTermProducts, lcTerms, lcRecord, lcRecords, lcSymbolQ, lcMomentaIn, lcSubstitute,
  lcTransverseRules, lcEliminate, lcEliminateTemplate, lcEliminateTemplateValue, lcEliminateConstraints, lcEliminateConstraintsValue,
  lcApplySubRulesRational, lcApplySubRulesRationalValue, lcMatrixInverse, lcChangeBasis, lcChangeBasisRecord, lcChangeBasisRecordValue,
  lcChangeBasisRational, lcChangeBasisRationalValue,
  lcScalingMaps, lcScalingMapsValue, lcScalingRules, lcScalingRulesValue, lcDiagonalScalingWeights, lcDiagonalScalingWeightsValue,
  lcLeadingMapsInfo, lcLeadingMapsInfoValue, lcPolyMonomialData, lcPolyMonomialDataValue, lcLowest, lcLeadingPolynomial, lcLeadingPolynomialDiag, lcLeadingPolynomialFast,
  lcLeadingRational, lcLeadingRationalValue, lcLeadingRationalDiag, lcLeadingRationalDiagValue, lcLeadingRationalMaps, lcLeadingRationalMapsValue,
  lcCelestialFar, lcRecordFactors, lcLeadingProduct, lcLeadingRecord, lcThetaSupportQ, lcThetaSupportQValue,
  lcRegionCheapSupport, lcRegionCheapSupportValue, lcRegionDenominatorLeading, lcRegionDenominatorLeadingValue, lcRegionLeading,
  lcExactKernelInvariantQ, lcMonomialWeight, lcPolynomialWeight, lcPolynomialWeightValue, lcPolyWeightPacked, lcPolyWeightPackedValue,
  lcWeightU, lcShellTheta, lcNullSpace, lcNullSpaceValue, lcTemplateHomogeneousSystem, lcTemplateHomogeneousSystemValue,
  lcConstraintHomogeneousSystem, lcConstraintHomogeneousSystemValue, lcHomogeneousScaling, lcSupportReduction, lcLoopSymbolQ, lcDependsQ, lcQuadraticForm,
  lcPerpDot, lcBDot, lcBSum, lcBScale, lcLeePomeransky, lcScalelessSubintegral, lcScalelessSubintegralValue, lcOrdinaryIR, lcRationalIR, lcSymbolIR, lcVectorIR, lcLinearDeltaIR, lcRecordIR, lcTermIR,
  lcLambda, lcA, lcC, lcG, lcE, lcGT, lcET, lcX, lcXT];

lcSystem[basis_Association, momenta_List, transverseDimension_] := <|
  "N" -> lcConstant[basis["Normalization"]],
  "NVector" -> basis["ProjectionDirection"], "NBarVector" -> basis["ConjugateDirection"],
  "Space" -> basis["MomentumSpace"], "Transverse" -> basis["TransverseSpace"],
  "Momenta" -> momenta, "Index" -> AssociationThread[momenta -> Range[Length[momenta]]],
  "TransverseDimension" -> transverseDimension|>;

(* A momentum-space vector as coefficients of integration momenta j, of n,
   of nbar and of fixed vectors {"Vector", v}. *)
lcLinear[sys_Association, x_] := Module[{parts, scalar, vectors},
  Which[
    KeyExistsQ[sys["Index"], x], <|sys["Index"][x] -> 1|>,
    x === sys["NVector"], <|"N" -> 1|>,
    x === sys["NBarVector"], <|"NBar" -> 1|>,
    MatchQ[x, (_?(RecordQ["ExternalVector"])) | (_?(RecordQ["Momentum"]))] &&
      MemberQ[{sys["Space"], sys["Transverse"]}, ObjectPart[x, 2]], <|{"Vector", x} -> 1|>,
    x === (0), <||>,
    MatchQ[x, Inactive[Total][_List]],
      parts = lcLinear[sys, #] & /@ ObjectPart[x, 1];
      If[MemberQ[parts, $Failed], $Failed, DeleteCases[Merge[parts, Total], 0]],
    MatchQ[x, Inactive[Apply][Times, _List]],
      If[MemberQ[ObjectPart[x, 1], 0], Return[<||>, Module]];
      vectors = Select[ObjectPart[x, 1], lorentzVectorQ];
      If[Length[vectors] =!= 1, Return[$Failed, Module]];
      scalar = Times @@ (lcConstant /@ Select[ObjectPart[x, 1], ! lorentzVectorQ[#] &]);
      If[! FreeQ[scalar, Alternatives @@ sys["Momenta"]], Return[$Failed, Module]];
      If[scalar === 0, Return[<||>, Module]];
      parts = lcLinear[sys, FirstArgument[vectors]];
      If[parts === $Failed, $Failed, DeleteCases[scalar # & /@ parts, 0]],
    MatchQ[x, (KeyValuePattern[{"LeftPosition" -> _, "RightPosition" -> _}]?(RecordQ["PositionDifference"]))],
      parts = lcLinear[sys, #] & /@ ExpressionArguments[x];
      If[MemberQ[parts, $Failed], $Failed,
        DeleteCases[Merge[{ObjectPart[parts, 1], -# & /@ ObjectPart[parts, 2]}, Total], 0]],
    True, $Failed]
];

lcFixedComponent[sys_, v_, direction_] := If[ObjectPart[v, 2] === sys["Transverse"], 0,
  lcConstant[<|"Metric" -> sys["Space"], "LeftVector" -> direction, "RightVector" -> v|>]];

lcElementaryDot[sys_, "Lorentz", u_Integer, v_Integer] :=
  (lcA[u] lcC[v] + lcC[u] lcA[v])/sys["N"] + lcG @@ Sort[{u, v}];
lcElementaryDot[_, "Transverse", u_Integer, v_Integer] := lcGT @@ Sort[{u, v}];
lcElementaryDot[sys_, kind_, u_, v_Integer] := lcElementaryDot[sys, kind, v, u];
lcElementaryDot[_, "Lorentz", j_Integer, "N"] := lcA[j];
lcElementaryDot[_, "Lorentz", j_Integer, "NBar"] := lcC[j];
lcElementaryDot[sys_, "Lorentz", j_Integer, {"Vector", v_}] := lcE[v, j] +
  (lcA[j] lcFixedComponent[sys, v, sys["NBarVector"]] + lcC[j] lcFixedComponent[sys, v, sys["NVector"]])/sys["N"];
lcElementaryDot[_, "Transverse", _Integer, "N" | "NBar"] := 0;
lcElementaryDot[_, "Transverse", j_Integer, {"Vector", v_}] := lcET[v, j];
lcElementaryDot[sys_, "Lorentz", "N", "NBar"] := sys["N"];
lcElementaryDot[sys_, "Lorentz", "NBar", "N"] := sys["N"];
lcElementaryDot[_, _, "N" | "NBar", "N" | "NBar"] := 0;
lcElementaryDot[sys_, "Lorentz", "N", {"Vector", v_}] := lcFixedComponent[sys, v, sys["NVector"]];
lcElementaryDot[sys_, "Lorentz", "NBar", {"Vector", v_}] := lcFixedComponent[sys, v, sys["NBarVector"]];
lcElementaryDot[sys_, kind_, {"Vector", v_}, direction : ("N" | "NBar")] := lcElementaryDot[sys, kind, direction, {"Vector", v}];
lcElementaryDot[_, "Transverse", "N" | "NBar", {"Vector", _}] := 0;
lcElementaryDot[sys_, "Lorentz", {"Vector", v_}, {"Vector", w_}] := lcX @@ Sort[{v, w}] +
  (lcFixedComponent[sys, v, sys["NVector"]] lcFixedComponent[sys, w, sys["NBarVector"]] +
    lcFixedComponent[sys, v, sys["NBarVector"]] lcFixedComponent[sys, w, sys["NVector"]])/sys["N"];
lcElementaryDot[_, "Transverse", {"Vector", v_}, {"Vector", w_}] := lcXT @@ Sort[{v, w}];

(* regionIntegrandTerms temporarily memoizes lcDot, lcValue and lcRational
   over these values: one analysis meets the same products many times. *)
lcDot[sys_Association, space_, x_, y_] := lcDotValue[sys, space, x, y];
lcDotValue[sys_Association, space_, x_, y_] := Module[{kind, lx, ly},
  kind = Which[space === sys["Space"], "Lorentz", space === sys["Transverse"], "Transverse", True, None];
  If[kind === None, Return[$Failed]];
  lx = lcLinear[sys, x]; ly = lcLinear[sys, y];
  If[lx === $Failed || ly === $Failed, Return[$Failed]];
  Total[Flatten[Table[lx[u] ly[v] lcElementaryDot[sys, kind, u, v], {u, Keys[lx]}, {v, Keys[ly]}]]]
];

lcConstantQ[sys_Association, e_] := FreeQ[e, Alternatives @@ sys["Momenta"]];

lcConstant[(v_?ordinaryCoefficientQ)] := v;
lcConstant[(KeyValuePattern[{"ParameterID" -> _, "Declaration" -> data_Association}]?(RecordQ["ScalarParameter"]))] :=
  lcConstant[data["Expression"]];
lcConstant[Inactive[Total][l_List]] := Total[lcConstant /@ l];
lcConstant[Inactive[Apply][Times, l_List]] := Times @@ (lcConstant /@ l);
lcConstant[Inactive[Power][b_, e_]] := lcConstant[b]^lcConstant[e];
lcConstant[e_] := Inactive[Identity][e];

lcValue[sys_Association, e_] := lcValueValue[sys, e];
lcValueValue[sys_Association, e_] := Module[{parts, base},
  Which[
    MatchQ[e, (_?(RecordQ["ScalarProduct"]))],
      base = lcDot[sys, ObjectPart[e, 1], ObjectPart[e, 2], ObjectPart[e, 3]];
      If[base === $Failed && lcConstantQ[sys, e], lcConstant[e], base],
    lcConstantQ[sys, e], lcConstant[e],
    MatchQ[e, Inactive[Total][_List] | Inactive[Apply][Times, _List]],
      parts = lcValue[sys, #] & /@ ObjectPart[e, 1];
      If[MemberQ[parts, $Failed], $Failed, If[ExpressionForm[e] === "Sum", Total[parts], Times @@ parts]],
    MatchQ[e, Inactive[Power][_, _Integer]],
      base = lcValue[sys, ObjectPart[e, 1]];
      If[base === $Failed, $Failed, base^ObjectPart[e, 2]],
    True, $Failed]
];

lcRational[value_] := lcRationalValue[value];
lcRationalValue[value_] := With[{t = Together[value]}, {Expand[Numerator[t]], Expand[Denominator[t]]}];

(* The integrand as a sum of products, each split into its sorted
   nonordinary and ordinary factors with a multiplicity. A sum is distributed
   only when it is not one ordinary rational value, so polynomial numerators
   stay whole; equal products merge as they are formed. *)
lcTermProducts[sys_Association, e_] := Which[
  MatchQ[e, Inactive[Total][_List]] && lcValue[sys, e] === $Failed,
    Merge[lcTermProducts[sys, #] & /@ ObjectPart[e, 1], Total],
  MatchQ[e, Inactive[Apply][Times, _List]],
    Fold[Function[{left, right}, Merge[Flatten[Outer[
        {Sort[Join[ObjectPart[#1, 1, 1], ObjectPart[#2, 1, 1]]],
          Sort[Join[ObjectPart[#1, 1, 2], ObjectPart[#2, 1, 2]]]} -> ObjectPart[#1, 2] ObjectPart[#2, 2] &,
        Normal[left], Normal[right], 1], 1], Total]],
      <|{{}, {}} -> 1|>, lcTermProducts[sys, #] & /@ ObjectPart[e, 1]],
  lcValue[sys, e] === $Failed, <|{{e}, {}} -> 1|>,
  True, <|{{}, {e}} -> 1|>
];

(* Collect only ordinary coefficients of exactly identical nonordinary
   factors. In particular, different pole prescriptions remain different
   groups. This keeps a polynomial numerator whole before region expansion,
   including cancellations between its monomials. *)
lcTerms[sys_Association, e_] := Module[{groups},
  groups = GatherBy[Normal[lcTermProducts[sys, e]], ObjectPart[#, 1, 1] &];
  Map[Function[group, Append[ObjectPart[group, 1, 1, 1], Inactive[Total][Map[
    Function[term, With[{ordinary = ObjectPart[term, 1, 2], count = ObjectPart[term, 2]},
      Which[ordinary === {}, count, count === 1, Inactive[Apply][Times, ordinary],
        True, Inactive[Apply][Times, Prepend[ordinary, count]]]]], group]]]], groups]
];

lcSymbolQ[x_] := MatchQ[x, _lcA | _lcC | _lcG | _lcE | _lcGT | _lcET];
lcMomentaIn[sys_Association, e_] := Sort@DeleteDuplicates@Cases[e,
  k_ /; KeyExistsQ[sys["Index"], k] :> sys["Index"][k], {0, Infinity}, Heads -> True];

lcRecord[sys_Association, f_] := Module[{value, base, exponent, combination},
  Which[
    lcConstantQ[sys, f], <|"Kind" -> "Constant", "Source" -> f|>,
    (* A celestial kernel keeps its momenta until a region takes the
       direction of one of its points beyond the measured directions. *)
    RecordQ["CelestialKernel"][f],
      <|"Kind" -> "Unknown", "Momenta" -> lcMomentaIn[sys, f], "Source" -> f,
        "Directions" -> Map[# -> lcRational[lcValue[sys, measurementCelestialSquare[#, f["CelestialDirections"]]]] &,
          Complement[DeleteDuplicates[Flatten[Lookup[f["CelestialEdges"], "EdgePoints"], 1]], f["CelestialPoints"]]],
        "Reduce" -> Function[{far, rules, maps}, lcCelestialFar[sys, f, far, rules, maps]]|>,
    (* a kernel minus its local limits vanishes with a point far removed *)
    RecordQ["CelestialRemainder"][f],
      With[{kernel = f["CelestialRemainderOf"]},
        <|"Kind" -> "Unknown", "Momenta" -> lcMomentaIn[sys, f], "Source" -> f,
          "Directions" -> Map[# -> lcRational[lcValue[sys, measurementCelestialSquare[#, kernel["CelestialDirections"]]]] &,
            Complement[DeleteDuplicates[Flatten[Lookup[kernel["CelestialEdges"], "EdgePoints"], 1]], kernel["CelestialPoints"]]],
          "Reduce" -> Function[{far, rules, maps}, "Vanishing"]|>],
    MatchQ[f, (KeyValuePattern[{"Tensor" -> "DifferentialMomentumMeasure", "Indices" -> _, "Arguments" -> {_}, "Properties" -> _}]?(RecordQ["Tensor"]))], <|"Kind" -> "Measure", "Source" -> f|>,
    MatchQ[f, (KeyValuePattern[{"Momentum" -> _, "Mass" -> _, "Multiplicity" -> _Integer, "Prescription" -> _?(RecordQ["PolePrescription"])}]?(RecordQ["PropagatorDenominator"]))],
      value = lcValue[sys, Inactive[Total][{<|"Metric" -> sys["Space"], "LeftVector" -> ObjectPart[f, 1], "RightVector" -> ObjectPart[f, 1]|>,
        Inactive[Apply][Times, {(-1), Inactive[Power][ObjectPart[f, 2], (2)]}]}]];
      If[value === $Failed, lcRecord[sys, None, f],
        <|"Kind" -> "Denominator", "Rational" -> lcRational[value], "Power" -> ObjectPart[f, 3],
          "Prescription" -> ObjectPart[f, 4], "Source" -> f|>],
    MatchQ[f, Inactive[Power][(KeyValuePattern[{"Momentum" -> _, "Mass" -> _, "Multiplicity" -> _Integer, "Prescription" -> _?(RecordQ["PolePrescription"])}]?(RecordQ["PropagatorDenominator"])) |
        (KeyValuePattern[{"Base" -> _, "Multiplicity" -> _Integer, "Prescription" -> _?(RecordQ["PolePrescription"])}]?(RecordQ["ScalarPropagatorDenominator"])), _Integer]],
      With[{record = lcRecord[sys, ObjectPart[f, 1]], n = ObjectPart[f, 2]},
        If[record["Kind"] === "Denominator", Append[record, {"Power" -> n record["Power"], "Source" -> f}],
          lcRecord[sys, None, f]]],
    MatchQ[f, (KeyValuePattern[{"Base" -> _, "Multiplicity" -> _Integer, "Prescription" -> _?(RecordQ["PolePrescription"])}]?(RecordQ["ScalarPropagatorDenominator"]))],
      value = lcValue[sys, ObjectPart[f, 1]];
      If[value === $Failed, lcRecord[sys, None, f],
        <|"Kind" -> "Denominator", "Rational" -> lcRational[value], "Power" -> ObjectPart[f, 2],
          "Prescription" -> ObjectPart[f, 3], "Source" -> f|>],
    MatchQ[f, Inactive[Power][(KeyValuePattern[{"Tensor" -> "EikonalLinearDenominator", "Indices" -> _, "Arguments" -> {_, _, (_?(RecordQ["PolePrescription"]))}, "Properties" -> _}]?(RecordQ["Tensor"])), _Integer]],
      value = lcDot[sys, sys["Space"], ObjectPart[f, 1, 3, 1], ObjectPart[f, 1, 3, 2]];
      If[value === $Failed, lcRecord[sys, None, f],
        <|"Kind" -> "Denominator", "Rational" -> lcRational[value],
          "Power" -> -ObjectPart[f, 2], "Prescription" -> ObjectPart[f, 1, 3, 3], "Source" -> f|>],
    MatchQ[f, Inactive[Exp][_]],
      value = lcValue[sys, ObjectPart[f, 1]];
      If[value === $Failed, lcRecord[sys, None, f],
        <|"Kind" -> "Exp", "Rational" -> lcRational[value], "Source" -> f|>],
    MatchQ[f, (KeyValuePattern[{"OnShellMomentum" -> _, "Mass" -> _}]?(RecordQ["OnShellDelta"]))],
      value = lcValue[sys, Inactive[Total][{<|"Metric" -> sys["Space"], "LeftVector" -> ObjectPart[f, 1], "RightVector" -> ObjectPart[f, 1]|>,
        Inactive[Apply][Times, {(-1), Inactive[Power][ObjectPart[f, 2], (2)]}]}]];
      If[value === $Failed, lcRecord[sys, None, f],
        <|"Kind" -> "Delta", "Rational" -> lcRational[value], "Shell" -> ObjectPart[f, 1], "Source" -> f|>],
    MatchQ[f, Inactive[HeavisideTheta][_]],
      value = lcValue[sys, ObjectPart[f, 1]];
      If[value === $Failed, lcRecord[sys, None, f],
        <|"Kind" -> "Theta", "Rational" -> lcRational[value], "Source" -> f|>],
    MatchQ[f, (KeyValuePattern[{"PositiveEnergyVector" -> _}]?(RecordQ["PositiveEnergyTheta"]))], <|"Kind" -> "Theta", "Momentum" -> ObjectPart[f, 1], "Source" -> f|>,
    MatchQ[f, (KeyValuePattern[{"Mode" -> _, "Projection" -> (KeyValuePattern[{"ProjectionDirection" -> _}]?(RecordQ["CutStateLightConeProjection"])), "Target" -> _, "Momenta" -> _List}]?(RecordQ["CutStateConstraintDelta"]))],
      value = lcValue[sys, Inactive[Total][Prepend[
        Inactive[Apply][Times, {(-1), <|"Metric" -> sys["Space"], "LeftVector" -> ObjectPart[f, 2, 1], "RightVector" -> #|>}] & /@ ObjectPart[f, 4], ObjectPart[f, 3]]]];
      If[value === $Failed, lcRecord[sys, None, f],
        <|"Kind" -> "Delta", "Rational" -> lcRational[value], "Source" -> f|>],
    MatchQ[f, (KeyValuePattern[{"Mode" -> _, "Projection" -> <|"TransverseSpace" -> sys["Transverse"]|>, "Target" -> _, "Momenta" -> _List}]?(RecordQ["CutStateConstraintDelta"]))],
      combination = lcLinear[sys, Inactive[Total][Join[ObjectPart[f, 4],
        If[ObjectPart[f, 3] === 0, {}, {Inactive[Apply][Times, {-1, ObjectPart[f, 3]}]}]]]];
      If[combination === $Failed, lcRecord[sys, None, f],
        <|"Kind" -> "VectorDelta",
          "Coefficients" -> Table[Lookup[combination, j, 0], {j, Length[sys["Momenta"]]}],
          "Fixed" -> KeySelect[combination, MatchQ[#, {"Vector", _}] &],
          "Source" -> f|>],
    MatchQ[f, Inactive[DiracDelta][(KeyValuePattern[{"Tensor" -> "MomentumConstraint", "Indices" -> {}, "Arguments" -> {_},
        "Properties" -> KeyValuePattern["MomentumSpace" -> sys["Space"]]}]?(RecordQ["Tensor"]))]],
      (* d^D k = d(n.k) d(nbar.k) d^dT k_perp / |n.nbar|. *)
      combination = ObjectPart[f, 1, 3, 1];
      Prepend[lcRecord[sys, <|"Mode" -> None, "Projection" -> #, "Target" -> 0,
          "Momenta" -> {combination}|>] & /@ {
          <|"ProjectionDirection" -> sys["NVector"]|>, <|"ProjectionDirection" -> sys["NBarVector"]|>,
          <|"TransverseSpace" -> sys["Transverse"]|>},
        <|"Kind" -> "Constant", "Source" -> Inactive[Abs][lcOrdinaryIR[sys, sys["N"]]]|>],
    MatchQ[f, Inactive[DiracDelta][_]],
      value = lcValue[sys, ObjectPart[f, 1]];
      If[value === $Failed, lcRecord[sys, None, f],
        <|"Kind" -> "Delta", "Rational" -> lcRational[value], "Source" -> f|>],
    MatchQ[f, Inactive[Power][_, _]] && lcConstantQ[sys, ObjectPart[f, 2]],
      base = lcValue[sys, ObjectPart[f, 1]]; exponent = lcConstant[ObjectPart[f, 2]];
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

(* The records of one product of factors. Start with the timelike energy
   direction n+nbar, then take its leading polynomial under the supplied
   parent scaling. Subsequent region maps are relative to that parent;
   applying them to a subleading parent energy component would spuriously
   promote it. On the original massless shell this leading future null
   projection selects the same energy sheet. OnShell keeps the momentum,
   n.K, nbar.K and its exact shell for the homogeneity test. *)
lcRecords[sys_Association, factors_List, parentRules_] := Module[{records, shells},
  records = Flatten[lcRecord[sys, #] & /@ factors, 1];
  shells = Association@Cases[records, r_ /; KeyExistsQ[r, "Shell"] && MatchQ[r["Source"], (KeyValuePattern[{"OnShellMomentum" -> _, "Mass" -> 0}]?(RecordQ["OnShellDelta"]))] :> (r["Shell"] -> r["Rational"])];
  Map[Function[record, If[record["Kind"] =!= "Theta" || !KeyExistsQ[record, "Momentum"], record,
    If[KeyExistsQ[shells, record["Momentum"]],
      With[{n = lcDot[sys, sys["Space"], sys["NVector"], record["Momentum"]],
          nb = lcDot[sys, sys["Space"], sys["NBarVector"], record["Momentum"]]},
        <|"Kind" -> "Theta", "Rational" -> Last[lcLeadingRational[lcRational[n + nb], parentRules]],
          "OnShell" -> {record["Momentum"], lcRational[n], lcRational[nb], shells[record["Momentum"]]},
          "Source" -> record["Source"]|>],
      lcRecord[sys, None, record["Source"]]]]], records]
];

(* {A+, A-, AT}: the component maps of k -> M^-1 Lambda M k. *)
lcMatrixInverse[matrix_?MatrixQ] := Inverse[matrix];
lcScalingMaps[matrix_?MatrixQ, weights_List] := lcScalingMapsValue[matrix, weights];
lcScalingMapsValue[matrix_?MatrixQ, weights_List] := With[{inverse = lcMatrixInverse[matrix]},
  Table[inverse . DiagonalMatrix[lcLambda^ObjectPart[weights, All, c]] . matrix, {c, 3}]];

lcScalingRules[m_Integer, maps_List] := lcScalingRulesValue[m, maps];
(* Sums run over the nonzero entries of each row only. *)
lcScalingRulesValue[m_Integer, {ap_, am_, at_}] := Module[{support},
  support = Table[Select[Range[m], ObjectPart[at, j, #] =!= 0 &], {j, m}];
  Dispatch[Join[
    Table[lcA[j] -> Expand[Sum[ObjectPart[ap, j, l] lcA[l], {l, Select[Range[m], ObjectPart[ap, j, #] =!= 0 &]}]], {j, m}],
    Table[lcC[j] -> Expand[Sum[ObjectPart[am, j, l] lcC[l], {l, Select[Range[m], ObjectPart[am, j, #] =!= 0 &]}]], {j, m}],
    Flatten[Table[lcG[i, j] -> Expand[Sum[ObjectPart[at, i, l] ObjectPart[at, j, l2] lcG @@ Sort[{l, l2}],
      {l, ObjectPart[support, i]}, {l2, ObjectPart[support, j]}]], {i, m}, {j, m}]],
    Flatten[Table[lcGT[i, j] -> Expand[Sum[ObjectPart[at, i, l] ObjectPart[at, j, l2] lcGT @@ Sort[{l, l2}],
      {l, ObjectPart[support, i]}, {l2, ObjectPart[support, j]}]], {i, m}, {j, m}]],
    {lcE[v_, j_] :> Sum[ObjectPart[at, j, l] lcE[v, l], {l, m}],
     lcET[v_, j_] :> Sum[ObjectPart[at, j, l] lcET[v, l], {l, m}]}]]];

lcDiagonalScalingWeights[m_Integer, maps_List] := lcDiagonalScalingWeightsValue[m, maps];
lcDiagonalScalingWeightsValue[m_Integer, maps_List] := Module[{ws},
  If[! AllTrue[maps, DiagonalMatrixQ], Return[None]];
  ws = Table[
    With[{entry = ObjectPart[maps, c, j, j]},
      With[{e = Exponent[entry, lcLambda]},
        If[NumericQ[e] && SameQ[entry, lcLambda^e], e, Return[None, Module]]]],
    {c, 3}, {j, m}];
  ws
];

lcLeadingMapsInfo[m_Integer, maps_List] := lcLeadingMapsInfoValue[m, maps];
lcLeadingMapsInfoValue[m_Integer, {ap_, am_, at_}] := Module[{aMin, aLead, cMin, cLead, eMin, eLead, leadRules},
  aMin = Table[With[{row = DeleteCases[ObjectPart[ap, j], 0]}, If[row === {}, Return[None, Module], Min[lcLowest /@ row]]], {j, m}];
  cMin = Table[With[{row = DeleteCases[ObjectPart[am, j], 0]}, If[row === {}, Return[None, Module], Min[lcLowest /@ row]]], {j, m}];
  eMin = Table[With[{row = DeleteCases[ObjectPart[at, j], 0]}, If[row === {}, Return[None, Module], Min[lcLowest /@ row]]], {j, m}];
  aLead = Table[Sum[Coefficient[ObjectPart[ap, j, l], lcLambda, ObjectPart[aMin, j]] lcA[l], {l, m}], {j, m}];
  cLead = Table[Sum[Coefficient[ObjectPart[am, j, l], lcLambda, ObjectPart[cMin, j]] lcC[l], {l, m}], {j, m}];
  eLead = Table[Coefficient[ObjectPart[at, j, l], lcLambda, ObjectPart[eMin, j]], {j, m}, {l, m}];
  leadRules = Dispatch[Join[
    Table[lcA[j] -> ObjectPart[aLead, j], {j, m}],
    Table[lcC[j] -> ObjectPart[cLead, j], {j, m}],
    Flatten[Table[lcG[i, j] -> Expand[Sum[ObjectPart[eLead, i, l] ObjectPart[eLead, j, l2] lcG @@ Sort[{l, l2}], {l, m}, {l2, m}]], {i, m}, {j, m}]],
    Flatten[Table[lcGT[i, j] -> Expand[Sum[ObjectPart[eLead, i, l] ObjectPart[eLead, j, l2] lcGT @@ Sort[{l, l2}], {l, m}, {l2, m}]], {i, m}, {j, m}]],
    {lcE[v_, j_] :> Sum[ObjectPart[eLead, j, l] lcE[v, l], {l, m}],
     lcET[v_, j_] :> Sum[ObjectPart[eLead, j, l] lcET[v, l], {l, m}]}]];
  {aMin, cMin, eMin, leadRules}
];

lcPolyMonomialData[p_] := lcPolyMonomialDataValue[p];
lcPolyMonomialDataValue[p_] := Module[{vars, cr},
  If[p === 0, Return[None]];
  vars = Union[Cases[p, _?lcSymbolQ, {0, Infinity}]];
  If[vars === {}, Return[With[{q = Expand[p]}, If[q === 0, None, {"Constant", q}]]]];
  If[! PolynomialQ[p, vars], Return[$Failed]];
  cr = CoefficientRules[p, vars];
  If[cr === {}, Return[None]];
  {"Poly", vars, Keys[cr], cr}
];

lcLowest[p_] := Min[Exponent[p, lcLambda, List]];

(* The leading Laurent coefficient of an expanded polynomial in lambda. *)
lcLeadingPolynomial[p_, rules_] := Module[{scaled, e},
  If[FreeQ[p, _?lcSymbolQ],
    scaled = Expand[p];
    Return[If[scaled === 0, None, {0, scaled}]]];
  scaled = Expand[p /. rules];
  If[scaled === 0, Return[None]];
  e = lcLowest[scaled];
  {e, Coefficient[scaled, lcLambda, e]}
];

lcLeadingPolynomialDiag[p_, {wp_List, wm_List, wt_List}] := Module[{data, vars, exps, cr, varW, monW, e, res},
  data = lcPolyMonomialData[p];
  Which[
    data === None, None,
    data === $Failed, $Failed,
    ObjectPart[data, 1] === "Constant", {0, ObjectPart[data, 2]},
    True,
      vars = ObjectPart[data, 2];
      exps = ObjectPart[data, 3];
      cr = ObjectPart[data, 4];
      varW = Replace[vars, {
        lcA[l_] :> ObjectPart[wp, l], lcC[l_] :> ObjectPart[wm, l],
        (lcG | lcGT)[l_, l2_] :> ObjectPart[wt, l] + ObjectPart[wt, l2],
        (lcE | lcET)[_, l_] :> ObjectPart[wt, l]}, {1}];
      monW = exps . varW;
      e = Min[monW];
      res = Expand[FromCoefficientRules[Pick[cr, monW, e], vars]];
      If[res === 0, $Failed, {e, res}]]
];

lcLeadingPolynomialFast[p_, rules_, {aMin_List, cMin_List, eMin_List, leadRules_}] := Module[
  {data, vars, exps, cr, varW, monW, e0, p0, res},
  If[Head[p] =!= Plus, Return[lcLeadingPolynomial[p, rules]]];
  data = lcPolyMonomialData[p];
  Which[
    data === None, None,
    data === $Failed, lcLeadingPolynomial[p, rules],
    ObjectPart[data, 1] === "Constant", {0, ObjectPart[data, 2]},
    True,
      vars = ObjectPart[data, 2]; exps = ObjectPart[data, 3]; cr = ObjectPart[data, 4];
      varW = Replace[vars, {
        lcA[l_] :> ObjectPart[aMin, l], lcC[l_] :> ObjectPart[cMin, l],
        (lcG | lcGT)[l_, l2_] :> ObjectPart[eMin, l] + ObjectPart[eMin, l2],
        (lcE | lcET)[_, l_] :> ObjectPart[eMin, l]}, {1}];
      monW = exps . varW;
      e0 = Min[monW];
      p0 = FromCoefficientRules[Pick[cr, monW, e0], vars];
      res = Expand[p0 /. leadRules];
      If[res === 0, lcLeadingPolynomial[p, rules], {e0, res}]]
];

lcLeadingRational[rat_, rules_] := lcLeadingRationalValue[rat, rules];
lcLeadingRationalValue[{num_, den_}, rules_] := Module[{n, d},
  n = lcLeadingPolynomial[num, rules];
  If[n === None, Return[None]];
  d = lcLeadingPolynomial[den, rules];
  {ObjectPart[n, 1] - ObjectPart[d, 1], {ObjectPart[n, 2], ObjectPart[d, 2]}}
];
lcLeadingRationalDiag[rat_, diagW_List] := lcLeadingRationalDiagValue[rat, diagW];
lcLeadingRationalDiagValue[{num_, den_}, diagW_List] := Module[{n, d},
  n = lcLeadingPolynomialDiag[num, diagW];
  If[n === None, Return[None]];
  If[n === $Failed, Return[$Failed]];
  d = lcLeadingPolynomialDiag[den, diagW];
  If[d === $Failed, Return[$Failed]];
  {ObjectPart[n, 1] - ObjectPart[d, 1], {ObjectPart[n, 2], ObjectPart[d, 2]}}
];
lcLeadingRationalMaps[rat_, maps_List] := lcLeadingRationalMapsValue[rat, maps];
lcLeadingRationalMapsValue[{num_, den_}, maps_List] := Module[{m = Length[First[maps]], diagW, res, rules, info, n, d},
  diagW = lcDiagonalScalingWeights[m, maps];
  If[diagW =!= None,
    res = lcLeadingRationalDiag[{num, den}, diagW];
    If[res =!= $Failed, Return[res]]];
  rules = lcScalingRules[m, maps];
  If[Head[num] === Plus || Head[den] === Plus,
    info = lcLeadingMapsInfo[m, maps];
    If[info =!= None,
      n = lcLeadingPolynomialFast[num, rules, info];
      If[n === None, Return[None]];
      d = lcLeadingPolynomialFast[den, rules, info];
      Return[{ObjectPart[n, 1] - ObjectPart[d, 1], {ObjectPart[n, 2], ObjectPart[d, 2]}}]]];
  lcLeadingRationalValue[{num, den}, rules]
];

(* A transformed factor can become a product. Keep its parent slot for IR
   reconstruction, but expose all children to subsequent scaling and
   scalelessness decisions. *)
lcRecordFactors[records_List] := Join @@ Map[
  If[#["Kind"] === "Product", lcRecordFactors[#["Factors"]], {#}] &, records];

lcLeadingProduct[records_List, rules_, maps_, d_] := Module[{leading},
  leading = lcLeadingRecord[#, rules, maps, d] & /@ records;
  Which[
    AnyTrue[leading, FailureQ], SelectFirst[leading, FailureQ],
    MemberQ[leading, "Empty" | "Vanishing"], "Vanishing",
    True, {Total[First /@ leading], <|"Kind" -> "Product", "Factors" -> (Last /@ leading)|>}]
];

(* Algebraic region coefficients. Fourier kernels remain exact: a pointwise
   Taylor expansion of a phase does not establish an expansion of its integral.
   Delta support is carried into the subsequent complete-integrand calculation. *)
lcLeadingRecord[record_Association, rules_, maps_, transverseDimension_] := Module[
  {lead, coefficients, e, kind = record["Kind"], fixed},
  Switch[kind,
    "Product", lcLeadingProduct[record["Factors"], rules, maps, transverseDimension],
    "Constant" | "Measure", {0, record},
    "Value",
      lead = lcLeadingRationalMaps[record["Rational"], maps];
      If[lead === None, "Vanishing", {ObjectPart[lead, 1], <|"Kind" -> "Value", "Rational" -> ObjectPart[lead, 2]|>}],
    "Denominator",
      lead = lcLeadingRationalMaps[record["Rational"], maps];
      If[lead === None, Failure["SingularRegionDenominator", <|"Factor" -> record["Source"]|>],
        {-record["Power"] ObjectPart[lead, 1], Append[record, "Rational" -> ObjectPart[lead, 2]]}],
    "Power",
      lead = lcLeadingRationalMaps[record["Rational"], maps];
      If[lead === None, Failure["SingularRegionPowerBase", <|"Factor" -> record["Source"]|>],
        {record["Exponent"] ObjectPart[lead, 1], Append[record, "Rational" -> ObjectPart[lead, 2]]}],
    "Exp", {0, record},
    "Delta",
      lead = lcLeadingRationalMaps[record["Rational"], maps];
      Which[
        lead === None, Failure["VanishingRegionDeltaArgument", <|"Factor" -> record["Source"]|>],
        NumberQ[ObjectPart[lead, 2, 1]/ObjectPart[lead, 2, 2]], "Empty",
        True, {-ObjectPart[lead, 1], Append[record, "Rational" -> ObjectPart[lead, 2]]}],
    "VectorDelta",
      coefficients = Expand[record["Coefficients"] . ObjectPart[maps, 3]];
      e = Min[Join[lcLowest /@ DeleteCases[coefficients, 0], If[record["Fixed"] === <||>, {}, {0}]]];
      If[e === Infinity, Return[Failure["VanishingRegionDeltaArgument", <|"Factor" -> record["Source"]|>]]];
      coefficients = Coefficient[#, lcLambda, e] & /@ coefficients;
      {-transverseDimension e, Append[record, {"Coefficients" -> coefficients,
        "Fixed" -> If[e === 0, record["Fixed"], <||>]}]},
    "Theta",
      lead = lcLeadingRationalMaps[record["Rational"], maps];
      If[lead === None, Return[Failure["UndecidedRegionTheta", <|"Factor" -> record["Source"]|>]]];
      (* lambda is positive. Its leading power does not change the sign;
         a numerical leading argument settles the whole open region. *)
      With[{argument = ObjectPart[lead, 2, 1]/ObjectPart[lead, 2, 2]},
        Which[
          NumberQ[argument] && TrueQ[argument < 0], "Empty",
          NumberQ[argument] && TrueQ[argument > 0], {0, <|"Kind" -> "Constant", "Source" -> 1|>},
          True, {0, Append[record, "Rational" -> ObjectPart[lead, 2]]}]],
    "Unknown",
      fixed = AllTrue[record["Momenta"], Function[j, AllTrue[maps, ObjectPart[#, j] === UnitVector[Length[#], j] &]]];
      Which[
        fixed, {0, record},
        KeyExistsQ[record, "Directions"],
          With[{far = Cases[record["Directions"], Verbatim[Rule][point_, rational_] /;
              ObjectPart[lcLeadingRational[rational, rules], 1] < 0 :> point]},
            If[far === {}, Failure["UnexpandedRegionFactor", <|"Factor" -> record["Source"]|>],
              record["Reduce"][far, rules, maps]]],
        True, Failure["UnexpandedRegionFactor", <|"Factor" -> record["Source"]|>]]
  ]
];

(* Take the same graph limit used by measurement compilation. Removed-edge
   powers, convolution coefficients and Fourier normalization all survive.
   A remaining multi-point graph is exact in the retained directions. *)
lcCelestialFar[sys_Association, f_, far_List, rules_, maps_] := Module[
  {rows = Map[Append[#["EdgePoints"], #["EdgeExponent"]] &, f["CelestialEdges"]], reduced,
   value, factors, records},
  reduced = celestialFarPoints[rows, far];
  value = measurementCelestialReduced[f, reduced["Edges"]];
  If[value === 0, Return["Vanishing"]];
  factors = flattenIRProductFactors[Join[
    measurementCelestialConstants[reduced["Constants"], f["CelestialDirections"]], {value}]];
  records = lcRecord[sys, #] & /@ factors;
  lcLeadingProduct[records, rules, maps, sys["TransverseDimension"]]
];

(* Whether the leading positive-energy conditions theta(L_i) > 0 with
   homogeneous linear L_i in the n.k components can hold together. By Gordan's
   theorem they cannot iff a nonnegative, nonzero combination of the L_i
   vanishes. Conditions of another form are not used. *)
lcThetaSupportQ[forms_List] := lcThetaSupportQValue[forms];
lcThetaSupportQValue[forms_List] := Module[{linear, variables, coefficients, y},
  linear = Select[Expand[forms], Function[f, Module[{v = Union[Cases[f, _lcA | _lcC, {0, Infinity}]]},
    v =!= {} && FreeQ[f, s_?lcSymbolQ /; ! MatchQ[s, _lcA | _lcC]] && PolynomialQ[f, v] &&
      Max[Exponent[f, v]] === 1 && (f /. Thread[v -> 0]) === 0 &&
      AllTrue[Coefficient[f, #] & /@ v, NumericQ]]]];
  If[Length[linear] < 2, Return[True]];
  variables = Union[Cases[linear, _lcA | _lcC, {0, Infinity}]];
  coefficients = Table[Coefficient[f, v], {f, linear}, {v, variables}];
  y = Table[executionSymbol["gordan"], Length[linear]];
  FindInstance[And @@ Thread[y >= 0] && Total[y] == 1 && And @@ Thread[y . coefficients == 0], y] === {}
];

(* Expand the algebraic density of a whole region term, retaining its exact
   Fourier kernel. Test the inexpensive support records before denominators.
   Power is the algebraic degree, including the measure Jacobian; it is not a
   selection rule or the asymptotic degree of the oscillatory integral.
   lead gives the leading term of one record under the scaling maps. *)
lcRegionCheapSupport[cheapRecords_List, maps_List, transverseDimension_] :=
  lcRegionCheapSupportValue[cheapRecords, maps, transverseDimension];
lcRegionCheapSupportValue[cheapRecords_List, maps_List, transverseDimension_] := Module[
  {rules = lcScalingRules[Length[First[maps]], maps], res},
  res = lcLeadingRecord[#, rules, maps, transverseDimension] & /@ cheapRecords;
  If[AnyTrue[res, FailureQ], Return[SelectFirst[res, FailureQ]]];
  If[MemberQ[res, "Empty" | "Vanishing"], Return[<|"Outcome" -> "EmptySupport"|>]];
  If[! lcThetaSupportQ[Cases[res, {_, r_Association /; r["Kind"] === "Theta"} :>
      ObjectPart[r["Rational"], 1]/ObjectPart[r["Rational"], 2]]],
    Return[<|"Outcome" -> "EmptySupport"|>]];
  res
];

lcRegionDenominatorLeading[denomRecords_List, maps_List, transverseDimension_] :=
  lcRegionDenominatorLeadingValue[denomRecords, maps, transverseDimension];
lcRegionDenominatorLeadingValue[denomRecords_List, maps_List, transverseDimension_] := Module[
  {rules = lcScalingRules[Length[First[maps]], maps], res},
  res = lcLeadingRecord[#, rules, maps, transverseDimension] & /@ denomRecords;
  If[AnyTrue[res, FailureQ], Return[SelectFirst[res, FailureQ]]];
  If[MemberQ[res, "Vanishing"], Return[<|"Outcome" -> "EmptySupport"|>]];
  res
];

lcRegionLeading[records_List,matrix_?MatrixQ,weights_List,transverseDimension_,lead_:lcLeadingRecord] := Module[
  {maps,rules,m=Length[matrix],kinds,cheapPos={},denomPos={},valuePos={},cheapRes,denomRes,results,jacobian},
  maps=lcScalingMaps[matrix,weights];
  rules=lcScalingRules[m,maps];
  jacobian=Total[ObjectPart[weights, All, 1]+ObjectPart[weights, All, 2]+transverseDimension ObjectPart[weights, All, 3]];
  kinds=Lookup[records,"Kind"];
  Do[Switch[ObjectPart[kinds, i],
    "Value", AppendTo[valuePos, i],
    "Denominator", AppendTo[denomPos, i],
    _, AppendTo[cheapPos, i]], {i, Length[kinds]}];
  cheapRes=lcRegionCheapSupport[ObjectPart[records, cheapPos],maps,transverseDimension];
  If[FailureQ[cheapRes] || AssociationQ[cheapRes],Return[cheapRes]];
  denomRes=lcRegionDenominatorLeading[ObjectPart[records, denomPos],maps,transverseDimension];
  If[FailureQ[denomRes] || AssociationQ[denomRes],Return[denomRes]];
  results=ConstantArray[None,Length[records]];
  Do[results[[ObjectPart[cheapPos, i]]]=ObjectPart[cheapRes, i],{i,Length[cheapPos]}];
  Do[results[[ObjectPart[denomPos, i]]]=ObjectPart[denomRes, i],{i,Length[denomPos]}];
  Do[
    With[{v=lead[ObjectPart[records, i],rules,maps,transverseDimension]},
      If[FailureQ[v],Return[v,Module]];
      If[v==="Vanishing",Return[<|"Outcome"->"EmptySupport"|>,Module]];
      results[[i]]=v],
    {i,valuePos}];
  <|"Outcome"->"Leading","Power"->jacobian+Total[FirstArgument/@results],"Records"->(Last/@results)|>
];

(* Algebraic leading coefficients are homogeneous under the map that produced
   them. Their degree is also the degree of the full density only when its
   exact kernels are invariant under that same map. In particular, a Fourier
   phase with nonzero scaling weight prevents this conclusion. *)
lcExactKernelInvariantQ[record_Association, rules_, maps_] := Switch[record["Kind"],
  "Product", AllTrue[record["Factors"], lcExactKernelInvariantQ[#, rules, maps] &],
  "Exp", With[{r = record["Rational"]},
    Together[(r[[1]] /. rules) r[[2]] - r[[1]] (r[[2]] /. rules)] === 0],
  "Unknown", AllTrue[record["Momenta"],
    Function[j, AllTrue[maps, #[[j]] === UnitVector[Length[#], j] &]]],
  _, True
];

(* Records in the basis q = M k. The component symbols keep their heads and
   now refer to the q momenta. *)
lcChangeBasisRational[rat_, matrix_?MatrixQ] := lcChangeBasisRationalValue[rat, matrix];
lcChangeBasisRationalValue[rat_, matrix_?MatrixQ] := Module[
  {inverse = lcMatrixInverse[matrix], rules, sub},
  rules = lcScalingRules[Length[matrix], {inverse, inverse, inverse}];
  sub = rat /. rules;
  If[SameQ[sub, rat], rat,
    If[ObjectPart[sub, 2] === 1 && FreeQ[ObjectPart[sub, 1], Power[_, Except[_Integer?NonNegative]] | _Rational | _Complex],
      {Expand[ObjectPart[sub, 1]], 1},
      lcRational[ObjectPart[sub, 1]/ObjectPart[sub, 2]]]]
];
lcChangeBasisRecord[record_Association, matrix_?MatrixQ] := lcChangeBasisRecordValue[record, matrix];
lcChangeBasisRecordValue[record_Association, matrix_?MatrixQ] := Module[{inverse = lcMatrixInverse[matrix], rules, sub, rat},
  Switch[record["Kind"],
    "Constant" | "Measure", record,
    "VectorDelta", Append[record, "Coefficients" -> record["Coefficients"] . inverse],
    "Unknown", Append[record, "Momenta" -> Union @@ (Flatten[Position[ObjectPart[inverse, #], x_ /; x =!= 0, {1},
      Heads -> False]] & /@ record["Momenta"])],
    "Value",
      rat = record["Rational"];
      rules = lcScalingRules[Length[matrix], {inverse, inverse, inverse}];
      sub = rat /. rules;
      <|"Kind" -> "Value", "Rational" -> Which[
        SameQ[sub, rat], rat,
        ObjectPart[sub, 2] =!= 0 && FreeQ[sub, Power[_Plus, Except[_Integer?NonNegative]] | Power[b_ /; ! FreeQ[b, _?lcSymbolQ], Except[_Integer?NonNegative]]],
          {Expand[ObjectPart[sub, 1]], Expand[ObjectPart[sub, 2]]},
        True, lcRational[ObjectPart[sub, 1]/ObjectPart[sub, 2]]]|>,
    _,
      Module[{r = record},
        If[KeyExistsQ[r, "Rational"], r["Rational"] = lcChangeBasisRational[r["Rational"], matrix]];
        If[KeyExistsQ[r, "OnShell"], r["OnShell"] = MapAt[lcChangeBasisRational[#, matrix] &, r["OnShell"], {{2}, {3}, {4}}]];
        r]]
];
lcChangeBasis[records_List, matrix_?MatrixQ] := With[{factors = lcRecordFactors[records]},
  If[matrix === IdentityMatrix[Length[matrix]],
    Map[If[#["Kind"] === "Value", <|"Kind" -> "Value", "Rational" -> #["Rational"]|>, #] &, factors],
    lcChangeBasisRecord[#, matrix] & /@ factors]];

lcSubstitute[records_List, rules_] := With[{
    substitute = Function[rat, With[{sub = rat /. rules},
      If[SameQ[sub, rat], rat,
        If[ObjectPart[sub, 2] === 1 && FreeQ[ObjectPart[sub, 1], Power[_, Except[_Integer?NonNegative]] | _Rational | _Complex],
          {Expand[ObjectPart[sub, 1]], 1},
          lcRational[ObjectPart[sub, 1]/ObjectPart[sub, 2]]]]]]},
  Map[Function[record, Module[{r = record},
    If[KeyExistsQ[r, "Rational"], r["Rational"] = substitute[r["Rational"]]];
    If[KeyExistsQ[r, "OnShell"], r["OnShell"] = MapAt[substitute, r["OnShell"], {{2}, {3}, {4}}]];
    r]], records]];

(* k_j0 transverse = sum_j r_j k_j transverse, on the support of a transverse delta. *)
lcTransverseRules[j0_Integer, r_Association] := With[{others = Keys[r]}, {
  (h : lcG | lcGT)[j0, j0] :> Sum[r[j] r[l] h @@ Sort[{j, l}], {j, others}, {l, others}],
  (h : lcG | lcGT)[a_, b_] /; a === j0 || b === j0 :>
    With[{i = If[a === j0, b, a]}, Sum[r[j] h @@ Sort[{j, i}], {j, others}]],
  (h : lcE | lcET)[v_, j0] :> Sum[r[j] h[v, j], {j, others}]}];

(* Homogeneous transverse constraints and scalar constraints linear in one
   component with a constant coefficient are
   integrated out: the component is replaced on the support in every other
   record, and that delta and that component integration both disappear,
   leaving a constant Jacobian. Affine transverse constraints remain explicit
   in the homogeneity equations. Components of momenta in unknown records are
   not replaced. Returns {records, eliminated {component, momentum}}, with
   components 1 (n.k), 2 (nbar.k) and 3 (transverse k). *)
lcEliminate[records_List] := Module[
  {current = records, eliminated = {}, blocked, found, record, p, symbol, c, j0, r},
  blocked = Union @@ Lookup[Select[records, #["Kind"] === "Unknown" &], "Momenta", {}];
  While[True,
    found = None;
    Do[record = ObjectPart[current, i];
      Which[
        record["Kind"] === "Delta" && FreeQ[ObjectPart[record["Rational"], 2], _?lcSymbolQ],
          p = ObjectPart[record["Rational"], 1];
          symbol = SelectFirst[Union[Cases[p, _lcA | _lcC, {0, Infinity}]],
            ! MemberQ[blocked, FirstArgument[#]] && Exponent[p, #] === 1 && NumberQ[Coefficient[p, #]] &, None];
          If[symbol =!= None, found = {i, symbol}; Break[]],
        record["Kind"] === "VectorDelta" && record["Fixed"] === <||>,
          c = record["Coefficients"];
          j0 = SelectFirst[Range[Length[c]], ObjectPart[c, #] =!= 0 && NumericQ[ObjectPart[c, #]] && ! MemberQ[blocked, #] &, None];
          If[j0 =!= None, found = {i, j0}; Break[]]],
      {i, Length[current]}];
    If[found === None, Break[]];
    record = ObjectPart[current, ObjectPart[found, 1]];
    current = Delete[current, ObjectPart[found, 1]];
    If[record["Kind"] === "Delta",
      symbol = ObjectPart[found, 2]; p = ObjectPart[record["Rational"], 1];
      current = lcSubstitute[current, {symbol -> Expand[symbol - p/Coefficient[p, symbol]]}];
      AppendTo[eliminated, {If[Head[symbol] === lcA, 1, 2], FirstArgument[symbol]}],
      j0 = ObjectPart[found, 2]; c = record["Coefficients"];
      r = Association[# -> -ObjectPart[c, #]/ObjectPart[c, j0] & /@ DeleteCases[Range[Length[c]], j0]];
      current = lcSubstitute[current, lcTransverseRules[j0, r]];
      current = Map[If[#["Kind"] =!= "VectorDelta", #, With[{v = #["Coefficients"]},
        Append[#, "Coefficients" -> ReplaceObjectPart[v + ObjectPart[v, j0] Lookup[r, Range[Length[v]], 0], j0 -> 0]]]] &, current];
      AppendTo[eliminated, {3, j0}]]];
  {current, eliminated}
];

lcMonomialWeight[exponents_List, variables_List, u_] := Total[MapThread[#1 Replace[#2, {
    lcA[l_] :> u[l, 1], lcC[l_] :> u[l, 2],
    (lcG | lcGT)[l_, l2_] :> u[l, 3] + u[l2, 3], (lcE | lcET)[_, l_] :> u[l, 3]}] &,
  {exponents, variables}]];

(* {weight, equations} of a polynomial: every monomial carries one weight. *)
lcPolynomialWeight[p_, u_] := lcPolynomialWeightValue[p, u];
lcPolynomialWeightValue[p_, u_] := Module[{q = Expand[p], variables, monomials, varWeights, weights},
  If[q === 0, Return[{0, {}}]];
  variables = Union[Cases[q, _?lcSymbolQ, {0, Infinity}]];
  If[variables === {}, Return[{0, {}}]];
  monomials = Keys[CoefficientRules[q, variables]];
  varWeights = Replace[variables, {
    lcA[l_] :> u[l, 1], lcC[l_] :> u[l, 2],
    (lcG | lcGT)[l_, l2_] :> u[l, 3] + u[l2, 3], (lcE | lcET)[_, l_] :> u[l, 3]}, {1}];
  weights = monomials . varWeights;
  {FirstArgument[weights], (# - FirstArgument[weights] == 0) & /@ Rest[weights]}
];

(* On the exact massless shell of K, n.K nbar.K = |K_perp|^2 >= 0, so
   theta(a n.K + b nbar.K) with numbers a, b >= 0 is unchanged by every
   positive scaling of n.K and nbar.K, including where one of them is zero.
   Such a theta only requires n.K and nbar.K to scale; after an expansion of
   the shell it keeps its own polynomial. *)
lcShellTheta[record_Association, records_List] := Module[{k, n, nb, shell, p, a, b},
  If[record["Kind"] =!= "Theta" || ! KeyExistsQ[record, "OnShell"], Return[{record}]];
  {k, n, nb, shell} = record["OnShell"];
  If[! AnyTrue[records, #["Kind"] === "Delta" && Lookup[#, "Shell", None] === k &&
      Together[ObjectPart[#["Rational"], 1]/ObjectPart[#["Rational"], 2] - ObjectPart[shell, 1]/ObjectPart[shell, 2]] === 0 &],
    Return[{record}]];
  {p, n, nb} = Together[ObjectPart[#, 1]/ObjectPart[#, 2]] & /@ {record["Rational"], n, nb};
  If[n === 0 || nb === 0, Return[{record}]];
  a = Together[(p /. _lcC -> 0)/n]; b = Together[(p /. _lcA -> 0)/nb];
  If[NumericQ[a] && NumericQ[b] && a >= 0 && b >= 0 && a + b > 0 && Together[p - a n - b nb] === 0,
    Append[record, "Rational" -> lcRational[#]] & /@ {n, nb}, {record}]
];

(* A scaling of the m momenta of the records' own basis under which the
   term, after its linear constraints are integrated out, is exactly
   homogeneous with a degree that does not vanish identically; or None. *)
lcEliminateTemplate[template_List] := lcEliminateTemplateValue[template];
lcEliminateTemplateValue[template_List] := Module[
  {current = Join @@ (lcShellTheta[#, template] & /@ template), eliminated = {}, subRules = {},
   blocked, found, record, p, symbol, c, j0, r, rule},
  blocked = Union @@ Lookup[Select[template, #["Kind"] === "Unknown" &], "Momenta", {}];
  While[True,
    found = None;
    Do[record = ObjectPart[current, i];
      Which[
        record["Kind"] === "Delta" && FreeQ[ObjectPart[record["Rational"], 2], _?lcSymbolQ],
          p = ObjectPart[record["Rational"], 1];
          symbol = SelectFirst[Union[Cases[p, _lcA | _lcC, {0, Infinity}]],
            ! MemberQ[blocked, FirstArgument[#]] && Exponent[p, #] === 1 && NumberQ[Coefficient[p, #]] &, None];
          If[symbol =!= None, found = {i, symbol}; Break[]],
        record["Kind"] === "VectorDelta" && record["Fixed"] === <||>,
          c = record["Coefficients"];
          j0 = SelectFirst[Range[Length[c]], ObjectPart[c, #] =!= 0 && NumericQ[ObjectPart[c, #]] && ! MemberQ[blocked, #] &, None];
          If[j0 =!= None, found = {i, j0}; Break[]]],
      {i, Length[current]}];
    If[found === None, Break[]];
    record = ObjectPart[current, ObjectPart[found, 1]];
    current = Delete[current, ObjectPart[found, 1]];
    If[record["Kind"] === "Delta",
      symbol = ObjectPart[found, 2]; p = ObjectPart[record["Rational"], 1];
      rule = {symbol -> Expand[symbol - p/Coefficient[p, symbol]]};
      AppendTo[subRules, rule];
      current = lcSubstitute[current, rule];
      AppendTo[eliminated, {If[Head[symbol] === lcA, 1, 2], FirstArgument[symbol]}],
      j0 = ObjectPart[found, 2]; c = record["Coefficients"];
      r = Association[# -> -ObjectPart[c, #]/ObjectPart[c, j0] & /@ DeleteCases[Range[Length[c]], j0]];
      rule = lcTransverseRules[j0, r];
      AppendTo[subRules, rule];
      current = lcSubstitute[current, rule];
      current = Map[If[#["Kind"] =!= "VectorDelta", #, With[{v = #["Coefficients"]},
        Append[#, "Coefficients" -> ReplaceObjectPart[v + ObjectPart[v, j0] Lookup[r, Range[Length[v]], 0], j0 -> 0]]]] &, current];
      AppendTo[eliminated, {3, j0}]]];
  {current, eliminated, subRules}
];

lcNullSpace[system_List] := lcNullSpaceValue[system];
lcNullSpaceValue[system_List] := NullSpace[system];

lcTemplateHomogeneousSystem[templateReduced_List, eliminated_List, m_Integer, transverseDimension_] :=
  lcTemplateHomogeneousSystemValue[templateReduced, eliminated, m, transverseDimension];
lcTemplateHomogeneousSystemValue[templateReduced_List, eliminated_List, m_Integer, transverseDimension_] := Module[
  {u = lcWeightU, unknowns, degree, chunkEqs = {}, chunks = {}, add, rational, nonzero, flush, allRows, baseSystem},
  unknowns = Flatten[Table[u[l, c], {l, m}, {c, 3}]];
  add[e_List] := (chunkEqs = Join[chunkEqs, e]);
  rational[{num_, den_}] := Module[{n = lcPolynomialWeight[num, u], d = lcPolynomialWeight[den, u]},
    add[ObjectPart[n, 2]]; add[ObjectPart[d, 2]]; ObjectPart[n, 1] - ObjectPart[d, 1]];
  flush[] := Module[{eqs = DeleteCases[chunkEqs, True], rows},
    chunkEqs = {};
    If[eqs =!= {},
      rows = Normal[ObjectPart[CoefficientArrays[eqs /. Equal[a_, b_] :> a - b, unknowns], 2]];
      AppendTo[chunks, {"Rows", rows}]]];
  degree = Total[Table[ObjectPart[{1, 1, transverseDimension}, c] u[l, c], {l, m}, {c, 3}], 2] -
    Total[(ObjectPart[{1, 1, transverseDimension}, ObjectPart[#, 1]] u[ObjectPart[#, 2], ObjectPart[#, 1]]) & /@ eliminated];
  Do[Switch[record["Kind"],
      "Constant" | "Measure", Null,
      "ValueSlot", flush[]; AppendTo[chunks, {"Slot", record["Slot"]}],
      "Theta", rational[record["Rational"]],
      "Denominator", degree += -record["Power"] rational[record["Rational"]],
      "Power", degree += record["Exponent"] rational[record["Rational"]],
      "Exp", add[{rational[record["Rational"]] == 0}],
      "Delta", degree += -rational[record["Rational"]],
      "VectorDelta",
        nonzero = Flatten[Position[record["Coefficients"], x_ /; x =!= 0, {1}, Heads -> False]];
        If[nonzero =!= {},
          add[(u[#, 3] - u[FirstArgument[nonzero], 3] == 0) & /@ Rest[nonzero]];
          If[record["Fixed"] =!= <||>, add[{u[FirstArgument[nonzero], 3] == 0}]];
          degree += -transverseDimension u[FirstArgument[nonzero], 3]],
      "Unknown", add[Flatten[Table[u[l, c] == 0, {l, record["Momenta"]}, {c, 3}]]]],
    {record, templateReduced}];
  flush[];
  allRows = Join @@ Cases[chunks, {"Rows", r_} :> r];
  baseSystem = If[allRows === {}, ConstantArray[0, {1, Length[unknowns]}], allRows];
  <|"Chunks" -> chunks, "BaseDegree" -> degree, "BaseNull" -> lcNullSpace[baseSystem]|>
];

lcPolyWeightPacked[p_, m_Integer] := lcPolyWeightPackedValue[p, m];
lcPolyWeightPackedValue[p_, m_Integer] := Module[{data, vars, exps, dim = 3 m, varMat, weightRows, firstRow, diffRows},
  data = lcPolyMonomialData[p];
  Which[
    data === None || (ListQ[data] && ObjectPart[data, 1] === "Constant"),
      {ConstantArray[0, dim], {}},
    data === $Failed,
      Module[{u = lcWeightU, unknowns = Flatten[Table[lcWeightU[l, c], {l, m}, {c, 3}]], pw, wVec, eqs, rows},
        pw = lcPolynomialWeight[p, u];
        wVec = If[ObjectPart[pw, 1] === 0, ConstantArray[0, dim],
          Normal[ObjectPart[CoefficientArrays[{ObjectPart[pw, 1]}, unknowns], 2, 1]]];
        eqs = DeleteCases[ObjectPart[pw, 2], True];
        rows = If[eqs === {}, {}, Normal[ObjectPart[CoefficientArrays[eqs /. Equal[a_, b_] :> a - b, unknowns], 2]]];
        {wVec, rows}],
    True,
      vars = ObjectPart[data, 2];
      exps = ObjectPart[data, 3];
      varMat = ConstantArray[0, {Length[vars], dim}];
      Do[
        Replace[ObjectPart[vars, k], {
          lcA[l_] :> (varMat[[k, 3 (l - 1) + 1]] = 1),
          lcC[l_] :> (varMat[[k, 3 (l - 1) + 2]] = 1),
          (lcG | lcGT)[l_, l2_] :> (varMat[[k, 3 (l - 1) + 3]] += 1; varMat[[k, 3 (l2 - 1) + 3]] += 1),
          (lcE | lcET)[_, l_] :> (varMat[[k, 3 (l - 1) + 3]] = 1)}],
        {k, Length[vars]}];
      weightRows = exps . varMat;
      firstRow = ObjectPart[weightRows, 1];
      diffRows = If[Length[weightRows] <= 1, {},
        DeleteCases[Rest[weightRows] - ConstantArray[firstRow, Length[weightRows] - 1], {0 ..}]];
      {firstRow, diffRows}]
];

lcEliminateConstraints[constraints_List] := lcEliminateConstraintsValue[constraints];
lcEliminateConstraintsValue[constraints_List] := Module[
  {expanded, current, posList, eliminated = {}, subRules = {}, subKey = {},
   blocked, found, record, p, symbol, c, j0, r, rhs, rule},
  expanded = MapIndexed[With[{s = lcShellTheta[#1, constraints], idx = First[#2]}, {s, ConstantArray[idx, Length[s]]}] &, constraints];
  current = Join @@ (First /@ expanded);
  posList = Join @@ (Last /@ expanded);
  blocked = Union @@ Lookup[Select[constraints, #["Kind"] === "Unknown" &], "Momenta", {}];
  While[True,
    found = None;
    Do[record = ObjectPart[current, i];
      Which[
        record["Kind"] === "Delta" && FreeQ[ObjectPart[record["Rational"], 2], _?lcSymbolQ],
          p = ObjectPart[record["Rational"], 1];
          symbol = SelectFirst[Union[Cases[p, _lcA | _lcC, {0, Infinity}]],
            ! MemberQ[blocked, FirstArgument[#]] && Exponent[p, #] === 1 && NumberQ[Coefficient[p, #]] &, None];
          If[symbol =!= None, found = {i, symbol}; Break[]],
        record["Kind"] === "VectorDelta" && record["Fixed"] === <||>,
          c = record["Coefficients"];
          j0 = SelectFirst[Range[Length[c]], ObjectPart[c, #] =!= 0 && NumericQ[ObjectPart[c, #]] && ! MemberQ[blocked, #] &, None];
          If[j0 =!= None, found = {i, j0}; Break[]]],
      {i, Length[current]}];
    If[found === None, Break[]];
    record = ObjectPart[current, ObjectPart[found, 1]];
    current = Delete[current, ObjectPart[found, 1]];
    posList = Delete[posList, ObjectPart[found, 1]];
    If[record["Kind"] === "Delta",
      symbol = ObjectPart[found, 2]; p = ObjectPart[record["Rational"], 1];
      rhs = Expand[symbol - p/Coefficient[p, symbol]];
      rule = {symbol -> rhs};
      AppendTo[subRules, rule];
      AppendTo[subKey, {"Delta", symbol, rhs}];
      current = lcSubstitute[current, rule];
      AppendTo[eliminated, {If[Head[symbol] === lcA, 1, 2], FirstArgument[symbol]}],
      j0 = ObjectPart[found, 2]; c = record["Coefficients"];
      r = Association[# -> -ObjectPart[c, #]/ObjectPart[c, j0] & /@ DeleteCases[Range[Length[c]], j0]];
      rule = lcTransverseRules[j0, r];
      AppendTo[subRules, rule];
      AppendTo[subKey, {"Transverse", j0, r}];
      current = lcSubstitute[current, rule];
      current = Map[If[#["Kind"] =!= "VectorDelta", #, With[{v = #["Coefficients"]},
        Append[#, "Coefficients" -> ReplaceObjectPart[v + ObjectPart[v, j0] Lookup[r, Range[Length[v]], 0], j0 -> 0]]]] &, current];
      AppendTo[eliminated, {3, j0}]]];
  {current, eliminated, subRules, subKey, posList}
];

lcApplySubRulesRational[rat_, subKey_List] := lcApplySubRulesRationalValue[rat, subKey];
lcApplySubRulesRationalValue[rat_, subKey_List] := Module[{rules, sub},
  If[subKey === {}, Return[rat]];
  rules = Map[If[ObjectPart[#, 1] === "Delta", {ObjectPart[#, 2] -> ObjectPart[#, 3]},
    lcTransverseRules[ObjectPart[#, 2], ObjectPart[#, 3]]] &, subKey];
  sub = Fold[#1 /. #2 &, rat, rules];
  Which[
    SameQ[sub, rat], rat,
    ObjectPart[sub, 2] === 0, ObjectPart[Fold[lcSubstitute[#1, #2] &, {<|"Kind" -> "Value", "Rational" -> rat|>}, rules], 1, "Rational"],
    ObjectPart[sub, 2] === 1 && FreeQ[ObjectPart[sub, 1], Power[_, Except[_Integer?NonNegative]] | _Rational | _Complex],
      {Expand[ObjectPart[sub, 1]], 1},
    True, lcRational[ObjectPart[sub, 1]/ObjectPart[sub, 2]]]
];

(* dimensions: the measure dimension of each component of each momentum,
   {1, 1, d_T} for a momentum and {1, 0, 0} for a one-dimensional parameter. *)
lcConstraintHomogeneousSystem[reducedConstraints_List, eliminated_List, m_Integer, transverseDimension_, dimensions_List] :=
  lcConstraintHomogeneousSystemValue[reducedConstraints, eliminated, m, transverseDimension, dimensions];
lcConstraintHomogeneousSystemValue[reducedConstraints_List, eliminated_List, m_Integer, transverseDimension_, dimensions_List] := Module[
  {dim = 3 m, degVec, rowsByRec, recRows, n, d, nonzero, row},
  degVec = Flatten[dimensions];
  Do[degVec[[3 (ObjectPart[el, 2] - 1) + ObjectPart[el, 1]]] -= ObjectPart[dimensions, ObjectPart[el, 2], ObjectPart[el, 1]],
    {el, eliminated}];
  rowsByRec = Table[
    recRows = {};
    Switch[record["Kind"],
      "Theta",
        n = lcPolyWeightPacked[ObjectPart[record["Rational"], 1], m];
        d = lcPolyWeightPacked[ObjectPart[record["Rational"], 2], m];
        If[ObjectPart[n, 2] =!= {}, recRows = Join[recRows, ObjectPart[n, 2]]];
        If[ObjectPart[d, 2] =!= {}, recRows = Join[recRows, ObjectPart[d, 2]]],
      "Delta",
        n = lcPolyWeightPacked[ObjectPart[record["Rational"], 1], m];
        d = lcPolyWeightPacked[ObjectPart[record["Rational"], 2], m];
        degVec -= (ObjectPart[n, 1] - ObjectPart[d, 1]);
        If[ObjectPart[n, 2] =!= {}, recRows = Join[recRows, ObjectPart[n, 2]]];
        If[ObjectPart[d, 2] =!= {}, recRows = Join[recRows, ObjectPart[d, 2]]],
      "VectorDelta",
        nonzero = Flatten[Position[record["Coefficients"], x_ /; x =!= 0, {1}, Heads -> False]];
        If[nonzero =!= {},
          Do[row = ConstantArray[0, dim]; row[[3 (k - 1) + 3]] = 1; row[[3 (FirstArgument[nonzero] - 1) + 3]] = -1; AppendTo[recRows, row],
            {k, Rest[nonzero]}];
          If[record["Fixed"] =!= <||>,
            row = ConstantArray[0, dim]; row[[3 (FirstArgument[nonzero] - 1) + 3]] = 1; AppendTo[recRows, row]];
          degVec[[3 (FirstArgument[nonzero] - 1) + 3]] -= transverseDimension],
      "Unknown",
        Do[row = ConstantArray[0, dim]; row[[3 (l - 1) + c]] = 1; AppendTo[recRows, row],
          {l, record["Momenta"]}, {c, 3}]];
    recRows,
    {record, reducedConstraints}];
  {degVec, rowsByRec}
];

lcHomogeneousScaling[records_List, m_Integer, transverseDimension_, dimensions_List] := Module[
  {dim = 3 m, constraints = {}, cOrigIdx = {}, otherRecs = {}, valueRecs = {}, reducedConstraints, eliminated, subRules, subKey, posList,
   degVec, rowsByRec, recRowSlots, valRows = {}, rat, n, d, oRows, vRows, nonValRows, nonValSystem, nonValNull,
   sub, denExp, numExp, reducedRat, prod, allRows, null, degrees, found, rec},
  (* Exact unknown kernels fix all components of their momenta. If they cover
     the whole basis, no nonzero scaling can satisfy the equations below;
     these momenta also cannot be eliminated by lcEliminate. *)
  If[Complement[Range[m], Union @@ Lookup[
      Select[lcRecordFactors[records], #["Kind"] === "Unknown" &], "Momenta", {}]] === {},
    Return[None]];
  Do[
    rec = ObjectPart[records, i];
    Switch[rec["Kind"],
      "Constant" | "Measure", Null,
      "Delta" | "VectorDelta" | "Theta" | "Unknown", AppendTo[constraints, KeyDrop[rec, "Source"]]; AppendTo[cOrigIdx, i],
      "Value", AppendTo[valueRecs, {i, rec}],
      _, AppendTo[otherRecs, {i, rec}]],
    {i, Length[records]}];
  {reducedConstraints, eliminated, subRules, subKey, posList} = lcEliminateConstraints[constraints];
  {degVec, rowsByRec} = lcConstraintHomogeneousSystem[reducedConstraints, eliminated, m, transverseDimension, dimensions];
  recRowSlots = ConstantArray[{}, Length[records]];
  Do[
    If[ObjectPart[rowsByRec, j] =!= {},
      With[{orig = ObjectPart[cOrigIdx, ObjectPart[posList, j]]},
        recRowSlots[[orig]] = Join[recRowSlots[[orig]], ObjectPart[rowsByRec, j]]]],
    {j, Length[rowsByRec]}];
  Do[
    rec = ObjectPart[entry, 2];
    rat = lcApplySubRulesRational[rec["Rational"], subKey];
    n = lcPolyWeightPacked[ObjectPart[rat, 1], m];
    d = lcPolyWeightPacked[ObjectPart[rat, 2], m];
    oRows = Join[ObjectPart[n, 2], ObjectPart[d, 2]];
    Switch[rec["Kind"],
      "Denominator", degVec += -rec["Power"] (ObjectPart[n, 1] - ObjectPart[d, 1]),
      "Power", degVec += rec["Exponent"] (ObjectPart[n, 1] - ObjectPart[d, 1]),
      "Exp", With[{r = ObjectPart[n, 1] - ObjectPart[d, 1]}, If[AnyTrue[r, # =!= 0 &], AppendTo[oRows, r]]]];
    If[oRows =!= {}, recRowSlots[[ObjectPart[entry, 1]]] = oRows],
    {entry, otherRecs}];
  nonValRows = Join @@ recRowSlots;
  nonValSystem = If[nonValRows === {}, ConstantArray[0, {1, dim}], nonValRows];
  nonValNull = lcNullSpace[nonValSystem];
  If[nonValNull === {}, Return[None]];
  (* The substituted values are free of the eliminated components: scalings of
     these alone leave every value unchanged, whatever its polynomial is. *)
  If[AllTrue[nonValNull, Function[v, AllTrue[Flatten[Position[v, x_ /; x =!= 0, {1}, Heads -> False]],
      MemberQ[eliminated, {Mod[#, 3, 1], Quotient[# - 1, 3] + 1}] &]]],
    valueRecs = {}];
  Do[
    rec = ObjectPart[entry, 2];
    rat = rec["Rational"];
    reducedRat = If[subRules === {}, rat,
      sub = Fold[#1 /. #2 &, rat, subRules];
      Which[
        SameQ[sub, rat], rat,
        ObjectPart[sub, 2] === 0, ObjectPart[Fold[lcSubstitute[#1, #2] &, {rec}, subRules], 1, "Rational"],
        FreeQ[sub, Power[_Plus, Except[_Integer?NonNegative]] | Power[b_ /; ! FreeQ[b, _?lcSymbolQ], Except[_Integer?NonNegative]]],
          denExp = Expand[ObjectPart[sub, 2]];
          If[denExp =!= 0 && Head[denExp] =!= Plus,
            numExp = Expand[ObjectPart[sub, 1]];
            If[numExp === 0, {0, 1}, {numExp, denExp}],
            lcRational[ObjectPart[sub, 1]/ObjectPart[sub, 2]]],
        True, lcRational[ObjectPart[sub, 1]/ObjectPart[sub, 2]]]];
    n = lcPolyWeightPacked[ObjectPart[reducedRat, 1], m];
    d = lcPolyWeightPacked[ObjectPart[reducedRat, 2], m];
    degVec += ObjectPart[n, 1] - ObjectPart[d, 1];
    vRows = Join[ObjectPart[n, 2], ObjectPart[d, 2]];
    If[vRows =!= {},
      valRows = Join[valRows, vRows];
      recRowSlots[[ObjectPart[entry, 1]]] = vRows],
    {entry, valueRecs}];
  If[valRows === {},
    null = nonValNull,
    prod = DeleteDuplicates[valRows] . Transpose[nonValNull];
    If[NullSpace[prod] === {}, Return[None]];
    allRows = Join @@ recRowSlots;
    null = lcNullSpace[If[allRows === {}, ConstantArray[0, {1, dim}], allRows]]];
  degrees = Together[degVec . #] & /@ null;
  found = SelectFirst[Range[Length[null]], ObjectPart[degrees, #] =!= 0 &, None];
  If[found === None, None, <|"Weights" -> Partition[ObjectPart[null, found], 3], "Degree" -> ObjectPart[degrees, found]|>]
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
  vectors = Union[Cases[records, (lcE | lcET)[v_, _] :> v, Infinity],
    Flatten[(Last /@ Keys[#["Fixed"]] &) /@ Select[records, #["Kind"] === "VectorDelta" &], 1]];
  relations = Join[
    Cases[records, r_Association /; r["Kind"] === "Delta" && FreeQ[ObjectPart[r["Rational"], 2], _?lcSymbolQ] :>
      ObjectPart[r["Rational"], 1]],
    Flatten[Cases[records, r_Association /; r["Kind"] === "VectorDelta" :> With[{c = r["Coefficients"], fixed = r["Fixed"]},
      Join[Table[Sum[ObjectPart[c, j] lcG @@ Sort[{j, i}], {j, Length[c]}] +
          Total[KeyValueMap[#2 lcE[Last[#1], i] &, fixed]], {i, Length[c]}],
        Table[Sum[ObjectPart[c, j] lcE[v, j], {j, Length[c]}] +
          Total[KeyValueMap[#2 (lcX @@ Sort[{Last[#1], v}]) &, fixed]], {v, vectors}]]]]]];
  (* Parameters constrained by deltas are polynomial variables too. Treating
     them as invertible coefficients would lose endpoint support, including
     parameter relations produced by eliminating integration components. *)
  relations = DeleteCases[Expand[Numerator[Together[#]]] & /@ relations, 0];
  If[relations === {}, Return[Function[x, Expand[x]]]];
  variables = Variables[relations];
  If[! AllTrue[relations, PolynomialQ[#, variables] &], Return[Function[x, Expand[x]]]];
  basis = GroebnerBasis[relations, variables, CoefficientDomain -> RationalFunctions];
  With[{b = basis, v = variables},
    Function[x, Module[{r = Together[x], all},
      all = Join[v, Complement[Variables[Numerator[r]], v]];
      If[! PolynomialQ[Numerator[r], all], Return[r]];
      Together[ObjectPart[PolynomialReduce[Expand[Numerator[r]], b, all,
        CoefficientDomain -> RationalFunctions], 2]/Denominator[r]]]]]
];

lcLoopSymbolQ[x_, loops_List] := MatchQ[x, (lcA | lcC)[j_] /; MemberQ[loops, j]] ||
  MatchQ[x, (lcE | lcET)[_, j_] /; MemberQ[loops, j]] ||
  MatchQ[x, (lcG | lcGT)[i_, j_] /; MemberQ[loops, i] || MemberQ[loops, j]];

lcDependsQ[record_Association, loops_List] := Switch[record["Kind"],
  "Constant" | "Measure", False,
  "VectorDelta", AnyTrue[loops, ObjectPart[record["Coefficients"], #] =!= 0 &],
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
  expected = Sum[ObjectPart[quadratic, i, j] ((lcA[ObjectPart[loops, i]] lcC[ObjectPart[loops, j]] + lcC[ObjectPart[loops, i]] lcA[ObjectPart[loops, j]])/normalization +
    lcG @@ Sort[{ObjectPart[loops, i], ObjectPart[loops, j]}]), {i, Length[loops]}, {j, Length[loops]}];
  If[Expand[quad - expected] =!= 0, Return[$Failed]];
  linear = Table[<|"N" -> normalization Coefficient[lin, lcC[s]]/2, "NBar" -> normalization Coefficient[lin, lcA[s]]/2,
    "Perp" -> DeleteCases[Join[
      Association[Cases[Union[Cases[lin, lcG[i_, j_] /; MemberQ[{i, j}, s], {0, Infinity}]],
        g : lcG[i_, j_] :> ({"k", If[i === s, j, i]} -> Coefficient[lin, g]/2)]],
      Association[Cases[Union[Cases[lin, lcE[_, s], {0, Infinity}]],
        e : lcE[v_, _] :> ({"v", v} -> Coefficient[lin, e]/2)]]], 0]|>, {s, loops}];
  rest = lin - Sum[With[{b = ObjectPart[linear, i], s = ObjectPart[loops, i]},
    2 (b["NBar"] lcA[s] + b["N"] lcC[s])/normalization +
      2 Total[KeyValueMap[#2 If[ObjectPart[#1, 1] === "k", lcG @@ Sort[{s, ObjectPart[#1, 2]}], lcE[ObjectPart[#1, 2], s]] &, b["Perp"]]]],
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
      "Denominator", AppendTo[factors, If[record["Power"] > 0, ObjectPart[record["Rational"], 1], ObjectPart[record["Rational"], 2]]],
      "Value", AppendTo[factors, ObjectPart[record["Rational"], 2]],
      "Constant" | "Measure", Null,
      _, Return[None, Module]],
    {record, dependent}];
  (* Every loop-dependent irreducible factor of a denominator is one propagator. *)
  Do[Do[If[! FreeQ[f, x_ /; lcLoopSymbolQ[x, loops]] && NoneTrue[propagators, FreeQ[Together[f/#], _?lcSymbolQ] &],
      AppendTo[propagators, f]], {f, FirstArgument /@ FactorList[Numerator[Together[factor]]]}], {factor, factors}];
  If[propagators === {}, Return[None]];
  forms = lcQuadraticForm[#, loops, normalization] & /@ propagators;
  If[MemberQ[forms, $Failed], Return[None]];
  xs = Table[executionSymbol["feynman"], Length[propagators]];
  quadratic = Sum[ObjectPart[xs, i] ObjectPart[forms, i, 1], {i, Length[xs]}];
  linear = Table[lcBSum[Table[lcBScale[ObjectPart[forms, i, 2, s], ObjectPart[xs, i]], {i, Length[xs]}]], {s, Length[loops]}];
  constant = Sum[ObjectPart[xs, i] ObjectPart[forms, i, 3], {i, Length[xs]}];
  uPolynomial = Expand[Det[quadratic]];
  If[uPolynomial === 0, Return[<|"Momenta" -> loops, "Propagators" -> Length[xs], "Degree" -> None|>]];
  adj = Together[Det[quadratic] Inverse[quadratic]];
  fPolynomial = Expand[Sum[ObjectPart[adj, s, t] lcBDot[ObjectPart[linear, s], ObjectPart[linear, t], normalization], {s, Length[loops]}, {t, Length[loops]}] - uPolynomial constant];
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
lcScalelessSubintegral[input_List, loops_List, normalization_] :=
  lcScalelessSubintegralValue[input, loops, normalization];
lcScalelessSubintegralValue[input_List, loops_List, normalization_] := Module[{reduce, records = lcRecordFactors[input]},
  If[loops === {}, Return[None]];
  reduce = lcSupportReduction[records];
  Catch[Do[With[{found = lcLeePomeransky[records, reduce, subset, normalization]},
      If[AssociationQ[found], Throw[found, lcScalelessSubintegral]]],
    {subset, Subsets[loops, {1, Length[loops]}]}]; None, lcScalelessSubintegral]
];

(* Inverse map of components to IR, used when a leading term must be handed on. *)
lcSymbolIR[sys_Association, x_] := Module[{k = sys["Momenta"], dot, component, perp, n = sys["NVector"], nb = sys["NBarVector"], s = sys["Space"]},
  dot[a_, b_] := <|"Metric" -> s, "LeftVector" -> a, "RightVector" -> b|>;
  component[direction_, v_] := If[ObjectPart[v, 2] === sys["Transverse"], 0, dot[direction, v]];
  perp[a_, b_] := Inactive[Total][{dot[a, b],
    Inactive[Apply][Times, {(-1/sys["N"]), component[n, a], component[nb, b]}],
    Inactive[Apply][Times, {(-1/sys["N"]), component[nb, a], component[n, b]}]}];
  Replace[x, {
    lcA[j_] :> dot[n, ObjectPart[k, j]], lcC[j_] :> dot[nb, ObjectPart[k, j]],
    lcG[i_, j_] :> Inactive[Total][{dot[ObjectPart[k, i], ObjectPart[k, j]],
      Inactive[Apply][Times, {(-1/sys["N"]), dot[n, ObjectPart[k, i]], dot[nb, ObjectPart[k, j]]}],
      Inactive[Apply][Times, {(-1/sys["N"]), dot[nb, ObjectPart[k, i]], dot[n, ObjectPart[k, j]]}]}],
    lcE[v_, j_] :> perp[v, ObjectPart[k, j]],
    lcGT[i_, j_] :> <|"Metric" -> sys["Transverse"], "LeftVector" -> ObjectPart[k, i], "RightVector" -> ObjectPart[k, j]|>,
    lcET[v_, j_] :> <|"Metric" -> sys["Transverse"], "LeftVector" -> v, "RightVector" -> ObjectPart[k, j]|>,
    lcX[v_, w_] :> perp[v, w], lcXT[v_, w_] :> <|"Metric" -> sys["Transverse"], "LeftVector" -> v, "RightVector" -> w|>}]
];

lcOrdinaryIR[sys_, x_] := Which[
  FreeQ[x, _?lcSymbolQ | _lcX | _lcXT | Inactive[Identity][_]], (x),
  MatchQ[x, Inactive[Identity][_]], ObjectPart[x, 1],
  lcSymbolQ[x] || MatchQ[x, _lcX | _lcXT], lcSymbolIR[sys, x],
  Head[x] === Plus, Inactive[Total][lcOrdinaryIR[sys, #] & /@ ExpressionArguments[x]],
  Head[x] === Times, Inactive[Apply][Times, lcOrdinaryIR[sys, #] & /@ ExpressionArguments[x]],
  Head[x] === Power, Inactive[Power][lcOrdinaryIR[sys, ObjectPart[x, 1]], lcOrdinaryIR[sys, ObjectPart[x, 2]]],
  Head[x] === Abs, Inactive[Abs][lcOrdinaryIR[sys, ObjectPart[x, 1]]],
  True, Failure["UnrepresentableRegionValue", <|"Value" -> x|>]
];

lcRationalIR[sys_, {num_, den_}] := lcOrdinaryIR[sys, Together[num/den]];

(* Keep the coefficients of a vector constraint explicit. Factoring out one
   nonzero coefficient gives delta^d(c v) = |c|^-d delta^d(v). *)
lcVectorIR[sys_, coefficients_List, fixed_Association] := Join[
  MapThread[If[#1 === 0, Nothing, If[#1 === 1, #2,
    Inactive[Apply][Times, {lcOrdinaryIR[sys, #1], #2}]]] &, {coefficients, sys["Momenta"]}],
  KeyValueMap[If[#2 === 1, Last[#1], Inactive[Apply][Times, {lcOrdinaryIR[sys, #2], Last[#1]}]] &, fixed]];

lcLinearDeltaIR[sys_, record_] := Module[{source = record["Source"], direction, variables, value, coefficients, c, target},
  If[! MatchQ[source, (_?(RecordQ["CutStateConstraintDelta"]))],
    Return[Inactive[DiracDelta][lcRationalIR[sys, record["Rational"]]]]];
  direction = source["Projection"]["ProjectionDirection"];
  If[! MemberQ[{sys["NVector"], sys["NBarVector"]}, direction],
    Return[Inactive[DiracDelta][lcRationalIR[sys, record["Rational"]]]]];
  variables = If[direction === sys["NVector"], lcA, lcC] /@ Range[Length[sys["Momenta"]]];
  value = Together[ObjectPart[record["Rational"], 1]/ObjectPart[record["Rational"], 2]];
  coefficients = Coefficient[value, #] & /@ variables;
  If[AllTrue[coefficients, # === 0 &], Return[Inactive[DiracDelta][lcRationalIR[sys, record["Rational"]]]]];
  c = SelectFirst[coefficients, NumberQ[#] && # =!= 0 &, 1];
  target = -(value /. Thread[variables -> 0])/c;
  Inactive[Apply][Times, {lcOrdinaryIR[sys, 1/Abs[c]],
    Append[source, {"Target" -> lcOrdinaryIR[sys, target],
      "Momenta" -> lcVectorIR[sys, coefficients/c, <||>]}]}]
];

(* A leading record as an IR factor. The light-cone theta must be emitted
   even when its polynomial is unchanged: its equivalence to the original
   energy theta used the massless shell before that shell was expanded. *)
lcRecordIR[sys_Association, original_Association, record_Association] := Module[{coefficients, c},
  If[record["Kind"] === "Value",
    Return[If[Lookup[original, "Kind", None] === "Value" && SameQ[record["Rational"], original["Rational"]],
      original["Source"], lcRationalIR[sys, record["Rational"]]]]];
  If[record["Kind"] =!= "Theta" && KeySort[record] === KeySort[original], Return[record["Source"]]];
  Switch[record["Kind"],
    "Product", canonicalizeIRProduct[lcRecordIR[sys, <||>, #] & /@ record["Factors"]],
    "Constant" | "Measure" | "Unknown", record["Source"],
    "Value", lcRationalIR[sys, record["Rational"]],
    "Denominator", <|"Base" -> lcRationalIR[sys, record["Rational"]], "Multiplicity" -> record["Power"], "Prescription" -> record["Prescription"]|>,
    "Power", Inactive[Power][lcRationalIR[sys, record["Rational"]], (record["Exponent"])],
    "Exp", Inactive[Exp][lcRationalIR[sys, record["Rational"]]],
    "Delta", lcLinearDeltaIR[sys, record],
    "Theta", Inactive[HeavisideTheta][lcRationalIR[sys, record["Rational"]]],
    "VectorDelta",
      coefficients = record["Coefficients"];
      c = SelectFirst[coefficients, NumberQ[#] && # =!= 0 &, 1];
      Inactive[Apply][Times, {Inactive[Power][lcOrdinaryIR[sys, Abs[c]], -sys["TransverseDimension"]],
        Append[record["Source"], {"Target" -> 0,
          "Momenta" -> lcVectorIR[sys, coefficients/c, (#/c & /@ record["Fixed"])]}]}]
  ]
];

lcTermIR[sys_Association, originals_List, records_List, coefficient_] := Module[{factors},
  factors = MapThread[lcRecordIR[sys, #1, #2] &, {originals, records}];
  If[AnyTrue[factors, FailureQ], SelectFirst[factors, FailureQ],
    canonicalizeIR[Inactive[Apply][Times, Prepend[factors, (coefficient)]]]]
];
