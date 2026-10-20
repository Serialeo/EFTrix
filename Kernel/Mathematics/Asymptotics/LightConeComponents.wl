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
   an algebraic record is computed by exact Laurent-polynomial arithmetic in
   lambda, so cancelling leading terms are resolved. Fourier kernels are kept
   exact for the subsequent integral. Measures are replaced by the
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
  lcRational, lcTermProducts, lcTerms, lcRecord, lcRecords, lcRefineRecord, lcSymbolQ, lcMomentaIn, lcSubstitute,
  lcTransverseRules, lcEliminate, lcChangeBasis,
  lcScalingMaps, lcScalingRules, lcLowest, lcLeadingPolynomial, lcLeadingRational,
  lcLeadingRecord, lcJointDeltaLeading, lcThetaSupportQ, lcRegionLeading, lcMonomialWeight, lcPolynomialWeight,
  lcHomogeneousScaling, lcSupportReduction, lcLoopSymbolQ, lcDependsQ, lcQuadraticForm,
  lcPerpDot, lcBDot, lcBSum, lcBScale, lcLeePomeransky, lcScalelessSubintegral, lcOrdinaryIR, lcRationalIR, lcSymbolIR, lcRecordIR, lcTermIR,
  lcLambda, lcA, lcC, lcG, lcE, lcGT, lcET, lcX, lcXT];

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
    MatchQ[x, KeyValuePattern[{"ExternalVector" -> _, "VectorSpace" -> _}]] && ObjectPart[x, 2] === sys["Transverse"], <|{"Vector", x} -> 1|>,
    x === (0), <||>,
    MatchQ[x, Inactive[Total][_List]],
      parts = lcLinear[sys, #] & /@ ObjectPart[x, 1];
      If[MemberQ[parts, $Failed], $Failed, DeleteCases[Merge[parts, Total], 0]],
    MatchQ[x, Inactive[Apply][Times, _List]],
      vectors = Select[ObjectPart[x, 1], ! MatchQ[#, (_?ordinaryCoefficientQ)] &];
      If[Length[vectors] =!= 1, Return[$Failed, Module]];
      scalar = Times @@ Cases[ObjectPart[x, 1], (c_?ordinaryCoefficientQ) :> c];
      If[! FreeQ[scalar, Alternatives @@ sys["Momenta"]], Return[$Failed, Module]];
      parts = lcLinear[sys, FirstArgument[vectors]];
      If[parts === $Failed, $Failed, DeleteCases[scalar # & /@ parts, 0]],
    MatchQ[x, (KeyValuePattern[{"LeftPosition" -> _, "RightPosition" -> _}]?(RecordQ["PositionDifference"]))],
      parts = lcLinear[sys, #] & /@ ExpressionArguments[x];
      If[MemberQ[parts, $Failed], $Failed,
        DeleteCases[Merge[{ObjectPart[parts, 1], -# & /@ ObjectPart[parts, 2]}, Total], 0]],
    True, $Failed]
];

lcElementaryDot[sys_, "Lorentz", u_Integer, v_Integer] :=
  (lcA[u] lcC[v] + lcC[u] lcA[v])/sys["N"] + lcG @@ Sort[{u, v}];
lcElementaryDot[_, "Transverse", u_Integer, v_Integer] := lcGT @@ Sort[{u, v}];
lcElementaryDot[sys_, kind_, u_, v_Integer] := lcElementaryDot[sys, kind, v, u];
lcElementaryDot[_, "Lorentz", j_Integer, "N"] := lcA[j];
lcElementaryDot[_, "Lorentz", j_Integer, "NBar"] := lcC[j];
lcElementaryDot[_, "Lorentz", j_Integer, {"Vector", v_}] := lcE[v, j];
lcElementaryDot[_, "Transverse", _Integer, "N" | "NBar"] := 0;
lcElementaryDot[_, "Transverse", j_Integer, {"Vector", v_}] := lcET[v, j];
lcElementaryDot[sys_, "Lorentz", "N", "NBar"] := sys["N"];
lcElementaryDot[sys_, "Lorentz", "NBar", "N"] := sys["N"];
lcElementaryDot[_, _, "N" | "NBar", "N" | "NBar"] := 0;
lcElementaryDot[_, _, "N" | "NBar", {"Vector", _}] := 0;
lcElementaryDot[_, _, {"Vector", _}, "N" | "NBar"] := 0;
lcElementaryDot[_, "Lorentz", {"Vector", v_}, {"Vector", w_}] := lcX @@ Sort[{v, w}];
lcElementaryDot[_, "Transverse", {"Vector", v_}, {"Vector", w_}] := lcXT @@ Sort[{v, w}];

lcDot[sys_Association, space_, x_, y_] := Module[{kind, lx, ly},
  kind = Which[space === sys["Space"], "Lorentz", space === sys["Transverse"], "Transverse", True, None];
  If[kind === None, Return[$Failed]];
  lx = lcLinear[sys, x]; ly = lcLinear[sys, y];
  If[lx === $Failed || ly === $Failed, Return[$Failed]];
  Total[Flatten[Table[lx[u] ly[v] lcElementaryDot[sys, kind, u, v], {u, Keys[lx]}, {v, Keys[ly]}]]]
];

lcConstantQ[sys_Association, e_] := FreeQ[e, Alternatives @@ sys["Momenta"]];

lcConstant[(v_?ordinaryCoefficientQ)] := v;
lcConstant[Inactive[Total][l_List]] := Total[lcConstant /@ l];
lcConstant[Inactive[Apply][Times, l_List]] := Times @@ (lcConstant /@ l);
lcConstant[Inactive[Power][b_, e_]] := lcConstant[b]^lcConstant[e];
lcConstant[e_] := Inactive[Identity][e];

lcValue[sys_Association, e_] := Module[{parts, base},
  Which[
    lcConstantQ[sys, e], lcConstant[e],
    MatchQ[e, (KeyValuePattern[{"Metric" -> _, "LeftVector" -> _, "RightVector" -> _}]?(RecordQ["ScalarProduct"]))], lcDot[sys, ObjectPart[e, 1], ObjectPart[e, 2], ObjectPart[e, 3]],
    MatchQ[e, Inactive[Total][_List] | Inactive[Apply][Times, _List]],
      parts = lcValue[sys, #] & /@ ObjectPart[e, 1];
      If[MemberQ[parts, $Failed], $Failed, If[ExpressionForm[e] === "Sum", Total[parts], Times @@ parts]],
    MatchQ[e, Inactive[Power][_, _Integer]],
      base = lcValue[sys, ObjectPart[e, 1]];
      If[base === $Failed, $Failed, base^ObjectPart[e, 2]],
    True, $Failed]
];

lcRational[value_] := With[{t = Together[value]}, {Expand[Numerator[t]], Expand[Denominator[t]]}];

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
    MatchQ[f, (KeyValuePattern[{"PositiveEnergyVector" -> _}]?(RecordQ["PositiveEnergyTheta"]))], <|"Kind" -> "Theta", "Momentum" -> ObjectPart[f, 1], "Source" -> f|>,
    MatchQ[f, (KeyValuePattern[{"Mode" -> _, "Projection" -> (KeyValuePattern[{"ProjectionDirection" -> _}]?(RecordQ["CutStateLightConeProjection"])), "Target" -> _, "Momenta" -> _List}]?(RecordQ["CutStateConstraintDelta"]))],
      value = lcValue[sys, Inactive[Total][Prepend[
        Inactive[Apply][Times, {(-1), <|"Metric" -> sys["Space"], "LeftVector" -> ObjectPart[f, 2, 1], "RightVector" -> #|>}] & /@ ObjectPart[f, 4], ObjectPart[f, 3]]]];
      If[value === $Failed, lcRecord[sys, None, f],
        <|"Kind" -> "Delta", "Rational" -> lcRational[value], "Source" -> f|>],
    MatchQ[f, (KeyValuePattern[{"Mode" -> _, "Projection" -> (KeyValuePattern[{"TransverseSpace" -> _}]?(RecordQ["CutStateTransverseProjection"])), "Target" -> 0, "Momenta" -> _List}]?(RecordQ["CutStateConstraintDelta"]))],
      combination = lcLinear[sys, Inactive[Total][ObjectPart[f, 4]]];
      If[combination === $Failed || ! AllTrue[Keys[combination], IntegerQ], lcRecord[sys, None, f],
        <|"Kind" -> "VectorDelta",
          "Coefficients" -> Table[Lookup[combination, j, 0], {j, Length[sys["Momenta"]]}],
          "Source" -> f|>],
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

(* The records of one product of factors. A positive-energy theta of a
   momentum on its own massless shell is theta(n.K): on that shell n.K and
   nbar.K have one sign. *)
lcRecords[sys_Association, factors_List] := Module[{records, shells},
  records = lcRecord[sys, #] & /@ factors;
  shells = Cases[records, r_ /; KeyExistsQ[r, "Shell"] && MatchQ[r["Source"], (KeyValuePattern[{"OnShellMomentum" -> _, "Mass" -> 0}]?(RecordQ["OnShellDelta"]))] :> r["Shell"]];
  Map[Function[record, If[record["Kind"] =!= "Theta", record,
    If[MemberQ[shells, record["Momentum"]],
      <|"Kind" -> "Theta", "Rational" -> lcRational[lcDot[sys, sys["Space"], sys["NVector"], record["Momentum"]]],
        "Source" -> record["Source"]|>,
      lcRecord[sys, None, record["Source"]]]]], records]
];

(* {A+, A-, AT}: the component maps of k -> M^-1 Lambda M k. *)
lcScalingMaps[matrix_?MatrixQ, weights_List] := With[{inverse = Inverse[matrix]},
  Table[inverse . DiagonalMatrix[lcLambda^ObjectPart[weights, All, c]] . matrix, {c, 3}]];

lcScalingRules[m_Integer, {ap_, am_, at_}] := Join[
  Table[lcA[j] -> Sum[ObjectPart[ap, j, l] lcA[l], {l, m}], {j, m}],
  Table[lcC[j] -> Sum[ObjectPart[am, j, l] lcC[l], {l, m}], {j, m}],
  {lcG[i_, j_] :> Sum[ObjectPart[at, i, l] ObjectPart[at, j, l2] lcG @@ Sort[{l, l2}], {l, m}, {l2, m}],
   lcGT[i_, j_] :> Sum[ObjectPart[at, i, l] ObjectPart[at, j, l2] lcGT @@ Sort[{l, l2}], {l, m}, {l2, m}],
   lcE[v_, j_] :> Sum[ObjectPart[at, j, l] lcE[v, l], {l, m}],
   lcET[v_, j_] :> Sum[ObjectPart[at, j, l] lcET[v, l], {l, m}]}];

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
  {ObjectPart[n, 1] - ObjectPart[d, 1], {ObjectPart[n, 2], ObjectPart[d, 2]}}
];

(* Algebraic region coefficients. Fourier kernels remain exact: a pointwise
   Taylor expansion of a phase does not establish an expansion of its integral.
   Delta support is carried into the subsequent complete-integrand calculation. *)
(* Apply declared scalar facts before choosing a lowest scaling power. *)
lcRefineRecord[record_Association,facts_] := Join[record,
  If[KeyExistsQ[record,"Rational"],<|"Rational"->lcRational[Simplify[Divide@@record["Rational"],facts]]|>,<||>],
  Association@Map[#->Simplify[record[#],facts]&,Intersection[Keys[record],{"Coefficients","Exponent","Power"}]]];

lcLeadingRecord[record_Association, rules_, maps_, transverseDimension_,facts_:True] := Module[
  {lead, coefficients, e, kind = record["Kind"], fixed},
  Switch[kind,
    "Constant" | "Measure", {0, record},
    "Value",
      lead = lcLeadingRational[record["Rational"], rules];
      If[lead === None, "Vanishing", {ObjectPart[lead, 1], Append[record, "Rational" -> ObjectPart[lead, 2]]}],
    "Denominator",
      lead = lcLeadingRational[record["Rational"], rules];
      If[lead === None, Failure["SingularRegionDenominator", <|"Factor" -> record["Source"]|>],
        {-record["Power"] ObjectPart[lead, 1], Append[record, "Rational" -> ObjectPart[lead, 2]]}],
    "Power",
      lead = lcLeadingRational[record["Rational"], rules];
      If[lead === None, Failure["SingularRegionPowerBase", <|"Factor" -> record["Source"]|>],
        {record["Exponent"] ObjectPart[lead, 1], Append[record, "Rational" -> ObjectPart[lead, 2]]}],
    "Exp", {0, record},
    "Delta",
      lead = lcLeadingRational[record["Rational"], rules];
      Which[
        lead === None, Failure["VanishingRegionDeltaArgument", <|"Factor" -> record["Source"]|>],
        FreeQ[ObjectPart[lead, 2], _?lcSymbolQ],
          If[TrueQ[Simplify[Divide@@lead[[2]]!=0,facts]],"Empty",
            Failure["UndecidedRegionDelta",<|"Factor"->record["Source"],"Condition"->(Divide@@lead[[2]]!=0)|>]],
        True, {-ObjectPart[lead, 1], Append[record, "Rational" -> ObjectPart[lead, 2]]}],
    "VectorDelta",
      coefficients = Expand[record["Coefficients"] . ObjectPart[maps, 3]];
      lead = If[#===0,None,lcLeadingRational[lcRational[#],{}]]&/@coefficients;
      If[DeleteCases[lead,None]==={},Return[Failure["VanishingRegionDeltaArgument",<|"Factor"->record["Source"]|>]]];
      e = Min[First/@DeleteCases[lead,None]];
      {-transverseDimension e, Append[record, "Coefficients" ->
        (If[#===None||First[#]=!=e,0,Divide@@Last[#]]&/@lead)]},
    "Theta",
      lead = lcLeadingRational[record["Rational"], rules];
      Which[lead === None,Failure["UndecidedRegionTheta", <|"Factor" -> record["Source"]|>],
        TrueQ[Divide@@lead[[2]]>0],{0,<|"Kind"->"Constant","Source"->1|>},
        TrueQ[Divide@@lead[[2]]<0],"Empty",
        True,{0, Append[record, "Rational" -> ObjectPart[lead, 2]]}],
    "Unknown",
      fixed = AllTrue[record["Momenta"], Function[j, AllTrue[maps, ObjectPart[#, j] === UnitVector[Length[#], j] &]]];
      If[fixed, {0, record}, Failure["UnexpandedRegionFactor", <|"Factor" -> record["Source"]|>]]
  ]
];

(* Constraint shears have unit determinant. Before taking leading powers,
   eliminate exact pivot roots from the other deltas, choosing pivots of
   lowest lambda order so independent constraints stay independent. Pivot
   rows retain their coefficient and hence their delta Jacobian. *)
lcJointDeltaLeading[records_List,rules_,maps_,transverseDimension_,facts_:True] := Module[
  {indices,scaled,pending,candidates,pivot,i,j,c,row,root,others,scalar,variables,num,den,
   coefficient,leading,identity=IdentityMatrix[Length[First[maps]]]},
  indices=Select[Range[Length[records]],MemberQ[{"Delta","VectorDelta"},records[[#,"Kind"]]]&];
  scaled=Association@Map[Function[k,k->If[records[[k,"Kind"]]==="VectorDelta",
    Append[records[[k]],"Coefficients"->Together[records[[k,"Coefficients"]].maps[[3]]]],
    First[lcSubstitute[{records[[k]]},rules]]]],indices];
  scalar=Select[indices,scaled[#]["Kind"]==="Delta"&];
  pending=Complement[indices,scalar];
  While[pending=!={},
    candidates=Flatten[Table[row=scaled[k]["Coefficients"];
      Table[If[row[[col]]===0,Nothing,
        {First[lcLeadingRational[lcRational[row[[col]]],{}]],k,col}],{col,Length[row]}],{k,pending}],1];
    If[candidates==={},Break[]];
    pivot=First[SortBy[candidates,First]];{i,j}=Rest[pivot];row=scaled[i]["Coefficients"];
    pending=DeleteCases[pending,i];
    root=Association@Table[If[col===j,Nothing,col->Together[-row[[col]]/row[[j]]]],{col,Length[row]}];
    Do[c=scaled[k]["Coefficients"];
      scaled[k]=Append[scaled[k],"Coefficients"->Together[c-c[[j]] row/row[[j]]]],{k,pending}];
    Do[scaled[k]=First[lcSubstitute[{scaled[k]},lcTransverseRules[j,root]]],{k,scalar}]
  ];
  pending=scalar;
  While[pending=!={},
    candidates=Flatten[Table[{num,den}=scaled[k]["Rational"];
      If[!FreeQ[den,_?lcSymbolQ],{},
        variables=DeleteDuplicates@Cases[num,_?lcSymbolQ,{0,Infinity}];
        Table[coefficient=Coefficient[num,v];
          If[Exponent[num,v]=!=1 || coefficient===0 || !FreeQ[coefficient,_?lcSymbolQ] ||
              First[lcLeadingRational[lcRational[coefficient/den],{}]]=!=
                First[lcLeadingRational[scaled[k]["Rational"],{}]],Nothing,
            {First[lcLeadingRational[lcRational[coefficient/den],{}]],k,v}],{v,variables}]],{k,pending}],1];
    If[candidates==={},Break[]];
    pivot=First[SortBy[candidates,First]];{i,j}=Rest[pivot];num=scaled[i]["Rational"][[1]];
    root=Together[j-num/Coefficient[num,j]];pending=DeleteCases[pending,i];
    Do[scaled[k]=First[lcSubstitute[{scaled[k]},{j->root}]],{k,pending}]
  ];
  Association@Map[Function[k,k->lcLeadingRecord[lcRefineRecord[scaled[k],facts],{},
    {identity,identity,identity},transverseDimension,facts]],indices]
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
  y = Table[executionSymbol["gordan"], Length[linear]];
  FindInstance[And @@ Thread[y >= 0] && Total[y] == 1 && And @@ Thread[y . coefficients == 0], y] === {}
];

(* Expand the algebraic density of a whole region term, retaining its exact
   Fourier kernel. Test the inexpensive support records before denominators.
   Power is the algebraic degree, including the measure Jacobian; it is not a
   selection rule or the asymptotic degree of the oscillatory integral.
   lead gives the leading term of one record under the scaling maps. *)
lcRegionLeading[records_List,matrix_?MatrixQ,weights_List,transverseDimension_,lead_:lcLeadingRecord,facts_:True] := Module[
  {maps,rules,m=Length[matrix],cheap,costly,results,jacobian,leading},
  maps=lcScalingMaps[matrix,weights];
  rules=lcScalingRules[m,maps];
  jacobian=Total[ObjectPart[weights, All, 1]+ObjectPart[weights, All, 2]+transverseDimension ObjectPart[weights, All, 3]];
  cheap=Select[Range[Length[records]],!MemberQ[{"Value","Denominator"},ObjectPart[records, #, "Kind"]]&];
  costly=Complement[Range[Length[records]],cheap];
  results=lcJointDeltaLeading[records,rules,maps,transverseDimension,facts];
  Do[If[!KeyExistsQ[results,i],results[i]=lead[records[[i]],rules,maps,transverseDimension]],{i,cheap}];
  If[AnyTrue[results,FailureQ],Return[SelectFirst[Values[results],FailureQ]]];
  If[MemberQ[results,"Empty"|"Vanishing"],Return[<|"Outcome"->"EmptySupport"|>]];
  If[!lcThetaSupportQ[Cases[Values[results],{_,r_Association/;r["Kind"]==="Theta"}:>
      ObjectPart[r["Rational"], 1]/ObjectPart[r["Rational"], 2]]],Return[<|"Outcome"->"EmptySupport"|>]];
  Do[results[i]=lead[ObjectPart[records, i],rules,maps,transverseDimension],{i,costly}];
  If[AnyTrue[results,FailureQ],Return[SelectFirst[Values[results],FailureQ]]];
  If[MemberQ[results,"Vanishing"],Return[<|"Outcome"->"EmptySupport"|>]];
  leading=Values[KeySort[results]];
  <|"Outcome"->"Leading","Power"->jacobian+Total[FirstArgument/@leading],"Records"->(Last/@leading)|>
];

(* Records in the basis q = M k. The component symbols keep their heads and
   now refer to the q momenta. *)
lcChangeBasis[records_List, matrix_?MatrixQ] := Module[{inverse = Inverse[matrix], rules},
  rules = lcScalingRules[Length[matrix], {inverse, inverse, inverse}];
  Map[Function[record, Switch[record["Kind"],
    "VectorDelta", Append[record, "Coefficients" -> record["Coefficients"] . inverse],
    "Unknown", Append[record, "Momenta" -> Union @@ (Flatten[Position[ObjectPart[inverse, #], x_ /; x =!= 0, {1},
      Heads -> False]] & /@ record["Momenta"])],
    _, ObjectPart[lcSubstitute[{record}, rules], 1]]], records]
];

lcSubstitute[records_List, rules_] := Map[If[KeyExistsQ[#, "Rational"],
  Append[#, "Rational" -> lcRational[(ObjectPart[#["Rational"], 1] /. rules)/(ObjectPart[#["Rational"], 2] /. rules)]], #] &, records];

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
    Do[record = ObjectPart[current, i];
      Which[
        record["Kind"] === "Delta" && FreeQ[ObjectPart[record["Rational"], 2], _?lcSymbolQ],
          p = ObjectPart[record["Rational"], 1];
          symbol = SelectFirst[Union[Cases[p, _lcA | _lcC, {0, Infinity}]],
            ! MemberQ[blocked, FirstArgument[#]] && Exponent[p, #] === 1 && FreeQ[D[p, #], _?lcSymbolQ] &, None];
          If[symbol =!= None, found = {i, symbol}; Break[]],
        record["Kind"] === "VectorDelta",
          c = record["Coefficients"];
          j0 = SelectFirst[Range[Length[c]], ObjectPart[c, #] =!= 0 && NumericQ[ObjectPart[c, #]] && ! MemberQ[blocked, #] &, None];
          If[j0 =!= None, found = {i, j0}; Break[]]],
      {i, Length[current]}];
    If[found === None, Break[]];
    record = ObjectPart[current, ObjectPart[found, 1]];
    current = Delete[current, ObjectPart[found, 1]];
    If[record["Kind"] === "Delta",
      symbol = ObjectPart[found, 2]; p = ObjectPart[record["Rational"], 1];
      current = lcSubstitute[current, {symbol -> Expand[symbol - p/D[p, symbol]]}];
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
lcPolynomialWeight[p_, u_] := Module[{q = Expand[p], variables, monomials, weights},
  If[q === 0, Return[{0, {}}]];
  variables = Union[Cases[q, _?lcSymbolQ, {0, Infinity}]];
  If[variables === {}, Return[{0, {}}]];
  monomials = Keys[CoefficientRules[q, variables]];
  weights = lcMonomialWeight[#, variables, u] & /@ monomials;
  {FirstArgument[weights], (# - FirstArgument[weights] == 0) & /@ Rest[weights]}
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
    add[ObjectPart[n, 2]]; add[ObjectPart[d, 2]]; ObjectPart[n, 1] - ObjectPart[d, 1]];
  degree = Total[Table[ObjectPart[{1, 1, transverseDimension}, c] u[l, c], {l, m}, {c, 3}], 2] -
    Total[(ObjectPart[{1, 1, transverseDimension}, ObjectPart[#, 1]] u[ObjectPart[#, 2], ObjectPart[#, 1]]) & /@ eliminated];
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
          add[(u[#, 3] - u[FirstArgument[nonzero], 3] == 0) & /@ Rest[nonzero]];
          degree += -transverseDimension u[FirstArgument[nonzero], 3]],
      "Unknown", add[Flatten[Table[u[l, c] == 0, {l, record["Momenta"]}, {c, 3}]]]],
    {record, reduced}];
  equations = DeleteCases[equations, True];
  system = If[equations === {}, ConstantArray[0, {1, Length[unknowns]}],
    Normal[ObjectPart[CoefficientArrays[equations /. Equal[a_, b_] :> a - b, unknowns], 2]]];
  null = NullSpace[system];
  degrees = Together[degree /. Thread[unknowns -> #]] & /@ null;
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
  vectors = Union[Cases[records, (lcE | lcET)[v_, _] :> v, Infinity]];
  relations = Join[
    Cases[records, r_Association /; r["Kind"] === "Delta" && FreeQ[ObjectPart[r["Rational"], 2], _?lcSymbolQ] :>
      ObjectPart[r["Rational"], 1]],
    Flatten[Cases[records, r_Association /; r["Kind"] === "VectorDelta" :> With[{c = r["Coefficients"]},
      Join[Table[Sum[ObjectPart[c, j] lcG @@ Sort[{j, i}], {j, Length[c]}], {i, Length[c]}],
        Table[Sum[ObjectPart[c, j] lcE[v, j], {j, Length[c]}], {v, vectors}]]]]]];
  relations = DeleteCases[Expand[relations], 0];
  If[relations === {}, Return[Function[x, Expand[x]]]];
  variables = Union[Cases[relations, _?lcSymbolQ, Infinity]];
  basis = GroebnerBasis[relations, variables, CoefficientDomain -> RationalFunctions];
  With[{b = basis, v = variables},
    Function[x, Together[ObjectPart[PolynomialReduce[Expand[x], b, Union[v, Cases[x, _?lcSymbolQ, Infinity]],
      CoefficientDomain -> RationalFunctions], 2]]]]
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
  (* A singular quadratic form can still have its zero modes fixed by linear
     denominators. The Gaussian polynomial criterion does not apply there. *)
  If[uPolynomial === 0, Return[None]];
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
lcScalelessSubintegral[records_List, loops_List, normalization_] := Module[{reduce},
  If[loops === {}, Return[None]];
  reduce = lcSupportReduction[records];
  Catch[Do[With[{found = lcLeePomeransky[records, reduce, subset, normalization]},
      If[AssociationQ[found], Throw[found, lcScalelessSubintegral]]],
    {subset, Subsets[loops, {1, Length[loops]}]}]; None, lcScalelessSubintegral]
];

(* Inverse map of components to IR, used when a leading term must be handed on. *)
lcSymbolIR[sys_Association, x_] := Module[{k = sys["Momenta"], dot, n = sys["NVector"], nb = sys["NBarVector"], s = sys["Space"]},
  dot[a_, b_] := <|"Metric" -> s, "LeftVector" -> a, "RightVector" -> b|>;
  Replace[x, {
    lcA[j_] :> dot[n, ObjectPart[k, j]], lcC[j_] :> dot[nb, ObjectPart[k, j]],
    lcG[i_, j_] :> Inactive[Total][{dot[ObjectPart[k, i], ObjectPart[k, j]],
      Inactive[Apply][Times, {(-1/sys["N"]), dot[n, ObjectPart[k, i]], dot[nb, ObjectPart[k, j]]}],
      Inactive[Apply][Times, {(-1/sys["N"]), dot[nb, ObjectPart[k, i]], dot[n, ObjectPart[k, j]]}]}],
    lcE[v_, j_] :> dot[v, ObjectPart[k, j]],
    lcGT[i_, j_] :> <|"Metric" -> sys["Transverse"], "LeftVector" -> ObjectPart[k, i], "RightVector" -> ObjectPart[k, j]|>,
    lcET[v_, j_] :> <|"Metric" -> sys["Transverse"], "LeftVector" -> v, "RightVector" -> ObjectPart[k, j]|>,
    lcX[v_, w_] :> dot[v, w], lcXT[v_, w_] :> <|"Metric" -> sys["Transverse"], "LeftVector" -> v, "RightVector" -> w|>}]
];

lcOrdinaryIR[sys_, x_] := Which[
  FreeQ[x, _?lcSymbolQ | _lcX | _lcXT | Inactive[Identity][_]], (x),
  MatchQ[x, Inactive[Identity][_]], ObjectPart[x, 1],
  lcSymbolQ[x] || MatchQ[x, _lcX | _lcXT], lcSymbolIR[sys, x],
  Head[x] === Plus, Inactive[Total][lcOrdinaryIR[sys, #] & /@ ExpressionArguments[x]],
  Head[x] === Times, Inactive[Apply][Times, lcOrdinaryIR[sys, #] & /@ ExpressionArguments[x]],
  Head[x] === Power, Inactive[Power][lcOrdinaryIR[sys, ObjectPart[x, 1]], lcOrdinaryIR[sys, ObjectPart[x, 2]]],
  True, Failure["UnrepresentableRegionValue", <|"Value" -> x|>]
];

lcRationalIR[sys_, {num_, den_}] := lcOrdinaryIR[sys, Together[num/den]];

(* A leading record as an IR factor; an unchanged record keeps its source. *)
lcRecordIR[sys_Association, original_Association, record_Association] := Module[{coefficients},
  If[record === original, Return[record["Source"]]];
  Switch[record["Kind"],
    "Constant" | "Measure" | "Unknown", record["Source"],
    "Value", lcRationalIR[sys, record["Rational"]],
    "Denominator", <|"Base" -> lcRationalIR[sys, record["Rational"]], "Multiplicity" -> record["Power"], "Prescription" -> record["Prescription"]|>,
    "Power", Inactive[Power][lcRationalIR[sys, record["Rational"]], (record["Exponent"])],
    "Exp", Inactive[Exp][lcRationalIR[sys, record["Rational"]]],
    "Delta", Inactive[DiracDelta][lcRationalIR[sys, record["Rational"]]],
    "Theta", Inactive[HeavisideTheta][lcRationalIR[sys, record["Rational"]]],
    "VectorDelta",
      coefficients = record["Coefficients"];
      If[! MatchQ[record["Source"], (KeyValuePattern[{"Mode" -> _, "Projection" -> _?(RecordQ["CutStateTransverseProjection"]), "Target" -> _, "Momenta" -> _List}]?(RecordQ["CutStateConstraintDelta"]))],
        Failure["UnrepresentableRegionTransverseDelta", <|"Coefficients" -> coefficients|>],
        ReplaceObjectPart[record["Source"], 4 -> MapThread[
          If[#1===0,Nothing,If[#1===1,#2,Inactive[Apply][Times,{#1,#2}]]] &,
          {coefficients,sys["Momenta"]}]]]
  ]
];

lcTermIR[sys_Association, originals_List, records_List, coefficient_] := Module[{factors},
  factors = MapThread[lcRecordIR[sys, #1, #2] &, {originals, records}];
  If[AnyTrue[factors, FailureQ], SelectFirst[factors, FailureQ],
    canonicalizeIR[Inactive[Apply][Times, Prepend[factors, (coefficient)]]]]
];
