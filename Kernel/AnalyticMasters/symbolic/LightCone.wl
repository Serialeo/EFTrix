(* Light-cone parametrization of positive-energy cut family integrals.

   A family whose linear cuts fix the projection of massless cut momenta on
   one null external direction nb is written in the frame (n, nb, transverse)
   with n a null combination of externals and alpha = n.nb:
     d^D k delta(k^2) = da d^(D-2)kappa /(2|a|),  a = nb.k,  n.k = alpha|kappa|^2/(2a).
   The linear nb-cuts fix the a's; the remaining a is a fraction on the
   interval allowed by positive energy. A cut momentum that is dependent on
   the chosen parton basis gives a constraint linear in mu = n.e for one
   external e. Every other factor is rewritten on that support. With no
   uncut factors the quadratic and transverse linear deltas are eliminated
   directly by their constrained sphere density. With uncut factors the
   constraint is represented by its Mellin transform in |mu|.
   Transverse linear cuts are Fourier deltas and all uncut factors are
   semidefinite quadratic forms in kappa with a definite sign; the transverse
   Gaussian then gives a projective Schwinger (Euler) integrand.

   Sectors: s = +-1 orients nb (s nb future, support IRPositiveEnergyTheta),
   sigma = +-1 is the sign of alpha. Each sector carries its parameter
   conditions; outside them the sector vanishes. None means the family is
   not of this form; no approximation is made. *)

ClearAll[ibpLightConeVectorDot, ibpLightConeBasisDot, ibpLightConeFrame,
  ibpLightConeQuadraticForm, ibpLightConeFormSign, ibpLightConeSector, ibpLightConeTransverseContraction,
  ibpLightConeCutSector, ibpLightConeKK, ibpLightConeKE];

ibpLightConeBasisDot[ibpLightConeN, ibpLightConeNb, alpha_, _] := alpha;
ibpLightConeBasisDot[ibpLightConeNb, ibpLightConeN, alpha_, _] := alpha;
ibpLightConeBasisDot[ibpLightConeN | ibpLightConeNb, _, __] := 0;
ibpLightConeBasisDot[_, ibpLightConeN | ibpLightConeNb, __] := 0;
ibpLightConeBasisDot[ibpLightConeK[i_], ibpLightConeK[j_], __] := -ibpLightConeKK @@ Sort[{i, j}];
ibpLightConeBasisDot[ibpLightConeK[i_], ibpLightConeE[m_], __] := -ibpLightConeKE[i, m];
ibpLightConeBasisDot[ibpLightConeE[m_], ibpLightConeK[i_], __] := -ibpLightConeKE[i, m];
ibpLightConeBasisDot[ibpLightConeE[m_], ibpLightConeE[k_], _, gram_] := gram[[m, k]];

(* Minkowski product of two vectors given as basis coefficient associations. *)
ibpLightConeVectorDot[u_Association, v_Association, alpha_, gram_] := Total[Flatten[
  KeyValueMap[Function[{bu, cu}, KeyValueMap[Function[{bv, cv},
    cu cv ibpLightConeBasisDot[bu, bv, alpha, gram]], v]], u]]];

ibpLightConeTransverseContraction[left_,matrix_,right_,gram_] :=
  If[gram==={},0,Tr[Transpose[left].matrix.right.gram]];

(* Euclidean quadratic form kappa.A.kappa + 2 Sum_i (B_i,kappa_i) + constant, with
   B_i = Sum_b F[[i,b]]/2 e_b over the independent transverse externals. *)
ibpLightConeQuadraticForm[expression_, loops_Integer, basis_List] := Module[
  {x = Expand[expression], A, F, constant, i, j, b, k},
  A = Table[If[i === j, Coefficient[x, ibpLightConeKK[i, i]],
    Coefficient[x, ibpLightConeKK @@ Sort[{i, j}]]/2], {i, loops}, {j, loops}];
  F = Table[Coefficient[x, ibpLightConeKE[i, b]], {i, loops}, {b, basis}];
  constant = Expand[x - Sum[If[i <= j, Coefficient[x, ibpLightConeKK[i, j]] ibpLightConeKK[i, j], 0],
      {i, loops}, {j, loops}] -
    Sum[F[[i, k]] ibpLightConeKE[i, basis[[k]]], {i, loops}, {k, Length[basis]}]];
  If[! FreeQ[constant, ibpLightConeKK | ibpLightConeKE], Return[None]];
  Map[Together, <|"A" -> A, "F" -> F, "C" -> constant|>, {2}]
];

(* sigma with sigma R >= 0 for all transverse momenta, or None. A maximal
   nonsingular principal block is a generalized inverse of a semidefinite
   form; the linear part must lie in its range. *)
ibpLightConeFormSign[form_Association, gram_, assumptions_] := Module[
  {A = form["A"], F = form["F"], constant = form["C"], rows, block, min, semidefinite, rest, sub},
  rows = Select[Range[Length[A]], AnyTrue[A[[#]], # =!= 0 &] &];
  If[rows === {}, Return[If[AllTrue[Flatten[F], # === 0 &],
    Which[TrueQ[Simplify[constant > 0, assumptions]], 1, TrueQ[Simplify[constant < 0, assumptions]], -1, True, None],
    None]]];
  If[AnyTrue[Complement[Range[Length[A]], rows], AnyTrue[F[[#]], # =!= 0 &] &], Return[None]];
  semidefinite[M_] := AllTrue[Flatten[Table[Together[Det[M[[sub, sub]]]],
      {sub, Subsets[Range[Length[M]], {1, Length[M]}]}]],
    # === 0 || TrueQ[Simplify[# >= 0, assumptions]] &];
  block = Last@SortBy[Select[Subsets[rows, {1, Length[rows]}], Together[Det[A[[#, #]]]] =!= 0 &], Length];
  rest = Complement[Range[Length[A]], block];
  If[rest =!= {} && gram =!= {} && Together[F[[rest]] - A[[rest, block]].Inverse[A[[block, block]]].F[[block]]] =!=
      ConstantArray[0, {Length[rest], Length[First[F]]}], Return[None]];
  min = Together[constant - ibpLightConeTransverseContraction[
    F[[block]],Inverse[A[[block,block]]],F[[block]],gram]/4];
  Which[
    semidefinite[A] && (min === 0 || TrueQ[Simplify[min >= 0, assumptions]]), 1,
    semidefinite[-A] && (min === 0 || TrueQ[Simplify[min <= 0, assumptions]]), -1,
    True, None]
];

(* Frame data common to all sectors, or None. *)
ibpLightConeFrame[problem_IBPReductionProblemIR, integral_IBPIntegralIR, choice_Integer : 1] := Module[
  {data = problem[[2]], powers, cut, active, loops, external, products, dot, energy, quadratic,
   linearIndices, linear, nullCuts, otherCuts, nb, n, alpha, transverseGram, basis, transverse,
   nComponents, vectors, cutMatrix, shifts, subsets, chosen, dependent, inverse, aSymbols,
   bSymbols, partons, vectorOf, invariants, scalar, onShell, cutScales, nValues, dependentCut = None,
   substitute, fixed, aSolution, jacobian, free, energies, forms, linearForms, uncut, constraint,
   euclidean, loopCount, externalCount, i, j, k, m, a, b, e, l},
  powers = ibpIntegralEffectivePowers[integral, data];
  cut = Flatten@Position[data["Cut"], 1];
  active = Union[cut, Flatten@Position[powers, p_ /; p =!= 0, {1}, Heads -> False]];
  loops = data["LoopMomenta"]; external = data["ExternalMomenta"]; products = data["ScalarProducts"];
  loopCount = Length[loops]; externalCount = Length[external];
  energy = Lookup[data, "CutEnergyMomenta", None];
  If[energy === None || cut === {} || AnyTrue[powers[[cut]], # =!= 1 &], Return[None]];
  dot[a_, b_] := Together[Expand[a b] /. products];
  quadratic = Select[cut, energy[[#]] =!= 0 &];
  linearIndices = Complement[cut, quadratic];
  (* Linear cuts: constant minus w.(beta.l) with a rank-one coefficient matrix. *)
  linear = Table[Module[{p = Expand[data["Propagators"][[i]]], matrix, position},
      matrix = Table[Coefficient[p, e l], {e, external}, {l, loops}];
      If[MatrixRank[matrix] =!= 1 || ! FreeQ[p /. Thread[external -> 0], Alternatives @@ loops],
        Return[None, Module]];
      position = FirstPosition[matrix, x_ /; x =!= 0, None, {2}, Heads -> False];
      <|"Index" -> i, "Direction" -> Expand[matrix[[All, position[[2]]]].external]|>],
    {i, linearIndices}];
  If[MemberQ[linear, None], Return[None]];
  nullCuts = Select[linear, dot[#["Direction"], #["Direction"]] === 0 &];
  otherCuts = Complement[linear, nullCuts];
  If[nullCuts === {}, Return[None]];
  nb = nullCuts[[1, "Direction"]];
  If[! AllTrue[nullCuts, FreeQ[Together[Expand[#["Direction"]]/nb], Alternatives @@ external] &],
    Return[None]];
  n = SelectFirst[external, dot[#, nb] =!= 0 &, None];
  If[n === None, Return[None]];
  n = Expand[n - dot[n, n]/(2 dot[n, nb]) nb];
  alpha = dot[n, nb];
  (* Transverse parts of the externals: an independent subset and the
     components of the others in it (the transverse space is Euclidean). *)
  transverseGram = Table[Together[dot[external[[a]], external[[b]]] -
      (dot[external[[a]], nb] dot[external[[b]], n] + dot[external[[a]], n] dot[external[[b]], nb])/alpha],
    {a, externalCount}, {b, externalCount}];
  basis = {};
  Do[If[MatrixRank[transverseGram[[Append[basis, m], Append[basis, m]]]] > Length[basis], AppendTo[basis, m]],
    {m, externalCount}];
  transverse = If[basis==={},ConstantArray[<||>,externalCount],Table[If[MemberQ[basis, m], <|ibpLightConeE[m] -> 1|>,
      AssociationThread[ibpLightConeE /@ basis,
        Together /@ (Inverse[transverseGram[[basis, basis]]].transverseGram[[basis, m]])]], {m, externalCount}]];
  nComponents = Table[Unique["EFTrix`Private`lightConeNE$", {Temporary}], externalCount];
  vectors = Table[Join[<|ibpLightConeN -> dot[external[[m]], nb]/alpha,
      ibpLightConeNb -> nComponents[[m]]/alpha|>, transverse[[m]]], {m, externalCount}];
  (* Parton basis: L independent cut energy momenta. *)
  cutMatrix = Table[Coefficient[energy[[i]], l], {i, quadratic}, {l, loops}];
  shifts = Expand[energy[[quadratic]] /. Thread[loops -> 0]];
  subsets = Select[Subsets[Range[Length[quadratic]], {loopCount}], Det[cutMatrix[[#]]] =!= 0 &];
  If[subsets === {}, Return[None]];
  subsets = SortBy[subsets, {Abs[Det[cutMatrix[[#]]]] =!= 1, #} &];
  If[choice > Length[subsets], Return[None]];
  chosen = subsets[[choice]];
  dependent = Complement[Range[Length[quadratic]], chosen];
  If[Length[dependent] > 1, Return[None]];
  inverse = Inverse[cutMatrix[[chosen]]];
  aSymbols = Table[Unique["EFTrix`Private`lightConeA$", {Temporary}], loopCount];
  bSymbols = Table[Unique["EFTrix`Private`lightConeB$", {Temporary}], loopCount];
  partons = Table[<|ibpLightConeN -> aSymbols[[j]]/alpha, ibpLightConeNb -> bSymbols[[j]]/alpha,
    ibpLightConeK[j] -> 1|>, {j, loopCount}];
  vectorOf[v_] := Module[{c = Expand[v], sum = <||>, add},
    add[assoc_, f_] := KeyValueMap[(sum[#1] = Lookup[sum, Key[#1], 0] + f #2) &, assoc];
    Do[With[{cl = Coefficient[c, loops[[j]]]}, If[cl =!= 0,
      Do[If[inverse[[j, i]] =!= 0, add[partons[[i]], cl inverse[[j, i]]];
        Do[With[{cs = Coefficient[shifts[[chosen[[i]]]], external[[m]]]},
          If[cs =!= 0, add[vectors[[m]], -cl inverse[[j, i]] cs]]], {m, externalCount}]], {i, loopCount}]]],
      {j, loopCount}];
    Do[With[{ce = Coefficient[c, external[[m]]]}, If[ce =!= 0, add[vectors[[m]], ce]]], {m, externalCount}];
    Map[Together, sum]];
  (* Invariant symbols defined by exactly one scalar product are restored to
     that product. For an affine relation P = a s + b the inverse is
     s = (P - b)/a on its nonsingular chart, not P/a. Nonpolynomial
     dependence is not an affine coordinate change. *)
  invariants = Module[{symbols = Map[Cases[Last[#], y_Symbol /; Context[y] =!= "System`", {0, Infinity}] &, products], own},
    Flatten@Table[own = Select[DeleteDuplicates[symbols[[k]]], Count[Flatten[symbols], #] === 1 &];
      If[Length[own] === 1 && PolynomialQ[Last[products[[k]]], First[own]] &&
          Exponent[Last[products[[k]]], First[own]] === 1,
        First[own] -> Together[(First[products[[k]]] -
          Coefficient[Last[products[[k]]], First[own], 0])/
          Coefficient[Last[products[[k]]], First[own]]], {}],
      {k, Length[products]}]];
  scalar[p0_] := Module[{p = Expand[p0 /. invariants], variables = Join[loops, external]},
    Total[Map[Function[rule, Module[{degree = Total[rule[[1]]], index},
      Which[degree === 0, rule[[2]],
        degree === 2, index = Flatten[Table[ConstantArray[k, rule[[1, k]]], {k, Length[variables]}]];
          rule[[2]] ibpLightConeVectorDot[vectorOf[variables[[index[[1]]]]],
            vectorOf[variables[[index[[2]]]]], alpha, transverseGram],
        True, Throw[None, ibpLightConeFrame]]]], CoefficientRules[p, variables]]]];
  Catch[
  onShell = Thread[bSymbols -> Table[alpha ibpLightConeKK[j, j]/(2 aSymbols[[j]]), {j, loopCount}]];
  nValues = Thread[nComponents -> (dot[#, n] & /@ external)];
  cutScales = Table[Module[{value = Expand[scalar[data["Propagators"][[quadratic[[chosen[[j]]]]]]]], c},
      c = Together[-Coefficient[value, ibpLightConeKK[j, j]]];
      If[c === 0 || Together[(value - c * (2 aSymbols[[j]] bSymbols[[j]]/alpha - ibpLightConeKK[j, j])) /. nValues] =!= 0,
        Throw[None, ibpLightConeFrame]];
      c], {j, loopCount}];
  (* The dependent cut momentum: linear in one n-component mu. *)
  If[dependent =!= {}, Module[{value, candidates, m0, lambda},
    value = Expand[scalar[data["Propagators"][[quadratic[[First[dependent]]]]]] /. onShell];
    candidates = Select[Range[externalCount], ! FreeQ[value, nComponents[[#]]] &];
    If[candidates === {}, Throw[None, ibpLightConeFrame]];
    m0 = First[candidates]; value = value /. Delete[nValues, m0];
    If[Exponent[value, nComponents[[m0]]] =!= 1, Throw[None, ibpLightConeFrame]];
    lambda = Together[Coefficient[value, nComponents[[m0]]]];
    If[! FreeQ[lambda, ibpLightConeKK | ibpLightConeKE], Throw[None, ibpLightConeFrame]];
    dependentCut = <|"Value" -> dot[external[[m0]], n], "Coefficient" -> lambda,
      "Star" -> Together[Expand[-(value /. nComponents[[m0]] -> 0)/lambda]],
      "Energy" -> Together[vectorOf[energy[[quadratic[[First[dependent]]]]]][ibpLightConeN] alpha],
      "Rule" -> {nComponents[[m0]] -> Together[Expand[-(value /. nComponents[[m0]] -> 0)/lambda]]}|>]];
  substitute[e_] := Together[Expand[e /. onShell /. If[dependentCut === None, {}, dependentCut["Rule"]] /. nValues]];
  (* Null cuts fix a's. *)
  fixed = substitute[scalar[data["Propagators"][[#["Index"]]]]] & /@ nullCuts;
  If[! FreeQ[fixed, ibpLightConeKK | ibpLightConeKE], Throw[None, ibpLightConeFrame]];
  aSolution = Quiet@Solve[Thread[fixed == 0], aSymbols];
  If[! MatchQ[aSolution, {{__Rule}}], Throw[None, ibpLightConeFrame]];
  aSolution = First[aSolution];
  jacobian = 1/Abs[Det[D[fixed, {First /@ aSolution}]]];
  free = Complement[aSymbols, First /@ aSolution];
  If[Length[free] > 1, Throw[None, ibpLightConeFrame]];
  energies = Join[aSymbols, If[dependentCut === None, {}, {dependentCut["Energy"]}]] /. aSolution;
  (* Transverse cuts are linear deltas in kappa; uncut factors are forms. *)
  linearForms = Map[Function[c, Module[{q = ibpLightConeQuadraticForm[
        substitute[scalar[data["Propagators"][[c["Index"]]]]] /. aSolution, loopCount, basis]},
      If[q === None || ! AllTrue[Flatten[q["A"]], # === 0 &], Throw[None, ibpLightConeFrame]]; q]], otherCuts];
  uncut = Select[active, ! MemberQ[cut, #] &];
  If[AnyTrue[powers[[uncut]], ! (IntegerQ[#] && # > 0) &], Throw[None, ibpLightConeFrame]];
  forms = Table[Module[{q = ibpLightConeQuadraticForm[substitute[scalar[data["Propagators"][[i]]]] /. aSolution,
        loopCount, basis]}, If[q === None, Throw[None, ibpLightConeFrame]]; Append[q, "Power" -> powers[[i]]]], {i, uncut}];
  constraint = If[dependentCut === None, None, Module[{q = ibpLightConeQuadraticForm[dependentCut["Star"] /. aSolution, loopCount, basis]},
    If[q === None, Throw[None, ibpLightConeFrame]]; q]];
  euclidean = -transverseGram[[basis, basis]];
  <|"NullDirection" -> nb, "Alpha" -> alpha, "Free" -> free, "ASolution" -> aSolution,
    "Energies" -> energies, "CutJacobian" -> jacobian, "DependentCut" -> dependentCut, "Linear" -> linearForms,
    "Uncut" -> forms, "Constraint" -> constraint, "BasisA" -> (aSymbols /. aSolution),
    "CutScales" -> cutScales, "LoopJacobian" -> Abs[Det[cutMatrix[[chosen]]]]^-data["Dimension"],
    "Gram" -> euclidean, "Loops" -> loopCount, "Dimension" -> data["Dimension"]|>,
  ibpLightConeFrame]
];

(* Direct elimination of one definite quadratic delta and independent
   transverse linear deltas. For Q=k.A.k+2 B.k+C and L.k+c=0,

     W=L.A^-1.L^T, v=c-L.A^-1.B,
     minimum=C-B.A^-1.B+v.W^-1.v, tau=sign(A) (mu-minimum),
     density=Pi^nu tau^(nu-1)/(Gamma[nu] det(sign A)^(d/2)
       Sqrt[det(sign W)]), nu=(loops d-number of linear cuts)/2.

   The radial delta includes its Jacobian; the longitudinal and original
   dependent-cut Jacobians are already in scalar. The real sphere exists
   only at tau>0. Its Euclidean Gram chart is a value condition, not a
   zero outside that chart or a dimensional convergence restriction.
   This Euler chart has fraction-independent W and tau; its remaining
   fraction density goes to the same Euler/Barnes grammar. *)
ibpLightConeCutSector[frame_Association, parameterConditions_List, assumptions_, scalar_,
    fraction_, orientation_Integer] := Module[
  {q=frame["Constraint"], gram=frame["Gram"], linear=frame["Linear"],
   d=frame["Dimension"]-2, m=Length[frame["Linear"]], sign, inverse, b, W, v,
   minimum, threshold, determinant, linearDeterminant, nu, geometry, density},
  determinant=Together[Det[q["A"]]];
  If[determinant===0,Return[None]];
  (* Definiteness concerns the quadratic part, independent of its shift. *)
  sign=ibpLightConeFormSign[<|"A"->q["A"],"F"->0 q["F"],"C"->0|>,gram,assumptions];
  If[sign===None || !TrueQ[Simplify[sign^frame["Loops"] determinant>0,assumptions]],Return[None]];
  inverse=Together[Inverse[q["A"]]];b=q["F"]/2;
  W=Table[Together[ibpLightConeTransverseContraction[linear[[i,"F"]],inverse,
    linear[[j,"F"]],gram]],{i,m},{j,m}];
  linearDeterminant=If[m===0,1,Together[Det[W]]];
  If[linearDeterminant===0,Return[None]];
  v=Table[Together[linear[[i,"C"]]-ibpLightConeTransverseContraction[
    linear[[i,"F"]],inverse,b,gram]],{i,m}];
  minimum=Together[q["C"]-ibpLightConeTransverseContraction[b,inverse,b,gram]+
    If[m===0,0,v.Inverse[W].v]];
  threshold=Together[sign * (frame["DependentCut"]["Value"]-minimum)];
  If[!FreeQ[{W,threshold},Alternatives@@frame["Free"]],Return[None]];
  geometry=Element[Flatten[gram],Reals]&&And@@Table[
    Together[Det[gram[[Range[i],Range[i]]]]]>0,{i,Length[gram]}];
  (* This ordinary sphere density requires strictly independent linear
     cuts throughout the chart, including parameter-dependent coefficients. *)
  If[!TrueQ[Simplify[sign^m linearDeterminant>0,assumptions&&geometry]],Return[None]];
  nu=Together[(frame["Loops"] d-m)/2];
  density=(sign^frame["Loops"] determinant)^(-d/2) *
    (sign^m linearDeterminant)^(-1/2) threshold^(nu-1);
  {<|"Conditions"->analyticConditionList[And@@parameterConditions&&threshold>0],
    "Support"->IRPositiveEnergyTheta[Expand[orientation frame["NullDirection"]]],
    "Prefactor"->Pi^nu/Gamma[nu],"Integrand"->scalar density,
    "Projective"->{},"Fraction"->fraction,"Mellin"->None,
    "ConvergenceConditions"->Re[d]>0&&Re[nu]>0,
    "ValueConditions"->geometry,"Assumptions"->assumptions&&geometry&&threshold>0|>}
];

(* One sector: a directly eliminated cut density or a projective Schwinger
   Euler integrand, with its free fraction and optional Mellin scale. *)
ibpLightConeSector[frame_Association, orientation_Integer, alphaSign_Integer, conditions_List] := Module[
  {assumptions, lower = {}, upper = {}, bound, region, a, parameterConditions, scalar, forms, signs,
   schwinger = {}, xi, A, B, constant, U, adjugate, linear = frame["Linear"], m, W, v, V, F, total, omega,
   d = frame["Dimension"] - 2, loops = frame["Loops"], gram = frame["Gram"], integrand, prefactor,
   constraintSign = None, abs, r, i, j, f},
  parameterConditions = Join[{alphaSign frame["Alpha"] > 0}, conditions];
  (* positivity of every parton energy in this orientation *)
  region = Thread[orientation frame["Energies"] > 0];
  If[MemberQ[region,False],Return[{}]];
  region=DeleteCases[region,True];
  If[frame["Free"] === {},
    parameterConditions = Join[region, parameterConditions],
    a = First[frame["Free"]];
    Do[With[{c = Together[Coefficient[Expand[First[r]], a]], r0 = Together[First[r] /. a -> 0]},
        Which[c === 0, AppendTo[parameterConditions, r0 > 0],
          TrueQ[Simplify[c > 0, And @@ parameterConditions]], AppendTo[lower, Together[-r0/c]],
          TrueQ[Simplify[c < 0, And @@ parameterConditions]], AppendTo[upper, Together[-r0/c]],
          True, Return[None, Module]]], {r, region}];
    If[Length[lower] =!= 1 || Length[upper] =!= 1, Return[None]];
    AppendTo[parameterConditions, First[upper] > First[lower]]];
  (* an empty sector contributes nothing *)
  If[frame["Uncut"]==={} && frame["Constraint"]=!=None,
    (* The energy cone also orients its total momentum. Exposing this
       fraction-independent condition fixes its chart before elimination. *)
    AppendTo[parameterConditions,orientation Together[Total[frame["Energies"]]]>0]];
  If[Check[Simplify[And @@ parameterConditions], False, Simplify::cas] === False, Return[{}]];
  assumptions = And @@ Join[parameterConditions,
    If[frame["Free"] === {}, {}, {Element[a,Reals],First[lower] < a < First[upper]}]];
  abs[e_] := Which[TrueQ[Simplify[e > 0, assumptions]], e, TrueQ[Simplify[e < 0, assumptions]], -e,
    True, Return[None, Module]];
  scalar = frame["LoopJacobian"] frame["CutJacobian"] Times @@ (1/(2 abs[#]) & /@ frame["BasisA"]) *
    Times @@ (1/abs[#] & /@ frame["CutScales"]);
  If[frame["DependentCut"] =!= None,
    scalar = scalar/abs[frame["DependentCut"]["Coefficient"] /. frame["ASolution"]]];
  If[frame["Uncut"]==={} && frame["Constraint"]=!=None,
    Return[ibpLightConeCutSector[frame,parameterConditions,assumptions,scalar,
      If[frame["Free"]==={},None,{a,First[lower],First[upper]}],orientation]]];
  forms = frame["Uncut"];
  If[frame["Constraint"] =!= None, forms = Append[forms, Append[frame["Constraint"], "Power" -> 1 - ibpLightConeMellin]]];
  signs = ibpLightConeFormSign[#, gram, assumptions] & /@ forms;
  If[MemberQ[signs, None], Return[None]];
  Do[If[AllTrue[Flatten[forms[[i, "A"]]], # === 0 &] && AllTrue[Flatten[forms[[i, "F"]]], # === 0 &],
      scalar = scalar (signs[[i]] forms[[i, "C"]])^-forms[[i, "Power"]] signs[[i]]^-forms[[i, "Power"]],
      AppendTo[schwinger, Join[forms[[i]], <|"Sign" -> signs[[i]]|>]]], {i, Length[forms]}];
  Do[If[FreeQ[f["Power"], ibpLightConeMellin], scalar = scalar f["Sign"]^-f["Power"]], {f, schwinger}];
  If[frame["Constraint"] =!= None, constraintSign = Last[signs];
    (* the constraint is supported only where sigma mu > 0 *)
    AppendTo[parameterConditions, constraintSign frame["DependentCut"]["Value"] > 0];
    If[Check[Simplify[And @@ parameterConditions], False, Simplify::cas] === False, Return[{}]]];
  (* No quadratic factor: a scaleless transverse integral. *)
  If[schwinger === {}, Return[None]];
  xi = Table[Unique["EFTrix`Private`lightConeX$", {Temporary}], Length[schwinger]];
  A = Sum[xi[[i]] schwinger[[i, "Sign"]] schwinger[[i, "A"]], {i, Length[xi]}];
  B = Sum[xi[[i]] schwinger[[i, "Sign"]] schwinger[[i, "F"]]/2, {i, Length[xi]}];
  constant = Sum[xi[[i]] schwinger[[i, "Sign"]] schwinger[[i, "C"]], {i, Length[xi]}];
  U = Together[Det[A]];
  If[U === 0, Return[None]];
  adjugate = Together[U Inverse[A]];
  m = Length[linear];
  W = Table[Together[ibpLightConeTransverseContraction[linear[[i,"F"]],adjugate,linear[[j,"F"]],gram]], {i, m}, {j, m}];
  v = Table[Together[U linear[[i, "C"]] - ibpLightConeTransverseContraction[linear[[i,"F"]],adjugate,B,gram]], {i, m}];
  V = If[m === 0, 1, Together[Det[W]]];
  F = Together[V * (U constant - ibpLightConeTransverseContraction[B,adjugate,B,gram]) + If[m === 0, 0, v.(Together[Det[W] Inverse[W]]).v]];
  total = Total[Lookup[schwinger, "Power"]];
  omega = total - loops d/2 + m/2;
  integrand = Times @@ MapThread[#1^(#2 - 1) &, {xi, Lookup[schwinger, "Power"]}] *
    U^(-d/2 + m/2 + omega) V^(-1/2 + omega) F^(-omega);
  prefactor = Pi^(loops d/2 - m/2) Gamma[omega]/Times @@ (Gamma /@ Lookup[schwinger, "Power"]);
  {<|"Conditions" -> analyticConditionList[And @@ parameterConditions],
    "Support" -> IRPositiveEnergyTheta[Expand[orientation frame["NullDirection"]]],
    "Prefactor" -> prefactor scalar, "Integrand" -> integrand, "Projective" -> xi,
    "ConvergenceConditions" -> Re[d]>0 && Re[omega]>0 &&
      And@@Thread[(Re /@ Lookup[schwinger,"Power"])>0],
    "Fraction" -> If[frame["Free"] === {}, None, {a, First[lower], First[upper]}],
    "Mellin" -> If[frame["DependentCut"] === None, None,
      <|"Variable" -> ibpLightConeMellin, "Scale" -> constraintSign frame["DependentCut"]["Value"]|>],
    "Assumptions" -> assumptions|>}
];

(* Joint null-projection pushforward of two massless future shells. The
   shell Laplace Gaussians leave a normalized Schwinger radial Gamma integral;
   the full joint boundary gives projection deltas and a normalized power cone. *)
ClearAll[ibpLightConeNullProjectionCutChart,ibpLightConeNullProjectionCutInput];

ibpLightConeNullProjectionCutChart[problem_IBPReductionProblemIR,integral_IBPIntegralIR] := Module[
  {data=problem[[2]],powers,cut,energy,physical,loops,external,matrix,shifts,q,replacement,
   propagators,scalar,dot,scales,linear={},mixed={},p,coefficients,constant,position,direction,
   null,transverse,n,pivot,nullMatrix,b,cross,s,contacts,normalization,conditions,i},
  WithCleanup[
  loops=data["LoopMomenta"];external=data["ExternalMomenta"];
  powers=ibpIntegralEffectivePowers[integral,data];cut=Flatten@Position[data["Cut"],1];
  If[Length[loops]=!=2 || Length[cut]=!=6 || AnyTrue[powers[[cut]],#=!=1&] ||
      AnyTrue[powers[[Complement[Range[Length[powers]],cut]]],#=!=0&],Return[None]];
  energy=Lookup[data,"CutEnergyMomenta",ConstantArray[0,Length[powers]]];
  physical=Select[cut,energy[[#]]=!=0&];If[Length[physical]=!=2,Return[None]];
  matrix=Table[Coefficient[energy[[i]],l],{i,physical},{l,loops}];
  If[Det[matrix]===0,Return[None]];
  shifts=Expand[energy[[physical]]/.Thread[loops->0]];
  q=Table[Unique["EFTrix`Private`nullProjectionMomentum$",{Temporary}],2];
  replacement=Thread[loops->(Expand/@(Inverse[matrix].(q-shifts)))];
  scalar[value_]:=Together[Expand[value]/.data["ScalarProducts"]];dot[a_,b_]:=scalar[a b];
  propagators=scalar/@(Expand/@(data["Propagators"]/.replacement));
  scales=Table[constant=Coefficient[propagators[[physical[[i]]]],q[[i]],2];
    If[constant===0 || scalar[propagators[[physical[[i]]]]-constant q[[i]]^2]=!=0,Return[None,Module]];
    constant,{i,2}];
  Do[
    p=Expand[propagators[[i]]/.Thread[q^2->0]];
    coefficients=Table[Coefficient[p,e l],{e,external},{l,q}];
    constant=Expand[p/.Thread[q->0]];
    If[Together[p-constant-Total[Flatten[Table[coefficients[[j,k]] external[[j]] q[[k]],
        {j,Length[external]},{k,2}]]]]===0 && MatrixRank[coefficients]===1,
      position=FirstPosition[coefficients,x_/;x=!=0,None,{2},Heads->False];
      direction=Expand[coefficients[[All,position[[2]]]].external];
      AppendTo[linear,<|"Matrix"->coefficients,"Direction"->direction,"Constant"->constant|>],
      AppendTo[mixed,<|"Polynomial"->p,"Constant"->constant|>]],
    {i,Complement[cut,physical]}];
  If[Length[linear]=!=3 || Length[mixed]=!=1,Return[None]];
  null=Select[linear,dot[#["Direction"],#["Direction"]]===0&];
  transverse=Complement[linear,null];
  If[Length[null]=!=2 || Length[transverse]=!=1,Return[None]];
  n=First[null]["Direction"];pivot=SelectFirst[external,Coefficient[n,#]=!=0&];
  nullMatrix=Table[Together[Coefficient[null[[i,"Matrix",All,j]].external,pivot]/Coefficient[n,pivot]],
    {i,2},{j,2}];
  If[Det[nullMatrix]===0 || !And@@Flatten[Table[
      Expand[null[[i,"Matrix",All,j]].external-nullMatrix[[i,j]] n]===0,{i,2},{j,2}]],Return[None]];
  b=First[transverse]["Direction"];
  If[dot[n,b]=!=0 || Count[Transpose[First[transverse]["Matrix"]],row_/;AnyTrue[row,#=!=0&]] =!=1,Return[None]];
  p=First[mixed]["Polynomial"];constant=First[mixed]["Constant"];
  cross=Coefficient[Coefficient[p,q[[1]]],q[[2]]];
  If[cross===0 || Together[p-constant-cross q[[1]]q[[2]]]=!=0,Return[None]];
  s=Together[-constant/cross];contacts=Lookup[linear,"Constant"];
  normalization=Abs[Det[matrix]]^-data["Dimension"]/Abs[cross Times@@scales];
  conditions=dot[b,b]<0 && Coefficient[n,pivot]!=0 && Det[matrix]!=0 && Det[nullMatrix]!=0 &&
    cross!=0 && And@@(#!=0&/@scales) &&
    Element[Join[Flatten[matrix],Flatten[Lookup[linear,"Matrix"]],scales,{cross,s,dot[b,b]},contacts],Reals];
  <|"Dimension"->data["Dimension"],"Invariant"->s,"Contacts"->contacts,
    "Normalization"->normalization,"Conditions"->conditions,
    "Support"->IRProduct[Join[IRDelta[IRScalar[#]]&/@contacts,{IRTheta[IRScalar[s]]}]]|>,
  Clear[scalar,dot]]
 ];

ibpLightConeNullProjectionCutInput[chart_Association,requirements_Association,backend_] := Module[
  {dimension=chart["Dimension"],nu,gaussian,mb,form,domain},
  nu=dimension/2-1;domain=1<Re[dimension]<2;
  gaussian=2^(dimension-3) Pi^nu Gamma[nu];
  mb=<|"Variables"->{},"Scales"->{},"Numerator"->{-nu},"Denominator"->{},
    "Prefactor"->chart["Normalization"] gaussian^2/Gamma[nu] *
      4^-nu chart["Invariant"]^(2 nu-1)/Gamma[2 nu],
    "Conditions"->domain,"ValueConditions"->chart["Conditions"]|>;
  form=mellinBarnesAnalyticForm[mb,And@@requirements["KinematicConditions"]];
  If[form===None,Return[None]];
  <|"Input"-><|"Operation"->"MellinBarnes","Form"->form,"SectorConditions"->{},
      "Conditions"->And@@requirements["KinematicConditions"]|>,
    "Prefactor"->1,"Support"->chart["Support"],"Backend"->backend,
    "KinematicConditions"->requirements["KinematicConditions"],"ConvergenceDomain"->domain,
    "AnalyticContinuation"-><|"Definition"->"JointMeromorphicContinuationOfThePositiveEnergyShellLaplaceGaussian",
      "Boundary"->"OriginalPositiveEnergyCutsAndNormalizedPowerCone"|>|>
 ];
