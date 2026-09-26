(* Differential equations of integral families in their kinematic invariants.

   A family is a list of propagator polynomials in loop and external momentum
   symbols (a product of two momentum symbols is their scalar product).  For an
   invariant s entering the external scalar products, an operator
   O_s = sum a_ij p_i . d/dp_j with O_s(p_k.p_l) = d(p_k.p_l)/ds exists when the
   linear system for a_ij is solvable; acting under the integral sign,
   dI/ds = Integral O_s(integrand).  O_s acts on a propagator polynomial P as
   sum a_ij X_i dP/dX_j, whose loop-dependent scalar products are rewritten in
   the (complete) propagator basis.  The resulting shifted-index family
   integrals are reduced to the masters by the IBP backend, giving
   dF/ds = A_s F.  Cut lines are formal propagators (reverse unitarity).
   Symbolic base powers enter through the effective indices. *)
ClearAll[ibpDifferentialFailure, ibpDerivativeOperator, ibpPropagatorCoordinates,
  ibpDerivativeTerms, ibpDifferentialTargets, ibpDifferentialIndependentBasis,
  ibpDifferentialFlatness, ibpFamilyDifferentialSystem];

ibpDifferentialFailure[tag_, data_Association : <||>] := Failure[tag, data];

(* Coefficients a_ij of O_s acting on the external momenta. *)
ibpDerivativeOperator[externals_List, scalarRules_List, symbol_Symbol] := Module[
  {n, a, value, equations, solution},
  n = Length[externals];
  (* Explicit propagator parameters can vary with the Gram matrix fixed. *)
  If[FreeQ[Last /@ scalarRules, symbol], Return[ConstantArray[0, {n, n}]]];
  If[n === 0, Return[ibpDifferentialFailure["ExternalMomentaRequired"]]];
  a = Array[Unique["EFTrix`Private`ibpdo$"] &, {n, n}];
  value[k_, l_] := Replace[externals[[k]] externals[[l]] /. scalarRules,
    x_ /; ! FreeQ[x, Alternatives @@ externals] :> $Failed];
  If[MemberQ[Flatten@Table[value[k, l], {k, n}, {l, k, n}], $Failed],
    Return[ibpDifferentialFailure["CompleteExternalScalarProductsRequired"]]];
  equations = Flatten@Table[
    Sum[a[[i, k]] value[i, l] + a[[i, l]] value[k, i], {i, n}] == D[value[k, l], symbol],
    {k, n}, {l, k, n}];
  solution = Quiet@Solve[equations, Flatten[a]];
  If[solution === {} || ! ListQ[solution],
    Return[ibpDifferentialFailure["InvariantDerivativeOperatorUnavailable", <|"Invariant" -> symbol|>]]];
  a /. First[solution] /. (Alternatives @@ Flatten[a] -> 0)
];

(* Loop scalar coordinates (l.l, l.p) as affine combinations of propagators. *)
ibpPropagatorCoordinates[propagators_List, loops_List, externals_List, scalarRules_List] := Module[
  {coordinates, variables, linear, matrix, constants, symbols, independent, rank},
  coordinates = DeleteDuplicates@Join[
    Flatten@Table[loops[[i]] loops[[j]], {i, Length[loops]}, {j, i, Length[loops]}],
    Flatten@Outer[Times, loops, externals]];
  variables = Array[Unique["EFTrix`Private`ibpdu$"] &, Length[coordinates]];
  linear = Expand[Expand[propagators] /. Thread[coordinates -> variables] /. scalarRules];
  matrix = Outer[Coefficient, linear, variables];
  constants = Expand[linear - matrix.variables];
  If[! FreeQ[{matrix, constants}, Alternatives @@ Join[loops, externals, variables]] ||
      MatrixRank[matrix] =!= Length[variables],
    Return[ibpDifferentialFailure["CompletePropagatorBasisRequired"]]];
  independent = {}; rank = 0;
  Do[
    If[MatrixRank[matrix[[Append[independent, i]]]] > rank,
      AppendTo[independent, i]; rank++];
    If[rank === Length[variables], Break[]],
    {i, Length[propagators]}];
  symbols = Array[Unique["EFTrix`Private`ibpdD$"] &, Length[propagators]];
  <|"PropagatorSymbols" -> symbols,
    "Rules" -> Thread[coordinates -> Expand[
      LinearSolve[matrix[[independent]], (symbols - constants)[[independent]]]]]|>
];

(* O_s applied to one family integral: {coefficient, integer powers} terms.
   The integrand is prod D_m^-a_m with effective indices a_m, so
   O_s prod D^-a = sum_m -a_m (O_s D_m) D_m^-1 prod D^-a, and O_s D_m is a
   polynomial in the propagators. *)
ibpDerivativeTerms[problem_IBPReductionProblemIR, powers_List, invariant_Symbol, operator_List,
    coordinates_Association] := Module[
  {data, loops, externals, propagators, effective, symbols, derivative, expression, rules},
  data = problem[[2]];
  loops = data["LoopMomenta"]; externals = data["ExternalMomenta"];
  propagators = data["Propagators"];
  effective = ibpIntegralEffectivePowers[IBPIntegralIR[data["Family"], powers], data];
  If[! FreeQ[effective, invariant],
    Return[ibpDifferentialFailure["VariableDependentPropagatorPowers",
      <|"Invariant" -> invariant, "Powers" -> effective|>]]];
  symbols = coordinates["PropagatorSymbols"];
  derivative[p_] := Expand[D[p, invariant] +
    Sum[operator[[i, j]] externals[[i]] D[p, externals[[j]]],
      {i, Length[externals]}, {j, Length[externals]}]];
  expression = Expand[Sum[-effective[[m]] symbols[[m]]^-1 *
      Expand[derivative[propagators[[m]]] /. coordinates["Rules"] /.
        data["ScalarProducts"]],
    {m, Length[propagators]}]];
  If[! FreeQ[expression, Alternatives @@ Join[loops, externals]],
    Return[ibpDifferentialFailure["DerivativeCoordinatesUnresolved"]]];
  (* shift by one power of every symbol so the Laurent terms become polynomial *)
  rules = CoefficientRules[Expand[expression Times @@ symbols], symbols];
  (* A cut denominator at nonpositive index is zero in reverse unitarity.
     Differentiation can create these formal terms, but they are not Kira
     targets and contribute nothing to the differential equation. *)
  Select[{#[[2]], powers - (#[[1]] - 1)} & /@ rules,
    And @@ MapThread[#1 === 0 || #2 > 0 &, {data["Cut"], #[[2]]}] &]
];

(* Targets whose reduction gives dF/ds for every master and invariant. *)
ibpDifferentialTargets[problem_IBPReductionProblemIR, masters_List, invariants_List] := Module[
  {data, coordinates, operators, terms},
  data = problem[[2]];
  coordinates = ibpPropagatorCoordinates[data["Propagators"], data["LoopMomenta"],
    data["ExternalMomenta"], data["ScalarProducts"]];
  If[FailureQ[coordinates], Return[coordinates]];
  operators = ibpDerivativeOperator[data["ExternalMomenta"], data["ScalarProducts"], #] & /@
    invariants;
  If[AnyTrue[operators, FailureQ], Return[SelectFirst[operators, FailureQ]]];
  terms = Table[ibpDerivativeTerms[problem, masters[[k, 2]], invariants[[i]],
      operators[[i]], coordinates],
    {i, Length[invariants]}, {k, Length[masters]}];
  If[! FreeQ[terms, _Failure], Return[FirstCase[terms, _Failure, None, Infinity]]];
  terms
];

(* A new IBP basis may simply be a different basis of the same space. Keep
   the requested independent rows and add only genuinely missing directions. *)
ibpDifferentialIndependentBasis[basis_List, backendMasters_List, rules_List] := Module[
  {rows, rank, count, enlarged, candidate},
  count = Length[backendMasters];
  rows = Table[Coefficient[basis[[i]] /. rules, backendMasters[[j]]],
    {i, Length[basis]}, {j, count}];
  rank = MatrixRank[rows];
  If[rank =!= Length[basis],
    Return[ibpDifferentialFailure["DependentDifferentialMasters",
      <|"Masters" -> basis|>]]];
  enlarged = basis;
  Do[
    If[rank === count, Break[]];
    candidate = Append[rows, UnitVector[count, j]];
    If[MatrixRank[candidate] > rank,
      rows = candidate; rank++;
      AppendTo[enlarged, backendMasters[[j]]]],
    {j, count}];
  enlarged
];

(* For d_i F=A_i F, [d_i,d_j]F vanishes iff
   d_i A_j-d_j A_i+A_j A_i-A_i A_j=0. *)
ibpDifferentialFlatness[variables_List, matrices_Association] := Module[{residual},
  Do[
    residual = Together[D[matrices[variables[[j]]], variables[[i]]] -
      D[matrices[variables[[i]]], variables[[j]]] +
      matrices[variables[[j]]].matrices[variables[[i]]] -
      matrices[variables[[i]]].matrices[variables[[j]]]];
    If[! AllTrue[Flatten[residual], # === 0 &],
      Return[ibpDifferentialFailure["InconsistentDifferentialConnection",
        <|"Variables" -> variables[[{i, j}]], "Residual" -> residual|>], Module]],
    {i, Length[variables]}, {j, i + 1, Length[variables]}];
  True
];

(* dF/ds = A_s F for the given masters and invariants, using the IBP backend
   to reduce every shifted integral to the same masters. *)
ibpFamilyDifferentialSystem[problem_IBPReductionProblemIR, masters : {__IBPIntegralIR},
    invariants : {__Symbol}, backend_] := Module[
  {data, basis, terms, targets, reductionProblem, job, reduction, rules, family,
   matrices, backendMasters, enlarged, reduced, transform, inverse, validation},
  data = problem[[2]]; family = data["Family"];
  If[! AllTrue[masters, #[[1]] === family &],
    Return[ibpDifferentialFailure["FamilyMastersRequired"]]];
  basis = masters;
  While[True,
    terms = ibpDifferentialTargets[problem, basis, invariants];
    If[FailureQ[terms], Return[terms]];
    targets = DeleteDuplicates[IBPIntegralIR[family, #[[2]]] & /@ Flatten[terms, 2]];
    reductionProblem = IBPReductionProblemIR[{problem[[1]], "Differential"},
      Join[data, <|"Targets" -> DeleteDuplicates[Join[targets, basis]],
        "PreferredIntegrals" -> {}|>]];
    job = CompileKiraReductionJob[
      StringRiffle[ToString /@ Flatten[{problem[[1]]}], "-"] <> "-de",
      reductionProblem, backend];
    If[FailureQ[job], Return[job]];
    reduction = RunKiraReduction[job];
    If[FailureQ[reduction], Return[reduction]];
    backendMasters = reduction[[2, "Masters"]];
    rules = reduction[[2, "Results"]];
    enlarged = ibpDifferentialIndependentBasis[basis, backendMasters, rules];
    If[FailureQ[enlarged], Return[enlarged]];
    If[Length[enlarged] === Length[basis], Break[]];
    basis = enlarged
  ];
  (* The backend chooses its masters M'; the given masters reduce as M = T M',
     the derivatives as dM = C M', hence dM = C T^-1 M when T is invertible. *)
  reduced[integral_] := integral /. rules;
  transform = Table[Coefficient[reduced[basis[[k]]], backendMasters[[j]]],
    {k, Length[basis]}, {j, Length[backendMasters]}];
  If[Length[backendMasters] =!= Length[basis] ||
      ! TrueQ[Together[Det[transform]] =!= 0],
    Return[ibpDifferentialFailure["DifferentialMastersNotClosed",
      <|"Masters" -> basis, "BackendMasters" -> backendMasters|>]]];
  inverse = Together[Inverse[transform]];
  matrices = Table[
    Together[Table[Total[(#[[1]] Coefficient[reduced[IBPIntegralIR[family, #[[2]]]],
          backendMasters[[j]]]) & /@ terms[[i, k]]],
        {k, Length[basis]}, {j, Length[backendMasters]}].inverse],
    {i, Length[invariants]}];
  matrices = AssociationThread[invariants, matrices];
  validation = ibpDifferentialFlatness[invariants, matrices];
  If[FailureQ[validation], Return[validation]];
  <|"Family" -> family, "Masters" -> basis, "Invariants" -> invariants,
    "Matrices" -> matrices, "Dimension" -> data["Dimension"]|>
];
