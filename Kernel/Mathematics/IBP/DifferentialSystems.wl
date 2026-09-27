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
  ibpDifferentialData, ibpDerivativeTerms, ibpDifferentialTargets,
  ibpDifferentialRows, ibpDifferentialTransport, ibpDifferentialIndependentBasis,
  ibpDifferentialFlatness, ibpFamilyDifferentialSystem];

ibpDifferentialFailure[tag_, data_Association : <||>] := Failure[tag, data];

(* Coefficients a_ij of O_s acting on the external momenta. *)
ibpDerivativeOperator[externals_List, scalarRules_List, symbol_Symbol] := Module[
  {n, a, value, equations, solution},
  n = Length[externals];
  (* Explicit propagator parameters can vary with the Gram matrix fixed. *)
  If[FreeQ[Last /@ scalarRules, symbol], Return[ConstantArray[0, {n, n}]]];
  If[n === 0, Return[ibpDifferentialFailure["ExternalMomentaRequired"]]];
  a = Array[Unique["EFTrix`Private`ibpdo$",{Temporary}] &, {n, n}];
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
  variables = Array[Unique["EFTrix`Private`ibpdu$",{Temporary}] &, Length[coordinates]];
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
  symbols = Array[Unique["EFTrix`Private`ibpdD$",{Temporary}] &, Length[propagators]];
  <|"PropagatorSymbols" -> symbols,
    "Rules" -> Thread[coordinates -> Expand[
      LinearSolve[matrix[[independent]], (symbols - constants)[[independent]]]]]|>
];

(* The coordinate inverse and differentiated propagators depend on the
   family and invariants, not on the master powers. Construct them once and
   pass them through admission and every subsequent basis enlargement. *)
ibpDifferentialData[problem_IBPReductionProblemIR, invariants_List] := Module[
  {data=problem[[2]], coordinates, operators, derivatives, external},
  coordinates=ibpPropagatorCoordinates[data["Propagators"], data["LoopMomenta"],
    data["ExternalMomenta"], data["ScalarProducts"]];
  If[FailureQ[coordinates], Return[coordinates]];
  external=data["ExternalMomenta"];
  operators=Table[With[{value=ibpDerivativeOperator[external,data["ScalarProducts"],v]},
    If[FailureQ[value],Return[value,Module]];value],{v,invariants}];
  derivatives=Table[Expand[Expand[D[p,invariants[[r]]] +
      Sum[operators[[r,i,j]] external[[i]] D[p,external[[j]]],
        {i,Length[external]},{j,Length[external]}]] /.
      coordinates["Rules"] /. data["ScalarProducts"]],
    {r,Length[invariants]},{p,data["Propagators"]}];
  If[!FreeQ[derivatives,Alternatives@@Join[data["LoopMomenta"],external]],
    Return[ibpDifferentialFailure["DerivativeCoordinatesUnresolved"]]];
  <|"PropagatorSymbols"->coordinates["PropagatorSymbols"],"Derivatives"->derivatives|>
];

(* d(prod D_m^-a_m)/ds = -Sum a_m (dD_m/ds)/D_m prod D_m^-a_m.
   Only the exact effective indices vary between members of this family. *)
ibpDerivativeTerms[problem_IBPReductionProblemIR, powers_List, invariant_Symbol,
    derivatives_List, symbols_List] := Module[{data=problem[[2]],effective,expression,rules},
  effective=ibpIntegralEffectivePowers[IBPIntegralIR[data["Family"],powers],data];
  If[!FreeQ[effective,invariant],Return[ibpDifferentialFailure[
    "VariableDependentPropagatorPowers",<|"Invariant"->invariant,"Powers"->effective|>]]];
  expression=Expand[Total[MapThread[-#1 #2/#3&,{effective,derivatives,symbols}]]];
  rules=CoefficientRules[Expand[expression Times@@symbols],symbols];
  (* Nonpositive cut indices vanish as reverse-unitarity distributions. *)
  Select[{#[[2]],powers-(#[[1]]-1)}&/@rules,
    And@@MapThread[#1===0 || #2>0&,{data["Cut"],#[[2]]}]&]
];

ibpDifferentialTargets[problem_IBPReductionProblemIR, masters_List,
    invariants_List, data_Association] := Module[{},
  Table[With[{value=ibpDerivativeTerms[problem,masters[[k,2]],invariants[[i]],
      data["Derivatives"][[i]],data["PropagatorSymbols"]]},
    If[FailureQ[value],Return[value,Module]];value],
    {i,Length[invariants]},{k,Length[masters]}]
];

(* One exact coefficient row per distinct integral, not one substitution per
   matrix entry. The new linear operation checks its own reconstruction. *)
ibpDifferentialRows[expressions_List, masters_List] := Module[{parts},
  parts=Table[With[{part=ibpAffineMasterDecomposition[expression,masters]},
    If[part===$Failed || Together[part[[1]]]=!=0 ||
        Together[expression-part[[2]].masters]=!=0,
      Return[ibpDifferentialFailure["NonlinearDifferentialReduction",<|"Expression"->expression|>],Module]];
    part[[2]]],{expression,expressions}];
  parts
];

(* Old rows are expressed in M_old. The incremental job includes precisely
   these basis members as transport anchors, giving M_old = B M_new. Apply
   that single simultaneous substitution to old RHSs before combining rows.
   Repeated anchors are necessary basis data, not repeated derivative work. *)
ibpDifferentialTransport[index_Association, oldMasters_List,
    reduction_IBPReductionResultIR] := Module[{masters,next,bridge,transported,overlap,rows},
  masters=reduction[[2,"Masters"]];
  next=Association@Join[Thread[masters->masters],reduction[[2,"Results"]]];
  If[!AllTrue[masters,Together[next[#]-#]===0&],
    Return[ibpDifferentialFailure["InconsistentDifferentialMasterIdentity"]]];
  If[!ContainsAll[Keys[next],oldMasters],
    Return[ibpDifferentialFailure["DifferentialBasisTransportMissing",
      <|"Masters"->Complement[oldMasters,Keys[next]]|>]]];
  bridge=Thread[oldMasters->Lookup[next,oldMasters]];
  rows=ibpDifferentialRows[Last/@bridge,masters];
  If[FailureQ[rows] || (oldMasters=!={} && MatrixRank[rows]=!=Length[oldMasters]),
    Return[ibpDifferentialFailure["InvalidDifferentialBasisTransport"]]];
  transported=If[AllTrue[bridge,Together[First[#]-Last[#]]===0&],index,
    Map[Together[#/.bridge]&,index]];
  overlap=Intersection[Keys[transported],Keys[next]];
  If[!AllTrue[overlap,Together[transported[#]-next[#]]===0&],
    Return[ibpDifferentialFailure["InconsistentDifferentialBasisTransport"]]];
  Join[transported,next]
];

(* Keep the requested independent rows; append only missing directions.
   Return the rows too, so the final change of basis is not reconstructed. *)
ibpDifferentialIndependentBasis[basis_List, masters_List, inputRows_List] := Module[
  {rows=inputRows,rank,count=Length[masters],enlarged=basis,candidate},
  rank=MatrixRank[rows];
  If[rank=!=Length[basis],Return[ibpDifferentialFailure[
    "DependentDifferentialMasters",<|"Masters"->basis|>]]];
  Do[If[rank===count,Break[]];
    candidate=Append[rows,UnitVector[count,j]];
    If[MatrixRank[candidate]>rank,rows=candidate;rank++;AppendTo[enlarged,masters[[j]]]],
    {j,count}];
  <|"Masters"->enlarged,"Rows"->rows|>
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

(* Incremental closure. Only new master rows are differentiated and only
   missing targets are reduced. All sharing belongs to this invocation;
   neither backend workspaces nor scientific results survive the request. *)
ibpFamilyDifferentialSystem[problem_IBPReductionProblemIR, initial_IBPReductionResultIR,
    masters : {__IBPIntegralIR}, invariants : {__Symbol}, backend_, prepared_:Automatic] := Module[
  {data=problem[[2]],family,basis=masters,derivativeData,derivativeRows=<||>,terms,
   new,missing,targets,index,backendMasters,requested,reductionProblem,job,reduction,
   rows,enlarged,transform,coefficients,solve,matrices,validation,needed,activeMasters},
  family=data["Family"];
  If[!AllTrue[masters,#[[1]]===family&],Return[ibpDifferentialFailure["FamilyMastersRequired"]]];
  derivativeData=If[prepared===Automatic,ibpDifferentialData[problem,invariants],prepared["DerivativeData"]];
  If[FailureQ[derivativeData],Return[derivativeData]];
  If[prepared=!=Automatic,
    terms=prepared["DerivativeTerms"];
    derivativeRows=AssociationThread[masters,Table[terms[[All,k]],{k,Length[masters]}]]];
  backendMasters=initial[[2,"Masters"]];
  index=Association@Join[Thread[backendMasters->backendMasters],initial[[2,"Results"]]];
  While[True,
    new=Select[basis,!KeyExistsQ[derivativeRows,#]&];
    If[new=!={},
      terms=ibpDifferentialTargets[problem,new,invariants,derivativeData];
      If[FailureQ[terms],Return[terms]];
      AssociateTo[derivativeRows,AssociationThread[new,Table[terms[[All,k]],{k,Length[new]}]]]];
    terms=Table[derivativeRows[basis[[k]]][[i]],{i,Length[invariants]},{k,Length[basis]}];
    targets=DeleteDuplicates[IBPIntegralIR[family,#[[2]]]&/@Flatten[terms,2]];
    missing=Select[DeleteDuplicates@Join[targets,basis],!KeyExistsQ[index,#]&];
    If[missing=!={},
      requested=DeleteDuplicates@Join[missing,backendMasters];
      reductionProblem=IBPReductionProblemIR[{problem[[1]],"Differential"},
        Join[data,<|"Targets"->requested,"PreferredIntegrals"->{}|>]];
      job=ibpCompileReductionJob[StringRiffle[ToString/@Flatten[{problem[[1]]}],"-"]<>"-de",
        reductionProblem,backend];
      If[FailureQ[job],Return[job]];
      reduction=ibpRunReductionJob[job];If[FailureQ[reduction],Return[reduction]];
      index=ibpDifferentialTransport[index,backendMasters,reduction];
      If[FailureQ[index],Return[index]];
      backendMasters=reduction[[2,"Masters"]];
      If[!ContainsAll[Keys[index],requested],
        Return[ibpDifferentialFailure["DifferentialReductionTargetMissing"]]]];
    needed=DeleteDuplicates@Cases[Lookup[index,DeleteDuplicates@Join[basis,targets]],_IBPIntegralIR,Infinity];
    activeMasters=Select[backendMasters,MemberQ[needed,#]&];
    rows=ibpDifferentialRows[Lookup[index,basis],activeMasters];
    If[FailureQ[rows],Return[rows]];
    enlarged=ibpDifferentialIndependentBasis[basis,activeMasters,rows];
    If[FailureQ[enlarged],Return[enlarged]];
    transform=enlarged["Rows"];
    If[enlarged["Masters"]===basis,Break[]];basis=enlarged["Masters"]];
  backendMasters=activeMasters;
  needed=Complement[targets,basis];
  rows=ibpDifferentialRows[Lookup[index,needed],backendMasters];
  If[FailureQ[rows],Return[rows]];
  rows=Join[AssociationThread[basis,transform],AssociationThread[needed,rows]];
  coefficients=Table[If[terms[[i,k]]==={},ConstantArray[0,Length[backendMasters]],
      Total[(#[[1]] rows[IBPIntegralIR[family,#[[2]]]])& /@ terms[[i,k]]]],
    {i,Length[invariants]},{k,Length[basis]}];
  (* A T = C. Solve with multiple RHSs rather than forming T^-1. *)
  solve=LinearSolve[Transpose[transform]];
  matrices=Table[Together[Transpose[solve[Transpose[c]]]],{c,coefficients}];
  If[!And@@MapThread[AllTrue[Flatten[Together[#1.transform-#2]],#===0&]&,
      {matrices,coefficients}],Return[ibpDifferentialFailure["DifferentialBasisReconstructionFailed"]]];
  matrices=AssociationThread[invariants,matrices];
  validation=ibpDifferentialFlatness[invariants,matrices];If[FailureQ[validation],Return[validation]];
  <|"Family"->family,"Masters"->basis,"Invariants"->invariants,
    "Matrices"->matrices,"Dimension"->data["Dimension"],"DerivativeTargets"->targets|>
];
