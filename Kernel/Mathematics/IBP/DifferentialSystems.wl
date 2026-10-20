(* Differential equations of an integral family in its kinematic invariants.

   A family is a list of propagator polynomials in loop and external momentum
   symbols (a product of two momentum symbols is their scalar product). For an
   invariant s entering the external scalar products, an operator
   O_s = sum a_ij p_i . d/dp_j with O_s(p_k.p_l) = d(p_k.p_l)/ds exists when the
   linear system for a_ij is solvable; acting under the integral sign,
   dI/ds = Integral (d/ds + O_s) integrand. It acts on a propagator polynomial
   P as dP/ds + sum a_ij X_i dP/dX_j, whose loop-dependent scalar products are
   rewritten in the complete propagator basis. The resulting shifted-index
   family integrals are reduced to the masters by the IBP backend, giving
   dM/ds = A_s M. Cut lines are formal propagators (reverse unitarity): a cut
   index lowered to zero gives a vanishing term. Symbolic base powers enter
   through the effective indices. *)
ClearAll[ibpDerivativeOperator,ibpPropagatorCoordinates,ibpDifferentialData,ibpDerivativeTerms,
  ibpFamilyDifferentialSystem];

(* Coefficients a_ij of O_s acting on the external momenta. *)
ibpDerivativeOperator[externals_List,scalarRules_List,symbol_Symbol] := Module[
  {n=Length[externals],a,value,equations,solution},
  If[FreeQ[Last/@scalarRules,symbol],Return[ConstantArray[0,{n,n}]]];
  a=Array[executionSymbol["operator"]&,{n,n}];
  value[k_,l_] := externals[[k]] externals[[l]]/.scalarRules;
  If[!FreeQ[Flatten@Table[value[k,l],{k,n},{l,k,n}],Alternatives@@externals],Return[None]];
  equations=Flatten@Table[
    Sum[a[[i,k]] value[i,l]+a[[i,l]] value[k,i],{i,n}]==D[value[k,l],symbol],{k,n},{l,k,n}];
  solution=Quiet@Solve[equations,Flatten[a]];
  If[!MatchQ[solution,{{___Rule},___}],Return[None]];
  a/.First[solution]/.(Alternatives@@Flatten[a]->0)
];

(* Loop scalar products as affine combinations of the propagator symbols. *)
ibpPropagatorCoordinates[propagators_List,loops_List,externals_List,scalarRules_List] := Module[
  {coordinates,variables,linear,matrix,constants,independent={},rank=0,symbols},
  coordinates=DeleteDuplicates@Join[
    Flatten@Table[loops[[i]] loops[[j]],{i,Length[loops]},{j,i,Length[loops]}],
    Flatten@Outer[Times,loops,externals]];
  variables=Table[executionSymbol["coordinate"],Length[coordinates]];
  linear=Expand[Expand[propagators]/.Thread[coordinates->variables]/.scalarRules];
  matrix=Outer[Coefficient,linear,variables];
  constants=Expand[linear-matrix.variables];
  If[!FreeQ[{matrix,constants},Alternatives@@Join[loops,externals,variables]] ||
      MatrixRank[matrix]=!=Length[variables],Return[None]];
  Do[If[MatrixRank[matrix[[Append[independent,i]]]]>rank,AppendTo[independent,i];rank++];
    If[rank===Length[variables],Break[]],{i,Length[propagators]}];
  symbols=Table[executionSymbol["propagator"],Length[propagators]];
  <|"PropagatorSymbols"->symbols,
    "Rules"->Thread[coordinates->Expand[LinearSolve[matrix[[independent]],(symbols-constants)[[independent]]]]]|>
];

(* Derivatives of every propagator with respect to every invariant, in the
   propagator symbols. *)
ibpDifferentialData[problem_?(RecordQ["IBPProblem"]),invariants_List] := Module[
  {data=problem[[2]],coordinates,operators,derivatives,external},
  (* Integer shifts close only when the symbolic indices are constant in
     every requested differentiation variable. *)
  If[!AllTrue[Flatten[Table[Together[D[a,s]],{a,Values[data["SymbolicIBP"]]},{s,invariants}]],#===0&],Return[None]];
  coordinates=ibpPropagatorCoordinates[data["Propagators"],data["LoopMomenta"],
    data["ExternalMomenta"],data["ScalarProducts"]];
  If[coordinates===None,Return[None]];
  external=data["ExternalMomenta"];
  operators=ibpDerivativeOperator[external,data["ScalarProducts"],#]&/@invariants;
  If[MemberQ[operators,None],Return[None]];
  derivatives=Table[Expand[Expand[D[p,invariants[[r]]]+
      Sum[operators[[r,i,j]] external[[i]] D[p,external[[j]]],{i,Length[external]},{j,Length[external]}]]/.
      coordinates["Rules"]/.data["ScalarProducts"]],
    {r,Length[invariants]},{p,data["Propagators"]}];
  If[!FreeQ[derivatives,Alternatives@@Join[data["LoopMomenta"],external]],Return[None]];
  <|"PropagatorSymbols"->coordinates["PropagatorSymbols"],"Derivatives"->derivatives|>
];

(* d(prod D_m^-a_m)/ds = -sum_m a_m (dD_m/ds) D_m^-1 prod D_m^-a_m, as
   {coefficient, shifted integer powers}, with a_m constant in s. *)
ibpDerivativeTerms[problem_?(RecordQ["IBPProblem"]),integral:Inactive[Integrate][_?(RecordQ["FamilyIntegral"])],derivatives_List,symbols_List] := Module[
  {data=problem[[2]],effective,expression,rules},
  effective=ibpIntegralEffectivePowers[integral,data];
  expression=Expand[Total[MapThread[-#1 #2/#3&,{effective,derivatives,symbols}]]];
  rules=CoefficientRules[Expand[expression Times@@symbols],symbols];
  Select[{#[[2]],integral[[1,"Powers"]]-(#[[1]]-1)}&/@rules,
    And@@MapThread[#1===0 || #2>0&,{data["Cut"],#[[2]]}]&]
];

(* dM/ds_r = A_r M on a basis closed under differentiation. The derivatives
   of the basis are reduced in one job of the configured backend together
   with the requested masters; when the reduction needs more masters, they
   join the basis and the job is repeated until it closes. When the closing
   job chooses other masters of the same number,
   M_old = B M_new and A_r = R_r B^-1 for the reduced derivative rows R_r.
   Requested holds every requested master as a row on the basis. A family
   without a complete basis or derivative operator is not of this form
   (None); backend failures propagate. *)
ibpFamilyDifferentialSystem[problem_?(RecordQ["IBPProblem"]),reduction_?(RecordQ["IBPReductionResult"]),invariants_List,backend_] := Module[
  {data=problem[[2]],requested=reduction[[2,"Masters"]],basis,differential,terms,targets,job,result,index,
   newMasters,bridge,inverse,rows,matrices,round=0},
  basis=requested;
  If[invariants==={},Return[<|"Invariants"->{},"Masters"->basis,"Matrices"-><||>,
    "Requested"->AssociationThread[requested,IdentityMatrix[Length[requested]]]|>]];
  differential=ibpDifferentialData[problem,invariants];
  If[differential===None,Return[None]];
  While[True,
    round++;
    terms=Table[ibpDerivativeTerms[problem,m,differential["Derivatives"][[r]],differential["PropagatorSymbols"]],
      {r,Length[invariants]},{m,basis}];
    (* the requested masters have vanishing derivatives: they are the closed
       basis and every matrix is zero *)
    If[basis===requested && AllTrue[Flatten[terms,1],#==={}&],
      Return[<|"Invariants"->invariants,"Masters"->requested,
        "Matrices"->AssociationThread[invariants,ConstantArray[ConstantArray[0,{Length[requested],Length[requested]}],Length[invariants]]],
        "Requested"->AssociationThread[requested,IdentityMatrix[Length[requested]]]|>,Module]];
    targets=DeleteDuplicates@Join[requested,basis,Inactive[Integrate][<|"Family"->data["Family"],"Powers"->#[[2]]|>]&/@Flatten[terms,2]];
    job=kiraReductionJob[StringRiffle[ToString/@Flatten[{problem[[1]],"Differential",round}],"-"],
      <|"ProblemID"->{problem[[1]],"Differential"},"Specification"->Append[data,"Targets"->targets]|>,backend];
    If[FailureQ[job],Return[job,Module]];
    result=RunKiraReduction[job];
    If[FailureQ[result],Return[result,Module]];
    newMasters=result[[2,"Masters"]];
    If[Length[newMasters]===Length[basis],Break[]];
    If[Length[newMasters]<Length[basis],Return[None,Module]];
    basis=newMasters];
  index=Association@Join[Thread[newMasters->newMasters],result[[2,"Results"]]];
  bridge=ibpDifferentialRows[Lookup[index,basis],newMasters];
  If[FailureQ[bridge] || TrueQ[Det[bridge]==0],Return[None]];
  inverse=Inverse[bridge];
  matrices=Table[
    rows=ibpDifferentialRows[Total[#[[1]] Lookup[index,Inactive[Integrate][<|"Family"->data["Family"],"Powers"->#[[2]]|>]]&/@#]&/@terms[[r]],
      newMasters];
    If[FailureQ[rows],Return[None,Module]];
    invariants[[r]]->Map[Together,rows.inverse,{2}],{r,Length[invariants]}];
  rows=ibpDifferentialRows[Lookup[index,requested],newMasters];
  If[FailureQ[rows],Return[None]];
  <|"Invariants"->invariants,"Masters"->basis,"Matrices"->Association[matrices],
    "Requested"->AssociationThread[requested,Map[Together,rows.inverse,{2}]]|>
];
