(* Master integrals from triangular differential equations, with constants
   from the corner asymptotics of the integrals themselves.

   Solution. On a chamber of the letters every master of a triangular
   system is M_k = Phi_k (C_k + I_k): Phi_k = exp(phi_k), phi_k the
   potential of the diagonal one-form, each logarithm with a base positive
   on the chamber; I_k the tangential primitive of the closed one-form
   omega_k = Phi_k^-1 sum_(j != k) A_kj M_j at a corner (TangentialPrimitives.wl),
   whose corner expansion has no constant term. C_k is the coefficient of
   Phi_k's exponents in the corner expansion of M_k, read at the first
   corner, over the orders of the invariants and their limit points (fixed
   points first, then letter roots moving with later invariants), where
   these exponents differ from those of every master M_k depends on by a
   non-integer vector. It is computed from positive parametric charts of
   M_k (ParametricBoundaries.wl). Where the cut support is empty every
   master is zero. Other systems and charts are not of this form (None).

   Each master is a function of the invariants and the other symbols of its
   family (dimension, symbolic powers), M_k -> Function[...], piecewise on
   disjoint chambers; its value is M_k[...] and a lower master in I_k is M_j
   at the points of the path, so every master formula is written once. Its
   differential equations and Euler scalings are stated beside it. *)
ClearAll[ibpSignOn,ibpAbelianPotential,ibpConditionVariables,ibpCornerLeading,ibpCorner,ibpCornerPotential,
  ibpCornerPoints,ibpCornerShifts,ibpConvexPathQ,ibpSeparatedExponentsQ,ibpPotentialFactor,ibpTangentialIntegral,ibpTriangularValues,
  ibpEulerScalings,ibpDifferentialMasterValue,ibpDifferentialMasterEvaluations];

ibpSignOn[x_,conditions_] := Which[TrueQ[Simplify[x>0,conditions]],1,TrueQ[Simplify[x<0,conditions]],-1,True,0];

(* Phi with d Phi/dv_r = a_r for the closed diagonal one-form of a triangular
   integral connection. Rational terms have polynomial or linear-pole
   primitives; logarithms have bases positive on the chamber. None when a
   term is outside these forms or its sign is not fixed on the chamber. *)
ibpAbelianPotential[forms_Association,conditions_] := Catch[Module[{phi=0,integrate},
  integrate[f_,v_] := Module[{parts=Apart[Together[f],v],terms},
    terms=If[Head[parts]===Plus,List@@parts,{parts}];
    Total[Map[Function[term,Module[{den=Factor[Denominator[Together[term]]],linear,sign},
      linear=Select[If[Head[den]===Times,List@@den,{den}],!FreeQ[#,v]&];
      Which[
        linear==={},Integrate[term,v],
        Length[linear]===1 && PolynomialQ[linear[[1]],v] && Exponent[linear[[1]],v]===1,
          sign=ibpSignOn[linear[[1]],conditions];
          If[sign===0,Throw[None,ibpAbelianPotential]];
          Together[term linear[[1]]/Coefficient[linear[[1]],v]] Log[sign linear[[1]]],
        Length[linear]===1 && MatchQ[linear[[1]],Power[b_,k_Integer]/;k>1 && PolynomialQ[b,v] && Exponent[b,v]===1],
          Integrate[term,v],
        True,Throw[None,ibpAbelianPotential]]]],terms]]];
  KeyValueMap[Function[{v,a},phi+=integrate[Together[a-D[phi,v]],v]],forms];
  phi],ibpAbelianPotential];

ibpConditionVariables[expression_] := Union@Cases[expression,s_Symbol/;Context[s]=!="System`" && !NumericQ[s],{0,Infinity}];

(* Corner of a chamber. A sequence of limits {v, c} is taken in order:
   v -> c along v = c + sigma w, sigma the side of the chamber and w -> 0+
   (w is v itself for c = 0 on the positive side). A limit point c may be a
   polynomial in the invariants of later limits: the corner variables are
   then a triangular shear of the invariants, Rules gives every invariant
   in the corner variables and Inverse every shifted corner variable in the
   invariants. An expression's iterated
   leading term is its leading Laurent term in w_1, then in w_2 of that
   coefficient, and so on: {orders, coefficient}. Before step i the
   variables w_1..w_(i-1) are set to 1 in the coefficient functions; the
   conditions of step i are w_i, w_(i+1).. > 0 and the oriented letters'
   leading coefficients through step i-1 positive. Conditions[[1]] is the
   chamber; a corner the chamber does not reach has contradictory
   conditions (None). *)
ibpCornerLeading[expression_,variables_List] := Module[{e=Together[expression],orders={},num,den,a,b},
  Do[num=Expand[Numerator[e]];den=Expand[Denominator[e]];
    If[num===0,Return[None,Module]];
    a=Min[Exponent[num,v,List]];b=Min[Exponent[den,v,List]];
    AppendTo[orders,a-b];
    e=Together[Coefficient[num,v,a]/Coefficient[den,v,b]],{v,variables}];
  {orders,e}];

ibpCorner[limits_List,letters_List,conditions_] := Module[{rules={},inverse={},variables={},w,side,signs,oriented,steps},
  Do[side=ibpSignOn[l[[1]]-l[[2]],conditions];
    If[side===0,Return[None,Module]];
    If[l[[2]]===0 && side===1,AppendTo[variables,l[[1]]],
      w=executionSymbol["corner"];AppendTo[rules,l[[1]]->l[[2]]+side w];
      AppendTo[inverse,w->(l[[1]]-l[[2]])/side];AppendTo[variables,w]],{l,limits}];
  rules=Fold[Prepend[#1,First[#2]->(Last[#2]/.#1)]&,{},Reverse[rules]];
  signs=ibpSignOn[#,conditions]&/@letters;
  If[MemberQ[signs,0],Return[None]];
  oriented=Together[(signs letters)/.rules];
  steps=Table[Module[{done=variables[[;;i-1]],leading},
      leading=ibpCornerLeading[#,done]&/@oriented;
      If[MemberQ[leading,None],Return[None,Module]];
      And@@Thread[variables[[i;;]]>0] && And@@Thread[(leading[[All,2]]/.Thread[done->1])>0]],
    {i,Length[variables]+1}];
  If[AnyTrue[steps,FindInstance[#,Union[variables,ibpConditionVariables[#]],Reals]==={}&],Return[None]];
  <|"Rules"->rules,"Inverse"->inverse,"Variables"->variables,"Conditions"->steps,"Limits"->limits|>];

(* Exponents and leading coefficient of exp(phi), phi = sum c log(b), at a
   corner, or None. *)
ibpCornerPotential[phi_,corner_Association] := Module[{terms,exponents,lead=1,logs,c,l},
  terms=DeleteCases[If[Head[#]===Plus,List@@#,{#}]&[Expand[phi]],0];
  exponents=ConstantArray[0,Length[corner["Variables"]]];
  Do[logs=Cases[term,_Log,{0,Infinity}];
    If[Length[logs]=!=1,Return[None,Module]];
    c=Together[term/logs[[1]]];
    If[!FreeQ[c,_Log],Return[None,Module]];
    l=ibpCornerLeading[logs[[1,1]]/.corner["Rules"],corner["Variables"]];
    If[l===None,Return[None,Module]];
    exponents+=c l[[1]];lead*=l[[2]]^c,{term,terms}];
  {Together/@exponents,lead}];

(* The finite limit points of a variable: 0 and the constant roots of the
   letters linear in it. *)
ibpCornerPoints[v_,letters_List] := Union[{0},Cases[letters,l_/;PolynomialQ[l,v] && Exponent[l,v]===1 &&
  FreeQ[l/.v->0,_Symbol] && FreeQ[Coefficient[l,v],_Symbol]:>-(l/.v->0)/Coefficient[l,v]]];

(* The roots of the letters linear in v with a constant coefficient that
   are nonconstant polynomials in the invariants of later limits: the
   letters stay polynomials in the sheared corner variables. *)
ibpCornerShifts[v_,later_List,letters_List] := Union@Cases[letters,l_/;PolynomialQ[l,v] && Exponent[l,v]===1 &&
  FreeQ[Coefficient[l,v],_Symbol] && !FreeQ[l/.v->0,_Symbol] && SubsetQ[later,ibpConditionVariables[l/.v->0]]:>
  -(l/.v->0)/Coefficient[l,v]];

(* Two exponent vectors whose difference is not an integer vector: their
   terms in the corner expansion never coincide. *)
ibpSeparatedExponentsQ[a_List,b_List] := AnyTrue[Together[a-b],!IntegerQ[#]&];

ibpPotentialFactor[phi_] := Times@@(Exp/@If[Head[#]===Plus,List@@#,{#}]&[Expand[phi]]);

(* Whether the finite path of the tangential primitive, log-linear in the
   corner's chart, stays in the chamber for every endpoint: it does when the
   nonconstant terms of each unit share one sign, since along it a sum of
   such monomials is convex and the unit is bounded by its positive values
   at the two ends. *)
ibpConvexPathQ[corner_Association,letters_List,conditions_] := Module[{signs,chart},
  signs=ibpSignOn[#,conditions]&/@letters;
  chart=tangentialMonomialChart[Expand[Numerator[Together[#]]]&/@((signs letters)/.corner["Rules"]),corner["Variables"]];
  chart=!=None && AllTrue[chart["Units"],Length[DeleteDuplicates[Sign[
    Rest[Last/@SortBy[CoefficientRules[#,chart["Variables"]],First]]]]]<=1&]];

(* I_k at a corner: the oriented letters, shifted to the corner, give a
   normal-crossing chart u; omega_k is pulled back to u, its Frobenius
   exponents are those of Phi_j/Phi_k for every master j that M_k depends
   on, lowered by the orders of the rational coefficients along each
   dependency, and its Mellin pole order is at most the dependency depth.
   The primitive is anchored at the centre of the chart's box with equal
   positive weights and returned in the invariants; a lower master is its
   reference at the points of the path. None when the letters have no such
   chart. *)
ibpTangentialIntegral[k_Integer,system_Association,phis_List,references_List,corner_Association,
    letters_List,dependencies_List,depth_Integer,conditions_] := Module[
  {invariants=system["Invariants"],matrices=system["Matrices"],w=corner["Variables"],signs,
   polynomials,chart,u,wOfU,uOfW,direct,jacobian,forms,exponent,orders,bounds,scale,primitive},
  signs=ibpSignOn[#,conditions]&/@letters;
  polynomials=Expand[Numerator[Together[#]]]&/@((signs letters)/.corner["Rules"]);
  chart=tangentialMonomialChart[polynomials,w];
  If[chart===None,Return[None]];
  u=chart["Variables"];wOfU=chart["Rules"];
  uOfW=Thread[u->(Times@@(w^#)&/@Inverse[chart["Matrix"]])];
  direct=Select[Range[Length[system["Masters"]]],#=!=k && AnyTrue[Values[matrices],Function[m,Together[m[[k,#]]]=!=0]]&];
  (* omega_k = sum over invariants v of f_v dv, dv = sum_j D[v, u_j] du_j *)
  jacobian=Association@Table[v->Table[D[v/.corner["Rules"]/.wOfU,x],{x,u}],{v,invariants}];
  (* lower masters enter as placeholders, one per master and path, and are
     substituted only in the finished primitive *)
  forms=Association@Table[u[[j]]->Sum[Indexed["MasterDependency",{l}]@@(invariants/.corner["Rules"]/.wOfU)*
      Together[Sum[((Exp[-phis[[k]]] matrices[v][[k,l]])/.corner["Rules"]/.wOfU) jacobian[v][[j]],
        {v,invariants}]],{l,direct}],{j,Length[u]}];
  exponent[phi_] := Module[{terms=If[Head[#]===Plus,List@@#,{#}]&[Expand[phi]]},
    Total[Map[Function[term,With[{log=First@Cases[term,_Log,{0,Infinity}]},
      Together[term/log] Min/@Transpose[First/@CoefficientRules[Expand[Numerator[Together[log[[1]]/.corner["Rules"]/.wOfU]]],u]]]],terms]]];
  (* lowest u-orders of the rational dlog coefficients of the dependencies *)
  orders=Min/@Transpose[Flatten[Table[With[{r=Together[(matrices[v][[k,j]]/.corner["Rules"]/.wOfU) jacobian[v][[i]] u[[i]]]},
      If[r===0,Nothing,Table[Min[Exponent[Expand[Numerator[r]],x,List]]-Min[Exponent[Expand[Denominator[r]],x,List]],{x,u}]]],
    {v,invariants},{j,direct},{i,Length[u]}],2]];
  bounds=Map[Together[exponent[phis[[#]]]-exponent[phis[[k]]]+depth Map[Min[#,0]&,orders]]&,dependencies];
  scale=ConstantArray[chart["Radius"]/2,Length[u]];
  primitive=tangentialPrimitive[forms,scale,ConstantArray[1,Length[u]],bounds,depth]/.
    ScalarIntegral[x_,d_,body_,p_]:>ScalarIntegral[x,d,Collect[body,Indexed["MasterDependency",{_Integer}][___],Together],p];
  primitive=primitive/.Indexed["MasterDependency",{l_Integer}][arguments__]:>(references[[l]]/.Thread[invariants->{arguments}]);
  (* back to the invariants: u from w, then each shifted w = (v - c)/side *)
  primitive/.uOfW/.Map[First[#]->Together[Last[#]]&,corner["Inverse"]]
];

(* Values of the masters of a triangular system on one chamber, a list of
   zeros where the cut support is empty, or None; references are the
   masters as functions of the invariants. *)
ibpTriangularValues[problem_?(RecordQ["IBPProblem"]),system_Association,letters_List,conditions_,references_List] := Catch[Module[
  {masters=system["Masters"],invariants=system["Invariants"],matrices=Values[system["Matrices"]],n,coupling,
   graph,dependencies,depths,order={},charts,phis,sequences,values},
  n=Length[masters];
  coupling=Table[If[i=!=j && AnyTrue[matrices,Together[#[[i,j]]]=!=0&],1,0],{i,n},{j,n}];
  graph=Graph[Range[n],Flatten@Table[If[coupling[[i,j]]===1,DirectedEdge[i,j],Nothing],{i,n},{j,n}]];
  dependencies=Table[Complement[VertexOutComponent[graph,k],{k}],{k,n}];
  If[!AcyclicGraphQ[graph],Throw[None,ibpTriangularValues]];
  (* the longest dependency chain of each master, from its direct dependencies *)
  depths=ConstantArray[0,n];
  Do[With[{next=Select[Range[n],coupling[[k,#]]===1&]},depths[[k]]=If[next==={},0,1+Max[depths[[next]]]]],
    {k,Reverse[TopologicalSort[graph]]}];
  While[Length[order]<n,order=Join[order,Select[Complement[Range[n],order],SubsetQ[order,dependencies[[#]]]&]]];
  charts=parametricBoundaryCharts[problem,#,conditions,invariants]&/@masters;
  If[AllTrue[charts,#==="Empty"&],Throw[ConstantArray[0,n],ibpTriangularValues]];
  If[!AllTrue[charts,ListQ],Throw[None,ibpTriangularValues]];
  phis=Table[ibpAbelianPotential[AssociationThread[invariants,Together[#[[k,k]]]&/@matrices],conditions],{k,n}];
  If[MemberQ[phis,None],Throw[None,ibpTriangularValues]];
  sequences={#,False}&/@Flatten[Tuples[Function[v,{v,#}&/@ibpCornerPoints[v,letters]]/@#]&/@Permutations[invariants],1];
  (* then the corners with a limit point on a letter that moves with later
     invariants, whose tangential path must provably stay in the chamber *)
  sequences=Join[sequences,{#,True}&/@Flatten[Function[order,Select[Tuples[MapIndexed[Function[{v,i},
      {v,#}&/@Join[ibpCornerPoints[v,letters],ibpCornerShifts[v,Drop[order,First[i]],letters]]],order]],
    !FreeQ[#[[All,2]],Alternatives@@invariants]&]]/@Permutations[invariants],1]];
  values=ConstantArray[None,n];
  Do[Module[{found=None},
    Do[Module[{corner=ibpCorner[First[entry],letters,conditions],own,constant,primitive},
        If[corner===None || (Last[entry] && dependencies[[k]]=!={} && !ibpConvexPathQ[corner,letters,conditions]),Continue[]];
        own=ibpCornerPotential[phis[[k]],corner];
        If[own===None || !AllTrue[dependencies[[k]],Function[j,With[{other=ibpCornerPotential[phis[[j]],corner]},
          other=!=None && ibpSeparatedExponentsQ[own[[1]],other[[1]]]]]],Continue[]];
        constant=parametricCornerConstant[charts[[k]],corner,own,invariants];
        If[constant===None,Continue[]];
        primitive=If[dependencies[[k]]==={},0,
          ibpTangentialIntegral[k,system,phis,references,corner,letters,dependencies[[k]],depths[[k]],conditions]];
        If[primitive===None,Continue[]];
        found=ibpPotentialFactor[phis[[k]]] (constant+primitive);Break[]],
      {entry,sequences}];
    If[found===None,Throw[None,ibpTriangularValues]];
    values[[k]]=found],{k,order}];
  values],ibpTriangularValues];

(* Euler scalings of the masters of a system: rational weights w on the
   invariants for which Omega = sum_i w_i s_i A_(s_i) is a constant diagonal
   matrix, so that sum_i w_i s_i dM_k/ds_i = Omega_kk M_k. For master k each
   chamber where it is not zero must also be a cone: its inequalities that
   are not weighted homogeneous follow from those that are (inequations
   exclude sets of measure zero). The orbit lambda^w s (lambda > 0) then
   stays in its chamber, and M_k(lambda^w s) = lambda^Omega_kk M_k(s). For
   each master, the weights with its degree; {} when there is none, the
   system has no invariant, or the weights are not unique up to scale. *)
ibpEulerScalings[system_Association,chambers_List,values_List] := Module[
  {invariants=system["Invariants"],n=Length[system["Masters"]],w,omega,coefficients,equations,basis,vector,
   homogeneousQ,coneQ},
  If[invariants==={},Return[ConstantArray[{},n]]];
  w=Table[executionSymbol["eulerWeight"],Length[invariants]];
  omega=Total[MapThread[#1 #2 system["Matrices"][#2]&,{w,invariants}]];
  coefficients[p_] := Values[CoefficientRules[p,Select[Variables[p],FreeQ[#,Alternatives@@w]&]]];
  equations=DeleteCases[Flatten[Table[If[k===l,
      Table[coefficients[Numerator[Together[D[omega[[k,k]],s]]]],{s,invariants}],
      coefficients[Numerator[Together[omega[[k,l]]]]]],{k,n},{l,n}]],0];
  basis=If[equations==={},IdentityMatrix[Length[w]],NullSpace[D[equations,{w}]]];
  If[Length[basis]=!=1,Return[ConstantArray[{},n]]];
  vector=First[basis]/SelectFirst[First[basis],#=!=0&];
  homogeneousQ[c_] := With[{p=Together[c[[1]]-c[[2]]]},AllTrue[{Numerator[p],Denominator[p]},
    Length[DeleteDuplicates[Keys[CoefficientRules[#,invariants]].vector]]<=1&]];
  coneQ[chamber_] := Module[{inequalities=Cases[If[Head[chamber]===And,List@@chamber,{chamber}],
      (Greater|Less|GreaterEqual|LessEqual|Equal)[_,_]],homogeneous},
    homogeneous=Select[inequalities,homogeneousQ];
    AllTrue[Complement[inequalities,homogeneous],TrueQ[Simplify[#,And@@homogeneous]]&]];
  Table[If[AllTrue[Pick[chambers,#=!=0&/@values[[All,k]]],coneQ],
    {vector->Together[omega[[k,k]]/.Thread[w->vector]]},{}],{k,n}]
];

(* Every master of a triangular system as a piecewise function on the
   chambers of its letters (signs of the irreducible denominator factors),
   each split by the signs of the factors that decide its cut support:
   <|"Values" -> master -> M_k[parameters], "Definitions" -> {M_k ->
   Function[...]}, "Identities" -> {M_k -> {ForAll[...], ..}}|>, or None.
   The parameters are the invariants and the other symbols of the family's
   dimension and powers. The identities of M_k are its differential
   equations D[M_k[a], a_i] == sum_j A_kj M_j[a] for every invariant a_i,
   and its scalings M_k[lambda^w1 a1, ..] == lambda^d M_k[a1, ..] for every
   lambda > 0. *)
ibpDifferentialMasterValue[problem_?(RecordQ["IBPProblem"]),system_Association,conditions_] := Module[
  {masters=system["Masters"],invariants=system["Invariants"],data=problem[[2]],letters,nonempty,realQ,pieces,chambers,
   parameters,functions,references,values,bound,scalings,lambda},
  letters=Select[DeleteDuplicates@Flatten[(First/@FactorList[Denominator[Together[#]]])&/@
      Flatten[Values[system["Matrices"]]]],!FreeQ[#,Alternatives@@invariants]&];
  letters=DeleteDuplicatesBy[letters,Abs[#]&];
  nonempty=FindInstance[#,analyticExpressionScalarSymbols[#],Complexes]=!={}&;
  (* The chambers are all nonempty sign patterns of the letters and, within
     each, of the factors that decide its cut support. They cover the domain
     up to the walls where one of these polynomials vanishes, which are null
     sets, exactly when the polynomials are real on it. A complex domain
     needs another representation; keep the original integral through the
     None route instead of supplying zero. *)
  realQ[domain_,f_] := Reduce[domain && !Element[f,Reals],analyticExpressionScalarSymbols[{domain,f}],Complexes]===False;
  If[!AllTrue[letters,realQ[conditions,#]&],Return[None]];
  chambers=Select[(conditions&&And@@MapThread[#1 #2>0&,{#,letters}])&/@Tuples[{1,-1},Length[letters]],nonempty];
  (* a chamber of the letters is split where the cut support changes; a
     piece where one of its functions is negative has empty support and is
     kept as a zero piece without deciding whether it is empty itself *)
  pieces=Flatten[Map[Function[chamber,With[{split=parametricSupportFactors[problem,First[masters],chamber,invariants]},
    Which[split===None,{{chamber,False}},
      split["Factors"]==={},{{chamber,parametricSupportEmptyQ[split,{}]}},
      !AllTrue[split["Factors"],realQ[chamber,#]&],Return[None,Module],
      True,Select[{chamber&&And@@MapThread[#1 #2>0&,{#,split["Factors"]}],parametricSupportEmptyQ[split,#]}&/@
        Tuples[{1,-1},Length[split["Factors"]]],Last[#] || nonempty[First[#]]&]]]],chambers],1];
  If[pieces==={},Return[None]];
  chambers=First/@pieces;
  parameters=Join[invariants,Complement[analyticExpressionScalarSymbols[
    {data["Dimension"],ibpIntegralEffectivePowers[#,data]&/@masters,chambers}],invariants]];
  functions=Table[executionSymbol["master"],Length[masters]];
  references=(#@@parameters)&/@functions;
  (* every master is zero where the cut support is empty *)
  values=If[Last[#],ConstantArray[0,Length[masters]],ibpTriangularValues[problem,system,letters,First[#],references]]&/@pieces;
  If[MemberQ[values,None],Return[None]];
  bound=Table[executionSymbol["argument"],Length[parameters]];
  scalings=ibpEulerScalings[system,chambers,values];
  lambda=executionSymbol["scale"];
  <|"Values"->AssociationThread[masters,references],
    "Definitions"->Table[functions[[k]]->Function[Evaluate[bound],Evaluate[
      Piecewise[Select[Transpose[{values[[All,k]],chambers}],#[[1]]=!=0&],0]/.Thread[parameters->bound]]],
      {k,Length[masters]}],
    "Identities"->Table[functions[[k]]->Join[
      MapThread[Function[{invariant,argument},ForAll@@{bound,Element[bound,Reals],
        D[functions[[k]]@@bound,argument]==(system["Matrices"][invariant][[k]].((#@@bound)&/@functions)/.
          Thread[parameters->bound])}],{invariants,Take[bound,Length[invariants]]}],
      Map[Function[scaling,ForAll@@{Prepend[bound,lambda],lambda>0 && Element[bound,Reals],
        (functions[[k]]@@MapThread[lambda^#1 #2&,{PadRight[First[scaling],Length[bound]],bound}])==
          lambda^(Last[scaling]/.Thread[parameters->bound]) (functions[[k]]@@bound)}],scalings[[k]]]],
      {k,Length[masters]}]|>
];

(* Master values of one family by its differential equations in its
   kinematic invariants, with the IBP backend of the execution context:
   integral -> FamilyIntegralEvaluation for every master solved, its
   Expression in the family's master functions and its Definitions those
   functions; <||> when the family is not of this form. Backend failures
   propagate. *)
ibpDifferentialMasterEvaluations[problem_?(RecordQ["IBPProblem"]),masters_List,requirements_Association,execution_Association] := Module[
  {backend=Lookup[execution,"IBPBackend",None],data=problem[[2]],invariants,conditions,system,solved,values,
   definitions,dependencies},
  If[backend===None || masters==={},Return[<||>]];
  invariants=Select[Keys[data["KinematicInvariantDimensions"]],
    !FreeQ[{data["Propagators"],data["ScalarProducts"]},#]&];
  conditions=And@@requirements["KinematicConditions"];
  system=ibpFamilyDifferentialSystem[problem,
    <|"ReductionID"->{problem[[1]],"DifferentialMasters"},"Reduction"-><|"Results"->{},"Masters"->masters|>|>,invariants,backend];
  If[FailureQ[system],Return[system]];
  If[system===None,Return[<||>]];
  solved=ibpDifferentialMasterValue[problem,system,conditions];
  If[solved===None,Return[<||>]];
  (* Requested masters are rows on the closed basis. *)
  values=(#.Lookup[solved["Values"],system["Masters"]]&)/@system["Requested"];
  (* Each value carries only the master functions it reaches. *)
  definitions=Association[solved["Definitions"]];
  dependencies=integralFunctionDependencies[definitions];
  Association@KeyValueMap[With[{used=integralReferencedFunctions[#2,definitions,dependencies]},
    #1-><|"EvaluationID"->{problem[[1]],#1},"Evaluation"-><|"ProblemID"->problem[[1]],"Integral"->#1,
      "Expression"->#2,"Definitions"->Select[solved["Definitions"],KeyExistsQ[used,First[#]]&],
      "Identities"->Select[solved["Identities"],KeyExistsQ[used,First[#]]&],
      "KinematicConditions"->requirements["KinematicConditions"],"ConvergenceDomain"->True,
      "AnalyticContinuation"->"DifferentialEquationWithParametricCornerBoundary"|>|>]&,values]
];
