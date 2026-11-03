(* Master integrals from triangular differential equations, with constants
   from the corner asymptotics of the integrals themselves.

   On a chamber of the letters every master of a triangular
   system is M_k = Phi_k (C_k + I_k): Phi_k = exp(phi_k), phi_k the
   potential of the diagonal one-form, each logarithm with a base positive
   on the chamber; I_k the tangential primitive of the closed one-form
   omega_k = Phi_k^-1 sum_(j != k) A_kj M_j at a corner (TangentialPrimitives.wl),
   whose corner expansion has no constant term. C_k is the coefficient of
   Phi_k's exponents in the corner expansion of M_k, read at the first
   corner, over the orders of the invariants and their limit points, where
   these exponents differ from those of every master M_k depends on by a
   non-integer vector. It is computed from positive parametric charts of
   M_k (ParametricBoundaries.wl). Where the cut support is empty every
   master is zero. Without a corner solution, positive point and
   one-dimensional Euler charts are integrated directly. Other systems and
   charts are not of this form (None).

   Each master is a function of the invariants and the other symbols of its
   family (dimension, symbolic powers), M_k -> Function[...], piecewise on
   disjoint chambers; its value is M_k[...] and a lower master in I_k is M_j
   at the points of the path, so every master formula is written once. Its
   differential equations and Euler scalings are stated beside it. *)
ClearAll[ibpAbelianPotential,ibpConditionVariables,ibpCornerLeading,ibpCorner,ibpCornerPotential,
  ibpCornerPoints,ibpCornerSequences,ibpAffineCornerChart,ibpCornerValues,ibpSeparatedExponentsQ,ibpPotentialFactor,ibpTangentialIntegral,ibpTriangularValues,
  ibpEulerScalings,ibpDifferentialMasterValue,ibpDifferentialMasterEvaluations];

(* Phi with d Phi/dv_r = a_r for the closed diagonal one-form of a triangular
   integral connection. Rational terms have polynomial or linear-pole
   primitives; logarithms have bases positive on the chamber. None when a
   term is outside these forms or its sign is not fixed on the chamber.
   A higher-degree polynomial P also gives Log[sign P] when its numerator
   is a variable-independent multiple of P'; no root factorization is needed. *)
ibpAbelianPotential[forms_Association,conditions_] := Catch[Module[{phi=0,integrate},
  integrate[f_,v_] := Module[{parts=Apart[Together[f],v],terms},
    terms=If[Head[parts]===Plus,List@@parts,{parts}];
    Total[Map[Function[term,Module[{den=Factor[Denominator[Together[term]]],linear,sign,coefficient},
      linear=Select[If[Head[den]===Times,List@@den,{den}],!FreeQ[#,v]&];
      Which[
        linear==={},Integrate[term,v],
        Length[linear]===1 && PolynomialQ[linear[[1]],v] && Exponent[linear[[1]],v]===1,
          sign=pbSign[linear[[1]],conditions];
          If[sign===0,Throw[None,ibpAbelianPotential]];
          Together[term linear[[1]]/Coefficient[linear[[1]],v]] Log[sign linear[[1]]],
        Length[linear]===1 && MatchQ[linear[[1]],Power[b_,k_Integer]/;k>1 && PolynomialQ[b,v] && Exponent[b,v]===1],
          Integrate[term,v],
        Length[linear]===1 && PolynomialQ[linear[[1]],v] &&
          FreeQ[coefficient=Together[term linear[[1]]/D[linear[[1]],v]],v],
          sign=pbSign[linear[[1]],conditions];
          If[sign===0,Throw[None,ibpAbelianPotential]];
          coefficient Log[sign linear[[1]]],
        True,Throw[None,ibpAbelianPotential]]]],terms]]];
  KeyValueMap[Function[{v,a},phi+=integrate[Together[a-D[phi,v]],v]],forms];
  phi],ibpAbelianPotential];

ibpConditionVariables[expression_] := Union@Cases[expression,s_Symbol/;Context[s]=!="System`" && !NumericQ[s],{0,Infinity}];

(* Corner of a chamber. A sequence of limits {v, c} is taken in order:
   v -> c along v = c + sigma w, sigma the side of the chamber and w -> 0+
   (w is v itself for c = 0 on the positive side). An expression's iterated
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

ibpCorner[limits_List,letters_List,conditions_] := Module[{rules={},variables={},w,side,signs,oriented,steps},
  Do[side=pbSign[l[[1]]-l[[2]],conditions];
    If[side===0,Return[None,Module]];
    If[l[[2]]===0 && side===1,AppendTo[variables,l[[1]]],
      w=executionSymbol["corner"];AppendTo[rules,l[[1]]->l[[2]]+side w];AppendTo[variables,w]],{l,limits}];
  signs=pbSign[#,conditions]&/@letters;
  If[MemberQ[signs,0],Return[None]];
  oriented=Together[(signs letters)/.rules];
  steps=Table[Module[{done=variables[[;;i-1]],leading},
      leading=ibpCornerLeading[#,done]&/@oriented;
      If[MemberQ[leading,None],Return[None,Module]];
      And@@Thread[variables[[i;;]]>0] && And@@Thread[(leading[[All,2]]/.Thread[done->1])>0]],
    {i,Length[variables]+1}];
  If[AnyTrue[steps,pbRealInstance[#,Union[variables,ibpConditionVariables[#]]]==={}&],Return[None]];
  <|"Rules"->rules,"Variables"->variables,"Conditions"->steps,"Limits"->limits|>];

(* Exponents and leading coefficient of exp(phi), phi = sum c log(b), at a
   corner, or None. *)
ibpCornerPotential[phi_,corner_Association] := Module[{terms,exponents,lead=1,logs,c,l},
  terms=If[Head[#]===Plus,List@@#,{#}]&[Expand[phi]];
  exponents=ConstantArray[0,Length[corner["Variables"]]];
  If[phi===0,Return[{exponents,1}]];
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

(* Boundary flags: after each chosen limit, specialize the letters before
   finding the next finite endpoint. For example x - 1 and y - x meet at
   x = 1, y = 1 even though y - x has no constant root in y initially. *)
ibpCornerSequences[invariants_List,letters_List] := Module[{extend},
  extend[{},_,limits_] := {limits};
  extend[remaining_List,polynomials_,limits_] := Flatten[Map[Function[point,
    extend[Rest[remaining],Expand[polynomials/.First[remaining]->point],
      Append[limits,{First[remaining],point}]]],ibpCornerPoints[First[remaining],polynomials]],1];
  Flatten[extend[#,letters,{}]&/@Permutations[invariants],1]
];

(* Two exponent vectors whose difference is not an integer vector: their
   terms in the corner expansion never coincide. *)
ibpSeparatedExponentsQ[a_List,b_List] := AnyTrue[Together[a-b],!IntegerQ[#]&];

ibpPotentialFactor[phi_] := Times@@(Exp/@If[Head[#]===Plus,List@@#,{#}]&[Expand[phi]]);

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
  {invariants=First/@corner["Limits"],matrices=system["Matrices"],w=corner["Variables"],toW,signs,
   polynomials,chart,u,wOfU,uOfW,direct,forms,exponent,orders,bounds,scale,primitive},
  (* each invariant as the corner variable it is sent to the corner with *)
  toW=Association@Map[Function[l,Module[{rule=SelectFirst[corner["Rules"],First[#]===l[[1]]&,None]},
    l[[1]]->If[rule===None,{l[[1]],l[[1]],1},
      With[{v=First@Cases[rule[[2]],s_Symbol/;MemberQ[w,s],{0,Infinity}]},{v,rule[[2]],Coefficient[rule[[2]],v]}]]]],
    corner["Limits"]];
  signs=pbSign[#,conditions]&/@letters;
  polynomials=Expand[Numerator[Together[#]]]&/@((signs letters)/.corner["Rules"]);
  chart=tangentialMonomialChart[polynomials,w];
  If[chart===None,Return[None]];
  u=chart["Variables"];wOfU=chart["Rules"];
  uOfW=Thread[u->(Times@@(w^#)&/@Inverse[chart["Matrix"]])];
  direct=Select[Range[Length[system["Masters"]]],#=!=k && AnyTrue[Values[matrices],Function[m,Together[m[[k,#]]]=!=0]]&];
  (* omega_k = sum over invariants v of f_v dv, dv = side dw *)
  (* lower masters enter as placeholders, one per master and path, and are
     substituted only in the finished primitive *)
  forms=Association@Table[u[[j]]->Sum[Indexed["MasterDependency",{l}]@@(invariants/.corner["Rules"]/.wOfU)*
      Together[Sum[((Exp[-phis[[k]]] toW[v][[3]] matrices[v][[k,l]])/.corner["Rules"]/.wOfU) D[toW[v][[1]]/.wOfU,u[[j]]],
        {v,invariants}]],{l,direct}],{j,Length[u]}];
  exponent[phi_] := Module[{terms=If[Head[#]===Plus,List@@#,{#}]&[Expand[phi]]},
    Total[Map[Function[term,With[{log=First@Cases[term,_Log,{0,Infinity}]},
      Together[term/log] Min/@Transpose[First/@CoefficientRules[Expand[Numerator[Together[log[[1]]/.corner["Rules"]/.wOfU]]],u]]]],terms]]];
  (* lowest u-orders of the rational dlog coefficients of the dependencies *)
  orders=Min/@Transpose[Flatten[Table[With[{r=Together[(toW[v][[3]] matrices[v][[k,j]]/.corner["Rules"]/.wOfU) D[toW[v][[1]]/.wOfU,u[[i]]] u[[i]]]},
      If[r===0,Nothing,Table[Min[Exponent[Expand[Numerator[r]],x,List]]-Min[Exponent[Expand[Denominator[r]],x,List]],{x,u}]]],
    {v,invariants},{j,direct},{i,Length[u]}],2]];
  bounds=Map[Together[exponent[phis[[#]]]-exponent[phis[[k]]]+depth Map[Min[#,0]&,orders]]&,dependencies];
  scale=ConstantArray[chart["Radius"]/2,Length[u]];
  primitive=tangentialPrimitive[forms,scale,ConstantArray[1,Length[u]],bounds,depth]/.
    ScalarIntegral[x_,d_,body_,p_]:>ScalarIntegral[x,d,Collect[body,Indexed["MasterDependency",{_Integer}][___],Together],p];
  primitive=primitive/.Indexed["MasterDependency",{l_Integer}][arguments__]:>(references[[l]]/.Thread[invariants->{arguments}]);
  (* back to the invariants: u from w, then w = (v - c)/side *)
  primitive/.uOfW/.Map[#[[1]]->Together[(#[[4]]-(#[[2]]/.#[[1]]->0))/#[[3]]]&,
    Select[KeyValueMap[Append[#2,#1]&,toW],#[[1]]=!=#[[4]]&]]
];

(* Straighten a finite interval bounded by affine letters of the chamber.
   Bounds are used only when their ordering and the positive width are
   decided on the whole chamber. Other support conditions are retained. *)
ibpAffineCornerChart[v_,invariants_List,letters_List,conditions_] := Module[
  {bounds={},lower,upper,lo,hi,u,rules,polynomials},
  Do[If[PolynomialQ[p,v] && Exponent[p,v]===1,
    With[{f=pbSign[p,conditions] p},With[{c=Coefficient[f,v]},
      With[{sign=pbSign[c,conditions]},If[MemberQ[{-1,1},sign],
        AppendTo[bounds,{sign,Together[-(f/.v->0)/c]}]]]]]],{p,letters}];
  lower=DeleteDuplicates[Cases[bounds,{1,b_}:>b]];
  upper=DeleteDuplicates[Cases[bounds,{-1,b_}:>b]];
  lo=SelectFirst[lower,Function[b,AllTrue[lower,Together[b-#]===0 || pbSign[b-#,conditions]===1&]],None];
  hi=SelectFirst[upper,Function[b,AllTrue[upper,Together[b-#]===0 || pbSign[b-#,conditions]===-1&]],None];
  If[lo===None || hi===None || pbSign[hi-lo,conditions]=!=1,Return[None]];
  u=executionSymbol["interval"];rules={v->lo+(hi-lo)u};
  polynomials=Flatten[({Numerator[#],Denominator[#]}&)/@(Together[letters/.rules])];
  <|"Rules"->rules,"Inverse"->{u->Together[(v-lo)/(hi-lo)]},"Invariants"->(invariants/.v->u),
    "Letters"->DeleteDuplicates[Select[Flatten[(First/@FactorList[#])&/@polynomials],
      !FreeQ[#,Alternatives@@(invariants/.v->u)]&]],
    "Conditions"->((conditions/.rules) && Element[u,Reals])|>
];

(* Search the finite coordinate corners of the supplied connection and charts. *)
ibpCornerValues[system_Association,charts_List,phis_List,references_List,letters_List,conditions_,
    order_List,dependencies_List,depths_List] := Catch[Module[
  {invariants=system["Invariants"],n=Length[phis],cornerInvariants,sequences,values},
  (* A parameter absent from the boundary charts and potentials, with zero
     derivative matrix, is constant along the solution. It needs no corner
     limit or choice of side; its sign may be free on the chamber. *)
  cornerInvariants=Select[invariants,Function[v,!FreeQ[{charts,phis},v] ||
    AnyTrue[Flatten[system["Matrices"][v]],Together[#]=!=0&]]];
  sequences=ibpCornerSequences[cornerInvariants,letters];
  values=ConstantArray[None,n];
  Do[Module[{found=None},
    Do[Module[{corner=ibpCorner[limits,letters,conditions],own,constant,primitive},
        If[corner===None,Continue[]];
        own=ibpCornerPotential[phis[[k]],corner];
        If[own===None || !AllTrue[dependencies[[k]],Function[j,With[{other=ibpCornerPotential[phis[[j]],corner]},
          other=!=None && ibpSeparatedExponentsQ[own[[1]],other[[1]]]]]],Continue[]];
        constant=parametricCornerConstant[charts[[k]],corner,own,invariants];
        If[constant===None,Continue[]];
        primitive=If[dependencies[[k]]==={},0,
          ibpTangentialIntegral[k,system,phis,references,corner,letters,dependencies[[k]],depths[[k]],conditions]];
        If[primitive===None,Continue[]];
        found=ibpPotentialFactor[phis[[k]]] (constant+primitive);Break[]],
      {limits,sequences}];
    If[found===None,Throw[None,ibpCornerValues]];
    values[[k]]=found],{k,order}];
  values],ibpCornerValues];

(* Values of the masters of a triangular system on one chamber, a list of
   zeros where the cut support is empty, or None; references are the
   masters as functions of the invariants. *)
ibpTriangularValues[problem_?(RecordQ["IBPProblem"]),system_Association,letters_List,conditions_,references_List] := Catch[Module[
  {masters=system["Masters"],invariants=system["Invariants"],matrices=Values[system["Matrices"]],n,coupling,
   graph,dependencies,depths,order={},charts,phis,values,direct,chart,rules,pulled},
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
  (* Cuts that fix every Baikov variable leave point charts: each master is
     its exact product of powers on the chamber, with no equation to solve. *)
  If[AllTrue[Flatten[charts],#["Variables"]==={}&],
    Throw[Map[Function[group,Total[pbChartValue[#,conditions]&/@group]],charts],ibpTriangularValues]];
  (* Direct chart values, only where the corner solution does not exist: its
     powers and tangent integrals are what the outer integration takes, a
     Gauss function of the outer variables is not. *)
  direct[] := With[{results=Map[Function[group,With[{terms=pbChartValue[#,conditions]&/@group},
      If[MemberQ[terms,None],None,
        pbAuxiliaryLimit[Total[terms],Union@@(Lookup[#,"Auxiliary",{}]&/@group)]]]],charts]},
    If[FreeQ[results,None],results,None]];
  phis=Table[ibpAbelianPotential[AssociationThread[invariants,Together[#[[k,k]]]&/@matrices],conditions],{k,n}];
  If[MemberQ[phis,None],Throw[direct[],ibpTriangularValues]];
  values=ibpCornerValues[system,charts,phis,references,letters,conditions,order,dependencies,depths];
  If[values=!=None,Return[values]];
  (* A moving affine boundary need not meet a finite coordinate flag.
     Pull back the complete connection, including all cross derivatives. *)
  Do[chart=ibpAffineCornerChart[v,invariants,letters,conditions];If[chart===None,Continue[]];
    rules=chart["Rules"];
    pulled=Join[system,<|"Invariants"->chart["Invariants"],"Matrices"->Association@Table[
      q->Together[Total[Map[Function[s,(system["Matrices"][s]/.rules) D[s/.rules,q]],invariants]]],
      {q,chart["Invariants"]}]|>];
    values=ibpCornerValues[pulled,charts/.rules,phis/.rules,references/.rules,chart["Letters"],
      chart["Conditions"],order,dependencies,depths];
    If[values=!=None,Return[values/.chart["Inverse"],Module]],{v,invariants}];
  direct[]],ibpTriangularValues];

(* Euler scalings of each master: rational weights w for which row k of
   Omega = sum_i w_i s_i A_(s_i) has only a constant diagonal entry, so
   sum_i w_i s_i dM_k/ds_i = Omega_kk M_k. The polynomials defining every
   chamber where master k is nonzero are weighted homogeneous. The orbit
   lambda^w s (lambda > 0) then
   stays in its chamber, and M_k(lambda^w s) = lambda^Omega_kk M_k(s). For
   each master, a basis of the weights with their degrees; {} when there
   is none or the system has no invariant. *)
ibpEulerScalings[system_Association,chambers_List,values_List] := Module[
  {invariants=system["Invariants"],n=Length[system["Masters"]],components},
  If[invariants==={},Return[ConstantArray[{},n]]];
  components=Table[Unique["component$"],n];
  Table[Replace[differentialEulerScalings[invariants,
      (system["Matrices"][#][[k]].components)&/@invariants,components[[k]],
      Pick[chambers,#=!=0&/@values[[All,k]]]],None->{}],{k,n}]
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
  {masters=system["Masters"],invariants=system["Invariants"],data=problem[[2]],letters,nonempty,chambers,boundaryLetters,
   parameters,functions,references,values,bound,scalings,lambda},
  letters=Select[DeleteDuplicates@Flatten[(First/@FactorList[Denominator[Together[#]]])&/@
      Flatten[Values[system["Matrices"]]]],!FreeQ[#,Alternatives@@invariants]&];
  letters=DeleteDuplicatesBy[letters,Abs[#]&];
  nonempty=pbRealInstance[#,Select[analyticExpressionScalarSymbols[#],FreeQ[problem[[2,"Dimension"]],#]&]]=!={}&;
  chambers=Select[(conditions&&And@@MapThread[#1 #2>0&,{#,letters}])&/@Tuples[{1,-1},Length[letters]],nonempty];
  (* A chamber is split where the cut support changes. Its boundary flags
     and tangent paths also retain these factors, even when the
     differential connection has no pole there. *)
  chambers=Flatten[Map[Function[chamber,With[{factors=parametricSupportFactors[problem,First[masters],chamber,invariants]},
    If[factors===None || factors==={},{{chamber,letters}},
      {#,Join[letters,factors]}&/@Select[
        (chamber&&And@@Thread[# factors>0])&/@Tuples[{1,-1},Length[factors]],nonempty]]]],chambers],1];
  boundaryLetters=chambers[[All,2]];chambers=chambers[[All,1]];
  parameters=Join[invariants,Complement[analyticExpressionScalarSymbols[
    {data["Dimension"],ibpIntegralEffectivePowers[#,data]&/@masters}],invariants]];
  functions=Table[executionSymbol["master"],Length[masters]];
  references=(#@@parameters)&/@functions;
  values=MapThread[ibpTriangularValues[problem,system,#2,#1,references]&,{chambers,boundaryLetters}];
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
  conditions=And@@requirements["KinematicConditions"]&&And@@(Element[#,Reals]&/@invariants);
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
      "AnalyticContinuation"->"MeromorphicContinuationFromPositiveParametricCharts"|>|>]&,values]
];
