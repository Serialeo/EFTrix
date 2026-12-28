(* Corner coefficients of cut family integrals from positive parametric
   charts.

   Baikov coordinates. For L loop momenta and E independent external
   vectors, with one time direction, the plain measure becomes
     Integral[prod_i d^D k_i] f
       = prod_{i=1..L} Pi^((D-E-i+1)/2)/Gamma[(D-E-i+1)/2] |G(p)|^((E+1-D)/2)
         Integral[prod ds] |G(p,k)|^((D-E-L-1)/2) f,
   s the independent scalar products of loop momenta with loop and external
   momenta and G the Gram determinants. Real momenta have a negative
   definite transverse Gram matrix: (-1)^(E+i-1) G(p,k_1..k_i) > 0 for
   every i. Each cut line is delta(D_c) with D_c affine in s; the cut and
   remaining propagators are coordinates with Jacobian 1/|det|.

   Support. A cut line with energy vector q is delta(q^2) theta(q^0): the
   cut energies are future pointing. When their sum T is free of loop
   momenta it is a fixed future causal vector, T^2 >= 0, and for a nonzero
   null q, theta(q^0) = theta(q.T). Every loop momentum in the span of the
   cut energies and the externals then has bounded components, so the
   support is bounded. Otherwise the sum e of the declared future
   directions of the family orients them, theta(q^0) = theta(q.e), and
   an elliptic or a parabolic support is described. Inside g = G(p,k) > 0
   the transverse Gram matrix is definite, so the minors and every q.T keep
   their signs on each connected component; on the support it is one
   component of {g > 0}.

   Elliptic support. When n = 1 or 2 coordinates remain, g is quadratic,
   g = gamma - (z-c).K.(z-c). If K is not positive definite, every
   component of {g > 0} is unbounded and the bounded support is empty. If K
   is positive definite the support is the interval (n = 1) or the ellipse
   (n = 2) when gamma, the minors and q.T are positive at its centre c, and
   empty otherwise. These
   conditions are decided on the whole chamber: all of them hold there, or
   the chamber and all of them have no common real point. The integral is an angular integral over a
   sphere, every line a product V_i.k with a future causal V_i; Feynman
   parameters and the Euler integral of the resulting 2F1 give one chart
   with positive coefficients (pbSphereCharts).

   Parabolic support. Without a bounded support the quadratic form may be
   degenerate, g = kappa (X - Y^2) in affine coordinates, kappa > 0: the
   support is the convex region X > Y^2 (pbParabolaRep). The projective map
   X = (1+xi)/(1-xi), Y = eta/(1-xi) sends the unit disk onto it, with
   X - Y^2 = (1-xi^2-eta^2)/(1-xi)^2 and Jacobian 2/(1-xi)^3; each line
   becomes L(xi,eta)/(1-xi). The integral is then elliptic, with the extra
   line 1 - xi, null and tangent to the disk at the image of infinity.

   Corner coefficient. Along iterated limits w_i -> 0 the regions of a
   chart are the lower facets of the Newton polytope of its factors in
   (chart variables, w_i) (Kaneko-Ueda; Schultka, Cor. 3.8); a facet with
   inward normal (r, 1) has degree sum_f e_f min_f(r.alpha) + sum r. The
   coefficient of w_i^target is the sum of the facet integrals of that
   degree, each with w_i = 1. A polytope that is not full dimensional is
   homogeneous: in w_i the integral is exactly a power, in the chart
   variables alone it is scaleless. Facet polynomials must keep one sign.
   Vertices are decided by exact linear programming and facets by exact
   supporting hyperplanes.

   Virtual loop momentum. A loop momentum absent from every cut line is
   integrated first, with the cut momenta as externals, by Schwinger
   parameters (pbVirtualCharts); its cut part must then be pointlike. The
   result is one positive chart per cone of the Schwinger simplex on which
   every linear form keeps one sign, its i0 phases constant. A cone alone
   may diverge on a face where a linear form vanishes while the sum of the
   cones, the boundary value (H - i0)^-nu, does not: the line of that form
   takes the power nu + delta on the whole simplex, and the corner
   coefficient is the limit delta -> 0 of the sum over the cones.

   Several virtual loop momenta. Quadratic lines are integrated loop by
   loop (pbLoopChart): a loop momentum of one massive line or of two
   massless lines alone integrates to Gamma functions, and two lines of one
   loop momentum combine by a Feynman parameter, one half-line variable of
   the chart each.

   Facet integrals. A chart variable v on which only one factor depends,
   A + B v^k, integrates as
     Integral[v^(a-1) (A + B v^k)^c, {v, 0, oo}]
       = A^(c+a/k) B^(-a/k) Gamma[a/k] Gamma[-c-a/k]/(k Gamma[-c]),
   continued meromorphically in the exponents. Other integrands are not of
   this form (None). *)
ClearAll[pbS,pbLinear,pbRealInstance,pbSign,pbBaikov,pbFactors,pbPointChart,pbSphereData,pbSphereLines,pbSphereCharts,
  pbSupportSign,pbSplit,pbTrivialCut,pbSupport,pbVirtualLine,pbConeSplit,pbVirtualCharts,pbLoopLine,pbLoopChart,pbLoopCharts,pbConstantIntegral,pbCubeIntegral,parametricSupportFactors,pbExponents,pbVertices,pbMinkowski,pbFacetNormals,pbInitial,pbCornerStep,pbMonomialSplit,
  pbFacetValue,pbFacetValueOf,pbFacetValueRecursive,pbChartValue,parametricBoundaryCharts,parametricCornerConstant,pbParabolaRep,pbAuxiliaryLimit,
  $pbFacetValues];
$pbFacetValues=None;

pbS[a_,b_] := pbS[b,a] /; !OrderedQ[{a,b}];

(* A Lorentz-scalar polynomial in momentum symbols as an affine function of
   the scalar products: every monomial has momentum degree 0 or 2. *)
pbLinear[expression_,vectors_List,loops_List,scalarRules_List] := Catch[Total[Map[
  Function[rule,Module[{indices=Flatten[MapIndexed[ConstantArray[First[#2],#1]&,First[rule]]]},
    Switch[Length[indices],
      0,Last[rule],
      2,Last[rule] With[{a=vectors[[indices[[1]]]],b=vectors[[indices[[2]]]]},
        If[FreeQ[{a,b},Alternatives@@loops],
          With[{v=Expand[a b]/.scalarRules},If[FreeQ[v,Alternatives@@vectors],v,Throw[None,pbLinear]]],
          pbS[a,b]]],
      _,Throw[None,pbLinear]]]],
  CoefficientRules[Expand[expression],vectors]]],pbLinear];

(* Order coordinates in real decisions by polynomial degree so that affine
   coordinates are eliminated before high-degree ones; generated symbol
   names must not dictate this expensive real-algebraic decision.
   Without variables the conditions are a closed statement: the empty
   instance satisfies them unless they are False. *)
pbRealInstance[conditions_,{}] := If[conditions===False,{},{{}}];
pbRealInstance[conditions_,variables_List] := Module[{differences,polynomials,order},
  differences=Flatten@Cases[conditions,
    c:(_Greater|_Less|_GreaterEqual|_LessEqual|_Unequal|_Equal) :>
      (Together[Subtract@@#]&/@Partition[List@@c,2,1]),{0,Infinity}];
  polynomials=Select[Flatten[({Numerator[#],Denominator[#]}&)/@differences],PolynomialQ[#,variables]&];
  order=SortBy[variables,Function[v,Max[0,Sequence@@(Exponent[#,v]&/@polynomials)]]];
  FindInstance[conditions,order,Reals]
];

(* 1 or -1 when the sign holds on the whole chamber, else 0.
   For real rational functions, decide the two counterexample sets
   directly. Numerator times denominator has the same sign away from a
   pole and vanishes at a pole, preventing a strict sign there. *)
pbSign[e_,conditions_] := Module[
  {variables,clauses,comparisons,rational,realPolynomial,parts,product,nonpositive,nonnegative},
  variables=analyticExpressionScalarSymbols[{e,conditions}];
  clauses=If[Head[conditions]===And,List@@conditions,{conditions}];
  comparisons={Greater,Less,GreaterEqual,LessEqual,Unequal,Equal};
  realPolynomial[p_] := PolynomialQ[p,variables] &&
    AllTrue[Last/@CoefficientRules[p,variables],TrueQ[Element[#,Reals]]&];
  rational[p_] := With[{r=Together[p]},AllTrue[{Numerator[r],Denominator[r]},realPolynomial]];
  If[variables=!={} && rational[e] && AllTrue[clauses,
      #===True || MatchQ[#,Element[_,Reals]] ||
        (MemberQ[comparisons,Head[#]] && Length[#]===2 &&
          rational[Subtract@@(List@@#)])&] &&
      TrueQ[Refine[Element[variables,Reals],conditions]],
    parts=Together[e];product=Numerator[parts] Denominator[parts];
    nonpositive=pbRealInstance[conditions && product<=0,variables];
    If[nonpositive==={},Return[1]];
    If[ListQ[nonpositive],
      nonnegative=pbRealInstance[conditions && product>=0,variables];
      If[nonnegative==={},Return[-1]];
      If[ListQ[nonnegative],Return[0]]]];
  Which[TrueQ[Simplify[e>0,conditions]],1,TrueQ[Simplify[e<0,conditions]],-1,True,0]
];

(* Baikov data of the cut loop momenta (data of an IBP family restricted to
   them, with the effective powers of its lines) whose cut energies sum to
   a vector free of loop momenta and span the loop momenta with the
   externals, or None. "Product" gives the scalar product of two of its
   momenta on the cut solution. *)
pbBaikov[data_Association,powers_List,conditions_] := Catch[Module[
  {loops,externals,vectors,rules,cut,lines,variables,matrix,
   basis={},z,solution,jacobian,minors,gram0,e,l,dimension,energies,total,bounded,reference,coefficients},
  loops=data["LoopMomenta"];externals=data["ExternalMomenta"];vectors=Join[loops,externals];
  rules=data["ScalarProducts"];dimension=data["Dimension"];cut=data["Cut"];
  If[AnyTrue[Pick[powers,cut,1],#=!=1&],Throw[None,pbBaikov]];
  energies=DeleteCases[Lookup[data,"CutEnergyMomenta",{}],0];
  total=Expand[Total[energies]];
  coefficients[v_] := Coefficient[Expand[v],vectors];
  If[energies==={} ||
    MatrixRank[coefficients/@Join[energies,externals]]=!=MatrixRank[coefficients/@Join[energies,externals,loops]],
    Throw[None,pbBaikov]];
  (* the energies sum to the declared final state, or the declared future
     directions orient them *)
  bounded=FreeQ[total,Alternatives@@loops];
  reference=If[bounded,total,Expand[Total[Lookup[data,"FutureDirections",{}]]]];
  If[reference===0 || !FreeQ[reference,Alternatives@@loops],Throw[None,pbBaikov]];
  lines=pbLinear[#,vectors,loops,rules]&/@data["Propagators"];
  If[MemberQ[lines,None],Throw[None,pbBaikov]];
  variables=DeleteDuplicates@Flatten@Table[pbS[loops[[i]],v],{i,Length[loops]},{v,Join[loops[[i;;]],externals]}];
  If[!AllTrue[lines,PolynomialQ[#,variables] && Max[0,Exponent[#,variables]]<=1&],Throw[None,pbBaikov]];
  matrix=Coefficient[#,variables]&/@lines;
  Do[If[MatrixRank[matrix[[Append[basis,j]]]]>Length[basis],AppendTo[basis,j]],
    {j,Join[Flatten@Position[cut,1],Flatten@Position[cut,0]]}];
  If[Length[basis]<Length[variables] || !SubsetQ[basis,Flatten@Position[cut,1]],Throw[None,pbBaikov]];
  z=Table[executionSymbol["baikov"],{Count[cut[[basis]],0]}];
  solution=First@Solve[MapThread[#1==#2&,{lines[[basis]],
    ReplacePart[ConstantArray[0,Length[basis]],Thread[Flatten@Position[cut[[basis]],0]->z]]}],variables];
  jacobian=Together[Det[matrix[[basis]]]];
  {e,l}={Length[externals],Length[loops]};
  minors=Table[Together[(-1)^(e+i-1) Det[Table[pbLinear[a b,vectors,loops,rules],
      {a,Join[externals,loops[[;;i]]]},{b,Join[externals,loops[[;;i]]]}]]/.solution],{i,l}];
  gram0=Together[(-1)^(e-1) Det[Table[Expand[a b]/.rules,{a,externals},{b,externals}]]];
  If[pbSign[gram0,conditions]=!=1 || pbSign[jacobian^2,conditions]=!=1,Throw[None,pbBaikov]];
  <|"Variables"->z,"Gram"->Last[minors],"Minors"->Most[minors],"GramExponent"->(dimension-e-l-1)/2,
    "Prefactor"->{{Product[Pi^((dimension-e-i+1)/2)/Gamma[(dimension-e-i+1)/2],{i,l}],1},
      {gram0,(e+1-dimension)/2},{pbSign[jacobian,conditions] jacobian,-1}},
    "Lines"->Select[MapThread[{Expand[#1/.solution],-#2}&,{Pick[lines,cut,0],Pick[powers,cut,0]}],#[[2]]=!=0&],
    "Bounded"->bounded,
    "Total"->If[bounded,Together[pbLinear[total^2,vectors,loops,rules]],1],
    "Thetas"->(Together[pbLinear[# reference,vectors,loops,rules]/.solution]&/@energies),
    "Product"->Function[{a,b},Together[pbLinear[a b,vectors,loops,rules]/.solution]]|>
],pbBaikov];

(* Irreducible factors of base^e as {f, e'}. A base free of the variables
   and invariants (numbers, phases, Gamma functions, regulators) joins the
   constant as it is. Every other base is positive on the domain: its
   irreducible factors have no zero there, each is oriented by its sign at
   variables = 1 on the whole chamber, and the signs of the oriented factors
   and of the numerical content multiply to 1, so the content enters with
   its absolute value. None when an orientation is not decided. *)
pbFactors[bases_List,variables_List,invariants_List,conditions_] := Catch[Module[{constant=1,factors={}},
  Do[With[{b=Together[base[[1]]],e=base[[2]]},
    If[FreeQ[b,Alternatives@@Join[variables,invariants]],constant*=b^e,
      Do[Which[
          NumericQ[f[[1]]],constant*=Abs[f[[1]]]^(f[[2]] e),
          FreeQ[f[[1]],Alternatives@@Join[variables,invariants]],constant*=f[[1]]^(f[[2]] e),
          True,With[{sign=pbSign[f[[1]]/.Thread[variables->1],conditions]},
            If[sign===0,Throw[None,pbFactors]];
            AppendTo[factors,{Expand[sign f[[1]]],f[[2]] e}]]],
        {f,Join[FactorList[Numerator[b]],{#[[1]],-#[[2]]}&/@FactorList[Denominator[b]]]}]]],{base,bases}];
  factors=KeyValueMap[{#1,#2}&,GroupBy[factors,First->Last,Total]];
  {constant,DeleteCases[factors,{_,0}]}],pbFactors];

pbPointChart[rep_Association,invariants_List,conditions_] := Module[{bases,f},
  If[AnyTrue[rep["Lines"],!IntegerQ[#[[2]]] && pbSign[#[[1]],conditions]=!=1&],Return[None]];
  bases=Join[rep["Prefactor"],{{rep["Gram"],rep["GramExponent"]}},rep["Lines"]];
  f=pbFactors[bases,{},invariants,conditions];
  If[f===None,None,{<|"Variables"->{},"Constant"->f[[1]],"Factors"->f[[2]]|>}]];

(* g = gamma - (z-c).K.(z-c): {c, gamma, K}, or None when g is not quadratic. *)
pbSphereData[rep_Association] := Module[{z=rep["Variables"],g=rep["Gram"],hessian,center},
  hessian=D[g,{z,2}];
  If[!FreeQ[hessian,Alternatives@@z] || Together[Det[hessian]]===0,Return[None]];
  center=First@Solve[Thread[(D[g,#]&/@z)==0],z];
  {center,Together[g/.center],-hessian/2}];

(* A degenerate quadratic g with Hessian H of rank 1, H_ii < 0 for some i:
   with e the i-th unit vector and n = H_ii e_j - H_ij e_i (H.n = 0),
   g(X n + Y e) = A + beta X - kappa (Y - b/(2 kappa))^2 + ..., kappa =
   -H_ii/2, beta the slope along n. The disk coordinates of the parabolic
   support give a representation with an elliptic Gram, or None when
   kappa is not positive. The map requires beta != 0; its square joins
   the support conditions so chamber construction can decide its sign. *)
pbParabolaRep[rep_Association,conditions_] := Catch[Module[
  {z=rep["Variables"],g=rep["Gram"],gp=rep["GramExponent"],hessian,i,j,n,e,kappa,g0,grad,beta,b,a,
   xi=executionSymbol["disk"],eta=executionSymbol["disk"],x,y,rules,lines},
  hessian=D[g,{z,2}];
  If[Length[z]=!=2 || !FreeQ[hessian,Alternatives@@z] || Together[Det[hessian]]=!=0,Throw[None,pbParabolaRep]];
  i=SelectFirst[{1,2},pbSign[hessian[[#,#]],conditions]===-1&,Throw[None,pbParabolaRep]];j=3-i;
  e=UnitVector[2,i];n=hessian[[i,i]] UnitVector[2,j]-hessian[[i,j]] UnitVector[2,i];
  kappa=-hessian[[i,i]]/2;
  g0=Together[g/.Thread[z->0]];grad=D[g,#]&/@z/.Thread[z->0];
  beta=Together[grad.n];b=Together[grad.e];
  If[beta===0,Throw[None,pbParabolaRep]];
  a=Together[g0+b^2/(4 kappa)];
  (* X = (A + beta X_n)/kappa, Y = Y_e - b/(2 kappa) *)
  x=(1+xi)/(1-xi);y=eta/(1-xi);
  rules=Thread[z->Together[n (kappa x-a)/beta+(y+b/(2 kappa)) e]];
  lines=Map[{Together[Cancel[Together[#[[1]]/.rules] (1-xi)]],#[[2]]}&,rep["Lines"]];
  If[!AllTrue[lines[[All,1]],PolynomialQ[#,{xi,eta}]&],Throw[None,pbParabolaRep]];
  Join[rep,<|"Variables"->{xi,eta},"Gram"->1-xi^2-eta^2,
    "Prefactor"->Join[rep["Prefactor"],{{kappa,gp},{4 kappa^2,1},
      {With[{sign=pbSign[beta,conditions]},If[sign===0,Abs[beta],sign beta]],-1}}],
    "ChartSupport"->{beta^2},
    "Lines"->DeleteCases[Append[lines,{1-xi,Together[-2gp-3-Total[rep["Lines"][[All,2]]]]}],{_,0}],
    "Minors"->(Together[#/.rules]&/@rep["Minors"]),"Thetas"->(Together[#/.rules]&/@rep["Thetas"]),
    "Product"->Function[{p,q},Together[rep["Product"][p,q]/.rules]]|>]],pbParabolaRep];

(* Elliptic support in n = 1 or 2 coordinates. z = c + A^-1 zeta,
   A^T A = K/gamma, maps it to the unit ball, and
     Integral[g^gp f, d^n z] = gamma^(gp+n/2) det(K)^(-1/2) Integral[(1-zeta^2)^gp f, d^n zeta].
   The ball with weight (1-zeta^2)^gp is the projection of the sphere
   S^(d-1), d = 2 gp + n + 2; a line l_i = a_i + beta_i.zeta, a_i = l_i(c),
   is V_i.k with k = (1, omega) and V_i = (a_i, -beta_i). Lines without
   zeros inside are future causal: M_ij = V_i.V_j = a_i a_j - gamma grad l_i.K^-1.grad l_j,
   M_ii >= 0. With Feynman parameters, V = sum t_i V_i, N = sum nu_i,
     Integral[dOmega (V.k)^-N] over S^(d-1) = Omega_(d-1) a^-N
       2F1(N/2,(N+1)/2;d/2;1-V^2/a^2),
   and the Euler integral of 2F1, rho = r/(1+r), gives
     Integral[(1-zeta^2)^gp prod l_i^-nu_i, d^n zeta]
       = Pi^(n/2) Gamma[gp+1]/Gamma[d/2] Gamma[N]/prod Gamma[nu_i]
         Gamma[d/2]/(Gamma[(N+1)/2] Gamma[d/2-(N+1)/2])
         Integral[prod t_i^(nu_i-1) r^((N-1)/2) (1+r)^(N/2-d/2) (a^2 + r V^2)^(-N/2)],
   t_m = 1 and t_1..t_(m-1) for m lines, r in (0, oo). Every polynomial has
   positive coefficients. Collinear limits are faces of the Feynman simplex.
   For N = d - 1 the 2F1 is elementary, (1 - z)^(-N/2), and no r remains. *)
pbSphereLines[rep_Association,{center_,gamma_,kernel_},conditions_] := Catch[Module[
  {z=rep["Variables"],gp=rep["GramExponent"],signs,lines,nu,n,a,grads,inverse,m},
  signs=pbSign[#[[1]]/.center,conditions]&/@rep["Lines"];
  If[MemberQ[signs,0] || AnyTrue[Transpose[{signs,rep["Lines"]}],#[[1]]===-1 && !IntegerQ[#[[2,2]]]&],
    Throw[None,pbSphereLines]];
  lines=MapThread[#1 #2[[1]]&,{signs,rep["Lines"]}];
  nu=-rep["Lines"][[All,2]];n=Length[lines];
  If[AnyTrue[nu,IntegerQ[#] && #<=0&],Throw[None,pbSphereLines]];
  a=Together[lines/.center];grads=Table[D[l,v],{l,lines},{v,z}];
  inverse=Inverse[kernel];
  m=Table[Together[a[[i]] a[[j]]-gamma grads[[i]].inverse.grads[[j]]],{i,n},{j,n}];
  If[!AllTrue[Diagonal[m],Together[#]===0 || pbSign[#,conditions]===1&],Throw[None,pbSphereLines]];
  <|"Half"->gp+1+Length[z]/2,"Powers"->nu,"Centre"->a,"Products"->m,
    "Constant"->Join[rep["Prefactor"],{{gamma,gp+Length[z]/2},{Det[kernel],-1/2},
        {Simplify[Pi^(Length[z]/2) Gamma[gp+1]/Gamma[gp+1+Length[z]/2]],1}},
      Select[Transpose[{signs,-nu}],#[[1]]===-1&]]|>],pbSphereLines];
pbSphereCharts[rep_Association,sphere_List,invariants_List,conditions_] := Catch[Module[
  {lines=pbSphereLines[rep,sphere,conditions],half,nu,n,a,m,t,r=executionSymbol["sphere"],big,constant,bases,f},
  If[lines===None,Throw[None,pbSphereCharts]];
  {half,nu,a,m,constant}=Lookup[lines,{"Half","Powers","Centre","Products","Constant"}];
  n=Length[nu];big=Total[nu];
  If[n===0,
    f=pbFactors[constant,{},invariants,conditions];
    Throw[If[f===None,None,{<|"Variables"->{},"Constant"->f[[1]],"Factors"->f[[2]]|>}],pbSphereCharts]];
  t=Append[Table[executionSymbol["feynman"],{n-1}],1];
  (* N = d - 1 (projectively invariant integrand): the 2F1 is
     (V^2/a^2)^(-N/2) and the sphere average is (V^2)^(-N/2) *)
  If[Together[half-(big+1)/2]===0,
    bases=Join[constant,{{Gamma[big]/Times@@(Gamma/@nu),1}},Table[{t[[i]],nu[[i]]-1},{i,n-1}],
      {{Expand[t.m.t],-big/2}}];
    f=pbFactors[bases,Most[t],invariants,conditions];
    If[f===None,Throw[None,pbSphereCharts]];
    Throw[{<|"Variables"->Most[t],"Constant"->f[[1]],"Factors"->f[[2]]|>},pbSphereCharts]];
  bases=Join[constant,{{Gamma[half]/(Gamma[(big+1)/2] Gamma[half-(big+1)/2]),1},{Gamma[big]/Times@@(Gamma/@nu),1}},
    Table[{t[[i]],nu[[i]]-1},{i,n-1}],
    {{r,(big-1)/2},{1+r,big/2-half},{Expand[(t.a)^2+r Expand[t.m.t]],-big/2}}];
  f=pbFactors[bases,Append[Most[t],r],invariants,conditions];
  If[f===None,Throw[None,pbSphereCharts]];
  {<|"Variables"->Append[Most[t],r],"Constant"->f[[1]],"Factors"->f[[2]]|>}],pbSphereCharts];

(* Whether conditions f_i > 0 hold on the whole chamber (1), nowhere on it
   (-1, no real solution of the chamber and all of them), or neither (0).
   The real decision comes first, since most chambers are empty. It is
   carried to completion: a time or memory budget would make the chamber
   decision depend on the machine. *)
pbSupportSign[functions_List,invariants_List,conditions_] := Module[{signs,system,instance},
  system=conditions && And@@(Numerator[Together[#]] Denominator[Together[#]]>0&/@functions);
  instance=pbRealInstance[system,invariants];
  If[instance==={},Return[-1]];
  signs=pbSign[#,conditions]&/@functions;
  Which[AllTrue[signs,#===1&],1,MemberQ[signs,-1],-1,True,0]];

(* Loop momenta absent from every cut line are virtual: {cut data, cut
   powers, virtual} with the data restricted to the other loop momenta and
   the lines free of the virtual ones, virtual = None or <|"Loops", "Lines"|>. *)
pbSplit[data_Association,powers_List] := Module[{loops=data["LoopMomenta"],cut=data["Cut"],
   propagators=data["Propagators"],virtual,keep},
  virtual=Select[loops,Function[k,NoneTrue[Pick[propagators,cut,1],!FreeQ[#,k]&]]];
  If[virtual==={},{data,powers,None},
    keep=Select[Range[Length[propagators]],FreeQ[propagators[[#]],Alternatives@@virtual]&];
      {Join[data,<|"LoopMomenta"->DeleteCases[loops,Alternatives@@virtual],"Propagators"->propagators[[keep]],
        "Cut"->cut[[keep]],"Prescription"->data["Prescription"][[keep]],
        "CutEnergyMomenta"->Lookup[data,"CutEnergyMomenta",ConstantArray[0,Length[propagators]]][[keep]]|>],
       powers[[keep]],<|"Loops"->virtual,"Lines"->Complement[Range[Length[propagators]],keep]|>}]];

(* No cut loop momentum: the measure is trivial and every remaining line is
   a constant. *)
pbTrivialCut[data_Association,powers_List] := <|"Variables"->{},"Gram"->1,"Minors"->{},"GramExponent"->0,
  "Prefactor"->{},"Bounded"->True,"Total"->1,"Thetas"->{},
  "Lines"->Select[MapThread[{Together[Expand[#1]/.data["ScalarProducts"]],-#2}&,{data["Propagators"],powers}],#[[2]]=!=0&],
  "Product"->Function[{a,b},Together[Expand[a b]/.data["ScalarProducts"]]]|>;

(* The functions whose positivity is the nonempty support, with the Baikov
   data and the ellipse: <|"Representation", "Sphere", "Virtual", "Data",
   "Powers", "Functions"|>, or None. The cut energies sum to the declared
   final state, so their sum T is future; the support is nonempty exactly
   where T^2 > 0 and, for one or two remaining coordinates, K is positive definite,
   gamma > 0 and the minors and q.T are positive at the centre. A virtual
   loop momentum needs a pointlike cut support. *)
pbSupport[problem_?(RecordQ["IBPProblem"]),integral:Inactive[Integrate][_?(RecordQ["FamilyIntegral"])],conditions_] := Module[
  {data=problem[[2]],powers,split,rep,sphere},
  powers=ibpIntegralEffectivePowers[integral,data];
  split=pbSplit[data,powers];
  rep=If[split[[1,"LoopMomenta"]]==={},pbTrivialCut[split[[1]],split[[2]]],pbBaikov[split[[1]],split[[2]],conditions]];
  If[rep===None || (split[[3]]=!=None && rep["Variables"]=!={}),Return[None]];
  Switch[Length[rep["Variables"]],
    0,<|"Representation"->rep,"Sphere"->None,"Virtual"->split[[3]],"Data"->data,"Powers"->powers,
      "Functions"->Join[{rep["Total"],rep["Gram"]},rep["Minors"],rep["Thetas"]]|>,
    1|2,sphere=pbSphereData[rep];
      If[sphere===None && !rep["Bounded"],
        rep=pbParabolaRep[rep,conditions];If[rep===None,Return[None]];sphere=pbSphereData[rep]];
      If[sphere===None || (!rep["Bounded"] &&
          (pbSign[sphere[[3,1,1]],conditions]=!=1 || pbSign[Det[sphere[[3]]],conditions]=!=1)),None,
        <|"Representation"->rep,"Sphere"->sphere,"Virtual"->None,"Data"->data,"Powers"->powers,
        "Functions"->Join[{rep["Total"],sphere[[3,1,1]],Det[sphere[[3]]],sphere[[2]]},Lookup[rep,"ChartSupport",{}],
          (#/.sphere[[1]])&/@Join[rep["Minors"],rep["Thetas"]]]|>],
    _,None]];

(* A virtual line s k^2 + 2 k.B + C in the virtual loop momentum k: {s, B, C}
   with B a combination of the other momenta, or None. *)
pbVirtualLine[line_,k_,others_List,product_] := Catch[Module[{s=0,b=0,c=0},
  Do[With[{e=First[r],coefficient=Last[r]},
    Which[
      e[[1]]===2 && Total[e]===2,s+=coefficient,
      e[[1]]===1 && Total[e]===2,b+=coefficient/2 others[[First@FirstPosition[Rest[e],1]]],
      e[[1]]===0 && Total[e]===2,c+=coefficient product@@others[[Flatten[MapIndexed[ConstantArray[First[#2],#1]&,Rest[e]]]]],
      Total[e]===0,c+=coefficient,
      True,Throw[None,pbVirtualLine]]],{r,CoefficientRules[Expand[line],Prepend[others,k]]}];
  {s,b,Together[c]}],pbVirtualLine];

(* A simplicial cone with rays G split by the hyperplane h = 0, the signs of
   h on the rays given: the simplicial cones of its two sides, or None. The
   rays on h = 0 are r_q = q - (h(q)/h(p)) p for the ray p alone on its
   side and the rays q on the other; the side of p is the cone over p and
   the r_q, the other a prism with bottom q_1..q_m and top r_1..r_m, cut
   into the cones over q_1..q_i, r_i..r_m. Rays with h = 0 join every
   piece. *)
pbConeSplit[generators_List,signs_List,form_,alpha_List] := Module[{plus,minus,zero,one,many,value,rays},
  plus=Pick[generators,signs,1];minus=Pick[generators,signs,-1];zero=Pick[generators,signs,0];
  If[plus==={} || minus==={},Return[{generators}]];
  If[Length[plus]>1 && Length[minus]>1,Return[None]];
  {one,many}=If[Length[plus]===1,{First[plus],minus},{First[minus],plus}];
  value[g_] := Together[form/.Thread[alpha->g]];
  rays=Map[Together[#-(value[#]/value[one]) one]&,many];
  Prepend[Table[Join[zero,many[[;;i]],rays[[i;;]]],{i,Length[many]}],Join[{one},zero,rays]]];

(* One-loop virtual integral. With every line L + i tau 0, tau common to the
   quadratic lines (k^2 coefficient 1) and the linear ones oriented to it,
     Integral[d^D k, prod (L_l + i tau 0)^-nu_l]
       = i tau (-1)^N Pi^(D/2) Gamma[N-D/2]/prod Gamma[nu_l]
         Integral[delta(1-sum alpha) prod alpha^(nu-1) prod z^(nu-1) U^(N-D) (F - i tau 0)^(D/2-N)],
   U = sum alpha, F = B^2 - U C for B = sum x_l b_l, C = sum x_l c_l. Linear
   lines along mutually orthogonal null vectors make F = F0 + sum z_j H_j,
   and their parameters integrate exactly (Euler):
     Integral[prod z^(nu_j-1) (F0 + sum z_j H_j - i tau 0)^-lambda]
       = Gamma[lambda-N_z] prod Gamma[nu_j]/Gamma[lambda] (F0 - i tau 0)^(N_z-lambda) prod (H_j - i tau 0)^-nu_j,
   all bases in one half plane. When the linear vectors couple, retain
   their Schwinger parameters in F. A parameter z with F = A + z B and
   A, B of fixed sign integrates by the same Euler formula, leaving a
   positive chart in the other parameters. A base X < 0 gives (X - i tau 0)^p =
   |X|^p E^(-I tau Pi p). Linear forms H_j of both signs on the simplex
   split it into cones on which they keep one sign; the coefficients of a
   form on a cone are cancelled exactly before their signs are read. *)
pbVirtualCharts[support_Association,invariants_List,conditions_] := Catch[Module[
  {rep=support["Representation"],data=support["Data"],powers=support["Powers"],virtual=support["Virtual"],
   dimension,k,others,product,gram,dot,lines,decompositions,prescriptions,nu,quadratic,linear,tau,phase=1,scale=1,
   b,c,bz,cz,linearGram,orthogonal,n,alpha,bsum,u,f0,h,split,auxiliary,big,nz,lambda,coefficientSigns,cones,charts},
  dimension=data["Dimension"];k=First[virtual["Loops"]];
  others=DeleteCases[Join[data["LoopMomenta"],data["ExternalMomenta"]],k];
  product=rep["Product"];
  (* the Gram matrix of the other momenta is built once, before the first
     product *)
  dot[x_,y_] := With[{cx=Coefficient[Expand[x],others],cy=Coefficient[Expand[y],others]},
    Together[cx.gram.cy]];
  lines=Select[virtual["Lines"],powers[[#]]=!=0&];
  decompositions=pbVirtualLine[data["Propagators"][[#]],k,others,product]&/@lines;
  prescriptions=data["Prescription"][[lines]];nu=powers[[lines]];
  If[MemberQ[decompositions,None] || MemberQ[prescriptions,0] || AnyTrue[nu,IntegerQ[#] && #<=0&],
    Throw[None,pbVirtualCharts]];
  quadratic=Select[Range[Length[lines]],decompositions[[#,1]]=!=0&];
  linear=Complement[Range[Length[lines]],quadratic];
  If[quadratic==={} || !AllTrue[decompositions[[quadratic,1]],NumericQ],Throw[None,pbVirtualCharts]];
  tau=DeleteDuplicates[prescriptions[[quadratic]] Sign[decompositions[[quadratic,1]]]];
  If[Length[tau]=!=1,Throw[None,pbVirtualCharts]];tau=First[tau];
  (* (s Y)^-nu = |s|^-nu Y^-nu, times E^(I tau Pi nu) for s < 0 *)
  Do[With[{sq=decompositions[[q,1]]},scale*=Abs[sq]^-nu[[q]];If[sq<0,phase*=Exp[I tau Pi nu[[q]]]]],{q,quadratic}];
  b=decompositions[[quadratic,2]]/decompositions[[quadratic,1]];c=decompositions[[quadratic,3]]/decompositions[[quadratic,1]];
  bz=(tau prescriptions[[#]] decompositions[[#,2]])&/@linear;cz=(tau prescriptions[[#]] decompositions[[#,3]])&/@linear;
  gram=Outer[product,others,others];
  linearGram=Outer[dot,bz,bz];
  orthogonal=AllTrue[Flatten[linearGram],#===0&];
  n=Length[quadratic];alpha=Table[executionSymbol["schwinger"],{n}];
  bsum=alpha.b;u=Total[alpha];
  f0=Expand[Together[dot[bsum,bsum]-u alpha.c]];
  h=Expand[Together[2 dot[bsum,#1]-u #2]]&@@@Transpose[{bz,cz}];
  (* coefficients cancelled exactly: a rational chart leaves zero
     coefficients that are not literally zero *)
  coefficientSigns[form_,variables_] := DeleteDuplicates[pbSign[#,conditions]&/@
    DeleteCases[Together/@(Last/@CoefficientRules[form,variables]),0]];
  If[orthogonal && (f0===0 || AnyTrue[h,#===0&]),Throw[None,pbVirtualCharts]];
  (* The simplex is split along every linear form of both signs. Each cone
     alone may diverge on the face H = 0 where the sum of the cones does
     not; the lines of these forms take the auxiliary power nu + delta on
     the whole simplex, and the corner coefficient is the delta -> 0 limit
     of the sum. *)
  split=Select[Range[Length[h]],Length[DeleteCases[coefficientSigns[h[[#]],alpha],0]]>1&];
  auxiliary=If[split==={},{},{executionSymbol["auxiliary"]}];
  Do[nu[[linear[[j]]]]+=First[auxiliary],{j,split}];
  Do[If[tau prescriptions[[j]]===-1,phase*=Exp[I tau Pi nu[[j]]]],{j,linear}];
  big=Total[nu];nz=Total[nu[[linear]]];lambda=big-dimension/2;
  cones={IdentityMatrix[n]};
  Do[With[{form=h[[j]]},
      cones=Flatten[Map[Function[cone,With[{values=Map[With[{v=Together[form/.Thread[alpha->#]]},
            If[v===0,0,With[{sign=pbSign[v,conditions]},If[sign===0,Throw[None,pbVirtualCharts],sign]]]]&,cone]},
        With[{pieces=pbConeSplit[cone,values,form,alpha]},If[pieces===None,Throw[None,pbVirtualCharts],pieces]]]],cones],1]],
    {j,split}];
  charts=Map[Function[cone,Module[{t=Append[Table[executionSymbol["cone"],{n-1}],1],a,signF,signsH,bases,f,jacobian,
      z,full,variables,rest,constantPart,slope,signA,signB,chosen=None},
    a=Expand[t.cone];
    jacobian=Together[Det[cone]];
    If[!orthogonal,
      z=Table[executionSymbol["schwingerLinear"],Length[linear]];
      full=Expand[(f0+z.h+z.linearGram.z)/.Thread[alpha->a]];
      variables=Join[Most[t],z];
      Do[If[Exponent[full,z[[q]]]=!=1,Continue[]];
        rest=DeleteCases[variables,z[[q]]];
        constantPart=full/.z[[q]]->0;slope=Coefficient[full,z[[q]]];
        signA=coefficientSigns[constantPart,rest];signB=coefficientSigns[slope,rest];
        If[Length[signA]=!=1 || First[signA]===0 || Length[signB]=!=1 || First[signB]===0,Continue[]];
        chosen=q;Break[],{q,Length[z]}];
      If[chosen===None,Throw[None,pbVirtualCharts]];
      With[{power=nu[[linear[[chosen]]]]},
        bases=Join[rep["Prefactor"],{{rep["Gram"],rep["GramExponent"]}},rep["Lines"],
          {{I tau (-1)^big Pi^(dimension/2) Gamma[lambda-power]/
              Times@@(Gamma/@Delete[nu,linear[[chosen]]]) phase scale,1},
           {pbSign[jacobian,conditions] jacobian,1},{Expand[u/.Thread[alpha->a]],big-dimension},
           {First[signA] constantPart,power-lambda},{First[signB] slope,-power}},
          If[First[signA]===-1,{{Exp[-I tau Pi (power-lambda)],1}},{}],
          If[First[signB]===-1,{{Exp[I tau Pi power],1}},{}],
          Table[{a[[q]],nu[[quadratic[[q]]]]-1},{q,n}],
          Table[If[q===chosen,Nothing,{z[[q]],nu[[linear[[q]]]]-1}],{q,Length[z]}]]];
      f=pbFactors[bases,rest,invariants,conditions];
      If[f===None,Throw[None,pbVirtualCharts]];
      Return[<|"Variables"->rest,"Constant"->f[[1]],"Factors"->f[[2]],"Auxiliary"->auxiliary|>,Module]];
    signF=coefficientSigns[Expand[f0/.Thread[alpha->a]],Most[t]];signsH=coefficientSigns[Expand[#/.Thread[alpha->a]],Most[t]]&/@h;
    If[Length[signF]=!=1 || First[signF]===0 || AnyTrue[signsH,Length[#]=!=1 || First[#]===0&],Throw[None,pbVirtualCharts]];
    bases=Join[rep["Prefactor"],{{rep["Gram"],rep["GramExponent"]}},rep["Lines"],
      {{I tau (-1)^big Pi^(dimension/2) Gamma[lambda-nz]/Times@@(Gamma/@nu[[quadratic]]) phase scale,1},
       {pbSign[jacobian,conditions] jacobian,1},{Expand[u/.Thread[alpha->a]],big-dimension},
       {First[signF] Expand[f0/.Thread[alpha->a]],nz-lambda}},
      If[First[signF]===-1,{{Exp[-I tau Pi (nz-lambda)],1}},{}],
      MapThread[{First[#2] Expand[#1/.Thread[alpha->a]],-#3}&,{h,signsH,nu[[linear]]}],
      MapThread[If[First[#2]===-1,{Exp[I tau Pi #3],1},Nothing]&,{h,signsH,nu[[linear]]}],
      Table[{a[[q]],nu[[quadratic[[q]]]]-1},{q,n}]];
    f=pbFactors[bases,Most[t],invariants,conditions];
    If[f===None,Throw[None,pbVirtualCharts]];
    <|"Variables"->Most[t],"Constant"->f[[1]],"Factors"->f[[2]],"Auxiliary"->auxiliary|>]],cones];
  charts],pbVirtualCharts];

(* A line s ((v.k + q)^2 + m) in the virtual loop momenta k, s a number, the
   first nonzero component of v 1, q given by its coefficients in the other
   momenta with their Gram matrix: {s, v, q, m}; None for another form. *)
pbLoopLine[line_,loops_List,others_List,gram_] := Catch[Module[
  {n=Length[loops],matrix,linear,constant=0,i,s,v,q},
  matrix=ConstantArray[0,{n,n}];linear=ConstantArray[0,{n,Length[others]}];
  Do[With[{at=Flatten[MapIndexed[ConstantArray[First[#2],#1]&,First[r]]],c=Last[r]},Which[
      at==={},constant+=c,
      Length[at]=!=2,Throw[None,pbLoopLine],
      at[[2]]<=n,matrix[[at[[1]],at[[2]]]]+=c/2;matrix[[at[[2]],at[[1]]]]+=c/2,
      at[[1]]<=n,linear[[at[[1]],at[[2]]-n]]+=c/2,
      True,constant+=c gram[[at[[1]]-n,at[[2]]-n]]]],{r,CoefficientRules[Expand[line],Join[loops,others]]}];
  i=SelectFirst[Range[n],matrix[[#,#]]=!=0&,Throw[None,pbLoopLine]];
  s=matrix[[i,i]];v=matrix[[i]]/s;q=linear[[i]]/s;
  If[!NumericQ[s] || matrix=!=s Outer[Times,v,v] || linear=!=s Outer[Times,v,q],Throw[None,pbLoopLine]];
  {s,v,q,Together[constant/s-q.gram.q]}],pbLoopLine];

(* The integral over the loop momenta k of lines ((v.k + q)^2 + m + i tau 0)^-nu,
   {v, q, m, tau, nu} each. While loop momenta remain:
   (a) a loop momentum on one line alone,
     Integral[d^D k, (k^2 + m + i tau 0)^-nu]
       = i tau E^(-i tau Pi D/2) Pi^(D/2) Gamma[nu-D/2]/Gamma[nu] (m + i tau 0)^(D/2-nu);
   (b) a loop momentum on two massless lines alone, with N = nu1 + nu2,
     Integral[d^D k, (k^2 + i tau 0)^-nu1 ((k+p)^2 + i tau 0)^-nu2]
       = i tau E^(-i tau Pi D/2) Pi^(D/2) Gamma[N-D/2] Gamma[D/2-nu1] Gamma[D/2-nu2]
         /(Gamma[nu1] Gamma[nu2] Gamma[D-N]) (p^2 + i tau 0)^(D/2-N),
     a massless line of the remaining loop momenta, or a number;
   (c) two lines of the same v combine with a Feynman parameter x,
     x A^2 + (1-x) B^2 = (x A + (1-x) B)^2 + x (1-x) (A-B)^2,
     first where the sum is massless, then the simplest mass.
   Only lines of one tau meet in (b) and (c). A loop momentum on a set of
   lines alone is a vector e that only their v do not annihilate; with
   e_i = 1, k -> k + e t replaces k_i by t.
   <|"Variables" -> parameters x in (0, 1), "Bases" -> {{b, e}..},
   "Boundary" -> {{X, p, tau}..}|> with the factors (X + i tau 0)^p, or None
   for a scaleless integral or another configuration. *)
pbLoopChart[lines0_List,gram_,dimension_] := Catch[Module[
  {lines=lines0,half=dimension/2,variables={},bases={},boundary={},square,own,set,e,i,c,rest,v,q,m,tau,nu,big,pairs,x},
  square[p_] := Together[p.gram.p];
  own[s_] := With[{null=NullSpace[Append[Delete[lines[[All,1]],List/@s],0 lines[[1,1]]]]},
    If[Length[null]===1 && AllTrue[s,lines[[#,1]].First[null]=!=0&],First[null],None]];
  While[lines=!={} && lines[[1,1]]=!={},
    lines=Map[({v,q,m,tau,nu}=#;c=SelectFirst[v,#=!=0&];AppendTo[bases,{Abs[c],-2 nu}];{v/c,q/c,m/c^2,tau,nu})&,lines];
    lines=KeyValueMap[Append,GroupBy[lines,Most->Last,Total]];
    pairs=Select[Subsets[Range[Length[lines]],{2}],lines[[#[[1]],4]]===lines[[#[[2]],4]]&];
    set=SelectFirst[Join[List/@Range[Length[lines]],Select[pairs,lines[[#,3]]==={0,0}&]],own[#]=!=None&,None];
    If[set=!=None,
      e=own[set];i=SelectFirst[Range[Length[e]],e[[#]]=!=0&];e=e/e[[i]];
      rest=Map[ReplacePart[#,1->Delete[First[#],i]]&,Delete[lines,List/@set]];
      {v,q,m,tau,nu}=Transpose[lines[[set]]];tau=First[tau];c=v.e;big=Total[nu];v=Delete[#,i]&/@v;lines=rest;
      AppendTo[bases,{I tau Exp[-I tau Pi half] Pi^half Gamma[big-half]/Times@@(Gamma/@nu),1}];
      If[Length[set]===1,
        If[First[m]===0,Throw[None,pbLoopChart]];
        AppendTo[bases,{Abs[First[c]],-dimension}];AppendTo[boundary,{First[m],half-big,tau}],
        AppendTo[bases,{Times@@(Gamma[half-#]&/@nu)/Gamma[dimension-big] Times@@(Abs[c]^(-2 nu)),1}];
        v={1,-1}.(v/c);q={1,-1}.(q/c);
        If[AnyTrue[v,#=!=0&],AppendTo[lines,{v,q,0,tau,big-half}],
          If[square[q]===0,Throw[None,pbLoopChart]];AppendTo[boundary,{square[q],half-big,tau}]]],
      x=executionSymbol["feynman"];
      pairs=Map[With[{p=lines[[#]]},{#,Together[{x,1-x}.p[[All,3]]+x (1-x) square[p[[1,2]]-p[[2,2]]]]}]&,
        Select[pairs,lines[[#[[1]],1]]===lines[[#[[2]],1]]&]];
      If[pairs==={},Throw[None,pbLoopChart]];
      {set,m}=First@MinimalBy[pairs,If[Last[#]===0,0,LeafCount[Last[#]]]&];
      {v,q,tau,nu}=Transpose[lines[[set]]][[{1,2,4,5}]];AppendTo[variables,x];
      bases=Join[bases,{{Gamma[Total[nu]]/Times@@(Gamma/@nu),1},{x,nu[[1]]-1},{1-x,nu[[2]]-1}}];
      lines=Append[Delete[lines,List/@set],{First[v],{x,1-x}.q,m,First[tau],Total[nu]}]]];
  If[lines=!={},Throw[None,pbLoopChart]];
  <|"Variables"->variables,"Bases"->bases,"Boundary"->boundary|>],pbLoopChart];

(* The positive chart of several virtual loop momenta on quadratic lines
   (pbLoopChart), each parameter x = t/(1+t) on the half-line. Every
   boundary value keeps one sign on the chart; X < 0 gives
   (X + i tau 0)^p = |X|^p E^(i tau Pi p). *)
pbLoopCharts[support_Association,invariants_List,conditions_] := Catch[Module[
  {rep=support["Representation"],data=support["Data"],powers=support["Powers"],loops=support["Virtual"]["Loops"],
   lines,others,gram,forms,nu,tau,chart,t,map,bases,f},
  lines=Select[support["Virtual"]["Lines"],powers[[#]]=!=0&];nu=powers[[lines]];
  others=Complement[Join[data["LoopMomenta"],data["ExternalMomenta"]],loops];
  gram=Outer[rep["Product"],others,others];
  forms=pbLoopLine[data["Propagators"][[#]],loops,others,gram]&/@lines;
  If[MemberQ[forms,None] || AnyTrue[nu,IntegerQ[#] && #<=0&],Throw[None,pbLoopCharts]];
  tau=data["Prescription"][[lines]] Sign[forms[[All,1]]];
  If[MemberQ[tau,0],Throw[None,pbLoopCharts]];
  chart=pbLoopChart[MapThread[Join[Rest[#1],{#2,#3}]&,{forms,tau,nu}],gram,data["Dimension"]];
  If[chart===None,Throw[None,pbLoopCharts]];
  t=Table[executionSymbol["cone"],Length[chart["Variables"]]];map=Thread[chart["Variables"]->t/(1+t)];
  bases=Join[rep["Prefactor"],{{rep["Gram"],rep["GramExponent"]}},rep["Lines"],
    (* (s Y)^-nu = |s|^-nu Y^-nu, times E^(I tau Pi nu) for s < 0 *)
    MapThread[{Abs[#1]^-#3 If[#1<0,Exp[I #2 Pi #3],1],1}&,{forms[[All,1]],tau,nu}],
    {Together[#[[1]]/.map],#[[2]]}&/@chart["Bases"],{1+#,-2}&/@t,
    Join@@Map[Function[value,Module[{form=Together[value[[1]]/.map],signs},
      signs=DeleteDuplicates[pbSign[#,conditions]&/@(Last/@CoefficientRules[Expand[Numerator[form]],t])];
      If[Length[signs]=!=1 || First[signs]===0,Throw[None,pbLoopCharts]];
      {{First[signs] form,value[[2]]},{If[First[signs]===-1,Exp[I value[[3]] Pi value[[2]]],1],1}}]],chart["Boundary"]]];
  f=pbFactors[bases,t,invariants,conditions];
  If[f===None,Throw[None,pbLoopCharts]];
  {<|"Variables"->t,"Constant"->f[[1]],"Factors"->f[[2]]|>}],pbLoopCharts];

(* Irreducible factors of the support functions whose sign is not fixed on
   the chamber: the chamber is split by their signs so that the support is
   decided on every piece. None when there is no support description. *)
parametricSupportFactors[problem_?(RecordQ["IBPProblem"]),integral:Inactive[Integrate][_?(RecordQ["FamilyIntegral"])],conditions_,invariants_List] := Module[
  {support=pbSupport[problem,integral,conditions]},
  If[support===None,Return[None]];
  Select[DeleteDuplicatesBy[Select[Flatten[(First/@FactorList[#])&/@
      Flatten[{Numerator[#],Denominator[#]}&/@Together/@support["Functions"]]],
    !FreeQ[#,Alternatives@@invariants]&],Abs],pbSign[#,conditions]===0&]];

(* Positive charts of a family integral on a chamber of its invariants: a
   list of charts, "Empty", or None when the support is not decided there. *)
parametricBoundaryCharts[problem_?(RecordQ["IBPProblem"]),integral:Inactive[Integrate][_?(RecordQ["FamilyIntegral"])],conditions_,invariants_List] := Module[
  {support=pbSupport[problem,integral,conditions]},
  If[support===None,Return[None]];
  Switch[pbSupportSign[support["Functions"],invariants,conditions],
    -1,"Empty",
    0,None,
    1,Which[
      support["Virtual"]=!=None,If[Length[support["Virtual"]["Loops"]]===1,pbVirtualCharts,pbLoopCharts][support,invariants,conditions],
      support["Sphere"]===None,pbPointChart[support["Representation"],invariants,conditions],
      True,pbSphereCharts[support["Representation"],support["Sphere"],invariants,conditions]]]];

(* Point charts and the shared exact positive half-line Euler integral.
   Boundary values use its meromorphic continuation. A chart in more
   variables has its Gamma value, or, when its integral is a number at every
   dimension, that integral. *)
pbChartValue[chart_Association,conditions_] := Module[{variables=chart["Variables"],value},
  If[variables==={},Return[chart["Constant"] Times@@(Power@@#&/@chart["Factors"])]];
  If[Length[variables]=!=1,
    value=pbFacetValue[chart["Factors"],variables];
    Return[If[value===None,pbConstantIntegral[chart],chart["Constant"] value]]];
  value=affineEulerIntegral[chart["Constant"],chart["Factors"],First[variables],pbSign[#,conditions]&];
  If[value===None,None,value["Value"]]
];

(* A positive chart as an integral over the unit cube, each half-line
   variable t = x/(1-x); pbConstantIntegral only for a chart whose factors
   have no parameters, else None. *)
pbConstantIntegral[chart_Association] := If[Complement[analyticExpressionScalarSymbols[chart["Factors"][[All,1]]],chart["Variables"]]=!={},
  None,pbCubeIntegral[chart]];
pbCubeIntegral[chart_Association] := Module[{t=chart["Variables"],x,factors},
  x=Table[executionSymbol["cube"],Length[t]];
  (* a polynomial positive in t, times the denominator of its degrees, is
     positive in x *)
  factors=Join@@Map[Function[f,With[{degrees=Exponent[f[[1]],t],rules=CoefficientRules[f[[1]],t]},
    Prepend[Thread[{1-x,-degrees f[[2]]}],
      {Expand[Total[(#[[2]] Times@@(x^#[[1]] (1-x)^(degrees-#[[1]])))&/@rules]],f[[2]]}]]],chart["Factors"]];
  factors=Join[factors,{1-#,-2}&/@x];
  chart["Constant"] ScalarIntegral[x,ConstantArray[{0,1},Length[x]],
    Times@@KeyValueMap[Power,GroupBy[factors,First->Last,Simplify[Total[#]]&]],<||>]];

pbExponents[f_,vars_List] := First/@CoefficientRules[f,vars];

(* Vertices of the convex hull: points that are not convex combinations of
   the others (exact linear programming). *)
pbVertices[points_List] := Module[{all=DeleteDuplicates[points]},
  If[Length[all]<=2,Return[all]];
  Select[all,Function[p,With[{others=DeleteCases[all,p]},
    !VectorQ[Quiet@LinearProgramming[ConstantArray[0,Length[others]],
      Append[Transpose[others],ConstantArray[1,Length[others]]],Thread[{Append[p,1],0}]],NumericQ]]]]];
pbMinkowski[sets_List] := Fold[pbVertices[DeleteDuplicates@Flatten[Outer[Plus,#1,pbVertices[#2],1],1]]&,
  {ConstantArray[0,Length[First[First[sets]]]]},sets];

(* Inward primitive normals of the facets of a full-dimensional polytope,
   built incrementally from a simplex of its vertices (beneath-beyond): a
   new vertex replaces the facets it sees by the hyperplanes through it and
   the ridges between a seen and an unseen facet (two facets whose common
   vertices span dimension d - 2); every facet lists the vertices added so
   far on its hyperplane. The facets are listed in the order of the
   lexicographically first d vertices spanning them. *)
pbFacetNormals[points_List] := Module[{vertices=pbVertices[points],d=Length[First[points]],rank,simplex,rest,centre,
   facet,facets,added,seen,unseen,ridges,basis},
  If[d===1,Return[{{1},{-1}}]];
  rank[s_] := MatrixRank[(#-First[s])&/@s];
  simplex={First[vertices]};
  Do[If[Length[simplex]<=d && rank[Append[simplex,v]]>rank[simplex],AppendTo[simplex,v]],{v,Rest[vertices]}];
  rest=Complement[vertices,simplex];centre=Mean[simplex];added=simplex;
  (* the facet spanned by s, its normal pointing into the polytope *)
  facet[s_] := With[{n=#/(GCD@@#)&[First[NullSpace[(#-First[s])&/@Rest[s]]]]},
    With[{inward=If[n.(centre-First[s])>0,n,-n]},
      <|"Normal"->inward,"Offset"->inward.First[s],"Vertices"->Select[added,inward.#===inward.First[s]&]|>]];
  facets=facet[Delete[simplex,#]]&/@Range[d+1];
  Do[added=Append[added,p];
    seen=Select[facets,#["Normal"].p<#["Offset"]&];
    unseen=Map[If[#["Normal"].p===#["Offset"],Append[#,"Vertices"->Append[#["Vertices"],p]],#]&,
      Select[facets,#["Normal"].p>=#["Offset"]&]];
    ridges=Select[Flatten[Outer[{#1,Intersection[#1["Vertices"],#2["Vertices"]]}&,unseen,seen,1],1],
      Length[#[[2]]]>=d-1 && rank[#[[2]]]===d-2 && #[[1]]["Normal"].p=!=#[[1]]["Offset"]&];
    facets=Join[unseen,DeleteDuplicatesBy[facet[Append[#[[2]],p]]&/@ridges,#["Normal"]&]],
    {p,rest}];
  (* the first spanning vertices of a facet, greedily in vertex order *)
  basis[f_] := Module[{s={}},
    Do[If[s==={} || rank[Append[s,v]]>rank[s],AppendTo[s,v]],{v,Select[vertices,MemberQ[f["Vertices"],#]&]}];
    Flatten[Position[vertices,#,{1},1]&/@s]];
  #["Normal"]&/@SortBy[facets,basis]];

pbInitial[f_,vars_List,r_List] := Module[{rules=CoefficientRules[f,vars],low},
  low=Min[(r.First[#])&/@rules];
  {low,FromCoefficientRules[Select[rules,r.First[#]==low&],vars]}];

(* Facet charts of one limit v -> 0 with degree target, or None. A degree
   is compared at auxiliary exponents zero: terms whose powers of v merge
   there are summed before the limit. *)
pbCornerStep[chart_Association,v_,target_,conditions_] := Catch[Module[
  {vars=Append[chart["Variables"],v],factors,points,dim,orthogonal,regions={},
   equal=Together[(#-target)/.Thread[Lookup[chart,"Auxiliary",{}]->0]]===0&},
  factors=Select[chart["Factors"],!FreeQ[#[[1]],Alternatives@@vars]&];
  If[FreeQ[factors,v],Throw[If[equal[0],{chart},{}],pbCornerStep]];
  points=pbMinkowski[pbExponents[#[[1]],vars]&/@factors];
  dim=MatrixRank[(#-First[points])&/@points];
  If[dim<Length[vars],
    orthogonal=If[Length[points]===1,IdentityMatrix[Length[vars]],NullSpace[(#-First[points])&/@Rest[points]]];
    If[AllTrue[orthogonal,Last[#]===0&],Throw[{},pbCornerStep]];
    With[{o=#/Last[#]&@SelectFirst[orthogonal,Last[#]=!=0&]},
      Throw[If[equal[Sum[f[[2]] (o.First[pbExponents[f[[1]],vars]]),{f,factors}]+Total[Most[o]]],
        {Append[chart,"Factors"->({Expand[#[[1]]/.v->1],#[[2]]}&/@chart["Factors"])]},{}],pbCornerStep]]];
  Do[If[Last[r]>0,With[{n=r/Last[r]},
      If[equal[Sum[f[[2]] pbInitial[f[[1]],vars,n][[1]],{f,factors}]+Total[Most[n]]],
        AppendTo[regions,Append[chart,"Factors"->Map[Function[f,With[{lead=Expand[pbInitial[f[[1]],vars,n][[2]]/.v->1]},
          (* a facet polynomial keeps one sign *)
          With[{signs=DeleteDuplicates[pbSign[#,conditions]&/@If[chart["Variables"]==={},{lead},
              Last/@CoefficientRules[lead,chart["Variables"]]]]},
            If[Length[signs]=!=1 || First[signs]===0,Throw[None,pbCornerStep]]];
          {lead,f[[2]]}]],chart["Factors"]]]]]]],{r,pbFacetNormals[points]}];
  regions],pbCornerStep];

pbMonomialSplit[f_,vars_List] := Module[{rules=CoefficientRules[f,vars],low},
  low=Min/@Transpose[First/@rules];
  {low,FromCoefficientRules[((First[#]-low)->Last[#])&/@rules,vars]}];

(* A facet integral's value, or None; within one evaluation every
   subproblem, None included, is solved once ($pbFacetValues). *)
pbFacetValue[factors_List,vars_List] := If[AssociationQ[$pbFacetValues],
  Lookup[$pbFacetValues,Key[{factors,vars}],$pbFacetValues[{factors,vars}]=pbFacetValueOf[factors,vars]],
  Block[{$pbFacetValues=<||>},pbFacetValue[factors,vars]]];
pbFacetValueOf[factors_List,vars_List] := Module[{constant=1,exponents=ConstantArray[0,Length[vars]],rest={}},
  Do[If[FreeQ[g[[1]],Alternatives@@vars],constant*=g[[1]]^g[[2]],
      With[{split=pbMonomialSplit[g[[1]],vars]},
        exponents+=g[[2]] split[[1]];
        If[FreeQ[split[[2]],Alternatives@@vars],constant*=split[[2]]^g[[2]],AppendTo[rest,{split[[2]],g[[2]]}]]]],
    {g,Flatten[Map[Function[f,{#[[1]],#[[2]] f[[2]]}&/@FactorList[f[[1]]]],factors],1]}];
  pbFacetValueRecursive[constant,exponents,DeleteCases[KeyValueMap[{#1,#2}&,GroupBy[rest,First->Last,Total]],{_,0}],vars]];
pbFacetValueRecursive[constant_,exponents_List,rest_List,vars_List] := Catch[
  If[vars==={},Throw[If[rest==={},constant,None],pbFacetValueRecursive]];
  Do[Module[{v=vars[[i]],depending,others,f,c,rules,k,a,b,alpha,inner},
    depending=Select[rest,!FreeQ[#[[1]],v]&];others=Complement[rest,depending];
    If[depending==={},Throw[0,pbFacetValueRecursive]];
    If[Length[depending]=!=1,Continue[]];
    {f,c}=First[depending];rules=CoefficientRules[f,{v}];
    If[Length[rules]=!=2,Continue[]];
    k=Max[First/@First/@rules];a=f/.v->0;b=Coefficient[f,v,k];alpha=exponents[[i]]+1;
    (* A Gamma pole at an exact point is an unregulated facet integral; it
       has no value of this form. *)
    With[{gamma=Gamma[alpha/k] Gamma[-c-alpha/k]/(k Gamma[-c])},
      If[!FreeQ[gamma,ComplexInfinity|Indeterminate|DirectedInfinity],Continue[]];
      inner=pbFacetValue[Join[others,{{a,c+alpha/k},{b,-alpha/k}},
        Transpose[{Delete[vars,i],Delete[exponents,i]}]],Delete[vars,i]];
      If[inner=!=None,Throw[constant gamma inner,pbFacetValueRecursive]]]],
    {i,Length[vars]}];
  None,pbFacetValueRecursive];

(* C with M = C exp(phi) + (terms of other exponents) at the corner, from the
   charts of M: corner as in ibpCorner, potential {exponents, leading
   coefficient} of exp(phi) there, invariants of the chamber. None when a
   facet is not of this form. *)
parametricCornerConstant[charts_List,corner_Association,potential_List,invariants_List] := Catch[Module[
  {symbols=Union[invariants,corner["Variables"]],terms,values},
  terms=Map[Function[chart,With[{f=pbFactors[{#[[1]]/.corner["Rules"],#[[2]]}&/@chart["Factors"],
      chart["Variables"],symbols,corner["Conditions"][[1]]]},
    If[f===None,Throw[None,parametricCornerConstant]];
    Join[chart,<|"Constant"->chart["Constant"] f[[1]],"Factors"->f[[2]]|>]]],charts];
  Do[terms=Flatten[Map[With[{step=pbCornerStep[#,corner["Variables"][[i]],potential[[1,i]],corner["Conditions"][[i+1]]]},
      If[step===None,Throw[None,parametricCornerConstant],step]]&,terms],1],{i,Length[corner["Variables"]]}];
  values=Map[#["Constant"] pbFacetValue[#["Factors"],#["Variables"]]&,terms];
  If[!FreeQ[values,None],Throw[None,parametricCornerConstant]];
  values=pbAuxiliaryLimit[Total[values],Union@@(Lookup[#,"Auxiliary",{}]&/@charts)];
  If[values===None,Throw[None,parametricCornerConstant]];
  Together[values/(potential[[2]]/.Thread[corner["Variables"]->1])]],parametricCornerConstant];

(* The value at auxiliary exponents zero: the Laurent coefficients of
   negative order must vanish identically, else None. *)
pbAuxiliaryLimit[value_,{}] := value;
pbAuxiliaryLimit[value_,{delta_}] := Module[{series=Series[value,{delta,0,0}]},
  Which[FreeQ[series,delta],series,
    Head[series]=!=SeriesData,None,
    AllTrue[Range[series[[4]],-1],TrueQ[Simplify[FunctionExpand[SeriesCoefficient[series,#]]]===0]&],
      Simplify[FunctionExpand[SeriesCoefficient[series,0]]],
    True,None]];
