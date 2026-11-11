(* Integrals of a pair kernel minus its local limits over three cut particles,
     Integrate[F(x, Y) Delta(y_r, y_s), x_1 + x_2 + x_3 = 1, y_1, y_2, y_3],
   F rational in x_i and Y_ij = (y_i - y_j)^2 with the only polynomial
   denominator S = Sum[x_i x_j Y_ij, i < j], and Delta = Omega - K (w_r + w_s),
   Omega the graph with edges (z, r), (z, s) of exponent e and (r, s) of
   exponent -e (CelestialKernels.wl), h = c - e, c = dT/2.

   Delta vanishes identically at h = 0, where Omega localizes on its two
   points.

   The value integrates the three particles and the internal point z of
   the kernel as one Gaussian, the x-centre at the origin. Schwinger
   parameters go on the kernel edges (z, r), (z, s) (exponent e), on Y_rs
   (with the kernel's -e), on each propagator Y_rt, Y_st and on S
   (exponent m), which adds sigma x_i x_j to the pair edges. The plane wave
   at z leaves, with L the Laplacian of the n points other than z grounded
   at z, U = det L and Phi = x.adj(L).x (its 2-forests, charges sums of
   x_i):
     J = Pi^(n d/2) Gamma[n d/2 - nu]/Prod Gamma[nu_E] (w/4)^(nu - n d/2)
       Integrate[Prod alpha^(nu_E - 1) U^((n - 1) d/2 - nu) Phi^(nu - n d/2), sigma = 1],
   n = 3, d = dT. A local term K w_r has no kernel edges, Y_rs with its own
   power, and L grounded at r (n = 2); the same at s. A numerator Y_ij^k is
   (-d/d beta)^k at beta = 0 of U^(-d/2) Exp[-t Phi/U], t = w/4, before the
   scale integral; each power t^j of the result, homogeneous of degree
   delta in the parameters, gives Gamma[n d/2 - nu - delta] and the powers
   U^(-d/2 - nu - delta + n d/2) Phi^(nu + delta - n d/2). At Y_rs = 1 by
   the radial moment this is Pi^(d/2)/Gamma[d/2] times the integral over
   y_t of the side-length chart. With x = (1, u, v)/(1 + u + v) and the
   propagator parameters scaled by (1 + u + v)^-2, U and Phi are
   polynomials with positive coefficients, and every integral is an Euler
   integral on the half-line (EulerIntegrals.wl), its exact decomposition
   continued from the point of the declared ordered limits. *)
ClearAll[CelestialFourierRemainder,celestialRemainderForm,celestialTriangleTerms,celestialGaussianFactors,celestialGaussianPiece,
  celestialRemainderPieces,celestialGaussianPolynomials];

(* The kernel of the pair: one internal point, the Fourier point, and two
   external points, unchanged when the external points are exchanged (the
   particles of the pair are not told apart); its graph, or None. *)
celestialRemainderForm[k:CelestialFourierRemainder[dT_,w_,{1,1},edges_List,{_,_},{_}]] :=
  With[{kernel=CelestialFourierKernel@@k},If[Sort[celestialRelabeled[kernel,{2,1}][[4]]]===Sort[edges],kernel,None]];
celestialRemainderForm[_] := None;

(* Y_rs of a side-length chart: sides a_i + a_j of the triangle of particles
   i, j, the Heron factor (a_1 a_2 a_3 Sum[a])^((d-3)/2) and the Jacobian of
   the sides are the measure. The terms of F:
     Y^-al -> "Y", S^-m -> "M", the powers of x_i -> "Powers", the rest ->
     "Rational", {r, s, t} -> "Pair". None for another form. *)
celestialTriangleTerms[record_Association] := Module[{xs,ravi,sides=Table[Unique["side"],3],rules,pair,factors,gram,mixed,
    pure,square,m,powers,sidePower,num,integers,order},
  {xs,ravi}=record["Simplices"];
  If[Length[xs]=!=3 || Length[ravi]=!=3,Return[None]];
  rules=Thread[ravi->{sides[[1]]+sides[[2]]-sides[[3]],sides[[1]]+sides[[3]]-sides[[2]],sides[[2]]+sides[[3]]-sides[[1]]}/2];
  square=Total[MapThread[Times,{{xs[[1]] xs[[2]],xs[[1]] xs[[3]],xs[[2]] xs[[3]]},
    {ravi[[1]]+ravi[[2]],ravi[[1]]+ravi[[3]],ravi[[2]]+ravi[[3]]}^2}]];
  pair=Factor[record["Kernel"][[6,1]]/.rules];
  order=Which[pair===sides[[1]]^2,{1,2,3},pair===sides[[2]]^2,{1,3,2},pair===sides[[3]]^2,{2,3,1},True,Return[None,Module]];
  factors=record["Factors"];
  gram=Select[factors,MemberQ[ravi,#[[1]]] || Expand[#[[1]]-Total[ravi]]===0 &];
  factors=Complement[factors,gram];
  mixed=Select[factors,!FreeQ[#[[1]],Alternatives@@ravi] && !FreeQ[#[[1]],Alternatives@@xs]&];
  pure=Select[factors,!FreeQ[#[[1]],Alternatives@@ravi] && FreeQ[#[[1]],Alternatives@@xs]&];
  powers=DeleteCases[Complement[factors,mixed,pure]/.{Total[xs]->1},{1,_}];
  If[AnyTrue[mixed,Expand[#[[1]]-square]=!=0 || !IntegerQ[#[[2]]]&] || !AllTrue[pure,IntegerQ[#[[2]]]&],Return[None]];
  m=-Total[mixed[[All,2]]];
  sidePower=Times@@(Power[Factor[#[[1]]/.rules],#[[2]]]&/@pure);
  sidePower=Exponent[sidePower,#]&/@sides;
  num=CoefficientRules[Expand[record["Numerator"]/.rules],sides];
  integers=Select[powers,IntegerQ[#[[2]]]&];
  powers=Select[powers,!IntegerQ[#[[2]]]&];
  Map[Function[rule,With[{y=(First[rule]+sidePower-{1,1,1})/2},
    If[!VectorQ[y,IntegerQ] || Total[y]-m=!=-2,Return[None,Module]];
    <|"Pair"->order,"M"->m,"Y"->y,"Powers"->powers,"Rational"->Last[rule] Times@@(Power@@@integers),"Variables"->xs|>]],num]
];

(* {coefficient, numerator, factors} of a product of powers in half-line
   variables: constants to the coefficient, a factor with coefficients of
   one sign stays a factor whatever its exponent, one of mixed sign must
   have a positive integer power and goes to the numerator. The constant
   and the signs of one base are combined before its power. *)
celestialGaussianFactors[pairs_List,vars_List] := Module[{coef=1,num=1,out={}},
  Do[Module[{list=FactorList[Together[pair[[1]]]],p=pair[[2]],constant=1},
      Do[With[{b=item[[1]],k=item[[2]]},
          If[FreeQ[b,Alternatives@@vars],constant*=b^k,
            Switch[eulerBernsteinSign[b,vars,vars],
              1,AppendTo[out,{Expand[b],k p}],
              -1,AppendTo[out,{Expand[-b],k p}];constant*=(-1)^k,
              _,If[IntegerQ[k p] && k p>0,num*=b^(k p),Throw[None,celestialGaussianPiece]]]]],{item,list}];
      If[!TrueQ[Positive[constant]] && !IntegerQ[p],Throw[None,celestialGaussianPiece]];
      coef*=constant^p],{pair,pairs}];
  {coef,Expand[num],DeleteCases[KeyValueMap[{#1,#2}&,GroupBy[out,First->Last,Total]],{_,0}]}];

(* The grounded Laplacian of the points of a graph other than its Fourier
   point f: an edge {A, B, w} adds w between A and B, an edge at f only on
   the diagonal of the other point. With the charges of the points (0 for
   one not given), {U, Phi} = {det L, c.adj(L).c}. *)
celestialGaussianPolynomials[points_List,fourier_,edges_List,charges_Association] := Module[
  {free=DeleteCases[points,fourier],index,n,laplacian,c},
  n=Length[free];index=AssociationThread[free,Range[n]];laplacian=ConstantArray[0,{n,n}];
  Do[With[{a=Lookup[index,edge[[1]],0],b=Lookup[index,edge[[2]],0],x=edge[[3]]},
    If[a>0,laplacian[[a,a]]+=x];If[b>0,laplacian[[b,b]]+=x];
    If[a>0 && b>0,laplacian[[a,b]]-=x;laplacian[[b,a]]-=x]],{edge,edges}];
  c=Lookup[charges,free,0];
  {Det[laplacian],Together[c.(Det[laplacian] Inverse[laplacian]).c]}];

(* The Euler piece on the half-line of one term of F for a graph on the
   particles r, s, t (term["Pair"]) and internal points: its points, its
   Fourier point and its edges {A, B, e}, factors ((y_A - y_B)^2)^(-e), with
   the given coefficient. An edge between particles joins the power of its
   pair in F; an edge at an internal point is a propagator. *)
celestialGaussianPiece[term_Association,graph_Association,d_,w_,coefficient_] := Catch[Module[
  {order=term["Pair"],xs0=term["Variables"],particles={"r","s","t"},pairs={"rs","rt","st"},
   slot,p,inner,brs,brt,bst,sigma,u,v,t,lambda,xr,xs,xt,rl,b,exponent,props,numerators,ws,n,withS,fixed,
   absent,U,P,U0,P0,nus,nu,ratio,parts,vars,hat,scale,sub,base,units,pairOf},
  {brs,brt,bst,sigma,u,v,t,lambda,xr,xs,xt}=Table[executionSymbol["y"],11];
  slot[i_,j_] := Sort[{order[[i]],order[[j]]}]/.{{1,2}->1,{1,3}->2,{2,3}->3};
  p=<|"rs"->term["Y"][[slot[1,2]]],"rt"->term["Y"][[slot[1,3]]],"st"->term["Y"][[slot[2,3]]]|>;
  rl=Thread[xs0[[order]]->{xr,xs,xt}];
  b=<|"rs"->brs,"rt"->brt,"st"->bst|>;
  pairOf[edge_] := StringJoin@@Sort[Most[edge]];
  inner=Select[graph["Edges"],!SubsetQ[particles,Most[#]]&];
  exponent=AssociationMap[Function[k,-p[k]+Total[Select[graph["Edges"],
    Function[edge,SubsetQ[particles,Most[edge]] && pairOf[edge]===k]][[All,3]]]],pairs];
  (* a propagator unless a nonpositive integer: 0 is absent, below a numerator *)
  props=Join[{executionSymbol["y"],#[[3]]}&/@inner,
    Select[{b[#],exponent[#]}&/@pairs,!(IntegerQ[#[[2]]] && #[[2]]<=0)&]];
  numerators=Select[{b[#],-exponent[#]}&/@pairs,IntegerQ[#[[2]]] && #[[2]]>0&];
  (* S^-M with its parameter sigma; without S (M = 0) no sigma *)
  withS=term["M"]=!=0;
  ws=<|"rs"->brs+If[withS,sigma xr xs,0],"rt"->brt+If[withS,sigma xr xt,0],"st"->bst+If[withS,sigma xs xt,0]|>;
  absent=Thread[Complement[{brs,brt,bst},props[[All,1]],numerators[[All,1]]]->0];
  {U,P}=celestialGaussianPolynomials[graph["Points"],graph["Fourier"],
    Join[MapThread[{#1[[1]],#1[[2]],#2[[1]]}&,{inner,Take[props,Length[inner]]}],
      {{"r","s",ws["rs"]},{"r","t",ws["rt"]},{"s","t",ws["st"]}}],
    <|"r"->xr,"s"->xs,"t"->xt|>];
  n=Length[graph["Points"]]-1;
  U=Expand[U/.absent];P=Expand[P/.absent];
  nus=If[withS,Append[props[[All,2]],term["M"]],props[[All,2]]];nu=Total[nus];
  U0=U/.Thread[numerators[[All,1]]->0];P0=P/.Thread[numerators[[All,1]]->0];
  (* the numerators by powers t^j, each with its degree in the parameters *)
  ratio=If[numerators==={},1,Together[(-1)^Total[numerators[[All,2]]]*
    (D[U^(-d/2) Exp[-t P/U],Sequence@@numerators]/.Thread[numerators[[All,1]]->0])/(U0^(-d/2) Exp[-t P0/U0])]];
  parts=DeleteCases[MapIndexed[Function[{c,j},With[{r=Together[c/Denominator[ratio]]},
    {r,Exponent[Together[(r/.Thread[Append[props[[All,1]],sigma]->lambda Append[props[[All,1]],sigma]])/r],lambda],First[j]-1}]],
    CoefficientList[Numerator[ratio],t]],{0,_,_}];
  (* x = (1, u, v)/N, the propagator parameters scaled by N^-2, then the
     projective chart: sigma = 1, or without S the last parameter = 1 *)
  fixed=If[withS,sigma,Last[props[[All,1]]]];
  vars=Join[DeleteCases[props[[All,1]],fixed],{u,v}];
  hat={xr->1/(1+u+v),xs->u/(1+u+v),xt->v/(1+u+v),fixed->1};
  scale=Thread[props[[All,1]]->props[[All,1]]/(1+u+v)^2];
  sub[q_] := Together[q/.scale/.hat];
  base=Join[{{term["Rational"]/.rl,1}},{#[[1]]/.rl,#[[2]]}&/@term["Powers"],
    {{1+u+v,-3-2 Length[props]}},{#[[1]],#[[2]]-1}&/@props];
  <|"Variables"->vars,"Domains"->AssociationThread[vars,"HalfLine"],"Terms"->Map[Function[part,
    Module[{r=part[[1]],delta=part[[2]],j=part[[3]],power,numerator,f,moved},
      power=nu+delta-n d/2;
      numerator=sub[Numerator[r]];
      f=celestialGaussianFactors[Join[{sub[#[[1]]],#[[2]]}&/@Join[base,{{U0,-d/2-power},{P0,power},{Denominator[r],-1}}],
        {{Denominator[numerator],-1}}],vars];
      units=f[[3]][[All,1]];
      (* factors of the numerator that are units stay factors *)
      moved=Select[FactorList[Numerator[numerator]],!FreeQ[#[[1]],Alternatives@@vars] && MemberQ[units,Expand[#[[1]]]]&];
      <|"Coefficient"->coefficient Pi^(n d/2)/Times@@(Gamma/@nus) (w/4)^(j+power) Gamma[n d/2-nu-delta] f[[1]],
        "Numerator"->Expand[f[[2]] Numerator[numerator]/Times@@(Power@@@moved)],
        "Factors"->DeleteCases[KeyValueMap[{#1,#2}&,GroupBy[Join[f[[3]],{Expand[#[[1]]],#[[2]]}&/@moved],First->Last,Total]],{_,0}]|>]],
    parts]|>
],celestialGaussianPiece];

(* The pieces of one record: for each term of F the graph of its kernel and
   each local limit, the plane wave at one particle of the pair
   (celestialLocalLimits), over the chart of the side lengths at Y_rs = 1
   (1/2 the pair average); None for another form. *)
celestialRemainderPieces[record_Association] := Module[{kernel=celestialRemainderForm[record["Kernel"]],
    terms=celestialTriangleTerms[record],d,w,base,label,graph,locals},
  If[terms===None || kernel===None,Return[None]];
  {d,w}={kernel[[1]],kernel[[2]]};
  base=1/2 Gamma[d/2]/Pi^(d/2) 2 Pi^(1/2-d/2) Gamma[(d-1)/2]/(8 4^((d-3)/2)) record["Prefactor"];
  label=<|1->"z",2->"r",3->"s"|>;
  graph=<|"Points"->{"z","r","s","t"},"Fourier"->"z","Edges"->({label[#[[1]]],label[#[[2]]],#[[3]]}&/@kernel[[4]])|>;
  locals=MapThread[{<|"Points"->{"r","s","t"},"Fourier"->#2,"Edges"->{}|>,-#1[[1]] base}&,
    {celestialLocalLimits[kernel],{"r","s"}}];
  Join@@Map[Function[term,Prepend[celestialGaussianPiece[term,#[[1]],d,w,#[[2]]]&/@locals,
    celestialGaussianPiece[term,graph,d,w,base]]],terms]];
