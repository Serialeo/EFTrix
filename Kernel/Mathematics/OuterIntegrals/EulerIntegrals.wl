(* Euler-type integrals over the unit cube (stage 06),
     Integrate[c N(x) Prod_j P_j(x)^e_j, x in [0, 1]^n],
   N and P_j polynomials, the exponents e_j linear in the regulators. A
   term is <|"Variables", "Coefficient", "Numerator", "Factors" -> {{P, e}..}|>.

   Factorization: x_i and 1 - x_i factors are the monomials at the two ends
   of x_i; every other factor (a unit) has no zero inside the cube and
   vanishes on its boundary only on faces x_S = v_S on which it vanishes
   identically, decided exactly.

   Resolution in the original variables: at a face where units vanish,
   coupled directions w carry the scaling exponents |w| + d_w. A complete
   integration-by-parts operator tangent to every cube boundary improves
   each regulated nonpositive exponent, retaining its exact pole. Units
   with a nonnegative Bernstein representation ensure that no other
   boundary approach worsens. The operators are composed before acting on
   the original numerator, so a common-power family stays one integral.
   Only existing unit exponents change; its letters and domain stay fixed.

   Expansion: ordinary coordinate endpoints, including those meeting a
   singular face, are treated here. The terms whose exponent is at most -1
   at the point are subtracted and
   integrated exactly, 1/(a + k + 1) times their coefficient, a term in the
   remaining variables; what is left converges at the point up to
   exponents free of the regulators, which come from the rational parts
   of the terms of a cell and cancel in their sum: those are left to the
   finite parts at the ends, the same for every term. There the leaf
   integrand with its exact prefactors is expanded in the regulators jointly
   through the declared order, and every piece is integrated by multiple
   polylogarithms in a linearly reducible variable order
   (Polylogarithms.wl), each piece with finite parts at the ends: the finite
   parts of the pieces add up to the convergent integral of their sum. *)
ClearAll[eulerSign,eulerFactorize,eulerStrata,eulerFaceZerosQ,eulerLocal,eulerStrip,eulerMonomialUnitQ,
  eulerResolutionRays,eulerChecks,eulerDivergence,eulerNumeratorFactors,eulerMergeFactors,
  eulerResolve,eulerCubePositiveQ,eulerFoldKernel,eulerExponentInteger,eulerPolynomialSum,eulerFamilies,eulerCommonOrder];

(* The sign of a polynomial without zero in the open cube, read at its
   centre; 0 when it vanishes inside. *)
eulerSign[p_,x_List] := Which[
  FreeQ[p,Alternatives@@x],Sign[p],
  TimeConstrained[Quiet@FindInstance[p==0 && And@@(0<#<1&/@x),x,Reals],$outerSupportLimits["Seconds"],$Aborted]=!={},0,
  True,Sign[p/.Thread[x->1/2]]];

(* Factors merged by irreducible polynomial, each factor in the variables
   oriented positive inside the cube (a factor without zero in the open cube
   has one sign there), so that a power with a symbolic exponent splits into
   a constant power and powers of positive bases; monomial exponents at the
   ends:
   <|"Variables","Coefficient","Numerator","Low"->a,"High"->b,"Units"->{{U,e}..}|>. *)
eulerFactorize[term_Association] := Module[{x=term["Variables"],c=term["Coefficient"],numerator=term["Numerator"],
   low,high,units={},list},
  low=AssociationThread[x,0];high=AssociationThread[x,0];
  list=Flatten[Map[Function[pe,Module[{fl=FactorList[pe[[1]]],own,signs},
    own=Select[Rest[fl],!FreeQ[#[[1]],Alternatives@@x]&];
    signs=eulerSign[#[[1]],x]&/@own;
    If[MemberQ[signs,0],Throw[None,eulerIntegrate]];
    Prepend[MapThread[{#2 #1[[1]],#1[[2]] pe[[2]]}&,{own,signs}],
      {Times@@Power@@@Complement[fl,own] Times@@MapThread[#2^#1[[2]]&,{own,signs}],pe[[2]]}]]],term["Factors"]],1];
  Do[With[{p=f[[1]],e=f[[2]]},Which[
      FreeQ[p,Alternatives@@x],c=c p^e,
      MemberQ[x,p],low[p]+=e,
      MemberQ[x,-p],low[-p]+=e;c=c (-1)^e,
      MatchQ[Expand[1-p],Alternatives@@x],high[Expand[1-p]]+=e,
      MatchQ[Expand[p+1],Alternatives@@x],high[Expand[p+1]]+=e;c=c (-1)^e,
      IntegerQ[e] && e>0,numerator=numerator p^e,
      True,AppendTo[units,{p,e}]]],{f,list}];
  (* the numerator's own monomial factors join the ends *)
  list=FactorList[numerator];numerator=1;
  Do[With[{p=f[[1]],e=f[[2]]},Which[
      MemberQ[x,p],low[p]+=e,
      MatchQ[Expand[1-p],Alternatives@@x],high[Expand[1-p]]+=e,
      True,numerator=numerator p^e]],{f,list}];
  units=Select[Normal@GroupBy[units,First->Last,Total[#]&],Expand[Last[#]]=!=0&];
  <|"Variables"->x,"Coefficient"->c,"Numerator"->numerator,"Low"->low,"High"->high,
    "Units"->(List@@@units)|>
];

(* Exact common-power families, with only scalar coefficient denominators.
   Exponents belong to the same class precisely when they differ by an
   explicit integer; no parameter specialization is used in the grouping. *)
eulerExponentInteger[e_] := With[{a=Expand[e]},
  Floor[Total[Cases[If[Head[a]===Plus,List@@a,{a}],_Integer|_Rational]]]];
eulerPolynomialSum[pieces_List,x_List] := Module[
 {polys,ids,fs,coeffs,den,common,pc,multiply,power,rows=<||>,uc,c,row,numerator},
 polys=DeleteDuplicates[Flatten[#[[2,All,1]]&/@pieces]];
 ids=AssociationThread[polys,Range[Length[polys]]];
 fs=Function[piece,Function[factor,{Lookup[ids,Key[First[factor]]],Last[factor]}]/@piece[[2]]]/@pieces;
 coeffs=Together[#/pieces[[1,1]]]&/@pieces[[All,1]];
 den=Times@@DeleteDuplicates[Denominator/@coeffs];
 coeffs=Cancel[den #]&/@coeffs;common=pieces[[1,1]]/den;
 pc=CoefficientList[#,First[x]]&/@polys;
 multiply[u_,v_] := Table[Sum[u[[j+1]] v[[k-j+1]],
   {j,Max[0,k-Length[v]+1],Min[k,Length[u]-1]}],{k,0,Length[u]+Length[v]-2}];
 power[id_,m_] := power[id,m]=Nest[multiply[#,pc[[id]]]&,{1},m];
 Do[
  uc=Fold[multiply,{1},(power@@#&/@SortBy[fs[[i]],LeafCount[polys[[First[#]]]]&])];
  c=coeffs[[i]];
  Do[
   row=If[Length[x]===1,<|{}->uc[[k+1]]|>,Association[CoefficientRules[uc[[k+1]],Rest[x]]]];
   rows[k]=Select[Map[Expand,Merge[{Lookup[rows,k,<||>],Map[c #&,row]},Total]],#=!=0&],
   {k,0,Length[uc]-1}],
 {i,Length[pieces]}];
 numerator=Total@KeyValueMap[Function[{k,r},First[x]^k Total@KeyValueMap[
   Function[{p,a},a Times@@MapThread[Power,{Rest[x],p}]],r]],rows];
 {common,numerator}
];
(* A common integration order for a union of unit polynomials. A union
   need not have one even when its separate summands do; in that case keep
   separate groups with the original unit sets. *)
eulerCommonOrder[units_List,x_List] := Module[{sets=<||>,reduce},
  reduce[prefix_] := Lookup[sets,Key[prefix],sets[prefix]=If[prefix==={},
    eulerIrreducible[Join[units,x,1-x],x],
    With[{set=reduce[Most[prefix]]},If[set===None,None,eulerReduce[set,Last[prefix],x]]]]];
  eulerOrderSearch[x,{},reduce,#&]
];
eulerFamilies[roots_List] := Flatten[Map[Function[ts,Module[
 {x=First[ts]["Variables"],units,bases,exps,integers,twists,groups},
 If[Length[ts]===1 || x==={},ts,
 units=Sort@DeleteDuplicates@Flatten[#["Units"][[All,1]]&/@ts];bases=Join[x,1-x,units];
 exps=Map[Function[t,Expand/@Join[Lookup[t["Low"],x],Lookup[t["High"],x],
   Lookup[Association[Rule@@@t["Units"]],units,0]]],ts];
 integers=Map[eulerExponentInteger,exps,{2}];twists=Map[Expand,exps-integers,{2}];
 groups=GatherBy[Range[Length[ts]],twists[[#]]&];
 Flatten[Map[Function[js,Module[{common,shifts,pieces,cn,term,unitGroups},
   unitGroups=GatherBy[js,Sort[ts[[#]]["Units"][[All,1]]]&];
   Which[
   Length[js]===1,{ts[[First[js]]]},
   Length[unitGroups]>1 && eulerCommonOrder[DeleteDuplicates[Flatten[ts[[#]]["Units"][[All,1]]&/@js]],x]===None,
     Flatten[eulerFamilies[ts[[#]]]&/@unitGroups,1],
   True,
   common=twists[[First[js]]]+Min/@Transpose[integers[[js]]];
   shifts=Map[Expand,exps[[js]]-ConstantArray[common,Length[js]],{2}];
   pieces=MapThread[Function[{t,shift},With[{nf=eulerNumeratorFactors[t["Numerator"],x]},
     {t["Coefficient"] nf[[1]],eulerMergeFactors[Join[nf[[2]],Select[Transpose[{bases,shift}],Last[#]>0&]]]}]],{ts[[js]],shifts}];
   cn=eulerPolynomialSum[pieces,x];
   If[cn[[2]]===0,Nothing,
    term=<|"Variables"->x,"Coefficient"->cn[[1]],"Numerator"->cn[[2]],"Factors"->Transpose[{bases,common}]|>;
    {eulerFactorize[term]}]]]],groups],1]]
 ]],GatherBy[roots,#["Variables"]&]],1];

(* The faces x_S = v_S of the cube, |S| >= 2, on which a unit vanishes
   identically, each with the units that do: {{S, v}, vanishes}, v_i = 0 off
   S, vanishes[[k]] for unit k. Without units there is none. *)
eulerStrata[{},_List] := {};
eulerStrata[units_List,x_List] := Flatten[Table[With[{v=ReplacePart[ConstantArray[0,Length[x]],Thread[S->vs]],
      vanishes=(Together[#/.Thread[x[[S]]->vs]]===0&)/@units},
    If[Or@@vanishes,{{{S,v},vanishes}},{}]],
  {S,Select[Subsets[Range[Length[x]]],Length[#]>=2&]},{vs,Tuples[{0,1},Length[S]]}],2];

(* A unit vanishes on the closed cube only on the faces on which it vanishes
   identically. *)
eulerFaceZerosQ[u_,x_List,faces_List] := (
  TimeConstrained[Quiet@FindInstance[u==0 && And@@(0<=#<=1&/@x) &&
      And@@Map[Function[F,Or@@(x[[#]]!=F[[2,#]]&/@F[[1]])],faces],x,Reals],
    $outerSupportLimits["Seconds"],$Aborted]==={});

(* A polynomial in the local coordinates at a face, y_i = x_i for v_i = 0
   and 1 - x_i for v_i = 1, written in the same symbols. *)
eulerLocal[p_,x_List,v_List] := Expand[p/.Thread[x->MapThread[If[#2===0,#1,1-#1]&,{x,v}]]];

(* A polynomial divided by its monomial content; whether it is a monomial
   times a polynomial not vanishing at the origin. *)
eulerStrip[q_,u_List] := With[{e=CoefficientRules[Expand[q],u][[All,1]]},Expand[q/Times@@(u^(Min/@Transpose[e]))]];
eulerMonomialUnitQ[q_,u_List] := With[{e=CoefficientRules[Expand[q],u][[All,1]]},MemberQ[e,Min/@Transpose[e]]];

(* The rays of a resolution of the polynomials vanishing at the origin:
   primary sectors u_i -> u_j u_i over a smallest set of coordinates whose
   vanishing makes a polynomial vanish, until each is a monomial times a
   unit; a chart's rays are the exponent vectors of its coordinates. With
   the coordinate rays they span a fan on whose cones every scaling degree
   below is linear. *)
eulerResolutionRays[ps_List,u_List] := Module[{go},
  go[qs_,m_,depth_] := With[{bad=SelectFirst[qs,!eulerMonomialUnitQ[#,u]&,None]},
    Which[
      bad===None,Transpose[m],
      depth>12,Throw[None,eulerIntegrate],
      True,With[{s=SelectFirst[Subsets[Range[Length[u]],{1,Length[u]}],
          Function[set,Expand[eulerStrip[bad,u]/.Thread[u[[set]]->0]]===0]]},
        Join@@Map[Function[j,Module[{mm=m},
          mm[[All,j]]=Total[m[[All,s]],{2}];
          go[eulerStrip[#/.Thread[u[[DeleteCases[s,j]]]->u[[j]] u[[DeleteCases[s,j]]]],u]&/@qs,mm,depth+1]]],s]]]];
  DeleteDuplicates[#/(GCD@@#)&/@Join[go[ps,IdentityMatrix[Length[u]],0],IdentityMatrix[Length[u]]]]
];

(* The rays {v, w}: at every face x_S = v_S where units vanish identically
   (strata),
   those of a resolution of these units in y_S (the other coordinates
   parameters), w zero off S; and the coordinate rays at the ends of the
   coordinates whose end face meets such a face. Coordinates of v outside
   the support of w do not affect the scaling degree or Euler field; set
   them to zero before merging equal rays. *)
eulerChecks[units_List,x_List,strata_List] := Module[{n=Length[x]},
  DeleteDuplicates[Function[ray,{MapThread[If[#2===0,0,#1]&,ray],ray[[2]]}]/@Join[
    Flatten[Map[Function[F,With[{local=Select[eulerLocal[#,x,F[[2]]]&/@units,(#/.Thread[x[[F[[1]]]]->0])===0&]},
      Map[{F[[2]],ReplacePart[ConstantArray[0,n],Thread[F[[1]]->#]]}&,eulerResolutionRays[local,x[[F[[1]]]]]]]],strata],1],
    Flatten[Table[If[AnyTrue[strata,!MemberQ[#[[1]],i] || #[[2,i]]===c&],
      {{ReplacePart[ConstantArray[0,n],i->c],UnitVector[n,i]}},{}],{i,n},{c,{0,1}}],2]]]];

(* The exponent |w| + d_w of a term along w at v: the integral converges in
   that direction at the point of the ordered limits when it is positive.
   degree[p, v, w] is the w-degree of the lowest part of p at v; the lowest
   parts of polynomials multiply, so the degree of the numerator is the sum
   over its factors. *)
eulerDivergence[t_Association,{v_List,w_List},degree_] := With[{x=t["Variables"]},
  Total[w]+Sum[w[[i]] If[v[[i]]===0,t["Low"],t["High"]][x[[i]]],{i,Length[x]}]+
    Total[#[[2]] degree[#[[1]],v,w]&/@t["Units"]]+Total[#[[2]] degree[#[[1]],v,w]&/@t["NumeratorFactors"]]];

(* A numerator as {coefficient free of the variables, factors {f, m}}; equal
   factors are combined and factors of power 0 dropped. *)
eulerNumeratorFactors[n_,x_List] := With[{fs=If[Head[n]===Times,List@@n,{n}]},
  {Times@@Select[fs,FreeQ[#,Alternatives@@x]&],
   eulerMergeFactors[Replace[Select[fs,!FreeQ[#,Alternatives@@x]&],{Power[b_,k_Integer?Positive]:>{b,k},b_:>{b,1}},{1}]]}];
eulerMergeFactors[factors_List] := Sort@Select[List@@@Normal@Merge[Rule@@@factors,Total],#[[2]]=!=0&];

(* Absorb an explicit numerator factor equal to an endpoint or unit base,
   including its integer sign, before composing differential operators. *)
eulerFoldKernel[t_Association] := Module[{x=t["Variables"],lo=t["Low"],hi=t["High"],u=t["Units"],nf,c=t["Coefficient"],p,m,j,sgn,np},
 nf=Join@@Last[Reap[Do[p=First[f];m=Last[f];sgn=1;
  np=If[Head[p]===Plus,-#&/@p,-p];
  j=FirstPosition[x,p,None,{1}];If[j=!=None,lo[p]+=m;Continue[]];
  j=FirstPosition[1-x,p,None,{1}];If[j=!=None,hi[x[[First[j]]]]+=m;Continue[]];
  j=FirstPosition[x,np,None,{1}];If[j=!=None,lo[np]+=m;c*=(-1)^m;Continue[]];
  j=FirstPosition[1-x,np,None,{1}];If[j=!=None,hi[x[[First[j]]]]+=m;c*=(-1)^m;Continue[]];
  j=FirstPosition[u[[All,1]],p,None,{1}];If[j===None,j=FirstPosition[u[[All,1]],np,None,{1}];sgn=-1];
  If[j=!=None,u[[First[j],2]]=Expand[u[[First[j],2]]+m];c*=sgn^m,Sow[f]],
 {f,t["NumeratorFactors"]}]]];
 <|t,"Low"->lo,"High"->hi,"Units"->Select[u,Last[#]=!=0&],"NumeratorFactors"->nf,"Coefficient"->c|>
];

(* A sufficient positive-cube form: the polynomial in projective positive
   coordinates has nonnegative coefficients. Equivalently P has a
   nonnegative Bernstein representation. For every cube-tangent field V,
   |V P| <= C P throughout the open cube, including angular boundary
   approaches. Failure to establish this form is a module route. *)
eulerCubePositiveQ[p_,x_List] := Module[{z=Table[Unique["positive"],{Length[x]}],q,cs},
  q=Cancel[(p/.Thread[x->z/(1+z)]) Times@@MapThread[Power,{1+z,Exponent[p,#]&/@x}]];
  If[!PolynomialQ[q,z],Return[False]];
  cs=Last/@CoefficientRules[q,z];
  AllTrue[cs,TrueQ[#>=0]&] && AnyTrue[cs,TrueQ[#>0]&]
];

(* Resolve a whole numerator with V_i=(1-2v_i) w_i x_i(1-x_i).
     F Integral[f] = Integral[F f-div(V f)].
   Boundary flux vanishes in the convergence domain; 1/F is retained in
   its meromorphic continuation. The complete operator improves its
   selected integral exponent by at least one and never lowers another
   boundary exponent. Initial exponents are therefore sufficient lower
   bounds for a finite sequence of steps; no intermediate large numerator
   needs to be expanded or split into separate integrals.

   Write V P_j=q_j P_j+r_j. Only nonzero remainders need a denominator
   C=Product[P_j,r_j!=0], so the step on the numerator is A+Sum[B_i d_i],
   with B_i=-C V_i. Compose these polynomial differential operators by
   derivative multi-index first, keeping coefficient products intact;
   apply each resulting derivative to the original numerator only once. *)
eulerResolve[root_Association,allChecks_List,val0_] := Module[
  {x=root["Variables"],checks,cache=<||>,degree,nf,t,bounds,required,ends,ops,
   bases,b,units,a,bvec,rows,n,result,need,f0,v,w,vf,reductions,quot,remainders,active},
  checks=SortBy[Select[allChecks,Count[#[[2]],_?Positive]>1&],
    {-Count[#[[2]],_?Positive],-Total[#[[2]]]}&];
  degree[p_,at_,weight_] := Min[weight.#&/@Lookup[cache,Key[{p,at}],
    cache[{p,at}]=CoefficientRules[eulerLocal[p,x,at],x][[All,1]]]];
  nf=eulerNumeratorFactors[root["Numerator"],x];
  t=eulerFoldKernel[<|KeyDrop[root,"Numerator"],
    "Coefficient"->root["Coefficient"] nf[[1]],"NumeratorFactors"->nf[[2]]|>];
  n=Times@@(Power@@@t["NumeratorFactors"]);
  bounds=eulerDivergence[t,#,degree]&/@checks;
  required=Select[Range[Length[checks]],!FreeQ[bounds[[#]],_Symbol] && val0[bounds[[#]]]<=0&];
  If[required==={},Return[<|KeyDrop[t,"NumeratorFactors"],"Numerator"->n|>]];
  (* Fixed divergent faces can have finite-part boundary terms, whereas
     this operator uses meromorphic continuation from vanishing flux. *)
  If[AnyTrue[bounds,NumericQ[#] && !TrueQ[#>0]&],Throw[None,eulerIntegrate]];
  ends=Select[Range[Length[x]],Function[i,AnyTrue[required,Function[j,checks[[j,2,i]]>0]]]];
  If[AnyTrue[Join[Lookup[t["Low"],x[[ends]]],Lookup[t["High"],x[[ends]]]],
      NumericQ[#] && !TrueQ[#>-1]&],Throw[None,eulerIntegrate]];
  units=t["Units"];bases=units[[All,1]];
  If[!AllTrue[bases,eulerCubePositiveQ[#,x]&],Throw[None,eulerIntegrate]];
  ops=<|ConstantArray[0,Length[x]]->1|>;
  Do[
    need=Floor[-val0[bounds[[j]]]]+1;{v,w}=checks[[j]];vf=(1-2v) w x (1-x);
    reductions=PolynomialReduce[Expand[Sum[vf[[i]] D[#,x[[i]]],{i,Length[x]}]],{#},x]&/@bases;
    quot=reductions[[All,1,1]];remainders=reductions[[All,2]];
    active=Select[Range[Length[bases]],remainders[[#]]=!=0&];b=Times@@bases[[active]];bvec=-b vf;
    Do[
      f0=Expand[bounds[[j]]+k];
      a=b Expand[f0-Sum[(1-2v[[i]]) w[[i]] (1-2x[[i]]+
          t["Low"][x[[i]]] (1-x[[i]])-t["High"][x[[i]]] x[[i]]),{i,Length[x]}]-units[[All,2]].quot]-
        Total[units[[#,2]] remainders[[#]] Times@@bases[[DeleteCases[active,#]]]&/@active];
      rows=Reap[KeyValueMap[Function[{m,c},
        Sow[m->(a c+Sum[bvec[[i]] D[c,x[[i]]],{i,Length[x]}])];
        Do[If[bvec[[i]]=!=0,Sow[(m+UnitVector[Length[x],i])->bvec[[i]] c]],{i,Length[x]}]],ops]][[2,1]];
      ops=Select[Merge[rows,Total],#=!=0&];
      If[ops===<||>,Return[<|KeyDrop[t,"NumeratorFactors"],"Numerator"->0|>]];
      t["Coefficient"]=t["Coefficient"]/f0;
      Do[units[[r,2]]=Expand[units[[r,2]]-1],{r,active}],
      {k,0,need-1}],{j,required}];
  result=Total@KeyValueMap[Function[{m,c},c Fold[Function[{p,vm},
    If[Last[vm]===0,p,D[p,{First[vm],Last[vm]}]]],n,Transpose[{x,m}]]],ops];
  <|KeyDrop[t,"NumeratorFactors"],"Units"->units,"Numerator"->result|>
];

ClearAll[eulerPowers,eulerExpression,eulerEndpointPolynomials,eulerEndpointLeading,eulerEndpointRegularValue,eulerEndpointValue,eulerExpand,eulerExpandTerms,eulerIrreducible,eulerReduce,eulerOrderSearch,eulerCoefficientSeries,eulerCoefficient0,eulerBetaValue,eulerLeafOrder,eulerRegulatorParts,eulerLeaf,eulerZeroTreeQ,eulerResolved,eulerLimitPoint,eulerTruncation,
  eulerIntegrate];

(* Exponents in expanded form, so that a power whose exponent vanishes is 1. *)
eulerPowers[e_] := e//.Power[q_,p_]/;!NumericQ[p] && p=!=Expand[p]:>Power[q,Expand[p]];

(* The integrand of a factorized term without the monomials at the ends;
   exponents in expanded form, so that powers of a base combine. *)
eulerExpression[f_Association] := f["Coefficient"] f["Numerator"] Times@@(#[[1]]^Expand[#[[2]]]&/@f["Units"]);

(* A polynomial DAG in one endpoint coordinate. Other variables remain
   coefficient expressions. Shared nodes have integer ids; only requested
   low-order coefficients are formed, and only a candidate leading
   coefficient is expanded to test exact cancellation. All storage belongs
   to one endpoint expansion and is released before leaf integration. *)
eulerEndpointPolynomials[] := Module[
 {cache=<||>,ids=<||>,nodes=<||>,jets=<||>,next=0,build,multiply,jet,leading},
 (* Nodes: {kind, data, lower degree, upper degree}; kinds 0..4 are
    coefficients, the endpoint coordinate, sums, products and powers. *)
 build[q_,v_,at_] := Lookup[ids,Key[{q,v,at}],Module[{id=++next,children,lo,hi,type,payload},
  ids[{q,v,at}]=id;
  Which[
   q===v,type=1;payload={at,1-2at};lo=If[at===0,1,0];hi=1,
   FreeQ[q,v],type=0;payload=q;lo=If[q===0,Infinity,0];hi=If[q===0,-Infinity,0],
   MemberQ[{Plus,Times},Head[q]],
    children=build[#,v,at]&/@(List@@q);payload=children;
    If[Head[q]===Plus,type=2;lo=Min[nodes[#][[3]]&/@children];hi=Max[nodes[#][[4]]&/@children],
     type=3;lo=Total[nodes[#][[3]]&/@children];hi=Total[nodes[#][[4]]&/@children]],
   True,type=4;children=build[q[[1]],v,at];payload={children,q[[2]]};
    lo=q[[2]] nodes[children][[3]];hi=q[[2]] nodes[children][[4]]];
  nodes[id]={type,payload,lo,hi};id]];
 multiply[a_List,b_List,k_Integer] := Table[Total[Table[
  If[a[[i+1]]===0 || b[[j-i+1]]===0,0,a[[i+1]] b[[j-i+1]]],{i,0,j}]],{j,0,k}];
 jet[id_Integer,k_Integer] := Lookup[jets,Key[{id,k}],jets[{id,k}]=Module[{entry=nodes[id],base,unit,r},
  unit=Prepend[ConstantArray[0,k],1];
  If[entry[[3]]>k,Return[ConstantArray[0,k+1]]];
  Switch[entry[[1]],
   0,Prepend[ConstantArray[0,k],entry[[2]]],
   1,Take[Join[entry[[2]],ConstantArray[0,k]],k+1],
   2,Total[jet[#,k]&/@entry[[2]]],
   3,Fold[multiply[#1,jet[#2,k],k]&,unit,entry[[2]]],
   4,base=jet[entry[[2,1]],k];r=unit;
     Do[r=multiply[r,r,k];If[bit===1,r=multiply[r,base,k]],{bit,IntegerDigits[entry[[2,2]],2]}];r]]];
 leading[e_,v_,at_] := (Lookup[cache,Key[{e,v,at}],cache[{e,v,at}]=Module[{id,m,c},
  id=build[e,v,at];If[nodes[id][[3]]===Infinity,Return[{Infinity,<||>}]];
  m=nodes[id][[3]];
  While[m<=nodes[id][[4]] && (c=Expand[Last[jet[id,m]]];c===0),m++];
  If[m>nodes[id][[4]],{Infinity,<||>},{m,<|m->c|>}]]]);
 leading
];

(* The lowest local layers at an endpoint: {order at the limit point,
   association of full symbolic exponents to coefficients}. Polynomial
   orders keep the complete parameter coefficients. Products add exponents;
   sums keep every layer of the lowest order. Omitted layers have strictly
   higher order, even when retained coefficients cancel. For a power, the
   base is polynomial, so its order is exact, also for negative exponents. *)
eulerEndpointLeading[e_,v_,at_,val0_,polynomial_] := Module[{m,a,b,rows,layers},Which[
  e===0,{Infinity,<||>},
  FreeQ[e,v],{0,<|0->e|>},
  Head[e]===Times,
    rows=eulerEndpointLeading[#,v,at,val0,polynomial]&/@(List@@e);
    layers=Fold[Function[{s,t},Merge[Flatten[Outer[
      Function[{p,q},Expand[First[p]+First[q]]->Last[p] Last[q]],Normal[s],Normal[t],1]],Total]],
      <|0->1|>,rows[[All,2]]];
    {Total[rows[[All,1]]],layers},
  PolynomialExpressionQ[e,v],
    polynomial[e,v,at],
  Head[e]===Power && PolynomialExpressionQ[e[[1]],v] && FreeQ[e[[2]],v],
    a=e[[2]];b=eulerEndpointLeading[e[[1]],v,at,val0,polynomial];
    If[b[[2]]===<||>,Throw[None,eulerIntegrate]];m=First@Keys[b[[2]]];
    {val0[a] b[[1]],<|Expand[m a]->First[Values[b[[2]]]]^a|>},
  Head[e]===Plus,
    rows=eulerEndpointLeading[#,v,at,val0,polynomial]&/@(List@@e);m=Min[rows[[All,1]]];
    {m,Merge[Last/@Select[rows,First[#]===m&],Total]},
  True,Throw[None,eulerIntegrate]]];

(* Restriction to an ordinary face: polynomials need only substitution,
   and a power with a nonzero base is regular there. Do not expand a
   complete polynomial numerator in all remaining variables to find its
   constant coefficient. A vanishing nonpolynomial base instead requires
   the full local-power calculation, including cancellations. *)
eulerEndpointRegularValue[e_,v_,at_] := Catch[Module[{go},
  go[q_] := Which[
    FreeQ[q,v],q,
    PolynomialExpressionQ[q,v],q/.v->at,
    MemberQ[{Times,Plus},Head[q]],Map[go,q],
    Head[q]===Power && PolynomialExpressionQ[q[[1]],v] && FreeQ[q[[2]],v],
      With[{b=q[[1]]/.v->at},If[Expand[b]===0,Throw[None,eulerEndpointRegularValue],b^q[[2]]]],
    True,Throw[None,eulerEndpointRegularValue]];
  go[e]
],eulerEndpointRegularValue];

(* A Taylor endpoint value in a neighborhood of the ordered-limit point.
   Combine local powers before taking the endpoint: a vanishing polynomial
   can cancel a singular factor. An exponent that only vanishes at the
   parameter point is not a constant layer; its endpoint pole cannot be
   discarded by assigning a value to 0 raised to that symbolic exponent. *)
eulerEndpointValue[e_,v_,at_,val0_,polynomial_] := Module[{r=eulerEndpointRegularValue[e,v,at]},
  If[r=!=None,Return[r]];
  r=eulerEndpointLeading[e,v,at,val0,polynomial];Which[
  TrueQ[r[[1]]>0],0,
  r[[1]]===0 && AllTrue[Keys[r[[2]]],#===0&],Lookup[r[[2]],0,0],
  True,Throw[None,eulerIntegrate]]];

(* Endpoint expansion, one variable at a time, of the integrand g times the
   monomials x^a (1 - x)^b of the variables still to be expanded: a list of
   {exact prefactor, integrand, leaf variables}. At each end of a variable
   v with exponent at most -1 at the point (val0), the terms of the
   expansion of g times the monomial of the other end are subtracted: their
   integrals 1/(a + k + 1) times a coefficient in the other variables go on
   as new terms, and v stays a leaf variable of the subtracted integrand.
   A zero integrand has no pieces. *)
eulerExpand[g_,x_List,leaf_List,low_Association,high_Association,val0_] :=
 eulerExpandTerms[g,x,leaf,low,high,val0,eulerEndpointPolynomials[]];
eulerExpandTerms[0,___] := {};
eulerExpandTerms[g_,{},leaf_List,_Association,_Association,_,_] := {{1,g,leaf}};
eulerExpandTerms[g_,x_List,leaf_List,low_Association,high_Association,val0_,polynomial_] := Module[
  {v=First[x],rest=Rest[x],a=Expand[low[First[x]]],b=Expand[high[First[x]]],n0,n1,c,d,full,out={}},
  n0=If[!NumericQ[a] && val0[a]<=-1,Floor[-1-val0[a]]+1,0];
  n1=If[!NumericQ[b] && val0[b]<=-1,Floor[-1-val0[b]]+1,0];
  full=v^a (1-v)^b g;
  If[n0===0 && n1===0,Return[eulerExpandTerms[full,rest,Append[leaf,v],low,high,val0,polynomial]]];
  c=Table[eulerEndpointValue[eulerPowers[D[(1-v)^b g,{v,k}]/k!],v,0,val0,polynomial],{k,0,n0-1}];
  d=Table[eulerEndpointValue[eulerPowers[(-1)^k D[v^a g,{v,k}]/k!],v,1,val0,polynomial],{k,0,n1-1}];
  Do[out=Join[out,{#[[1]]/(a+k+1),#[[2]],#[[3]]}&/@eulerExpandTerms[c[[k+1]],rest,leaf,low,high,val0,polynomial]],{k,0,n0-1}];
  Do[out=Join[out,{#[[1]]/(b+k+1),#[[2]],#[[3]]}&/@eulerExpandTerms[d[[k+1]],rest,leaf,low,high,val0,polynomial]],{k,0,n1-1}];
  Join[out,eulerExpandTerms[full-v^a Sum[c[[k+1]] v^k,{k,0,n0-1}]-(1-v)^b Sum[d[[k+1]] (1-v)^k,{k,0,n1-1}],
    rest,Append[leaf,v],low,high,val0,polynomial]]
];

(* Linear reducibility of a variable order: the irreducible polynomials -
   units and the ends x_i, 1 - x_i - are linear in the variable whose turn
   comes; after it, they are replaced by their coefficients A, B of
   p = A + B v and the compatibilities A_p B_q - A_q B_p of each pair,
   factored (eulerReduce; None when one is not linear in v). *)
eulerIrreducible[ps_List,x_List] := DeleteDuplicates[Flatten[Map[Function[p,
  Select[FactorList[p][[All,1]],!FreeQ[#,Alternatives@@x]&]],ps]],Expand[#1-#2]===0 || Expand[#1+#2]===0&];
eulerReduce[set_List,v_,x_List] := With[{linear=Select[set,!FreeQ[#,v]&]},
  If[!AllTrue[linear,PolynomialQ[#,v] && Exponent[#,v]===1&],None,
    eulerIrreducible[Join[Select[set,FreeQ[#,v]&],Flatten[CoefficientList[#,v]&/@linear],
      Flatten[Outer[Function[{p,q},Coefficient[p,v,0] Coefficient[q,v,1]-Coefficient[q,v,0] Coefficient[p,v,1]],
        linear,linear,1]]],x]]];

(* The first value of try other than None over the linearly reducible
   orders of x that extend the prefix, in the order of the permutations of
   x, searched depth first: reduce gives the polynomials after a prefix, or
   None. *)
eulerOrderSearch[x_List,prefix_List,reduce_,try_] := If[Length[prefix]===Length[x],try[prefix],
  Module[{result=None},
    Do[If[reduce[Append[prefix,v]]=!=None,
        result=eulerOrderSearch[x,Append[prefix,v],reduce,try];
        If[result=!=None,Break[]]],
      {v,Select[x,FreeQ[prefix,#]&]}];
    result]];

(* Laurent expansion of a product without passing its large polynomial
   factors to Series. If their lowest orders sum to p, the remaining
   meromorphic factors are needed only through n-p. When that expansion
   starts at q, a polynomial of order l is needed only through n-q-p+l.
   An empty expansion already proves the product has no requested terms;
   no search for the first nonzero coefficient is needed. *)
eulerCoefficientSeries[e_,v_,n_Integer] := Module[{fs,free,dep,groups,coeffs,indices,orders,p,s,q,pieces},
  If[e===0,Return[SeriesData[v,0,{},n+1,n+1,1]]];
  fs=If[Head[e]===Times,List@@e,{e}];
  free=Times@@Select[fs,FreeQ[#,v]&];dep=Select[fs,!FreeQ[#,v]&];
  groups=GroupBy[dep,PolynomialQ[#,v]&];
  (* Extract only the regulator monomials. The coefficients may be large
     polynomials in the integration variables and stay in product form. *)
  coeffs=Map[Function[poly,With[{terms=eulerRegulatorParts[poly,v,Except[v]]},
    If[terms==={},{0},Normal[SparseArray[({Exponent[First[#],v]+1}->Last[#]&)/@terms]]]]],Lookup[groups,True,{}]];
  indices=Function[cs,SelectFirst[Range[Length[cs]],cs[[#]]=!=0&,None]]/@coeffs;
  If[MemberQ[indices,None],Return[SeriesData[v,0,{},n+1,n+1,1]]];
  orders=indices-1;p=Total[orders];
  s=Series[Times@@Lookup[groups,False,{}],{v,0,n-p}];
  If[Head[s]=!=SeriesData,If[FreeQ[s,v],s=SeriesData[v,0,{s},0,n-p+1,1],Throw[None,eulerIntegrate]]];
  If[s[[3]]==={},Return[SeriesData[v,0,{},n+1,n+1,1]]];
  q=s[[4]]/s[[6]];
  pieces=MapThread[Function[{cs,l},With[{need=Floor[n-q-p+l]},
    SeriesData[v,0,Take[cs,UpTo[need+1]],0,need+1,1]]],{coeffs,orders}];
  free s Times@@pieces
];

(* Extract the constant Laurent coefficient from the product series.
   This avoids asking SeriesCoefficient to resolve the full product again. *)
eulerCoefficient0[e_,v_,point_] := If[point===0,
  SeriesCoefficient[eulerCoefficientSeries[e,v,0],0],
  Module[{t},SeriesCoefficient[eulerCoefficientSeries[e/.v->point+t,t,0],0]]
];

(* Exact separable Euler integrals; no choice of a MPL order is needed. *)
eulerBetaValue[h_,x_List] := Catch[Module[
 {bases=Join[x,1-x],powers,rules,poly,coeffs,result,atom,parts,factors,lo,hi,scale,weights,args},
 powers=DeleteDuplicates@Cases[h,Power[b_,p_]/;!FreeQ[b,Alternatives@@x] && !(IntegerQ[p]&&p>=0):>{b,p},{0,Infinity}];
 If[!AllTrue[powers,MemberQ[bases,First[#]] && FreeQ[Last[#],Alternatives@@x]&],Throw[None,eulerBetaValue]];
 rules=Map[Function[bp,With[{b=First[bp],p=Last[bp],i=First@FirstPosition[bases,First[bp]]},HoldPattern[Power[b,p]]->atom[i,p]]],powers];
 poly=h/.rules;If[!PolynomialQ[poly,x],Throw[None,eulerBetaValue]];
 coeffs=CoefficientRules[poly,x];
 result=Reap[Do[
   parts=If[Head[#]===Plus,List@@#,{#}]&[Expand[Last[cr],_atom]];
   Do[
     factors=If[Head[part]===Times,List@@part,{part}];
     scale=Times@@Select[factors,FreeQ[#,_atom]&];
     weights=Replace[Select[factors,!FreeQ[#,_atom]&],{atom[i_,p_]:>{i,p},Power[atom[i_,p_],k_Integer?Positive]:>{i,k p}},{1}];
     If[!MatchQ[weights,{{_Integer,_}...}],Throw[None,eulerBetaValue]];
     lo=First[cr];hi=ConstantArray[0,Length[x]];
     Scan[Function[ip,If[First[ip]<=Length[x],lo[[First[ip]]]+=Last[ip],hi[[First[ip]-Length[x]]]+=Last[ip]]],weights];
     args=Expand/@Join[1+lo,1+hi];
     If[!FreeQ[args,_Real] || AnyTrue[args,IntegerQ[#]&&#<=0&],Throw[None,eulerBetaValue]];
     Sow[scale Times@@MapThread[Gamma[1+#1] Gamma[1+#2]/Gamma[2+#1+#2]&,{lo,hi}]],{part,parts}],
   {cr,coeffs}]][[2]];
 If[result==={},0,Total[First[result]]]
],eulerBetaValue];

(* Reuse the shared polynomial bound when it supplies a working order.
   An endpoint restriction can remove polynomials or lower their degree;
   if the bound fails, refine it with the actual leaf's power bases.
   Failed integration orders are recorded so refinement cannot retry them.
   Keep the callback in a local symbol to avoid capturing its bound names
   in the delayed definition of attempt. *)
eulerLeafOrder[h_,vars_List,coarse_,try_] := Module[{tried=<||>,attempt,value,bases,sets=<||>,reduce,action=try},
 attempt[o_] := If[KeyExistsQ[tried,o],None,tried[o]=True;action[o]];
 value=coarse[attempt];If[value=!=None,Return[value]];
 bases=DeleteDuplicates@Cases[h,Power[p_,a_]/;!FreeQ[p,Alternatives@@vars] && !(IntegerQ[a]&&a>=0):>p,{0,Infinity}];
 reduce[prefix_] := Lookup[sets,Key[prefix],sets[prefix]=If[prefix==={},
   eulerIrreducible[Join[bases,vars,1-vars],vars],
   With[{s=reduce[Most[prefix]]},If[s===None,None,eulerReduce[s,Last[prefix],vars]]]]];
 value=eulerOrderSearch[vars,{},reduce,attempt];If[value=!=None,Return[value]];
 (* Compatibility polynomials overestimate the letters of the actual
    result. After the strict searches fail, let the integration itself
    decide the last variable; earlier reductions and tried orders stay. *)
 eulerOrderSearch[vars,{},If[Length[#]===Length[vars],{},reduce[#]]&,attempt]
];

(* Separate regulator monomials without expanding pure spatial factors.
   Only regulator-bearing sums and products need distribution. *)
eulerRegulatorParts[e_,reg_,space_] := Module[{go,multiply},
 multiply[a_,b_] := Merge[Flatten[Outer[Function[{p,q},First[p] First[q]->Last[p] Last[q]],Normal[a],Normal[b],1]],Total];
 go[q_] := Which[
  FreeQ[q,reg],<|1->q|>,
  Head[q]===Times,Fold[multiply,<|1->1|>,go/@(List@@q)],
  FreeQ[q,space],Merge[Map[Function[t,With[{fs=If[Head[t]===Times,List@@t,{t}]},
      Times@@Select[fs,!FreeQ[#,reg]&]->Times@@Select[fs,FreeQ[#,reg]&]]],
      If[Head[#]===Plus,List@@#,{#}]&[Expand[q]]],Total],
  Head[q]===Plus,Merge[go/@(List@@q),Total],
  Head[q]===Power && IntegerQ[q[[2]]] && q[[2]]>0,With[{a=go[q[[1]]]},Nest[multiply[#,a]&,<|1->1|>,q[[2]]]],
  True,<|1->q|>];
 Normal[Select[go[e],#=!=0&]]
];

(* The leaf integral of c h over the leaf variables, c the factor free of
   them. Separable endpoint powers have an exact Gamma value; the other
   leaves are expanded jointly in the regulators of the ordered limits through
   the sum of the declared Laurent orders: the coordinates of the Laurent steps and the
   deviation of each principal-part parameter from its point scale with
   lambda; a coefficient step contributes only its zeroth power. h is
   expanded to the order the leading power of c leaves, its coefficients
   split by their factors in the regulators; a part whose factor, times c,
   has no ordered-limit expansion is omitted, and the others are integrated
   by multiple polylogarithms in the first of the orders in which all of
   them integrate (search, eulerOrderSearch); the product is taken as
   series. None when no order integrates them. *)
eulerLeaf[c_,h_,leaf_List,search_,steps_List] := Catch[Module[
  {lambda,laurent,fixed,deviations,scale,order,series,exp,lead,sc,sh,regulators,split,back,contributesQ,integrated,beta,parts,spaces,ids},
  If[leaf=!={},beta=eulerBetaValue[h,leaf];If[beta=!=None,Return[c beta]]];
  laurent=Select[steps,MemberQ[{"Laurent","Coefficient"},#["Operation"]]&];
  fixed=DeleteDuplicatesBy[Cases[steps,s_/;MemberQ[{"PrincipalParts","Limit"},s["Operation"]]:>s],#["Parameter"]&];
  deviations=Table[Unique["deviation"],{Length[fixed]}];
  (* parameters through their coordinates, deviations from the points *)
  scale[e_] := e/.MapThread[#1["Parameter"]->#1["Point"]+lambda #2&,{fixed,deviations}]/.
    Map[If[KeyExistsQ[#,"Relation"],
      #["Parameter"]->(#["Relation"]/.#["Coordinate"]->#["Point"]+lambda #["Coordinate"]),
      #["Parameter"]->#["Point"]+lambda #["Parameter"]]&,laurent];
  (* a part homogeneous of degree d in the scaled regulators reaches the
     coefficient of the declared orders n_i only when d <= Sum[n_i] *)
  order=Total[Lookup[laurent,"Order",0]];
  (* the series of a scaled expression; a power whose exponent is linear in
     lambda is b^e0 Exp[lambda e1 Log[b]], the exponentials of a product
     combined and expanded apart from the rest *)
  series[e_,n_] := Module[{scaled=scale[e],exp,terms,s},
    scaled=scaled/.Power[b_,x_]/;!FreeQ[x,lambda] && FreeQ[b,lambda] && PolynomialQ[x,lambda] && Exponent[x,lambda]===1:>
      b^(x/.lambda->0) exp[Coefficient[x,lambda] Log[b]];
    scaled=scaled//.exp[u_] exp[v_]:>exp[u+v];
    terms=If[Head[#]===Plus,List@@#,{#}]&[Expand[scaled,exp[_]]];
    s=Total[Map[Function[t,With[{factors=If[Head[t]===Times,List@@t,{t}]},
      If[!FreeQ[Select[factors,!MatchQ[#,exp[_]|Power[exp[_],_]]&],exp],
        Series[t/.exp[u_]:>Exp[u],{lambda,0,n}],
        With[{l=Total[Replace[Select[factors,!FreeQ[#,exp]&],{exp[u_]:>u,Power[exp[u_],k_]:>k u},{1}]],
            rest=eulerCoefficientSeries[Times@@Select[factors,FreeQ[#,exp]&],lambda,n]},
          rest (1+Sum[(lambda l)^j/j!,{j,1,n-If[Head[rest]===SeriesData,rest[[4]]/rest[[6]],0]}])+
            SeriesData[lambda,0,{},n+1,n+1,1]]]]],terms]];
    If[Head[s]===SeriesData,s,SeriesData[lambda,0,{s},0,n+1,1]]];
  lead[s_] := If[s[[3]]==={},s[[5]],s[[4]]];
  sh=series[h,order-lead[series[c,order]]];
  sc=series[c,order-lead[sh]];
  (* a coefficient as {regulator factor, part in the leaf variables}: the
     parts are integrated with numeric coefficients, each once *)
  regulators=Alternatives@@Join[deviations,Map[Lookup[#,"Coordinate",#["Parameter"]]&,laurent]];
  split[e_] := eulerRegulatorParts[e,regulators,Alternatives@@leaf];
  (* back to the regulators *)
  back[e_] := e/.lambda->1/.MapThread[#2->#1["Parameter"]-#1["Point"]&,{fixed,deviations}]/.
    Map[If[KeyExistsQ[#,"Relation"],#["Coordinate"]->(#["Coordinate"]/.Solve[#["Relation"]==#["Parameter"],#["Coordinate"]][[1]]),
      Nothing]&,laurent];
  (* a part with regulator factor kappa in the coefficient of lambda^k
     contributes when the ordered limits of c kappa, the coefficient steps
     taking the zeroth power, are not zero *)
  (* A remainder of order zero is not 1; negative powers of O[lambda]
     attempt to invert an empty series. Construct its order explicitly. *)
  contributesQ[kappa_,k_] := Module[{e=back[Normal[sc+SeriesData[lambda,0,{},order-k+1,order-k+1,1]] lambda^k kappa],tree},
    Do[e=eulerCoefficient0[e,step["Parameter"],step["Point"]],{step,Select[steps,#["Operation"]==="Coefficient"&]}];
    tree=orderedLimitExpansion[e,Select[steps,#["Operation"]=!="Coefficient"&]];
    FailureQ[tree] || !eulerZeroTreeQ[tree]];
  (* Preserve each contributing regulator weight. Independent spatial
     components share rational blocks and MPL basis transformations in
     the first order in which all components integrate. *)
  If[leaf=!={},
    parts=MapIndexed[Function[{e,k},Select[split[e],contributesQ[First[#],sh[[4]]+First[k]-1]&]],sh[[3]]];
    spaces=DeleteDuplicates[Last/@Flatten[parts,1]];
    ids=AssociationThread[spaces,Range[Length[spaces]]];
    integrated=eulerLeafOrder[h,leaf,search,mplIntegrate[spaces,#]&];
    If[integrated===None,Throw[None,eulerLeaf]];
    sh[[3]]=Map[Function[group,Total[Map[Function[part,
      First[part] integrated[[Lookup[ids,Key[Last[part]]]]]],group]]],parts]];
  back[Normal[sc sh]]
],eulerLeaf];

(* An ordered-limit tree with no nonzero leaf. *)
eulerZeroTreeQ[tree_] := Which[
  AssociationQ[tree] && tree["Operation"]==="Laurent",AllTrue[Values[tree["Coefficients"]],eulerZeroTreeQ],
  AssociationQ[tree] && tree["Operation"]==="PrincipalParts",
    AllTrue[Lookup[tree["Poles"],"Residue",{}],eulerZeroTreeQ] && eulerZeroTreeQ[tree["Remainder"]],
  True,TrueQ[Simplify[tree==0]]];

(* A whole common-power family through the declared ordered limits:
   one resolved numerator, its exact endpoint subtractions and leaves. *)
eulerResolved[f_Association,steps_List,val0_] := Module[{x=f["Variables"],units=f["Units"][[All,1]],strata,resolved,sets=<||>,reduce,leaf},
  If[x==={},Return[With[{l=eulerLeaf[f["Coefficient"],eulerExpression[<|f,"Coefficient"->1|>],{},None&,steps]},
    If[l===None,Throw[None,eulerIntegrate],l]]]];
  strata=eulerStrata[units,x];
  If[!AllTrue[Range[Length[units]],eulerFaceZerosQ[units[[#]],x,Pick[strata[[All,1]],strata[[All,2,#]]]]&],
    Throw[None,eulerIntegrate]];
  resolved=eulerResolve[<|f,"Coefficient"->1|>,eulerChecks[units,x,strata[[All,1]]],val0];
  (* the polynomials after an order prefix of the leaf variables, reduced
     once for all leaves with these variables *)
  reduce[vars_,prefix_] := Lookup[sets,Key[{vars,prefix}],sets[{vars,prefix}]=If[prefix==={},
    eulerIrreducible[Join[units,vars,1-vars],vars],
    With[{set=reduce[vars,Most[prefix]]},If[set===None,None,eulerReduce[set,Last[prefix],vars]]]]];
  leaf[c_,h_,vars_] := With[{l=eulerLeaf[c,h,vars,eulerOrderSearch[vars,{},reduce[vars,#]&,#]&,steps]},
    If[l===None,Throw[None,eulerIntegrate],l]];
  Total[leaf[f["Coefficient"] #[[1]],#[[2]],#[[3]]]&/@
    eulerExpand[eulerExpression[resolved],x,{},resolved["Low"],resolved["High"],val0]]
];

(* The point of the ordered limits: the value of every parameter there. *)
eulerLimitPoint[steps_List] := Module[{rules={}},
  Do[Switch[step["Operation"],
      "Laurent"|"Coefficient",AppendTo[rules,step["Parameter"]->(Lookup[step,"Relation",step["Parameter"]]/.
        Lookup[step,"Coordinate",step["Parameter"]]->step["Point"])],
      "PrincipalParts"|"Limit",AppendTo[rules,step["Parameter"]->step["Point"]]],{step,steps}];
  rules=DeleteDuplicatesBy[rules,First];
  (First[#]->(Last[#]//.rules))&/@rules
];

(* The statement of the expansion that gives the value. *)
eulerTruncation=<|"Definition"->"EulerIntegrals","Remainder"->
  "Each Euler integral is resolved exactly at its end faces and singular faces. Separable endpoint powers are integrated exactly as Gamma ratios. Other leaf integrands, with their exact prefactors, are expanded jointly in the coordinates of the Laurent steps and the deviations of the other parameters from their points through the declared Laurent orders under the integral; terms of higher joint order, and parts whose ordered limits vanish, are omitted.",
  "Constants"->"Multiple polylogarithms mplG[w, 1] with a letter a in (0, 1) are taken at a - I 0."|>;

(* The integral of a sum through the declared ordered limits. Combine
   integer shifts of a common power kernel before any integration by parts;
   None when the input is not of this form. *)
eulerIntegrate[terms_List,steps_List] := Catch[Module[{point=eulerLimitPoint[steps],val0,roots},
  val0[e_] := With[{v=Together[e/.point]},If[NumericQ[v] && Im[v]==0,v,Throw[None,eulerIntegrate]]];
  roots=eulerFactorize/@Select[terms,#["Coefficient"]=!=0 && #["Numerator"]=!=0&];
  Total[eulerResolved[#,steps,val0]&/@eulerFamilies[roots]]
],eulerIntegrate];
