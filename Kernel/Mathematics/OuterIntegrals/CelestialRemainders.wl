(* Integrals of a pair kernel minus its local limits over three cut particles,
     Integrate[F(x, Y) Delta(y_r, y_s), x_1 + x_2 + x_3 = 1, y_1, y_2, y_3],
   F rational in x_i and Y_ij = (y_i - y_j)^2 with the only polynomial
   denominator S = Sum[x_i x_j Y_ij, i < j], and Delta = Omega - K (w_r + w_s),
   Omega the graph with edges (z, r), (z, s) of exponent e and (r, s) of
   exponent -e (CelestialKernels.wl), h = c - e, c = dT/2.

   Delta vanishes identically at h = 0, where Omega localizes on its two
   points.

   The scale of the three particles is integrated first (the radial moment
   of the record, exponent a = (Power + 1)/2 in rho = lambda^2). The moment
   of the plane wave of Omega about the x-centre O = Sum[x_i y_i] is a power:
     Integrate[rho^(a-1) Delta] = 1/2 Gamma[c] (w/4)^-e0 {Gamma[e0]/Gamma[c-e0] *
         Integrate[|z-O|^(-2 e0) |z-r|^(-2 e) |z-s|^(-2 e) Y_rs^e, z]
       - K (w/4)^h Gamma[a]/Gamma[c-a] ((y_r-O)^2)^-a - (the same at s)},
   e0 = a + h. What is left is an integral at Y_rs = 1 over the weights
   x_t, z = x_r/(x_r + x_s) and the spectator v = y_t - (z y_r + (1-z) y_s),
   with the measure of v the constant chart below. With u = x_t v = O every
   point lies on the axis of the pair: r at 1 - z, s at -z, and
     D1 = Y_tr = (u - x_t (1-z))^2/x_t^2, D2 = Y_ts = (u + x_t z)^2/x_t^2,
     D3 = S/(1 - x_t) = (u^2 + x_t z (1-z))/x_t,
     D3 = x_t z D1 + x_t (1-z) D2 + (1 - x_t) z (1-z).
   By this relation at most two of the three stay in a denominator
   (celestialSpectatorLines); a numerator is a polynomial in D3 and the
   component of v along the axis. Every term is then one Gaussian integral
   over u and the kernel point z of a graph on the axis: its lines from u
   (to x_t (1-z), to -x_t z, to 0 with the mass x_t z (1-z)), the edge (z, u)
   of exponent e0 and the edges (z, r), (z, s) of exponent e; a local term
   has the edge (u, r) or (u, s) of exponent a in place of the kernel. With
   L the Laplacian of the internal points, J_i = Sum[w_E p_E] over the edges
   of i to the axis and C = Sum[w_E (p_E^2 + m_E^2)]:
     U = det L, F = U C - J.adj(L).J,
     Integrate = Pi^(n c) Gamma[nu - n c]/Prod Gamma[nu_E] *
       Integrate[Prod w_E^(nu_E - 1) U^(nu - (n+1) c) F^(n c - nu)]  (projective),
   n the number of internal points. The component of u along the axis has
   the mean (adj(L).J)_u/U and the variance (adj L)_uu F/(2 U^2 (nu - n c - 1))
   (celestialAxisGraph). The terms with the same lines share U and F and
   differ by integer exponents: they are one Euler integral on one cube
   (EulerIntegrals.wl), in one of two charts of the projective integral:
     "Unit": x_t, z on the unit square, the parameters of the lines summing
       to 1 (one more unit variable for two lines), the kernel edges on
       the half-line;
     "HalfLine": x = (1, pu, pv)/(1 + pu + pv), every line with its own
       parameter and one kernel edge (or the local edge) set to 1.
   Its exact decomposition is continued from the point of the declared
   ordered limits. *)
ClearAll[CelestialFourierRemainder,celestialRemainderForm,celestialTriangleTerms,celestialGaussianFactors,
  celestialSpectatorLines,celestialAxisGraph,celestialCubeTerm,celestialRemainderEntries,celestialRemainderMerge,
  celestialRemainderCube];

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
              _,If[IntegerQ[k p] && k p>0,num*=b^(k p),Throw[None,celestialRemainderCube]]]]],{item,list}];
      If[!TrueQ[Positive[constant]] && !IntegerQ[p],Throw[None,celestialRemainderCube]];
      coef*=constant^p],{pair,pairs}];
  {coef,Expand[num],DeleteCases[KeyValueMap[{#1,#2}&,GroupBy[out,First->Last,Total]],{_,0}]}];

(* D1^-a D2^-b D3^-c by the relation of the three: <|{{n1, n2, n3}, k} ->
   coefficient|>, the lines i with exponents n_i > 0 and the power k of the
   component of v along the axis. A numerator is expanded in D3 and that
   component; without a denominator the integral over v is scaleless. None
   when a numerator stands over one massless line alone. *)
celestialSpectatorLines[a0_Integer,b0_Integer,c0_Integer,{xt_,z_}] := Catch[Module[{f,cache=<||>,comb,kappa=(1-xt) z (1-z)},
  comb[list___] := Merge[Map[Function[item,# item[[2]]&/@item[[1]]],{list}],Together[Total[#]]&];
  f[a_,b_,c_] := Lookup[cache,Key[{a,b,c}],cache[{a,b,c}]=Which[
    c<0,Throw[None,celestialSpectatorLines],
    a>0 && b>0 && c>0,comb[{f[a,b,c-1],1/kappa},{f[a-1,b,c],-xt z/kappa},{f[a,b-1,c],-xt (1-z)/kappa}],
    a<0 && b>0 && c>0,comb[{f[a+1,b,c-1],1/(xt z)},{f[a+1,b,c],-kappa/(xt z)},{f[a+1,b-1,c],-(1-z)/z}],
    b<0 && a>0 && c>0,comb[{f[a,b+1,c-1],1/(xt (1-z))},{f[a,b+1,c],-kappa/(xt (1-z))},{f[a-1,b+1,c],-z/(1-z)}],
    a<=0 && b<=0,If[c===0,<||>,Module[{d3,s,v2,poly},
      v2=(d3-z (1-z))/xt;
      poly=Expand[(v2-2 (1-z) s+(1-z)^2)^(-a) (v2+2 z s+z^2)^(-b)];
      Merge[Map[Function[rule,With[{j=rule[[1,1]],k=rule[[1,2]]},
        If[c-j<=0,<||>,<|{{0,0,c-j},k}->rule[[2]]|>]]],CoefficientRules[poly,{d3,s}]],Together[Total[#]]&]]],
    c===0 && (a<0 || b<0),Throw[None,celestialSpectatorLines],
    True,<|{{a,b,c},0}->1|>]];
  Select[f[a0,b0,c0],#=!=0&]
],celestialSpectatorLines];

(* The Gaussian integral of a graph on an axis: internal points and edges
   {A, B, w} or {A, B, w, m^2}, A internal, B internal or a position on the
   axis. <|"U", "F", "Mean", "Variance"|>: the mean of the axial component
   of internal point i is Mean[[i]]/U, and Variance[[i]] = (adj L)_ii. *)
celestialAxisGraph[internal_List,edges_List] := Module[{n=Length[internal],index,laplacian,source,constant=0,adjugate,u},
  index=AssociationThread[internal,Range[n]];laplacian=ConstantArray[0,{n,n}];source=ConstantArray[0,n];
  Do[With[{a=index[edge[[1]]],b=Lookup[index,Key[edge[[2]]],0],w=edge[[3]]},
    laplacian[[a,a]]+=w;
    If[Length[edge]>3,constant+=w edge[[4]]];
    If[b>0,laplacian[[b,b]]+=w;laplacian[[a,b]]-=w;laplacian[[b,a]]-=w,
      source[[a]]+=w edge[[2]];constant+=w edge[[2]]^2]],{edge,edges}];
  u=Det[laplacian];
  adjugate=If[n===1,{{1}},Table[(-1)^(i+j) Det[Drop[laplacian,{j},{i}]],{i,n},{j,n}]];
  <|"U"->Expand[u],"F"->Together[u constant-source.adjugate.source],
    "Mean"->Together/@(adjugate.source),"Variance"->Expand/@Diagonal[adjugate]|>];

(* One term of a cube from a coefficient, a rational function of the
   variables and powers: the constants of its denominator go to the
   coefficient, its other factors to the powers. *)
celestialCubeTerm[norm_,rational_,factors_List,vars_List] := Module[{ratio=Together[rational],list,free},
  list=FactorList[Denominator[ratio]];
  free=Select[list,FreeQ[#[[1]],Alternatives@@vars]&];
  <|"Coefficient"->norm/Times@@(Power@@@free),"Numerator"->Expand[Numerator[ratio]],
    "Factors"->Join[factors,{#[[1]],-#[[2]]}&/@Complement[list,free]]|>];

(* The terms of the records of one integral in the weights (x_t, z):
   <|"Data" -> <|"d", "w", "e", "a", "Wave"|>, "Coordinates" -> {x_t, z},
     "Entries" -> {<|"Lines", "Axial", "Weight", "Powers", "Prefactor"|>..}|>,
   Weight the rational function of the weights with the Jacobian 1 - x_t of
   x_r = (1 - x_t) z, x_s = (1 - x_t) (1 - z) and S = (1 - x_t) D3; Wave the
   plane wave K of a local limit. None for another form, or when the
   records do not share one kernel and one scale exponent. *)
celestialRemainderEntries[records_List] := Catch[Module[{xt=executionSymbol["y1"],z=executionSymbol["y2"],data,entries},
  data=DeleteDuplicates@Map[Function[record,Module[{kernel=celestialRemainderForm[record["Kernel"]],e,f},
    If[kernel===None,Throw[None,celestialRemainderEntries]];
    e=DeleteDuplicates[Select[kernel[[4]],#[[1]]===1&][[All,3]]];f=Select[kernel[[4]],#[[1]]=!=1&][[All,3]];
    If[Length[e]=!=1 || Length[f]=!=1 || Expand[First[e]+First[f]]=!=0,Throw[None,celestialRemainderEntries]];
    <|"d"->kernel[[1]],"w"->kernel[[2]],"e"->First[e],"a"->Together[(record["Power"]+1)/2],
      "Wave"->celestialLocalLimits[kernel][[1,1]]|>]],records];
  If[Length[data]=!=1,Throw[None,celestialRemainderEntries]];
  entries=Join@@Map[Function[record,With[{terms=celestialTriangleTerms[record]},
    If[terms===None,Throw[None,celestialRemainderEntries]];
    Join@@Map[Function[term,Module[{order=term["Pair"],xs=term["Variables"],slot,map,lines},
      slot[i_,j_] := Sort[{order[[i]],order[[j]]}]/.{{1,2}->1,{1,3}->2,{2,3}->3};
      map={xs[[order[[1]]]]->(1-xt) z,xs[[order[[2]]]]->(1-xt) (1-z),xs[[order[[3]]]]->xt};
      lines=celestialSpectatorLines[-term["Y"][[slot[1,3]]],-term["Y"][[slot[2,3]]],term["M"],{xt,z}];
      If[lines===None,Throw[None,celestialRemainderEntries]];
      KeyValueMap[<|"Lines"->#1[[1]],"Axial"->#1[[2]],
        "Weight"->(1-xt)^(1-term["M"]) (term["Rational"]/.map) #2,
        "Powers"->Sort[{#[[1]]/.map,#[[2]]}&/@term["Powers"]],"Prefactor"->record["Prefactor"]|>&,lines]]],terms]]],records];
  <|"Data"->First[data],"Coordinates"->{xt,z},"Entries"->entries|>
],celestialRemainderEntries];

(* Entries with the same lines, axial power and powers of the weights are
   one entry when their prefactors differ by a rational function of the
   parameters: the sum of their weights times these ratios, with the
   prefactor of the first. *)
celestialRemainderMerge[entries_List] := Module[{representatives={},class,rational},
  rational[q_] := FreeQ[q,Power[_,p_]/;!IntegerQ[p]] &&
    Cases[q,h_Symbol[___]/;!MemberQ[{Plus,Times,Power,Rational,Complex,Dot},h],{0,Infinity},Heads->True]==={};
  class[p_] := Module[{found=SelectFirst[representatives,rational[#[[2]][p]]&,None]},
    If[found===None,AppendTo[representatives,{p,Function[q,Together[Simplify[q/p]]]}];{p,1},{found[[1]],found[[2]][p]}]];
  Select[KeyValueMap[Function[{key,list},<|"Lines"->key[[1]],"Axial"->key[[2]],"Powers"->key[[3]],"Prefactor"->key[[4]],
      "Weight"->Together[Total[#[[2]] #[[1]]["Weight"]&/@list]]|>],
    GroupBy[{#,class[#["Prefactor"]]}&/@entries,
      Function[pair,{pair[[1]]["Lines"],pair[[1]]["Axial"],pair[[1]]["Powers"],pair[[2,1]]}]->(Function[pair,{pair[[1]],pair[[2,2]]}])]],
    #["Weight"]=!=0&]
];

(* The cube of the entries with the same lines for the graph of the kernel
   (kind "Graph") or a local limit ("LocalR", "LocalS") in a chart:
   <|"Variables", "Domains", "Terms"|>. None when the chart does not make
   every factor of one sign. A local term whose U has exponent zero over a
   single massless line is scaleless and has no term. *)
celestialRemainderCube[entries_List,data_Association,{xt_,z_},kind_String,chart_String] := Catch[Module[
  {d=data["d"],w=data["w"],e=data["e"],a=data["a"],c,h,e0,support,positions,masses,particle,base,
   lineSymbols,kernelSymbols,weights,lineEdges,graph,vars,domains,sub,jacobian,terms,pu,pv,nn},
  c=d/2;h=c-e;e0=a+h;
  support=Flatten[Position[First[entries]["Lines"],_?Positive,{1},Heads->False]];
  positions={xt (1-z),-xt z,0};masses={0,0,xt z (1-z)};
  particle=Switch[kind,"LocalR",1-z,"LocalS",-z,_,None];
  (* the measure of v at Y_rs = 1 and the moment of the kernel or of a local limit *)
  base=2 Pi^(1/2-d/2) Gamma[(d-1)/2]/(8 4^((d-3)/2)) Gamma[c]/2*
    If[kind==="Graph",(w/4)^-e0 Pi^d/(Gamma[c-e0] Gamma[e]^2),-data["Wave"] (w/4)^-a Pi^c/Gamma[c-a]];
  If[chart==="Unit",
    lineSymbols=If[Length[support]===2,{executionSymbol["y3"]},{}];
    kernelSymbols={executionSymbol["y4"],executionSymbol["y5"],executionSymbol["y6"]};
    weights=If[Length[support]===2,{First[lineSymbols],1-First[lineSymbols]},{1}];
    kernelSymbols=If[kind==="Graph",kernelSymbols,Take[kernelSymbols,1]];
    vars=Join[{xt,z},lineSymbols,kernelSymbols];
    domains=Join[AssociationThread[Join[{xt,z},lineSymbols],"Unit"],AssociationThread[kernelSymbols,"HalfLine"]];
    sub={};jacobian=1,
    {pu,pv}={executionSymbol["y1"],executionSymbol["y2"]};nn=1+pu+pv;
    lineSymbols=Table[executionSymbol["y"<>ToString[2+i]],{i,Length[support]}];
    kernelSymbols=If[kind==="Graph",{executionSymbol["y5"],executionSymbol["y6"]},{}];
    weights=lineSymbols;
    vars=Join[{pu,pv},lineSymbols,kernelSymbols];
    domains=AssociationThread[vars,"HalfLine"];
    sub={xt->pv/nn,z->1/(1+pu)};jacobian=1/((1+pu) nn^2)];
  lineEdges=MapThread[{"u",positions[[#1]],#2,masses[[#1]]}&,{support,weights}];
  graph=If[kind==="Graph",
    celestialAxisGraph[{"u","z"},Join[lineEdges,If[chart==="Unit",
      {{"u","z",kernelSymbols[[1]]},{"z",1-z,kernelSymbols[[2]]},{"z",-z,kernelSymbols[[3]]}},
      {{"u","z",kernelSymbols[[1]]},{"z",1-z,1},{"z",-z,kernelSymbols[[2]]}}]]],
    celestialAxisGraph[{"u"},Append[lineEdges,{"u",particle,If[chart==="Unit",kernelSymbols[[1]],1]}]]];
  terms=Join@@Map[Function[entry,Module[{n=entry["Lines"],k=entry["Axial"],total,nu,power,lineFactors,norm},
    total=Total[n];nu=If[kind==="Graph",total+e0+2 e,total+a];
    (* the exponent n c - nu of F and (n + 1) c - nu of 1/U, n internal points *)
    power=If[kind==="Graph",d-nu,c-nu];
    norm=base entry["Prefactor"]/Times@@(Gamma/@n[[support]]);
    lineFactors=If[chart==="Unit",
      If[Length[support]===2,{{weights[[1]],n[[support[[1]]]]-1},{weights[[2]],n[[support[[2]]]]-1}},{}],
      MapThread[{#1,n[[#2]]-1}&,{lineSymbols,support}]];
    If[kind=!="Graph" && Length[support]===1 && masses[[First[support]]]===0 && Expand[total+a-d-k]===0,{},
      Table[Module[{axial,factors,rational,xpower=2 n[[1]]+2 n[[2]]+n[[3]]-k-d},
        axial=Binomial[k,2 j] (2 j-1)!! graph["Mean"][[1]]^(k-2 j) (graph["Variance"][[1]]/2)^j;
        factors=Join[
          If[kind==="Graph",
            If[chart==="Unit",{{kernelSymbols[[1]],e0-1},{kernelSymbols[[2]],e-1},{kernelSymbols[[3]],e-1}},
              {{kernelSymbols[[1]],e0-1},{kernelSymbols[[2]],e-1}}],
            If[chart==="Unit",{{kernelSymbols[[1]],a-1}},{}]],
          {{graph["U"],-power-c-k},{graph["F"],power+j}}];
        If[chart==="Unit",
          celestialCubeTerm[norm Gamma[-power-j],entry["Weight"] axial,
            DeleteCases[Join[entry["Powers"],{{xt,xpower}},lineFactors,{Expand[#[[1]]],#[[2]]}&/@factors],{_,0}],vars],
          With[{f=celestialGaussianFactors[Join[{{Together[(entry["Weight"] axial/.sub) jacobian],1}},
              {Together[#[[1]]/.sub],#[[2]]}&/@Join[entry["Powers"],{{xt,xpower}},factors],lineFactors],vars]},
            <|"Coefficient"->norm Gamma[-power-j] f[[1]],"Numerator"->f[[2]],"Factors"->f[[3]]|>]]],
        {j,0,Floor[k/2]}]]]],entries];
  <|"Variables"->vars,"Domains"->domains,"Terms"->terms|>
],celestialRemainderCube];
