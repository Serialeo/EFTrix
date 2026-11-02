(* Integrals of a pair kernel minus its local limits over three cut particles,
     Integrate[F(x, Y) Delta(y_r, y_s), x_1 + x_2 + x_3 = 1, y_1, y_2, y_3],
   F rational in x_i and Y_ij = (y_i - y_j)^2 with the only polynomial
   denominator S = Sum[x_i x_j Y_ij, i < j], and Delta = Omega - K (w_r + w_s),
   Omega the graph with edges (z, r), (z, s) of exponent e and (r, s) of
   exponent -e (CelestialKernels.wl), h = c - e, c = dT/2.

   Delta vanishes identically at h = 0, where Omega localizes on its two
   points, and its dependence on the parameter of the ordered limits enters by
   exponents only in two regions of the integral, each a simple pole:
     Y_rs -> 0 at fixed y_t, Omega -> kappa Y_rs^h w_c, at 2 h + dT - 2 = 0;
     all points together, Omega -> kappa Y_rs^h, at h = -(A + 1)/2 for
       F ~ lambda^A, where the moment of Omega has Gamma[e0];
     kappa = Pi^c Gamma[2 e - c] Gamma[h]^2/(Gamma[e]^2 Gamma[2 h]).
   So I = Sum[R_p (1/(p - p_j) - 1/(P - p_j))] + (terms that vanish with p - P
   and are regular at the poles), P the point of the limit, h(P) = 0: the
   remainder of the principal parts at P is the sum of R_j/(p_j - P). The
   residues are needed one order beyond the declared one, P - p_j being of
   first order.

   Both residues are integrals of F at Y_rs = 1. With y_t = y_c + v, y_c =
   z y_r + (1 - z) y_s, z = x_r/(x_r + x_s):
     D1 = Y_tr, D2 = Y_ts, D3 = S/(1 - x_t) = x_t v^2 + z (1 - z),
     D3 = x_t z D1 + x_t (1 - z) D2 + (1 - x_t) z (1 - z),
   so at most two of the three remain after partial fractions. The overall
   residue integrates v exactly: a massless bubble, a tadpole, or
     Integrate[D1^-a D3^-c, v] = Pi^(d/2) Gamma[n-d/2]/(Gamma[a] Gamma[c])
       Integrate[t^(a-1) (1-t)^(c-1+d/2-n) x_t^(a-d/2) (1-z)^(d/2-n)
         (z + t x_t (1-z))^(d/2-n), {t,0,1}],  n = a + c,
   which leaves Euler integrals over (x_t, z, t). The pair residue is the term
   of degree -2 in y of F at fixed v, averaged over the angle of y, with the
   plane wave w_c = Exp[I x_t W.v] integrated against 1/v^2. *)
ClearAll[CelestialFourierRemainder,celestialRemainderForm,celestialTriangleTerms,celestialTriangleCenter,
  celestialSpectatorForms,celestialSpectatorNumerator,celestialGammaRatio,celestialCubeForm,celestialPairAverage,
  celestialCubeTerm,celestialRemainderResidues,celestialRaisedLimits,celestialRemainderLimits,celestialRemainderMoment,celestialRemainderValue];

(* The graph of the pair kernel: {e, c}, or None. *)
celestialRemainderForm[CelestialFourierRemainder[dT_,_,{1,1},edges_List,{_,_},{_}]] := Replace[Sort[edges],{
  {{1,2,e_},{1,3,e_},{2,3,f_}}/;Expand[e+f]===0:><|"Exponent"->e,"C"->dT/2|>,_->None}];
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

(* y_c^2 with the center of the x_i at the origin: x_t^2 Y_tc. *)
celestialTriangleCenter[xs_List,ravi_List,{r_,s_,t_}] := With[{y=<|{1,2}->(ravi[[1]]+ravi[[2]])^2,{1,3}->(ravi[[1]]+ravi[[3]])^2,
    {2,3}->(ravi[[2]]+ravi[[3]])^2|>,z=xs[[r]],w=xs[[s]]},
  xs[[t]]^2 (z y[Sort[{r,t}]]/(z+w)+w y[Sort[{s,t}]]/(z+w)-z w y[Sort[{r,s}]]/(z+w)^2)];

(* Integrate[D2^k D3^-c, v] over Integrate[D3^-c, v], k > 0. *)
celestialSpectatorNumerator[k_,c_,d_,{xt_,z_}] := Sum[With[{m=k-i-j,l=(k-i-j)/2},
    If[OddQ[m],0,With[{p=i+l},Multinomial[i,j,m] z^(2 j) (2 z)^m Pochhammer[1/2,l]/Pochhammer[d/2,l]*
      Pochhammer[d/2,p]/Pochhammer[c-p-d/2,p] (z (1-z)/xt)^p]]],{i,0,k},{j,0,k-i}];

(* Integrate[D1^-a D2^-b D3^-c, v] as {form -> rational coefficient}: partial
   fractions until one line is gone, then the numerator on the other. *)
celestialSpectatorForms[a0_,b0_,c0_,d_,{xt_,z_}] := Module[{f,comb,kappa=(1-xt) z (1-z)},
  comb[list___] := Merge[Map[Function[item,#*item[[2]]&/@item[[1]]],{list}],Total];
  f[a_,b_,c_] := f[a,b,c]=Which[
    c===0,If[a<=0 || b<=0,<||>,<|{"Bubble",a,b}->1|>],
    a<0,comb[{f[a+1,b,c-1],1/(xt z)},{f[a+1,b,c],-kappa/(xt z)},{f[a+1,b-1,c],-(1-z)/z}],
    b<0 && a>0,comb[{f[a,b+1,c-1],1/(xt (1-z))},{f[a,b+1,c],-kappa/(xt (1-z))},{f[a-1,b+1,c],-z/(1-z)}],
    b<0,<|{"Tadpole",c}->celestialSpectatorNumerator[-b,c,d,{xt,z}]|>,
    a>0 && b>0,comb[{f[a,b,c-1],1/kappa},{f[a-1,b,c],-xt z/kappa},{f[a,b-1,c],-xt (1-z)/kappa}],
    a===0 && b===0,<|{"Tadpole",c}->1|>,
    b===0,<|{"Line",1,a,c}->1|>,
    True,<|{"Line",2,b,c}->1|>];
  f[a0,b0,c0]
];

(* A form over the common Pi^(d/2) Gamma[2-d/2]: its coefficient, its factors
   and whether it depends on the Feynman parameter t. *)
celestialGammaRatio[n_,d_] := If[n>=2,Pochhammer[2-d/2,n-2],1/Pochhammer[n-d/2,2-n]];
celestialCubeForm[{"Bubble",a_,b_},d_,_] := {celestialGammaRatio[a+b,d] Gamma[d/2-a] Gamma[d/2-b]/(Gamma[a] Gamma[b] Gamma[d-a-b]),{},False};
celestialCubeForm[{"Tadpole",c_},d_,{xt_,z_,_}] := {celestialGammaRatio[c,d]/Gamma[c],{{xt,-d/2},{z,d/2-c},{1-z,d/2-c}},False};
celestialCubeForm[{"Line",side_,a_,c_},d_,{xt_,z_,t_}] := With[{n=a+c,y=If[side===1,1-z,z],w=If[side===1,z,1-z]},
  {celestialGammaRatio[n,d]/(Gamma[a] Gamma[c]),{{t,a-1},{1-t,c-1+d/2-n},{xt,a-d/2},{y,d/2-n},{w+t xt y,d/2-n}},True}];

(* The term of degree -2 in y of Y_rs^n Y_tr^p Y_ts^q (x_t v^2 + z (1-z) Y_rs)^-m
   at v^2 = 1, averaged over the angle between y and v. *)
celestialPairAverage[{n_,p_,q_,m_},d_,{xt_,z_}] := Module[{rho=Unique["rho"],u=Unique["u"],poly,series},
  poly=rho^(2 n) (1-2 (1-z) rho u+(1-z)^2 rho^2)^p (1+2 z rho u+z^2 rho^2)^q (1+z (1-z) rho^2/xt)^(-m);
  series=Coefficient[Expand[Normal[Series[poly,{rho,0,-2}]]],rho,-2];
  If[series===0,0,xt^(-m) Sum[Coefficient[series,u,2 k] Pochhammer[1/2,k]/Pochhammer[d/2,k],{k,0,Floor[Exponent[series,u]/2]}]]
];

(* One term of a cube from a rational coefficient and powers. *)
celestialCubeTerm[norm_,rational_,factors_List] := Module[{ratio=Together[rational],list},
  list=FactorList[Denominator[ratio]];
  <|"Coefficient"->norm/First[First[list]],"Numerator"->Expand[Numerator[ratio]],
    "Factors"->Join[factors,{#[[1]],-#[[2]]}&/@Rest[list]]|>];

(* The residues of records of one integral over their common prefactor base:
   {overall cubes in (x_t, z), (x_t, z, t), pair cubes}, or None. *)
celestialRemainderResidues[records_List,d_,base_] := Module[
  {terms,xt=executionSymbol["y"],z=executionSymbol["y"],t=executionSymbol["y"],two={},three={},pair={},map},
  terms=Map[Function[record,With[{list=celestialTriangleTerms[record]},
    If[list===None,None,Module[{r=Simplify[record["Prefactor"]/base]},Append[#,"Rational"->r #["Rational"]]&/@list]]]],records];
  If[MemberQ[terms,None] || !FreeQ[Lookup[Flatten[terms],"Rational"],_Gamma],Return[None]];
  Do[Module[{order=term["Pair"],xs=term["Variables"],slot,exponent,m=term["M"],powers,rational,average},
    slot[i_,j_] := Sort[{order[[i]],order[[j]]}]/.{{1,2}->1,{1,3}->2,{2,3}->3};
    exponent[i_,j_] := term["Y"][[slot[i,j]]];
    map={xs[[order[[1]]]]->(1-xt) z,xs[[order[[2]]]]->(1-xt) (1-z),xs[[order[[3]]]]->xt};
    powers={#[[1]]/.map,#[[2]]}&/@term["Powers"];
    rational=(1-xt)^(1-m) (term["Rational"]/.map);
    KeyValueMap[Function[{key,coefficient},With[{form=celestialCubeForm[key,d,{xt,z,t}]},
      With[{cube=celestialCubeTerm[form[[1]],rational coefficient,Join[powers,form[[2]]]]},
        If[form[[3]],AppendTo[three,cube],AppendTo[two,cube]]]]],
      celestialSpectatorForms[-exponent[1,3],-exponent[2,3],m,d,{xt,z}]];
    average=celestialPairAverage[{exponent[1,2],exponent[1,3],exponent[2,3],m},d,{xt,z}];
    If[average=!=0,AppendTo[pair,celestialCubeTerm[1,rational average,Append[powers,{xt,2-d}]]]]],
    {term,Flatten[terms]}];
  <|"Two"-><|"Variables"->{xt,z},"Terms"->two|>,"Three"-><|"Variables"->{xt,z,t},"Terms"->three|>,
    "Pair"-><|"Variables"->{xt,z},"Terms"->pair|>|>
];

(* The Laurent steps with one order more in the last. *)
celestialRaisedLimits[limits_List] := With[{last=Last[Position[limits,_Association?(#["Operation"]==="Laurent"&),{1},Heads->False]]},
  MapAt[Append[#,"Order"->#["Order"]+1]&,limits,last]];

(* The parameter p of the principal parts, the point P of the limit, the
   exponent h and a function giving p at a value of h; None when h(P) =/= 0. *)
celestialRemainderLimits[kernel_,limits_List] := Module[{form=celestialRemainderForm[kernel],principal,final,p,h},
  principal=SelectFirst[limits,#["Operation"]==="PrincipalParts"&,None];
  final=SelectFirst[limits,#["Operation"]==="Limit"&,None];
  If[form===None || principal===None || final===None,Return[None]];
  p=principal["Parameter"];h=form["C"]-form["Exponent"];
  If[!PolynomialQ[h,p] || Exponent[h,p]=!=1 || Together[h/.p->final["Point"]]=!=0,Return[None]];
  <|"Parameter"->p,"Point"->final["Point"],"Slope"->Coefficient[h,p],"Exponent"->h,
    "Kappa"->With[{e=form["Exponent"],c=form["C"]},Pi^c Gamma[2 e-c] Gamma[h]^2/(Gamma[e]^2 Gamma[2 h])],
    "Location"->Function[target,First[p/.Solve[h==target,p]]]|>];

(* The moment Integrate[rho^(a-1) Delta(rho singles, rho pairs), {rho,0,Infinity}]
   of a pair whose points meet at the origin: the pole at a + h = 0 of Y_rs^h,
   with its factor apart, and zero at P. *)
celestialRemainderMoment[kernel_,a_,limits_List] := With[{data=celestialRemainderLimits[kernel,limits]},
  If[data===None,None,With[{at=data["Location"][-a]},
    <|"Value"->(data["Kappa"]/.data["Parameter"]->at) kernel[[6,1]]^(-a),"Conditions"->{},
      "Factor"->(1/(data["Parameter"]-at)-1/(data["Point"]-at))/data["Slope"]|>]]];

(* The integral of F Delta at the declared ordered limits, or None. The cubes
   are integrated in the Laurent steps through one order more than declared,
   and one more again where the plane wave of the pair residue has its pole
   Gamma[d/2-1]; w is the square of the Fourier vector. *)
celestialRemainderValue[records_List,kernel_CelestialFourierRemainder,limits_List] := Module[
  {data=celestialRemainderLimits[kernel,limits],live=Select[records,#["Prefactor"]=!=0&],p,point,d=kernel[[1]],chart,steps,base,power,cubes,value},
  If[data===None || live==={},Return[None]];
  p=data["Parameter"];point=data["Point"];
  power=DeleteDuplicates[Lookup[live,"Power"]];
  If[Length[power]=!=1,Return[None]];
  (* a base with the common denominator of the ratios out: a zero of a color
     factor on the physical relation of the Casimirs must not be a 0/0 *)
  base=First[live]["Prefactor"];
  base=Cancel[base/(PolynomialLCM@@(Denominator[Together[Simplify[#["Prefactor"]/base]]]&/@live))];
  cubes=celestialRemainderResidues[live,d,base];
  If[cubes===None,Return[None]];
  steps=Select[celestialRaisedLimits[limits],#["Operation"]==="Laurent"&];
  chart=2 Pi^(1/2-d/2) Gamma[(d-1)/2]/(8 4^((d-3)/2));
  value=Function[{residue,at},(base data["Kappa"]/.p->at) chart residue (1/(p-at)-1/(point-at))];
  With[{overall=eulerCubeIntegrate[cubes["Two"],steps]+eulerCubeIntegrate[cubes["Three"],steps],
      collapsed=eulerCubeIntegrate[cubes["Pair"],Select[celestialRaisedLimits[celestialRaisedLimits[limits]],#["Operation"]==="Laurent"&]]},
    If[!FreeQ[{overall,collapsed},None],Return[None]];
    value[Pi^(d/2) Gamma[2-d/2] overall,data["Location"][-(First[power]+1)/2]]+
      value[celestialPlaneWave[1,d,kernel[[2]]] collapsed,data["Location"][1-d/2]]]
];
