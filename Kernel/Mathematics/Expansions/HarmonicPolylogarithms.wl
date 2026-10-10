(* Harmonic polylogarithms of one variable on the alphabet {0, 1}:
     H(0^n; x) = Log[x]^n/n!,
     H(a, w; x) = Integrate[f_a(t) H(w; t), {t, 0, x}],  f_0 = 1/t, f_1 = 1/(1-t),
   written hplH[w, x]. Products are shuffles of the words. The primitive from
   0 of a rational function with poles at 0 and 1 times an HPL is again such
   a combination; every boundary value is the finite part of the asymptotic
   expansion at that endpoint (the coefficient of the zeroth power with
   Log[x] -> 0 at 0 and Log[1-x] -> 0 at 1), so the integral over (0,1) of a
   convergent integrand is the difference of the finite parts of its
   primitive. Values at 1 are multiple zeta values
     zeta(s1,..,sk) = Sum[1/(n1^s1 .. nk^sk), n1 > .. > nk > 0]
     = H(0^(s1-1) 1 .. 0^(sk-1) 1; 1),
   reduced to products of single zeta values by the finite double shuffle
   and Hoffman relations, which give them all up to weight 7. *)
ClearAll[hplShuffle,hplNormal,hplSeries0,hplPowerLogIntegral,hplFinite0,hplReflect,hplFinite1,hplValue1,
  hplComposition,hplCompositionWord,hplStuffle,hplHoffman,hplMZVTable,hplMZVReduce,
  hplPrimitiveTerm,hplPrimitive,hplIntegrate01];

hplShuffle[{},v_List] := {v};
hplShuffle[u_List,{}] := {u};
hplShuffle[u_List,v_List] := hplShuffle[u,v] = Join[Prepend[#,First[u]]&/@hplShuffle[Rest[u],v],
  Prepend[#,First[v]]&/@hplShuffle[u,Rest[v]]];

(* Products of HPLs of x become sums of single HPLs; Log[x] and Log[1-x]
   are HPLs of weight one. *)
hplNormal[e_,x_Symbol] := Module[{f=Expand[e/.{Log[x]->hplH[{0},x],Log[1-x]->-hplH[{1},x]}]},
  f=Expand[f/.Power[hplH[u_,x],n_Integer/;n>1]:>Total[hplH[#,x]&/@Nest[Join@@(hplShuffle[u,#]&/@#)&,{u},n-1]]];
  FixedPoint[Expand[#/.hplH[u_,x] hplH[v_,x]:>Total[hplH[#,x]&/@hplShuffle[u,v]]]&,f]];

(* Expansion of H(w; t) at t -> 0 to order t^n, as a polynomial in t = hplT
   and l = hplL standing for Log[t]. *)
hplSeries0[{},_Integer] := 1;
hplSeries0[w_List,n_Integer] := hplSeries0[w,n] = Module[{inner,terms,t=hplT,l=hplL},
  If[DeleteDuplicates[w]==={0},Return[l^Length[w]/Length[w]!]];
  inner=hplSeries0[Rest[w],n];
  (* integrate s^i l^j against f_a(s) from 0 with the finite part at 0 *)
  terms=Flatten[Table[{i,j,Coefficient[Coefficient[inner,t,i],l,j]},{i,0,n},{j,0,Length[w]}],1];
  terms=Select[terms,#[[3]]=!=0&];
  Expand@Total@Map[Function[term,Module[{i=term[[1]],j=term[[2]],c=term[[3]]},
    If[First[w]===0,
      If[i===0,c l^(j+1)/(j+1),c hplPowerLogIntegral[i,j,t,l]],
      c Total[Table[hplPowerLogIntegral[i+m+1,j,t,l],{m,0,n-i-1}]]]]],terms]
];
(* Integrate[s^(i-1) Log[s]^j, {s, 0, t}] for i >= 1. *)
hplPowerLogIntegral[i_Integer,j_Integer,t_,l_] := t^i Sum[(-1)^(j-k) j!/k! l^k/i^(j-k+1),{k,0,j}];

(* Finite part at x -> 0 of a combination of rational functions of x times
   HPLs of x: each HPL is expanded to the order of the pole of its
   coefficient, and Log[x] -> 0. *)
hplFinite0[e_,x_Symbol] := Module[{f=hplNormal[e,x],groups},
  groups=GroupBy[If[Head[f]===Plus,List@@f,{f}],Cases[{#},hplH[w_,x]:>w,{0,Infinity}]&,Total[#]/.hplH[_,x]->1&];
  Total@KeyValueMap[Function[{words,r},Module[{order},
    order=Max[0,-Replace[Series[r,{x,0,0}],{s_SeriesData:>s[[4]],_->0}]];
    SeriesCoefficient[Series[(r/.x->hplT) (If[words==={},1,hplSeries0[First[words],order]]/.hplL->0),{hplT,0,0}],0]]],
    groups]
];

(* H(w; x) as a combination of HPLs of y = 1 - x with finite-part values at
   1 as constants:
     H(a, w; x) = H(a, w; 1) - Integrate[f_(1-a)(s) H(w; 1 - s), {s, 0, 1 - x}]. *)
hplReflect[{}] := 1;
hplReflect[w_List] := hplReflect[w] = Module[{y=hplY,inner,parts,a=1-First[w]},
  inner=hplNormal[hplReflect[Rest[w]],y];
  parts=If[Head[inner]===Plus,List@@inner,{inner}];
  Expand[hplValue1[w]-Total[Map[If[FreeQ[#,hplH[_,y]],# hplH[{a},y],#/.hplH[u_,y]:>hplH[Prepend[u,a],y]]&,parts]]]
];

(* Finite part at x -> 1. *)
hplFinite1[e_,x_Symbol] := hplFinite0[hplNormal[e,x]/.hplH[w_,x]:>hplReflect[w]/.x->1-hplY,hplY];

(* Finite-part value at 1 as multiple zeta values reduced to single zetas. *)
hplValue1[{}] := 1;
hplValue1[w_List] := hplValue1[w] = Module[{m,others},
  Which[
    DeleteDuplicates[w]==={0},0,
    Last[w]===0,
      m=Length[w]-Length[w/.{a___,1,0..}:>{a,1}];
      others=DeleteCases[hplShuffle[Most[w],{0}],w];
      -Total[hplValue1/@others]/m,
    First[w]===1,
      m=LengthWhile[w,#===1&];
      others=DeleteCases[hplShuffle[{1},Rest[w]],w];
      -Total[hplValue1/@others]/m,
    True,hplMZVReduce[hplComposition[w]]]
];
hplComposition[w_List] := Length/@Split[w,#1===0&]/.{}->{};

(* Multiple zeta values of a composition in terms of single zeta values. *)
hplCompositionWord[s_List] := Flatten[Append[ConstantArray[0,#-1],1]&/@s];
hplStuffle[{},t_List] := {t};
hplStuffle[s_List,{}] := {s};
hplStuffle[s_List,t_List] := hplStuffle[s,t] = Join[Prepend[#,First[s]]&/@hplStuffle[Rest[s],t],
  Prepend[#,First[t]]&/@hplStuffle[s,Rest[t]],Prepend[#,First[s]+First[t]]&/@hplStuffle[Rest[s],Rest[t]]];
hplHoffman[s_List] := Total[Table[zmzv[ReplacePart[s,i->s[[i]]+1]],{i,Length[s]}]]-
  Total[Flatten[Table[zmzv[Join[Take[s,i-1],{s[[i]]-j,j+1},Drop[s,i]]],{i,Length[s]},{j,0,s[[i]]-2}]]];
hplMZVTable[n_Integer] := hplMZVTable[n] = Module[{admissible,unknowns,products,relations,solution,reduceLower},
  admissible=Select[Join@@Permutations/@IntegerPartitions[n],First[#]>=2&];
  unknowns=zmzv/@Select[admissible,Length[#]>=2&];
  (* products of lower weights are already reduced *)
  reduceLower[e_] := e/.zmzv[s_]:>If[Length[s]===1,Zeta[First[s]],hplMZVReduce[s]];
  relations=Join[
    Flatten@Table[With[{u=hplCompositionWord[a],v=hplCompositionWord[b]},
        reduceLower[zmzv[a]] reduceLower[zmzv[b]]-Total[zmzv[hplComposition[#]]&/@hplShuffle[u,v]]],
      {k,2,n-2},{a,Select[Join@@Permutations/@IntegerPartitions[k],First[#]>=2&]},
      {b,Select[Join@@Permutations/@IntegerPartitions[n-k],First[#]>=2&]}],
    Flatten@Table[reduceLower[zmzv[a]] reduceLower[zmzv[b]]-Total[zmzv/@hplStuffle[a,b]],
      {k,2,n-2},{a,Select[Join@@Permutations/@IntegerPartitions[k],First[#]>=2&]},
      {b,Select[Join@@Permutations/@IntegerPartitions[n-k],First[#]>=2&]}],
    hplHoffman/@Select[Join@@Permutations/@IntegerPartitions[n-1],First[#]>=2&]];
  relations=Expand[relations/.zmzv[{m_}]:>Zeta[m]];
  solution=Quiet@Solve[Thread[relations==0],unknowns];
  If[!MatchQ[solution,{{___Rule}}],Return[$Failed]];
  Association[First[solution]/.Rule[zmzv[s_],v_]:>Rule[s,Expand[v]]]
];
hplMZVReduce[{m_Integer}] := Zeta[m];
hplMZVReduce[s_List] := With[{table=hplMZVTable[Total[s]]},Lookup[table,Key[s],zmzv[s]]];

(* Primitive from 0, with finite parts at 0, of x^k H(w; x) (k integer) and
   of (1-x)^-k H(w; x) (k >= 1). *)
hplPrimitiveTerm["Power",k_Integer,{},x_] := If[k===-1,hplH[{0},x],x^(k+1)/(k+1)];
hplPrimitiveTerm["Pole1",1,w_List,x_] := hplH[Prepend[w,1],x];
hplPrimitiveTerm["Pole1",k_Integer,{},x_] /; k>=2 := ((1-x)^(1-k)-1)/(k-1);
hplPrimitiveTerm["Power",-1,w_List,x_] := hplH[Prepend[w,0],x];
hplPrimitiveTerm["Power",k_Integer,w_List,x_] /; k>=0 := x^(k+1)/(k+1) hplH[w,x]-1/(k+1)*
  If[First[w]===0,hplPrimitiveTerm["Power",k,Rest[w],x],
    -Total[Table[hplPrimitiveTerm["Power",j,Rest[w],x],{j,0,k}]]+hplPrimitiveTerm["Pole1",1,Rest[w],x]];
hplPrimitiveTerm["Power",k_Integer,w_List,x_] /; k<=-2 := Module[{t},
  x^(k+1)/(k+1) hplH[w,x]-hplFinite0[t^(k+1)/(k+1) hplH[w,t],t]-1/(k+1)*
    If[First[w]===0,hplPrimitiveTerm["Power",k,Rest[w],x],
      Total[Table[hplPrimitiveTerm["Power",j,Rest[w],x],{j,k+1,-1}]]+hplPrimitiveTerm["Pole1",1,Rest[w],x]]];
hplPrimitiveTerm["Pole1",k_Integer,w_List,x_] /; k>=2 := (1-x)^(1-k)/(k-1) hplH[w,x]-1/(k-1)*
  If[First[w]===0,hplPrimitiveTerm["Power",-1,Rest[w],x]+Total[Table[hplPrimitiveTerm["Pole1",j,Rest[w],x],{j,1,k-1}]],
    hplPrimitiveTerm["Pole1",k,Rest[w],x]];

(* The primitive from 0 of a combination of rational functions with poles at
   0 and 1 times HPLs of x. *)
hplPrimitive[e_,x_Symbol] := Module[{f=hplNormal[e,x],groups},
  groups=GroupBy[If[Head[f]===Plus,List@@f,{f}],Cases[{#},hplH[w_,x]:>w,{0,Infinity}]&,Total[#]/.hplH[_,x]->1&];
  Expand@Total@KeyValueMap[Function[{words,r},With[{w=If[words==={},{},First[words]]},
    Total[Map[Function[term,Module[{c,k},
      Which[
        FreeQ[term,x],term hplPrimitiveTerm["Power",0,w,x],
        PolynomialQ[term,x],c=Coefficient[term,x,Exponent[term,x]];k=Exponent[term,x];c hplPrimitiveTerm["Power",k,w,x],
        MatchQ[Factor[Denominator[term]],_. x^_.],k=-Exponent[Denominator[term],x];c=Together[term/x^k];
          c hplPrimitiveTerm["Power",k,w,x],
        True,k=Exponent[Denominator[term],x];c=Together[term (1-x)^k];
          If[!FreeQ[c,x],Throw[$Failed,hplPrimitive]];c hplPrimitiveTerm["Pole1",k,w,x]]]],
      With[{a=Apart[r,x]},If[Head[a]===Plus,List@@a,{a}]]]]]],groups]
];

(* Integral over (0, 1) of a convergent combination. *)
hplIntegrate01[e_,x_Symbol] := With[{p=Catch[hplPrimitive[e,x],hplPrimitive]},
  If[p===$Failed,$Failed,Expand[hplFinite1[p,x]-hplFinite0[p,x]]]];
