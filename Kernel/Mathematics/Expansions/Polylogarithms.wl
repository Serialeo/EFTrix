(* Multiple polylogarithms of one variable,
     G(0^n; x) = Log[x]^n/n!,  G(a, w; x) = Integrate[G(w; t)/(t - a), {t, 0, x}],
   written mplG[w, x], with letters free of x. Products are shuffles. The
   primitive from 0 of a rational function of x whose denominator factors
   into linear factors, times an MPL of x, is again such a combination;
   every boundary value is the finite part of the asymptotic expansion at
   that endpoint (the coefficient of the zeroth power with Log -> 0), so the
   integral over (0, 1) of a convergent integrand is the difference of the
   finite parts of its primitive. Values at 1 with letters depending on
   another variable y become MPLs of y by the total differential
     dG(a_1..a_n; a_0) = Sum[G(.. a_i omitted ..)(dlog(a_(i-1) - a_i) - dlog(a_(i+1) - a_i))],
   a_0 = 1, a_(n+1) = 0, integrated from a base point 0 or 1 of y at which
   no letter tends to 0 or the first letter to 1 (a letter tending to
   infinity removes its word); otherwise None. Values with letters 0 and 1
   are multiple zeta values
     zeta(s1,..,sk) = Sum[1/(n1^s1 .. nk^sk), n1 > .. > nk > 0],
   G(0^(s1-1) 1 .. 0^(sk-1) 1; 1) = (-1)^k zeta(s1,..,sk),
   reduced to products of single zeta values by the finite double shuffle
   and Hoffman relations, which give them all up to weight 7. *)
ClearAll[mplShuffle,mplNormal,mplSeries0,mplPowerLogIntegral,mplFinite0,mplSeries1,mplFinite1,mplValue1,
  mplRegularValue,mplPrimitive,mplIntegrate01,mplLinearFactors,mplFibrate,mplFibrateWord,mplConstant,
  mplComposition,mplCompositionWord,mplStuffle,mplHoffman,mplMZVTable,mplMZVReduce];

mplG[{},_] := 1;

mplShuffle[{},v_List] := {v};
mplShuffle[u_List,{}] := {u};
mplShuffle[u_List,v_List] := mplShuffle[u,v] = Join[Prepend[#,First[u]]&/@mplShuffle[Rest[u],v],
  Prepend[#,First[v]]&/@mplShuffle[u,Rest[v]]];

(* Products of MPLs of x become sums of single MPLs; the logarithm of a
   linear function c + d x of x is Log[c] + G(-c/d; x), c the positive value
   at 0. *)
mplNormal[e_,x_Symbol] := Module[{f=Expand[e/.Log[p_]/;!FreeQ[p,x] && PolynomialQ[p,x] && Exponent[p,x]===1:>
    With[{c=p/.x->0,d=Coefficient[p,x]},If[c===0,Log[d]+mplG[{0},x],Log[c]+mplG[{-c/d},x]]]]},
  f=Expand[f/.Power[mplG[u_,x],n_Integer/;n>1]:>Total[mplG[#,x]&/@Nest[Join@@(mplShuffle[u,#]&/@#)&,{u},n-1]]];
  FixedPoint[Expand[#/.mplG[u_,x] mplG[v_,x]:>Total[mplG[#,x]&/@mplShuffle[u,v]]]&,f]];

(* Expansion of G(w; t) at t -> 0 to order t^n as a polynomial in t = mplT
   and l = mplL standing for Log[t]. *)
mplPowerLogIntegral[i_Integer,j_Integer] := mplT^i Sum[(-1)^(j-k) j!/k! mplL^k/i^(j-k+1),{k,0,j}];
mplSeries0[{},_Integer] := 1;
mplSeries0[w_List,n_Integer] := mplSeries0[w,n] = Module[{inner,terms,a=First[w]},
  If[DeleteDuplicates[w]==={0},Return[mplL^Length[w]/Length[w]!]];
  inner=mplSeries0[Rest[w],n];
  terms=Select[Flatten[Table[{i,j,Coefficient[Coefficient[inner,mplT,i],mplL,j]},{i,0,n},{j,0,Length[w]}],1],#[[3]]=!=0&];
  Expand@Total@Map[Function[term,Module[{i=term[[1]],j=term[[2]],c=term[[3]]},
    If[a===0,
      If[i===0,c mplL^(j+1)/(j+1),c mplPowerLogIntegral[i,j]],
      (* 1/(t - a) = -Sum[t^m/a^(m+1)] *)
      -c Total[Table[mplPowerLogIntegral[i+m+1,j]/a^(m+1),{m,0,n-i-1}]]]]],terms]
];

(* Finite part at x -> 0: each MPL is expanded to the order of the pole of
   its coefficient, and Log[x] -> 0. *)
mplFinite0[e_,x_Symbol] := Module[{f=mplNormal[e,x],groups},
  groups=GroupBy[If[Head[f]===Plus,List@@f,{f}],Cases[{#},mplG[w_,x]:>w,{0,Infinity}]&,Total[#]/.mplG[_,x]->1&];
  Total@KeyValueMap[Function[{words,r},Module[{order},
    order=Max[0,-Replace[Series[r,{x,0,0}],{s_SeriesData:>s[[4]],_->0}]];
    SeriesCoefficient[Series[(r/.x->mplT) (If[words==={},1,mplSeries0[First[words],order]]/.mplL->0),{mplT,0,0}],0]]],
    groups]
];

(* The value at 1, the finite part where the first letter is 1. *)
mplValue1[{}] := 1;
mplValue1[w_List] := mplValue1[w] = Module[{m,others},
  Which[
    DeleteDuplicates[w]==={0},0,
    First[w]===1,
      m=LengthWhile[w,#===1&];
      others=DeleteCases[mplShuffle[{1},Rest[w]],w];
      -Total[mplValue1/@others]/m,
    True,mplConstant[w]]
];

(* Expansion of G(w; x) at x -> 1 to order (1 - x)^n as a polynomial in
   s = mplS = 1 - x and m = mplM standing for Log[1 - x]:
   G(a, w; x) = G(a, w; 1) - Integrate[G(w; t)/(t - a), {t, x, 1}]. *)
mplSeries1[{},_Integer] := 1;
mplSeries1[w_List,n_Integer] := mplSeries1[w,n] = Module[{inner,terms,a=First[w],integral},
  inner=mplSeries1[Rest[w],n];
  terms=Select[Flatten[Table[{i,j,Coefficient[Coefficient[inner,mplS,i],mplM,j]},{i,0,n},{j,0,Length[w]}],1],#[[3]]=!=0&];
  (* Integrate[(1 - t)^p Log[1 - t]^j, {t, x, 1}] for p >= 0 *)
  integral[p_,j_] := mplPowerLogIntegral[p+1,j]/.{mplT->mplS,mplL->mplM};
  Expand[mplValue1[w]-Total@Map[Function[term,Module[{i=term[[1]],j=term[[2]],c=term[[3]]},
    If[a===1,
      (* 1/(t - 1) = -1/(1 - t) *)
      If[i===0,-c mplM^(j+1)/(j+1),-c integral[i-1,j]],
      c Total[Table[integral[i+m,j]/(1-a)^(m+1),{m,0,n-i}]]]]],terms]]
];

(* Finite part at x -> 1. *)
mplFinite1[e_,x_Symbol] := Module[{f=mplNormal[e,x],groups},
  groups=GroupBy[If[Head[f]===Plus,List@@f,{f}],Cases[{#},mplG[w_,x]:>w,{0,Infinity}]&,Total[#]/.mplG[_,x]->1&];
  Total@KeyValueMap[Function[{words,r},Module[{order},
    order=Max[0,-Replace[Series[r/.x->1-mplS,{mplS,0,0}],{s_SeriesData:>s[[4]],_->0}]];
    SeriesCoefficient[Series[(r/.x->1-mplS) (If[words==={},1,mplSeries1[First[words],order]]/.mplM->0),{mplS,0,0}],0]]],
    groups]
];

(* The primitive from 0 of a combination of rational functions of x, whose
   denominators factor into linear factors, times MPLs of x: the simple
   poles give MPLs of one more letter; the rest is integrated by parts. *)
mplPrimitive[e_,x_Symbol] := Module[{f=mplNormal[e,x],groups},
  groups=GroupBy[If[Head[f]===Plus,List@@f,{f}],Cases[{#},mplG[w_,x]:>w,{0,Infinity}]&,Total[#]/.mplG[_,x]->1&];
  Expand@Total@KeyValueMap[Function[{words,r},Module[{w=If[words==={},{},First[words]],parts,simple,rest,restPrimitive},
    parts=With[{a=Apart[Together[r],x]},If[Head[a]===Plus,List@@a,{a}]];
    simple=Select[parts,PolynomialQ[Denominator[#],x] && Exponent[Denominator[#],x]===1 && FreeQ[Numerator[#],x]&];
    rest=Total[Complement[parts,simple]];
    restPrimitive=If[rest===0,0,Integrate[rest,x]];
    If[!FreeQ[restPrimitive,(Log|ArcTan|RootSum)[a___]/;!FreeQ[{a},x]],Throw[$Failed,mplPrimitive]];
    Total[Map[Function[term,With[{den=Factor[Denominator[term]]},With[{root=x/.First@Solve[den==0,x]},
      Together[term (x-root)] mplG[Prepend[w,root],x]]]],simple]]+
    If[restPrimitive===0,0,
      If[w==={},restPrimitive-mplFinite0[restPrimitive,x],
        restPrimitive mplG[w,x]-mplFinite0[restPrimitive mplG[w,x],x]-
          mplPrimitive[restPrimitive/(x-First[w]) mplG[Rest[w],x],x]]]]],groups]
];

(* Integral over (0, 1) of a convergent combination. *)
mplIntegrate01[e_,x_Symbol] := With[{p=Catch[mplPrimitive[e,x],mplPrimitive]},
  If[p===$Failed,$Failed,Expand[mplFinite1[p,x]-mplFinite0[p,x]]]];

(* A value at 1 with letters 0 and 1 as multiple zeta values; any other
   value stays mplG[w, 1]. *)
mplComposition[w_List] := Length/@Split[w,#1===0&];
mplCompositionWord[s_List] := Flatten[Append[ConstantArray[0,#-1],1]&/@s];
mplConstant[w_List] := Which[
  !SubsetQ[{0,1},w],mplG[w,1],
  (* trailing zeros: H(u)H(0) = sum of shuffles, H(0; 1) = 0 *)
  Last[w]===0,With[{m=Length[w]-Length[w/.{a___,1,0..}:>{a,1}],others=DeleteCases[mplShuffle[Most[w],{0}],w]},
    -Total[mplValue1/@others]/m],
  True,(-1)^Count[w,1] mplMZVReduce[mplComposition[w]]];

mplStuffle[{},t_List] := {t};
mplStuffle[s_List,{}] := {s};
mplStuffle[s_List,t_List] := mplStuffle[s,t] = Join[Prepend[#,First[s]]&/@mplStuffle[Rest[s],t],
  Prepend[#,First[t]]&/@mplStuffle[s,Rest[t]],Prepend[#,First[s]+First[t]]&/@mplStuffle[Rest[s],Rest[t]]];
mplHoffman[s_List] := Total[Table[mplZ[ReplacePart[s,i->s[[i]]+1]],{i,Length[s]}]]-
  Total[Flatten[Table[mplZ[Join[Take[s,i-1],{s[[i]]-j,j+1},Drop[s,i]]],{i,Length[s]},{j,0,s[[i]]-2}]]];
mplMZVTable[n_Integer] := mplMZVTable[n] = Module[{admissible,unknowns,relations,solution,lower,lowerReduce},
  admissible[k_] := Select[Join@@Permutations/@IntegerPartitions[k],First[#]>=2&];
  unknowns=mplZ/@Select[admissible[n],Length[#]>=2&];
  lowerReduce[e_] := e/.mplZ[s_]:>mplMZVReduce[s];
  relations=Join[
    Flatten@Table[lowerReduce[mplZ[a]] lowerReduce[mplZ[b]]-
        Total[mplZ[mplComposition[#]]&/@mplShuffle[mplCompositionWord[a],mplCompositionWord[b]]],
      {k,2,n-2},{a,admissible[k]},{b,admissible[n-k]}],
    Flatten@Table[lowerReduce[mplZ[a]] lowerReduce[mplZ[b]]-Total[mplZ/@mplStuffle[a,b]],
      {k,2,n-2},{a,admissible[k]},{b,admissible[n-k]}],
    mplHoffman/@admissible[n-1]];
  relations=Expand[relations/.mplZ[{m_}]:>Zeta[m]];
  solution=Quiet@Solve[Thread[relations==0],unknowns];
  Association[First[solution]/.Rule[mplZ[s_],v_]:>Rule[s,Expand[v]]]
];
mplMZVReduce[{m_Integer}] := Zeta[m];
mplMZVReduce[s_List] := Lookup[mplMZVTable[Total[s]],Key[s]];

(* The dlog of a rational function of y as {multiplicity, root} pairs of its
   linear factors; None when a factor is not linear in y. *)
mplLinearFactors[d_,y_Symbol] := Module[{p=Together[d],factors},
  factors=Join[FactorList[Numerator[p]],{#[[1]],-#[[2]]}&/@FactorList[Denominator[p]]];
  factors=Select[factors,!FreeQ[#[[1]],y]&];
  If[!AllTrue[factors,PolynomialQ[#[[1]],y] && Exponent[#[[1]],y]===1&],Return[None]];
  {#[[2]],Together[-(#[[1]]/.y->0)/Coefficient[#[[1]],y]]}&/@factors
];

(* G(w(y); 1) as MPLs of y with letters free of y, from a base point 0 or 1
   of y; Throw[None] when neither base point is regular. *)
mplFibrateWord[w_List,y_Symbol] := mplFibrateWord[w,y] = Module[{n=Length[w],limit,base,start,terms,integrate},
  If[FreeQ[w,y],Return[mplValue1[w]]];
  limit[a_,y0_] := Module[{s=Series[a,{y,y0,0}]},
    Which[FreeQ[a,y],a,Head[s]=!=SeriesData,s,s[[4]]<0,Infinity,s[[4]]>0,0,True,SeriesCoefficient[s,0]]];
  base=SelectFirst[{0,1},Function[y0,Module[{l=limit[#,y0]&/@w},
    AllTrue[Range[n],Function[i,l[[i]]===Infinity || FreeQ[w[[i]],y] ||
      (l[[i]]=!=0 && (i>1 || Together[l[[i]]-1]=!=0))]]]],None];
  If[base===None,Throw[None,mplFibrateWord]];
  start=With[{l=limit[#,base]&/@w},If[MemberQ[l,Infinity],0,mplValue1[l]]];
  (* {multiplicity, root, lower word}: +dlog(a_(i-1) - a_i) - dlog(a_(i+1) - a_i) *)
  terms=Flatten[Table[With[{d=If[side===-1,If[i===1,1,w[[i-1]]]-w[[i]],If[i===n,0,w[[i+1]]]-w[[i]]]},
      If[Together[d]===0 || FreeQ[d,y],Nothing,
        With[{factors=mplLinearFactors[d,y]},
          If[factors===None,Throw[None,mplFibrateWord]];
          {-side #[[1]],#[[2]],Delete[w,i]}&/@factors]]],{i,n},{side,{-1,1}}],2];
  (* Integrate[G(u; t)/(t - r), {t, base, y}] *)
  integrate[r_,u_List] := mplG[Prepend[u,r],y]-If[base===1,mplValue1[Prepend[u,r]],0];
  Expand[start+Total[Map[Function[term,With[{lower=mplNormal[mplFibrateWord[term[[3]],y],y]},
    term[[1]] Total[Map[Function[part,With[{u=Cases[{part},mplG[v_,y]:>v,{0,Infinity}]},
      (part/.mplG[_,y]->1) integrate[term[[2]],If[u==={},{},First[u]]]]],
      If[Head[lower]===Plus,List@@lower,{lower}]]]]],terms]]]
];

(* Every value at 1 whose letters depend on y as MPLs of y, or None. *)
mplFibrate[e_,y_Symbol] := Catch[e/.mplG[w_,1]/;!FreeQ[w,y]:>mplFibrateWord[w,y],mplFibrateWord];
