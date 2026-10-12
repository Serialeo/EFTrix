(* Euler-type integrals over the unit cube (stage 06),
     Integrate[c N(x) Prod_j P_j(x)^e_j, x in [0, 1]^n],
   N and P_j polynomials, the exponents e_j linear in the regulators. A
   term is <|"Variables", "Coefficient", "Numerator", "Factors" -> {{P, e}..}|>.

   Factorization: x_i and 1 - x_i factors are the monomials at the two ends
   of x_i; every other factor (a unit) has no zero inside the cube and
   vanishes on its boundary only on faces x_S = v_S on which it vanishes
   identically, decided exactly.

   Resolution in the original variables: at a face where units vanish, the
   coupled directions w of a resolution of those units in the coordinates
   of S (the others parameters) carry the scaling exponents |w| + d_w of
   the integrand; where
   one depends on the regulators and is not positive at the point of the
   ordered limits, integration by parts along the Euler field of w
   (Panzer's analytic regularization)
   writes the integral with the exact pole 1/(|w| + d_w) as face integrals
   plus integrals lower along w. It keeps every polynomial and shifts only
   exponents, so the letters stay those of the original variables. A split
   by 1 = y + (1 - y) first gives the far side of a coordinate the margin
   the step takes from it.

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
  eulerResolutionRays,eulerChecks,eulerDivergence,eulerEndShift,eulerParts,eulerMerge,eulerNumeratorFactors,eulerMergeFactors,
  eulerResolve,eulerFoldKernel,eulerExponentInteger,eulerPolynomialSum,eulerFamilies,eulerCommonOrder];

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

(* A term with the exponent of the end of x_i at v_i (near) or at 1 - v_i
   (far) raised by k. *)
eulerEndShift[t_Association,i_Integer,v_List,side_,k_] := With[{key=If[(v[[i]]===0)===(side==="Near"),"Low","High"]},
  ReplacePart[t,{key,Key[t["Variables"][[i]]]}->Expand[t[key][t["Variables"][[i]]]+k]]];

(* Integration by parts along the Euler field D = Sum[w_i (x_i - v_i) d_i]:
   with F = |w| + d_w the exponent of the lowest part,
     F Integrate[f] = Sum[w_i Integrate[f at x_i = 1 - v_i]] - Integrate[(D - d_w) f],
   the boundary at x_i = v_i vanishing by analytic continuation and the one
   at 1 - v_i with a far monomial of symbolic or positive exponent too.
   The terms of (D - d_w) f have |w| + d_w higher by at least one and no
   lower exponent at the faces with x_i = v_i wherever w_i > 0; they keep
   the polynomials and shift their exponents. Interior terms and raw face
   terms. The numerator is a product of factors f_k^m_k; by the Leibniz rule
     (D - d_w) prod f_k^m_k = Sum[m_k (prod f^m / f_k) (D f_k - d_w(f_k) f_k)],
   one product for each numerator factor. The endpoint and unit powers
   form one common kernel; its logarithmic derivative is kept together,
   multiplying the unchanged numerator by a single polynomial factor. *)
eulerParts[t_Association,{v_List,w_List},degree_,f0_] := Module[
  {x=t["Variables"],c=t["Coefficient"],nf=t["NumeratorFactors"],n,field,parts,records,interior,faces,
   bases,fused,child,units},
  field[p_] := Expand[Sum[w[[i]] (x[[i]]-v[[i]]) D[p,x[[i]]],{i,Length[x]}]];
  n=Times@@(Power@@@nf);
  parts=Reap[
    Do[If[w[[i]]>0,With[{far=If[v[[i]]===0,t["High"],t["Low"]][x[[i]]],at=1-v[[i]]},
        If[far=!=0,Sow[{"End",i,If[v[[i]]===0,1-x[[i]],x[[i]]],
          w[[i]] far If[v[[i]]===0,x[[i]],1-x[[i]]]},"Power"]];
        Which[
          far===0,Sow[<|"Variables"->Delete[x,i],"Coefficient"->c w[[i]]/f0,"Numerator"->(n/.x[[i]]->at),
            "Factors"->Join[{#[[1]]/.x[[i]]->at,#[[2]]}&/@t["Units"],
              {#,t["Low"][#]}&/@Delete[x,i],{1-#,t["High"][#]}&/@Delete[x,i]]|>,"Faces"],
          NumericQ[far] && far<0,Throw[None,eulerIntegrate]]]],
      {i,Length[x]}];
    Do[With[{g=Expand[field[t["Units"][[j,1]]]-degree[t["Units"][[j,1]],v,w] t["Units"][[j,1]]]},
        If[g=!=0,Sow[{"Unit",j,t["Units"][[j,1]],-t["Units"][[j,2]] g},"Power"]]],
      {j,Length[t["Units"]]}];
    Do[With[{g=Expand[field[nf[[k,1]]]-degree[nf[[k,1]],v,w] nf[[k,1]]]},
        If[g=!=0,Sow[<|t,"Coefficient"->-c nf[[k,2]]/f0,
          "NumeratorFactors"->eulerMergeFactors[Append[ReplacePart[nf,{k,2}->nf[[k,2]]-1],{g,1}]]|>,"Interior"]]],
      {k,Length[nf]}],{"Power","Interior","Faces"}][[2]];
  records=Join@@parts[[1]];interior=Join@@parts[[2]];faces=Join@@parts[[3]];
  (* The logarithmic derivative of the whole power kernel is one rational
     factor. Only its small denominator bases enter the common numerator;
     the original, potentially large numerator remains a separate product. *)
  If[records=!={},
    bases=records[[All,3]];
    fused=Expand[Sum[records[[j,4]] Times@@Delete[bases,j],{j,Length[records]}]];
    If[fused=!=0,
      child=t;units=t["Units"];
      Scan[Function[r,If[First[r]==="End",child=eulerEndShift[child,r[[2]],v,"Far",-1],
        units[[r[[2]],2]]=Expand[units[[r[[2]],2]]-1]]],records];
      interior=Append[interior,<|child,"Coefficient"->c/f0,"Units"->units,
        "NumeratorFactors"->eulerMergeFactors[Append[nf,{fused,1}]]|>]]];
  {interior,faces}
];

(* A numerator as {coefficient free of the variables, factors {f, m}}; equal
   factors are combined and factors of power 0 dropped. *)
eulerNumeratorFactors[n_,x_List] := With[{fs=If[Head[n]===Times,List@@n,{n}]},
  {Times@@Select[fs,FreeQ[#,Alternatives@@x]&],
   eulerMergeFactors[Replace[Select[fs,!FreeQ[#,Alternatives@@x]&],{Power[b_,k_Integer?Positive]:>{b,k},b_:>{b,1}},{1}]]}];
eulerMergeFactors[factors_List] := Sort@Select[List@@@Normal@Merge[Rule@@@factors,Total],#[[2]]=!=0&];

(* Absorb an explicit numerator factor equal to an endpoint or unit base,
   including its integer sign, before it creates another derivative branch. *)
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

(* Terms of one shape merged: their coefficients go into the numerator.
   Keep its products intact; endpoint and regulator expansion below act on
   the sum directly, without expanding in the integration variables and
   putting every resulting coefficient over a common denominator. *)
eulerMerge[terms_List] :=
  Select[Values@GroupBy[terms,{#["Variables"],Lookup[#["Low"],#["Variables"]],Lookup[#["High"],#["Variables"]],#["Units"]}&,Function[g,If[Length[g]===1,First[g],
    <|First[g],"Coefficient"->1,"Numerator"->Total[#["Coefficient"] #["Numerator"]&/@g]|>]]],
    #["Numerator"]=!=0&];

(* Integration by parts, after a split by 1 = y_i + (1 - y_i) when the far
   side of x_i has a ray of a singular face with too little margin for
   the fall of at most w'_i there, until every coupled ray converges at
   the point. Coordinate rays are left to exact endpoint subtraction in
   eulerExpand, including those meeting singular faces:
   the terms of the same variables and the raw face terms. While resolving,
   numerators are factor lists. A term is its shape and numerator factors;
   its parts are linear in its coefficient, so every distinct term is
   resolved once, with coefficient 1, into its children and their
   coefficient ratios, and the coefficients are then carried from the root
   through these terms in an order in which every term follows all terms
   that produce it. A term among its own descendants is not of this form.
   The resolved terms of one shape are merged at the end. *)
eulerResolve[root_Association,allChecks_List,val0_] := Module[
  {checks=SortBy[Select[allChecks,Count[#[[2]],_?Positive]>1&],{-Count[#[[2]],_?Positive],-Total[#[[2]]]}&],cache=<||>,degrees=<||>,exponents,degree,count=0,
   ids=<||>,id,state=<||>,edges=<||>,faceEdges=<||>,done=<||>,closed=<||>,expand,first,coefficients,c,parts},
  (* the exponents of a polynomial at a face, expanded once for every
     direction there and every term that keeps the polynomial; the w-degree
     of its lowest part is their lowest w-weight, also cached for each ray *)
  exponents[p_,v_] := Lookup[cache,Key[{p,v}],
    cache[{p,v}]=CoefficientRules[eulerLocal[p,root["Variables"],v],root["Variables"]][[All,1]]];
  degree[p_,v_,w_] := Lookup[degrees,Key[{p,v,w}],degrees[{p,v,w}]=Min[w.#&/@exponents[p,v]]];
  id[t_] := With[{key={Lookup[t["Low"],t["Variables"]],Lookup[t["High"],t["Variables"]],t["Units"],t["NumeratorFactors"]}},Lookup[ids,Key[key],ids[key]=Length[ids]+1]];
  (* a term of coefficient 1, numbered k: its children {k', ratio} and its
     face terms *)
  expand[t_,k_] := Which[
    Lookup[state,k,None]==="Open",Throw[None,eulerIntegrate],
    KeyExistsQ[state,k],Null,
    True,
    state[k]="Open";
    If[++count>20000,Throw[None,eulerIntegrate]];
    Module[{f,regulated,check,tight,children={}},
      f=eulerDivergence[t,#,degree]&/@checks;
      regulated=!FreeQ[#,_Symbol]&/@f;
      check=SelectFirst[Range[Length[checks]],regulated[[#]] && val0[f[[#]]]<=0&,None];
      If[check===None,done[k]=t,
        With[{v=checks[[check,1]],w=checks[[check,2]]},
          tight=SelectFirst[Flatten@Position[w,_?Positive],Function[i,AnyTrue[Range[Length[checks]],
            regulated[[#]] && checks[[#,1,i]]=!=v[[i]] && checks[[#,2,i]]>0 && val0[f[[#]]]-checks[[#,2,i]]<=0&]],None];
          If[tight=!=None,
            children={eulerEndShift[t,tight,v,"Near",1],eulerEndShift[t,tight,v,"Far",1]},
            parts=eulerParts[t,checks[[check]],degree,f[[check]]];
            children=parts[[1]];faceEdges[k]=parts[[2]]]]];
      children=eulerFoldKernel/@children;
      edges[k]={id[#],#["Coefficient"]}&/@children;
      MapThread[expand[<|#1,"Coefficient"->1|>,#2[[1]]]&,{children,edges[k]}]];
    state[k]="Closed";closed[Length[closed]+1]=k];
  first=With[{split=eulerNumeratorFactors[root["Numerator"],root["Variables"]]},
    {<|KeyDrop[root,"Numerator"],"Coefficient"->1,"NumeratorFactors"->split[[2]]|>,root["Coefficient"] split[[1]]}];
  With[{t=eulerFoldKernel[first[[1]]]},first={<|t,"Coefficient"->1|>,first[[2]] t["Coefficient"]}];
  Block[{$RecursionLimit=Infinity},expand[first[[1]],id[first[[1]]]]];
  (* coefficients in reverse order of completion: every term after all
     terms that produce it *)
  coefficients=<|id[first[[1]]]->{first[[2]]}|>;
  parts=Reap[Do[With[{k=closed[n]},
      c=Together[Total[Lookup[coefficients,k,{}]]];
      If[c=!=0,
        If[KeyExistsQ[done,k],
          Sow[<|KeyDrop[done[k],"NumeratorFactors"],"Coefficient"->c,"Numerator"->Times@@(Power@@@done[k]["NumeratorFactors"])|>,"Done"]];
        Scan[(coefficients[#[[1]]]=Append[Lookup[coefficients,#[[1]],{}],c #[[2]]])&,edges[k]];
        Scan[Sow[<|#,"Coefficient"->c #["Coefficient"]|>,"Faces"]&,Lookup[faceEdges,k,{}]]]],
    {n,Length[closed],1,-1}],{"Done","Faces"}][[2]];
  {eulerMerge[Join@@parts[[1]]],Join@@parts[[2]]}
];

ClearAll[eulerPowers,eulerExpression,eulerEndpointLeading,eulerEndpointValue,eulerExpand,eulerIrreducible,eulerReduce,eulerOrderSearch,eulerCoefficientSeries,eulerLeaf,eulerZeroTreeQ,eulerResolved,eulerLimitPoint,eulerTruncation,
  eulerTermValue,eulerIntegrate];

(* Exponents in expanded form, so that a power whose exponent vanishes is 1. *)
eulerPowers[e_] := e//.Power[q_,p_]/;!NumericQ[p] && p=!=Expand[p]:>Power[q,Expand[p]];

(* The integrand of a factorized term without the monomials at the ends;
   exponents in expanded form, so that powers of a base combine. *)
eulerExpression[f_Association] := f["Coefficient"] f["Numerator"] Times@@(#[[1]]^Expand[#[[2]]]&/@f["Units"]);

(* The lowest local layers at an endpoint: {order at the limit point,
   association of full symbolic exponents to coefficients}. Polynomial
   orders keep the complete parameter coefficients. Products add exponents;
   sums keep every layer of the lowest order. Omitted layers have strictly
   higher order, even when retained coefficients cancel. For a power, the
   base is polynomial, so its order is exact, also for negative exponents. *)
eulerEndpointLeading[e_,v_,at_,val0_] := Module[{z,r,m,a,b,rows,layers},Which[
  e===0,{Infinity,<||>},
  FreeQ[e,v],{0,<|0->e|>},
  Head[e]===Times,
    rows=eulerEndpointLeading[#,v,at,val0]&/@(List@@e);
    layers=Fold[Function[{s,t},Merge[Flatten[Outer[
      Function[{p,q},Expand[First[p]+First[q]]->Last[p] Last[q]],Normal[s],Normal[t],1]],Total]],
      <|0->1|>,rows[[All,2]]];
    {Total[rows[[All,1]]],layers},
  PolynomialQ[e,v],
    z=Unique["endpoint"];
    r=CoefficientRules[Expand[e/.v->If[at===0,z,1-z]],{z}];
    m=Min[First[First[#]]&/@r];{m,<|m->Lookup[Association[r],Key[{m}]]|>},
  Head[e]===Power && PolynomialQ[e[[1]],v] && FreeQ[e[[2]],v],
    a=e[[2]];b=eulerEndpointLeading[e[[1]],v,at,val0];m=First@Keys[b[[2]]];
    {val0[a] b[[1]],<|Expand[m a]->First[Values[b[[2]]]]^a|>},
  Head[e]===Plus,
    rows=eulerEndpointLeading[#,v,at,val0]&/@(List@@e);m=Min[rows[[All,1]]];
    {m,Merge[Last/@Select[rows,First[#]===m&],Total]},
  True,Throw[None,eulerIntegrate]]];

(* A Taylor endpoint value in a neighborhood of the ordered-limit point.
   Combine local powers before taking the endpoint: a vanishing polynomial
   can cancel a singular factor. An exponent that only vanishes at the
   parameter point is not a constant layer; its endpoint pole cannot be
   discarded by assigning a value to 0 raised to that symbolic exponent. *)
eulerEndpointValue[e_,v_,at_,val0_] := With[{r=eulerEndpointLeading[e,v,at,val0]},Which[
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
eulerExpand[0,___] := {};
eulerExpand[g_,{},leaf_List,low_Association,high_Association,val0_] := {{1,g,leaf}};
eulerExpand[g_,x_List,leaf_List,low_Association,high_Association,val0_] := Module[
  {v=First[x],rest=Rest[x],a=Expand[low[First[x]]],b=Expand[high[First[x]]],n0,n1,c,d,full,out={}},
  n0=If[!NumericQ[a] && val0[a]<=-1,Floor[-1-val0[a]]+1,0];
  n1=If[!NumericQ[b] && val0[b]<=-1,Floor[-1-val0[b]]+1,0];
  full=v^a (1-v)^b g;
  If[n0===0 && n1===0,Return[eulerExpand[full,rest,Append[leaf,v],low,high,val0]]];
  c=Table[eulerEndpointValue[eulerPowers[D[(1-v)^b g,{v,k}]/k!],v,0,val0],{k,0,n0-1}];
  d=Table[eulerEndpointValue[eulerPowers[(-1)^k D[v^a g,{v,k}]/k!],v,1,val0],{k,0,n1-1}];
  Do[out=Join[out,{#[[1]]/(a+k+1),#[[2]],#[[3]]}&/@eulerExpand[c[[k+1]],rest,leaf,low,high,val0]],{k,0,n0-1}];
  Do[out=Join[out,{#[[1]]/(b+k+1),#[[2]],#[[3]]}&/@eulerExpand[d[[k+1]],rest,leaf,low,high,val0]],{k,0,n1-1}];
  Join[out,eulerExpand[full-v^a Sum[c[[k+1]] v^k,{k,0,n0-1}]-(1-v)^b Sum[d[[k+1]] (1-v)^k,{k,0,n1-1}],
    rest,Append[leaf,v],low,high,val0]]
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
  coeffs=CoefficientList[#,v]&/@Lookup[groups,True,{}];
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

(* The leaf integral of c h over the leaf variables, c the factor free of
   them, expanded jointly in the regulators of the ordered limits through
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
  {lambda,laurent,fixed,deviations,scale,order,series,exp,lead,sc,sh,regulators,split,back,contributesQ,integrate,integrated},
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
          rest (1+Sum[(lambda l)^j/j!,{j,1,n-If[Head[rest]===SeriesData,rest[[4]]/rest[[6]],0]}])+O[lambda]^(n+1)]]]],terms]];
    If[Head[s]===SeriesData,s,SeriesData[lambda,0,{s},0,n+1,1]]];
  lead[s_] := If[s[[3]]==={},s[[5]],s[[4]]];
  sh=series[h,order-lead[series[c,order]]];
  sc=series[c,order-lead[sh]];
  integrate[e_,order1_] := Fold[Function[{acc,v},Module[{r=mplIntegrate01[acc,v]},
      If[r===$Failed,Throw[None,integrate]];
      If[v===Last[order1],r,With[{next=order1[[First@FirstPosition[order1,v]+1]]},
        With[{fib=mplFibrate[r,next]},If[fib===None,Throw[None,integrate],fib]]]]]],e,order1];
  (* a coefficient as {regulator factor, part in the leaf variables}: the
     parts are integrated with numeric coefficients, each once *)
  regulators=Alternatives@@Join[deviations,Map[Lookup[#,"Coordinate",#["Parameter"]]&,laurent]];
  split[e_] := Normal@GroupBy[If[Head[#]===Plus,List@@#,{#}]&[Expand[e,regulators]],
    With[{factors=If[Head[#]===Times,List@@#,{#}]},Times@@Select[factors,!FreeQ[#,regulators] && FreeQ[#,Alternatives@@leaf]&]]&,
    Total[Function[t,t/(Times@@Select[If[Head[t]===Times,List@@t,{t}],!FreeQ[#,regulators] && FreeQ[#,Alternatives@@leaf]&])]/@#]&];
  (* back to the regulators *)
  back[e_] := e/.lambda->1/.MapThread[#2->#1["Parameter"]-#1["Point"]&,{fixed,deviations}]/.
    Map[If[KeyExistsQ[#,"Relation"],#["Coordinate"]->(#["Coordinate"]/.Solve[#["Relation"]==#["Parameter"],#["Coordinate"]][[1]]),
      Nothing]&,laurent];
  (* a part with regulator factor kappa in the coefficient of lambda^k
     contributes when the ordered limits of c kappa, the coefficient steps
     taking the zeroth power, are not zero *)
  contributesQ[kappa_,k_] := Module[{e=back[Normal[sc+O[lambda]^(order-k+1)] lambda^k kappa],tree},
    Do[e=SeriesCoefficient[e,{step["Parameter"],step["Point"],0}],{step,Select[steps,#["Operation"]==="Coefficient"&]}];
    tree=orderedLimitExpansion[e,Select[steps,#["Operation"]=!="Coefficient"&]];
    FailureQ[tree] || !eulerZeroTreeQ[tree]];
  (* the first order in which every contributing part integrates *)
  If[leaf=!={},
    integrated=search[Function[o,Catch[Module[{cache=<||>},MapIndexed[Function[{e,k},Total[Map[Function[part,
        If[contributesQ[part[[1]],sh[[4]]+First[k]-1],
          part[[1]] Lookup[cache,Key[part[[2]]],cache[part[[2]]]=integrate[part[[2]],o]],0]],split[e]]]],sh[[3]]]],integrate]]];
    If[integrated===None,Throw[None,eulerLeaf]];
    sh[[3]]=integrated];
  back[Normal[sc sh]]
],eulerLeaf];

(* An ordered-limit tree with no nonzero leaf. *)
eulerZeroTreeQ[tree_] := Which[
  AssociationQ[tree] && tree["Operation"]==="Laurent",AllTrue[Values[tree["Coefficients"]],eulerZeroTreeQ],
  AssociationQ[tree] && tree["Operation"]==="PrincipalParts",
    AllTrue[Lookup[tree["Poles"],"Residue",{}],eulerZeroTreeQ] && eulerZeroTreeQ[tree["Remainder"]],
  True,TrueQ[Simplify[tree==0]]];

(* The integral of a factorized term through the declared ordered limits:
   resolution, endpoint expansion of the resolved terms, leaf integrals and
   the face terms' integrals. *)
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
  Total[Map[Function[t,Total[leaf[f["Coefficient"] #[[1]],#[[2]],#[[3]]]&/@
      eulerExpand[eulerExpression[t],x,{},t["Low"],t["High"],val0]]],resolved[[1]]]]+
    Total[eulerTermValue[<|#,"Coefficient"->f["Coefficient"] #["Coefficient"]|>,steps,val0]&/@resolved[[2]]]
];

(* A term with a zero coefficient or numerator is zero; any other term is
   factorized and resolved. *)
eulerTermValue[t_Association,steps_List,val0_] := If[t["Coefficient"]===0 || t["Numerator"]===0,0,
  eulerResolved[eulerFactorize[t],steps,val0]];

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
  "Each Euler integral is resolved exactly at its end faces and singular faces; the integrand that remains, with its exact prefactors, is expanded jointly in the coordinates of the Laurent steps and the deviations of the other parameters from their points through the declared Laurent orders under the integral; terms of higher joint order, and parts whose ordered limits vanish, are omitted.",
  "Constants"->"Multiple polylogarithms mplG[w, 1] with a letter a in (0, 1) are taken at a - I 0."|>;

(* The integral of a sum through the declared ordered limits. Combine
   integer shifts of a common power kernel before any integration by parts;
   None when the input is not of this form. *)
eulerIntegrate[terms_List,steps_List] := Catch[Module[{point=eulerLimitPoint[steps],val0,roots},
  val0[e_] := With[{v=Together[e/.point]},If[NumericQ[v] && Im[v]==0,v,Throw[None,eulerIntegrate]]];
  roots=eulerFactorize/@Select[terms,#["Coefficient"]=!=0 && #["Numerator"]=!=0&];
  Total[eulerResolved[#,steps,val0]&/@eulerFamilies[roots]]
],eulerIntegrate];
