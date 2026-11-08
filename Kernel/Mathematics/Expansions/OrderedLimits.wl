(* Ordered limits of an exact value. A declared sequence of steps acts on an
   expansion tree whose leaves are exact expressions:

   Laurent  <|"Parameter"->p,"Coordinate"->c,"Relation"->r,"Point"->c0,"Order"->n|>
     p -> r(c) (p itself when no coordinate is declared), then the Laurent
     series in c about c0 up to (c-c0)^n, all other parameters fixed and
     generic. A leaf becomes a node of its exact coefficients. Under a
     Laurent node in a coordinate on which c0 depends, the coefficients are
     summed, expanded about the moving point, and each coefficient of that
     series is expanded again in the node's coordinate to the node's order;
     the parts of principal parts in p keep p, as under Limit.
   PrincipalParts  <|"Parameter"->p,"Point"->P|>
     the poles of a leaf in p that coincide with P when every later Laurent
     coordinate is at its point; at each such pole p_j the principal part
     sum_m r_m (p-p_j)^-m is taken with the other parameters fixed. The leaf
     becomes the list of these parts and the remainder.
   Limit  <|"Parameter"->p,"Point"->P|>
     the limit p -> P of the remainder of the principal parts in p (the
     parts keep p), including removable singularities of the remainder.
     Under a Laurent node in a coordinate on which P depends, the coefficients
     are substituted and the series is expanded again to the same order.

   Poles in p are found in Gamma and PolyGamma arguments and in denominators
   other than reciprocal Gamma functions;
   an expression whose dependence on p is of another form has undetermined
   poles, which is an error of this step. A regular factor RegularFactor[f]
   is holomorphic near the point of the ordered limits in every parameter
   and regulator: it has no poles there, and every series expands it by
   Taylor coefficients that are again regular factors, those of a regular
   integral RegularFactor[ScalarIntegral[...]] under the integral sign.
   Before a value is expanded, each distinct regular integral becomes an
   atom r[p1, p2, ...] of the step parameters it depends on
   (orderedLimitRegularAtoms); the expansion then holds only derivatives of
   atoms at points, the Taylor coefficients it needs
   (orderedLimitAtomIndices), which are integrated and substituted
   (orderedLimitAtomValues). The finished tree is written without the
   markers. Nodes are associations with an "Operation" key; everything else
   is a leaf. *)
ClearAll[RegularFactor,$orderedLimitSeriesCache,orderedLimitSubstitutions,orderedLimitMonomialParts,
  orderedLimitPowerSeries,orderedLimitIntegralSeries,orderedLimitFactorSeries,orderedLimitProductSeries,orderedLimitSeries,orderedLimitLaurent,orderedLimitPoles,orderedLimitPrincipal,
  orderedLimitApply,orderedLimitExpansion,orderedLimitRegularVariable,orderedLimitRegularAtom,orderedLimitRegularAtoms,orderedLimitAtomIndices,orderedLimitAtomValues,
  orderedLimitRealLog,orderedLimitRealForm];

RegularFactor::usage = "RegularFactor[f] is f, declared holomorphic near the point of the ordered limits in every parameter and regulator. RegularFactor[ScalarIntegral[...]] is a regular integral: the iterated endpoint finite part at that point, in which at each end of each integration variable the terms whose exponent is exactly -1 there, with any power of the logarithm, are dropped and every other power is continued. Ordered limits find no poles in a regular factor and expand it by its Taylor series.";
(* It is the identity, so a derivative through it is the derivative of f. *)
RegularFactor[x_?NumericQ] := x;
Derivative[1][RegularFactor][_] := 1;
Derivative[n_Integer/;n>1][RegularFactor][_] := 0;

(* The values the later Laurent steps give their parameters at their points. *)
orderedLimitSubstitutions[steps_List] := Map[Function[step,
  step["Parameter"]->(Lookup[step,"Relation",step["Parameter"]]/.Lookup[step,"Coordinate",step["Parameter"]]->step["Point"])],
  Select[steps,#["Operation"]==="Laurent"&]];

(* The monomials in reg of e as {monomial, coefficient} pairs, without
   expanding the factors free of reg: only sums and products that hold reg
   are distributed. *)
orderedLimitMonomialParts[e_,reg_,space_] := Module[{go,multiply},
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


(* The Laurent series of e in x through x^n over its expression tree: sums
   and products are combined as truncated series and never distributed; a
   power b^(e0 + x e1) with b free of x is b^e0 Sum[(x e1 Log[b])^j/j!];
   every other factor depending on x by its product series. Each node is
   expanded through the order its cofactors leave: lower bounds of the
   orders of the nodes give the order each node is needed through, the
   largest over its places. Kinds: 1 free of x, 2 sum, 3 product,
   4 nonnegative integer power, 5 power b^(e0 + x e1), 6 other. None when a
   factor has no Laurent series. *)
orderedLimitPowerSeries[e_,x_,n_Integer] := Catch[Module[{low=<||>,need=<||>,done=<||>,kind,lower,require,series,product},
  product[q_,m_] := With[{s=orderedLimitProductSeries[q,x,m]},If[s===None,Throw[None,orderedLimitPowerSeries],s]];
  kind[q_] := Which[FreeQ[q,x],1,Head[q]===Plus,2,Head[q]===Times,3,
    Head[q]===Power && IntegerQ[q[[2]]] && q[[2]]>=0,4,
    Head[q]===Power && FreeQ[q[[1]],x] && PolynomialQ[q[[2]],x] && Exponent[q[[2]],x]===1,5,
    True,6];
  (* the order of an other factor is that of its series *)
  lower[q_] := Lookup[low,Key[q],low[q]=Switch[kind[q],
    1,If[q===0,Infinity,0],
    2,Min[lower/@List@@q],
    3,Total[lower/@List@@q],
    4,q[[2]] lower[q[[1]]],
    5,0,
    6,Module[{m=n,s},
      While[True,s=product[q,m];If[s[[3]]=!={},Break[]];If[m>n+12,Throw[None,orderedLimitPowerSeries]];m+=4];
      s[[4]]/s[[6]]]]];
  require[q_,r_] := If[kind[q]=!=1 && r>Lookup[need,Key[q],-Infinity],need[q]=r;
    Switch[kind[q],
      2,Scan[require[#,r]&,List@@q],
      3,With[{fs=List@@q},With[{ls=lower/@fs},If[FreeQ[ls,Infinity],
        MapThread[require[#1,r-(Total[ls]-#2)]&,{fs,ls}]]]],
      4,If[q[[2]]>0 && lower[q[[1]]]=!=Infinity,require[q[[1]],r-(q[[2]]-1) lower[q[[1]]]]],
      _,Null]];
  (* a sum collects the coefficients of each power once *)
  series[q_] := If[kind[q]===1,q,Lookup[done,Key[q],done[q]=With[{r=Lookup[need,Key[q],n]},Switch[kind[q],
    2,Module[{parts=GroupBy[Join@@Map[If[Head[#]===SeriesData,
          Select[MapIndexed[Function[{c,i},{#[[4]]+First[i]-1,c}],#[[3]]],#[[1]]<=r && #[[2]]=!=0&],
          If[r>=0,{{0,#}},{}]]&,series/@List@@q],First->Last,Plus@@#&]},
      If[parts===<||>,SeriesData[x,0,{},r+1,r+1,1],
        With[{l=Min[Keys[parts]]},SeriesData[x,0,Table[Lookup[parts,k,0],{k,l,r}],l,r+1,1]]]],
    3,If[lower[q]===Infinity,0,Times@@(series/@List@@q)],
    4,series[q[[1]]]^q[[2]],
    5,With[{l=Coefficient[q[[2]],x] Log[q[[1]]]},
      q[[1]]^(q[[2]]/.x->0) (1+Sum[(x l)^j/j!,{j,1,Max[r,0]}])+SeriesData[x,0,{},r+1,r+1,1]],
    6,product[q,r]]]]];
  If[lower[e]===Infinity,Return[SeriesData[x,0,{},n+1,n+1,1],Module]];
  require[e,n];
  With[{s=series[e]},If[Head[s]===SeriesData,s,SeriesData[x,0,{s},0,n+1,1]]]
],orderedLimitPowerSeries];

(* The Taylor series of a regular integral about v = 0 through v^m, under
   the integral sign: the coefficients of its innermost integrand, each
   under the same integrations. *)
orderedLimitIntegralSeries[ScalarIntegral[x_,d_,b_,o_],v_,m_] := With[{s=If[Head[b]===ScalarIntegral,
    orderedLimitIntegralSeries[b,v,m],Replace[orderedLimitPowerSeries[b,v,m],None:>orderedLimitSeries[b,{v,0,m}]]]},
  If[Head[s]===SeriesData,ReplacePart[s,3->Map[If[#===0,0,ScalarIntegral[x,d,#,o]]&,s[[3]]]],s]];

(* The series of one factor about v = 0 through v^m. A regular factor has
   regular Taylor coefficients. *)
orderedLimitFactorSeries[RegularFactor[f_],v_,m_] := With[{s=If[Head[f]===ScalarIntegral,
    orderedLimitIntegralSeries[f,v,m],orderedLimitSeries[f,{v,0,m}]]},
  If[Head[s]===SeriesData,ReplacePart[s,3->Map[RegularFactor,s[[3]]]],s]];
orderedLimitFactorSeries[Power[f_RegularFactor,n_Integer?Positive],v_,m_] := orderedLimitFactorSeries[f,v,m]^n;
orderedLimitFactorSeries[f_,v_,m_] := If[Head[f]===Plus,orderedLimitSeries[f,{v,0,m}],Series[f,{v,0,m}]];

(* Laurent expansion of a product without passing its large polynomial
   factors to Series. If their lowest orders sum to p, the remaining
   meromorphic factors are needed only through n-p. When that expansion
   starts at q, a polynomial of order l is needed only through n-q-p+l.
   A zero polynomial factor already proves the product has no requested
   terms. None when the meromorphic factors have no Laurent series. *)
orderedLimitProductSeries[e_,v_,n_Integer] := Module[{fs,free,dep,groups,coeffs,indices,orders,p,s,q,pieces},
  If[e===0,Return[SeriesData[v,0,{},n+1,n+1,1]]];
  fs=If[Head[e]===Times,List@@e,{e}];
  free=Times@@Select[fs,FreeQ[#,v]&];dep=Select[fs,!FreeQ[#,v]&];
  groups=GroupBy[dep,PolynomialQ[#,v]&];
  (* Extract only the regulator monomials. The coefficients may be large
     polynomials in the integration variables and stay in product form. *)
  coeffs=Map[Function[poly,With[{terms=orderedLimitMonomialParts[poly,v,Except[v]]},
    If[terms==={},{0},Normal[SparseArray[({Exponent[First[#],v]+1}->Last[#]&)/@terms]]]]],Lookup[groups,True,{}]];
  indices=Function[cs,SelectFirst[Range[Length[cs]],cs[[#]]=!=0&,None]]/@coeffs;
  If[MemberQ[indices,None],Return[SeriesData[v,0,{},n+1,n+1,1]]];
  orders=indices-1;p=Total[orders];
  (* each meromorphic factor through the order the leading orders of the
     others leave, a sum term by term; the series of a factor is shared
     within an expansion ($orderedLimitSeriesCache). A factor without terms
     through its order has its leading order above it; it is expanded
     further through the order the others leave (they may have poles),
     until every leading order is known or their bounds exceed n - p. *)
  s=Module[{fs2=Lookup[groups,False,{}],series,orders,first,empty,low,total},
    series[f_,m_] := With[{compute=Function[orderedLimitFactorSeries[f,v,m]]},
      If[AssociationQ[$orderedLimitSeriesCache],
        Lookup[$orderedLimitSeriesCache,Key[{f,v,m}],$orderedLimitSeriesCache[{f,v,m}]=compute[]],compute[]]];
    orders=ConstantArray[n-p,Length[fs2]];
    While[True,
      first=MapThread[series,{fs2,orders}];
      If[!AllTrue[first,Head[#]===SeriesData&],Return[None,Module]];
      empty=#[[3]]==={}&/@first;
      low=MapThread[If[#1,#2+1,#3[[4]]/#3[[6]]]&,{empty,orders,first}];total=Total[low];
      If[total>n-p,Return[SeriesData[v,0,{},n+1,n+1,1],Module]];
      If[!MemberQ[empty,True],Break[]];
      orders=MapThread[If[#1,Ceiling[n-p-(total-#2)],#3]&,{empty,low,orders}]];
    Times@@MapThread[Function[{f,s1,l,m0},With[{m=Ceiling[n-p-(total-l)]},If[m>m0,series[f,m],s1]]],{fs2,first,low,orders}]];
  If[s===None,Return[None]];
  If[Head[s]=!=SeriesData,If[FreeQ[s,v],s=SeriesData[v,0,{s},0,n-p+1,1],Return[None]]];
  If[s[[3]]==={},Return[SeriesData[v,0,{},n+1,n+1,1]]];
  q=s[[4]]/s[[6]];
  pieces=MapThread[Function[{cs,l},With[{need=Floor[n-q-p+l]},
    SeriesData[v,0,Take[cs,UpTo[need+1]],0,need+1,1]]],{coeffs,orders}];
  free s Times@@pieces
];

(* The Laurent series of e in c about c0 through order n: a series is
   linear, so a sum is expanded term by term, each product by its product
   series, or by Series when it has none. The sum collects the coefficients
   of each power once: SeriesData arithmetic normalizes the coefficients at
   every addition. *)
orderedLimitSeries[e_,{c_,c0_,n_}] := Module[{shifted=If[c0===0,e,e/.c->c0+c],series,data,plain,high,parts},
  series=Map[Function[t,With[{s=orderedLimitProductSeries[t,c,n]},If[s===None,Series[t,{c,0,n}],s]]],
    If[Head[shifted]===Plus,List@@shifted,{shifted}]];
  data=Select[series,Head[#]===SeriesData&];plain=Select[series,Head[#]=!=SeriesData&];
  If[data==={} || !FreeQ[plain,c] || AnyTrue[data,#[[6]]=!=1&],Return[Total[series]]];
  high=Min[#[[5]]&/@data];
  parts=GroupBy[Select[Join[If[high>0,{{0,Total[plain]}},{}],
      Join@@Map[Function[s,MapIndexed[{s[[4]]+First[#2]-1,#1}&,s[[3]]]],data]],First[#]<high && Last[#]=!=0&],
    First->Last,Total];
  If[parts===<||>,SeriesData[c,0,{},high,high,1],
    With[{low=Min[Keys[parts]]},SeriesData[c,0,Table[Lookup[parts,k,0],{k,low,high-1}],low,high,1]]]
];

orderedLimitLaurent[e_,step_Association] := Module[{c=Lookup[step,"Coordinate",step["Parameter"]],value,series,lowest},
  value=If[KeyExistsQ[step,"Relation"],e/.step["Parameter"]->step["Relation"],e];
  series=orderedLimitSeries[value,{c,step["Point"],step["Order"]}];
  If[Head[series]=!=SeriesData,
    Return[If[FreeQ[series,_SeriesData],<|"Operation"->"Laurent","Variable"->c,"Point"->step["Point"],
      "Order"->step["Order"],"Coefficients"-><|0->series|>|>,Failure["OrderedLimitLaurentUndetermined",<|"Step"->step|>]]]];
  If[series[[6]]=!=1,Return[Failure["OrderedLimitFractionalLaurent",<|"Step"->step|>]]];
  lowest=series[[4]];
  <|"Operation"->"Laurent","Variable"->c,"Point"->step["Point"],"Order"->step["Order"],
    "Coefficients"->Association@DeleteCases[MapIndexed[(lowest+First[#2]-1)->#1&,series[[3]]],_->0]|>
];

(* Pole locations of e in p coinciding with point when the substitutions
   hold. Regular factors have none. *)
orderedLimitPoles[e_,p_Symbol,point_,later_List] := Module[{target=point/.later,singular=e/._RegularFactor->1,
    arguments,linear,locations={},offending,denominators},
  offending=Cases[singular,f_[args__]/;!FreeQ[{args},p] && !MemberQ[{Plus,Times,Power,Gamma,PolyGamma,Log,Exp},f]:>f,{0,Infinity}];
  If[offending=!={},Return[Failure["OrderedLimitPolesUndetermined",<|"Functions"->DeleteDuplicates[offending]|>]]];
  If[!FreeQ[singular,Power[b_,k_]/;!FreeQ[b,p] && !IntegerQ[k]],
    Return[Failure["OrderedLimitPolesUndetermined",<|"BranchPoint"->p|>]]];
  (* Each distinct argument and denominator is solved once. *)
  arguments=DeleteDuplicates@Join[Cases[singular,Gamma[a_]/;!FreeQ[a,p]:>a,{0,Infinity}],
    Cases[singular,PolyGamma[_,a_]/;!FreeQ[a,p]:>a,{0,Infinity}]];
  Do[If[!PolynomialQ[a,p] || Exponent[a,p]=!=1,Return[Failure["OrderedLimitPolesUndetermined",<|"Argument"->a|>],Module]];
    linear=Together[(a/.p->target)/.later];
    If[IntegerQ[linear] && linear<=0,AppendTo[locations,Together[(linear-(a/.p->0))/Coefficient[a,p]]]],{a,arguments}];
  (* 1/Gamma is entire: a reciprocal Gamma function has no pole *)
  denominators=DeleteDuplicates@Cases[singular,Power[b_,k_Integer?Negative]/;!FreeQ[b,p] && Head[b]=!=Gamma:>b,{0,Infinity}];
  Do[If[!PolynomialQ[b,p],Return[Failure["OrderedLimitPolesUndetermined",<|"Denominator"->b|>],Module]];
    Do[If[Together[(r/.later)-target]===0,AppendTo[locations,Together[r]]],{r,p/.Solve[b==0,p]}],{b,denominators}];
  DeleteDuplicatesBy[locations,Together]
];

orderedLimitPrincipal[e_,step_Association,later_List] := Module[{p=step["Parameter"],poles,t,parts,principal},
  poles=orderedLimitPoles[e,p,step["Point"],later];
  If[FailureQ[poles],Return[poles]];
  parts=Map[Function[location,Module[{series},
    series=orderedLimitSeries[e/.p->location+t,{t,0,-1}];
    If[Head[series]=!=SeriesData,Return[{},Module]];
    MapIndexed[<|"Location"->location,"Order"->-(series[[4]]+First[#2]-1),"Residue"->#1|>&,series[[3]]]]],poles];
  parts=Select[Flatten[parts,1],#["Residue"]=!=0 && #["Order"]>0&];
  principal=Total[(#["Residue"] (p-#["Location"])^-#["Order"])&/@parts];
  <|"Operation"->"PrincipalParts","Parameter"->p,"Point"->step["Point"],"Poles"->parts,"Remainder"->e-principal|>
];

(* One step on a node; later steps give the coincidence points. *)
orderedLimitApply[node_,step_Association,later_List] := Which[
  !AssociationQ[node] || !KeyExistsQ[node,"Operation"],
    Switch[step["Operation"],
      "Laurent",orderedLimitLaurent[node,step],
      "PrincipalParts",orderedLimitPrincipal[node,step,later],
      "Limit",With[{p=step["Parameter"],point=step["Point"]},Limit[node,p->point]]],
  node["Operation"]==="Laurent" && step["Operation"]==="Limit" && !FreeQ[step["Point"],node["Variable"]],
    Module[{c=node["Variable"],total},
      total=Total[KeyValueMap[(c-node["Point"])^#1 (#2/.step["Parameter"]->step["Point"])&,node["Coefficients"]]];
      orderedLimitLaurent[total,<|"Parameter"->c,"Point"->node["Point"],"Order"->node["Order"]|>]],
  (* At the moving point P(c), with P0 = P(c0), delta = P - P0 of lowest
     order q in c - c0 and y = x - P0 = delta + (x - P): each coefficient
     c_k of (c - c0)^k is a Laurent series Sum[l_km y^m] at P0, and
     y^m = Sum[Binomial[m, j] (x - P)^j delta^(m - j)], so the coefficient
     of (x - P)^j (c - c0)^b gathers l_km Binomial[m, j] times the
     (c - c0)^(b - k) coefficient of delta^(m - j). This is the series of
     the sum of the coefficients about P, each of its coefficients expanded
     in c, without forming the sum. *)
  node["Operation"]==="Laurent" && step["Operation"]==="Laurent" && !FreeQ[step["Point"],node["Variable"]],
    Module[{c=node["Variable"],c0=node["Point"],nc=node["Order"],x=Lookup[step,"Coordinate",step["Parameter"]],nx=step["Order"],
        point=step["Point"],p0,delta,q,rows={},parts},
      p0=Together[point/.c->c0];delta=Together[point-p0];
      q=orderedLimitSeries[delta,{c,c0,12}];
      q=If[Head[q]===SeriesData && q[[3]]=!={},q[[4]],Return[Failure["OrderedLimitLaurentUndetermined",<|"Step"->step|>],Module]];
      Do[With[{s=orderedLimitSeries[If[KeyExistsQ[step,"Relation"],node["Coefficients"][k]/.step["Parameter"]->step["Relation"],
            node["Coefficients"][k]],{x,p0,nx+Floor[(nc-k)/q]}]},
          If[Head[s]=!=SeriesData,Return[Failure["OrderedLimitLaurentUndetermined",<|"Step"->step|>],Module]];
          Do[If[s[[3,i]]=!=0,AppendTo[rows,{k,s[[4]]+i-1,s[[3,i]]}]],{i,Length[s[[3]]]}]],
        {k,Keys[node["Coefficients"]]}];
      parts=Merge[Flatten[Table[Map[Function[row,Module[{k=row[[1]],m=row[[2]],ser},
          ser=orderedLimitSeries[(c-c0)^k delta^(m-j),{c,c0,nc}];
          If[Head[ser]=!=SeriesData,{},MapIndexed[{j,ser[[4]]+First[#2]-1}->row[[3]] Binomial[m,j] #1&,ser[[3]]]]]],rows],
        {j,0,nx}]],Total];
      parts=Select[parts,#=!=0&];
      Append[node,"Coefficients"->Association@Map[Function[b,b-><|"Operation"->"Laurent","Variable"->x,"Point"->point,
          "Order"->nx,"Coefficients"->Association@SortBy[Normal@KeySelect[parts,#[[2]]===b&]/.Rule[{j_,_},v_]:>Rule[j,v],First]|>],
        Union[Keys[parts][[All,2]]]]]],
  node["Operation"]==="Laurent",
    Module[{children=Map[orderedLimitApply[#,step,later]&,node["Coefficients"]]},
      If[AnyTrue[children,FailureQ],SelectFirst[Values[children],FailureQ],Append[node,"Coefficients"->children]]],
  node["Operation"]==="PrincipalParts",
    Module[{poles,remainder},
      poles=If[MemberQ[{"Limit","Laurent"},step["Operation"]] && step["Parameter"]===node["Parameter"],node["Poles"],
        Map[Append[#,"Residue"->orderedLimitApply[#["Residue"],step,later]]&,node["Poles"]]];
      remainder=orderedLimitApply[node["Remainder"],step,later];
      Which[AnyTrue[poles,FailureQ[#["Residue"]]&],SelectFirst[Lookup[poles,"Residue"],FailureQ],
        FailureQ[remainder],remainder,
        True,Join[node,<|"Poles"->poles,"Remainder"->remainder|>]]],
  True,node
];

(* The tree of a value under its declared ordered limits. A Laurent step's
   relation also rewrites the points of the steps after it. *)
orderedLimitExpansion[value_,steps_List] := Block[{$orderedLimitSeriesCache=<||>},Module[{tree=value,list=steps,current},
  Do[current=list[[i]];
    tree=orderedLimitApply[tree,current,orderedLimitSubstitutions[Drop[list,i]]];
    If[FailureQ[tree],Return[tree,Module]];
    If[current["Operation"]==="Laurent" && KeyExistsQ[current,"Relation"],
      Do[list[[j]]=Append[list[[j]],"Point"->(list[[j]]["Point"]/.current["Parameter"]->current["Relation"])],
        {j,i+1,Length[list]}]],{i,Length[list]}];
  tree//.RegularFactor[f_]:>f
]];

(* Each distinct regular integral of e, its integration variables renamed in
   order, as an atom r[args] of the step parameters it depends on, in step
   order: {e with the atoms, <|r -> <|"Integral" -> s, "Parameters" -> args|>|>}.
   The atoms are numbered in the order the integrals occur, so the same value
   gives the same expansion. *)
orderedLimitRegularAtoms[e_,steps_List] := Module[{parameters=DeleteDuplicates[Lookup[steps,"Parameter"]],atoms=<||>,table=<||>,rules},
  rules=Map[Function[s,Module[{variables=Flatten[Cases[s,ScalarIntegral[x_List,___]:>x,{0,Infinity}]],canonical,args},
      canonical=s/.Thread[variables->Array[orderedLimitRegularVariable,Length[variables]]];
      args=Select[parameters,!FreeQ[s,#]&];
      If[!KeyExistsQ[atoms,canonical],With[{r=orderedLimitRegularAtom[Length[atoms]+1]},
        atoms[canonical]=r;table[r]=<|"Integral"->canonical,"Parameters"->args|>]];
      RegularFactor[s]->RegularFactor[atoms[canonical]@@args]]],
    DeleteDuplicates@Cases[e,RegularFactor[s_ScalarIntegral]:>s,{0,Infinity}]];
  {e/.Dispatch[rules],table}];

(* The Taylor coefficients of each atom a finished tree needs:
   <|r -> <|point -> {multi-index, ...}|>|>. *)
orderedLimitAtomIndices[tree_,table_Association] := Module[{needs=<||>,add},
  add[r_,point_List,index_List] := (needs[r]=Lookup[needs,r,<||>];
    needs[r][point]=Union[Lookup[needs[r],Key[point],{}],{index}]);
  Scan[add[#[[1]],#[[2]],#[[3]]]&,Join[
    Cases[tree,Derivative[n__][r_orderedLimitRegularAtom/;KeyExistsQ[table,r]][pt___]:>{r,{pt},{n}},{0,Infinity}],
    Cases[tree,(r_orderedLimitRegularAtom/;KeyExistsQ[table,r])[pt___]:>{r,{pt},ConstantArray[0,Length[{pt}]]},{0,Infinity}]]];
  needs];

(* The tree with the Taylor coefficients values[r][point][index] of its
   atoms: a derivative of order n is n! times the coefficient. *)
orderedLimitAtomValues[tree_,values_Association] := tree/.{
  Derivative[n__][r_orderedLimitRegularAtom/;KeyExistsQ[values,r]][pt___]:>(Times@@Factorial[{n}]) values[r][{pt}][{n}],
  (r_orderedLimitRegularAtom/;KeyExistsQ[values,r])[pt___]:>values[r][{pt}][ConstantArray[0,Length[{pt}]]]};

(* The logarithm of a real x whose factors have signs known under the facts,
   on the principal branch: the logarithms of the absolute values of its
   factors, a rational content as logarithms of primes, plus I Pi when x is
   negative. Another argument keeps its logarithm. *)
orderedLimitRealLog[x_,facts_] := Module[{r=Together[x],factors,content,signs},
  If[!FreeQ[r,_Complex],Return[Log[x]]];
  factors=Join[FactorList[Numerator[r]],{#[[1]],-#[[2]]}&/@FactorList[Denominator[r]]];
  content=Times@@(#[[1]]^#[[2]]&/@Select[factors,NumericQ[#[[1]]]&]);
  factors=Select[factors,!NumericQ[#[[1]]]&];
  signs=Map[Which[TrueQ[Simplify[#>=0,facts]],1,TrueQ[Simplify[#<=0,facts]],-1,True,0]&,factors[[All,1]]];
  If[MemberQ[signs,0] || !TrueQ[Element[content,Reals]],Return[Log[x]]];
  If[MatchQ[Abs[content],_Integer|_Rational],Total[#[[2]] Log[#[[1]]]&/@FactorInteger[Abs[content]]],Log[Abs[content]]]+
    Total[MapThread[#3 Log[#2 #1]&,{factors[[All,1]],signs,factors[[All,2]]}]]+
    If[Sign[content] Times@@(signs^factors[[All,2]])<0,I Pi,0]];

(* The leaves of a tree in a manifestly real form under the facts: their
   logarithms of real arguments are taken apart on the principal branch
   (orderedLimitRealLog), and each leaf is collected in its logarithms,
   polylogarithmic, zeta and PolyGamma constants, EulerGamma and Sqrt[Pi],
   every coefficient over a common denominator. Imaginary parts that cancel
   do not appear. *)
orderedLimitRealForm[tree_,facts_] := Module[{logs=<||>,log,leaf,map,constant,root},
  log[x_] := Lookup[logs,Key[x],logs[x]=orderedLimitRealLog[x,facts]];
  leaf[e_] := Module[{f=e/.Log[x_]:>log[x],atoms,symbols},
    atoms=DeleteDuplicates@Cases[f,_Log|_PolyLog|_Zeta|_PolyGamma|EulerGamma,{0,Infinity}];
    symbols=Array[constant,Length[atoms]];
    f=f/.Thread[atoms->symbols]/.Power[Pi,p_]:>root^(2 p)/.Pi->root^2;
    Collect[f,Append[symbols,root],Together]/.root->Sqrt[Pi]/.Thread[symbols->atoms]];
  map[node_] := Which[
    AssociationQ[node] && node["Operation"]==="Laurent",Append[node,"Coefficients"->Map[map,node["Coefficients"]]],
    AssociationQ[node] && node["Operation"]==="PrincipalParts",
      Join[node,<|"Poles"->Map[Append[#,"Residue"->map[#["Residue"]]]&,node["Poles"]],"Remainder"->map[node["Remainder"]]|>],
    True,leaf[node]];
  map[tree]
];
