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
     becomes the list of these parts and the remainder. A later Laurent step
     in another coordinate expands the residues further than its order when
     the pole lies a distance of positive order in that coordinate from the
     point of a later step in p (orderedLimitResidueStep), so that the
     series of the part about that point holds through the order.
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
  orderedLimitInfiniteSumQ,orderedLimitJet,orderedLimitJetProduct,orderedLimitJetSum,orderedLimitCoefficientSeries,
  orderedLimitPowerSeries,orderedLimitIntegralSeries,orderedLimitFactorSeries,orderedLimitProductSeries,orderedLimitSeries,orderedLimitLaurent,orderedLimitPoles,orderedLimitPrincipal,
  orderedLimitDenominatorPolynomial,orderedLimitGammaSeries,orderedLimitAtomSeries,orderedLimitPolynomialFormQ,orderedLimitPoleTerms,
  orderedLimitRationalFormQ,orderedLimitPoleFilter,orderedLimitPrincipalPart,
  orderedLimitApply,orderedLimitResidueStep,orderedLimitSplitPrincipalQ,orderedLimitSubtractParts,orderedLimitMovingData,orderedLimitMovingAssemble,
  orderedLimitExpansion,orderedLimitRegularAtom,orderedLimitRegularAtoms,orderedLimitAtomIndices,orderedLimitAtomValues,
  orderedLimitLeafMap,orderedLimitTreeSum,orderedLimitLinearSummands,orderedLimitRealLog,orderedLimitRealForm];

(* On the unit interval a plus distribution pairs the kernel with
   phi(u) - phi(0). Differentiation in a inserts a logarithm, so ordinary
   Laurent expansion preserves the distribution before any point is set. *)
ClearAll[EndpointPlusPower];
EndpointPlusPower::usage = "EndpointPlusPower[u,a,k] is the plus distribution of u^(a-1) Log[u]^k on [0,1], subtracted at u=0. Its pairing is the integral of the kernel times (phi(u)-phi(0)), continued from Re[a]>-1. At a=0 it is the logarithmic plus distribution of order k.";
EndpointPlusPower /: Derivative[0,n_Integer?Positive,0][EndpointPlusPower] :=
  Function[{u,a,k},EndpointPlusPower[u,a,k+n]];
EndpointPlusPower[u_?NumberQ,a_,k_Integer?NonNegative] /; TrueQ[0 < u < 1] := u^(a-1) Log[u]^k;
EndpointPlusPower[u_?NumberQ,_,_Integer?NonNegative] /; TrueQ[u < 0 || u > 1] := 0;
analyticExpressionStructureQ[EndpointPlusPower[u_,a_,_Integer?NonNegative]] :=
  analyticExpressionStructureQ[u] && analyticExpressionStructureQ[a];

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
 WithCleanup[
 multiply[a_,b_] := Merge[Flatten[Outer[Function[{p,q},First[p] First[q]->Last[p] Last[q]],Normal[a],Normal[b],1]],Total];
 go[q_] := go[q]=Which[
  FreeQ[q,reg],<|1->q|>,
  scalarFunctionQ[q],go[scalarFunctionBody[q]],
  Head[q]===Times,Fold[multiply,<|1->1|>,go/@(List@@q)],
  Head[q]===Plus,Merge[go/@(List@@q),Total],
  Head[q]===Power && IntegerQ[q[[2]]] && q[[2]]>0,With[{a=go[q[[1]]]},Nest[multiply[#,a]&,<|1->1|>,q[[2]]]],
  (* Traverse arithmetic before expanding a scalar-only expression. A
     declared function inside such a sum can itself be a polynomial in
     reg; Expand leaves its call intact, which is not a monomial key. *)
  FreeQ[q,space],Merge[Map[Function[t,With[{fs=If[Head[t]===Times,List@@t,{t}]},
      Times@@Select[fs,!FreeQ[#,reg]&]->Times@@Select[fs,FreeQ[#,reg]&]]],
      If[Head[#]===Plus,List@@#,{#}]&[Expand[q]]],Total],
  True,<|1->q|>];
 Normal[Select[go[e],#=!=0&]],Clear[go,multiply]]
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
(* Coefficients are combined as finite jets. Multiplication is a truncated
   convolution and addition collects equal powers once, without repeatedly
   sending the growing symbolic coefficients through SeriesData's rational
   normalization. Each shared expression is evaluated at its greatest
   required order. SeriesData is used only at a special-function boundary
   and when the caller requests a series representation. *)
orderedLimitJet[l_,h_,cs_List]/;cs=!={} && First[cs]===0 := Module[{position=FirstPosition[cs,q_/;q=!=0,None,{1},Heads->False]},
 If[position===None,orderedLimitJet[h,h,{}],orderedLimitJet[l+First[position]-1,h,Drop[cs,First[position]-1]]]];
orderedLimitJetProduct[jets_List,n_Integer] := Module[{low,high,degree,coefficients={1},a},
 If[jets==={},Return[orderedLimitJet[0,n+1,{1}]]];
 If[AnyTrue[jets,#[[1]]===Infinity&],Return[orderedLimitJet[n+1,n+1,{}]]];
 low=Total[#[[1]]&/@jets];high=Min[n+1,Min[(#[[2]]+low-#[[1]])&/@jets]];
 If[low>=high || AnyTrue[jets,#[[3]]==={}&],Return[orderedLimitJet[high,high,{}]]];
 degree=high-low-1;
 Do[a=s[[3]];
 coefficients=Table[Total[Table[coefficients[[j+1]] a[[k-j+1]],
 {j,Max[0,k-Length[a]+1],Min[k,Length[coefficients]-1]}]],
 {k,0,Min[degree,Length[coefficients]+Length[a]-2]}],{s,jets}];
 orderedLimitJet[low,high,coefficients]
];
orderedLimitJetSum[jets_List,n_Integer] := Module[{high,parts,low},
 high=Min[n+1,Min[#[[2]]&/@jets]];
 parts=GroupBy[Select[Join@@Map[Function[s,MapIndexed[{s[[1]]+First[#2]-1,#1}&,s[[3]]]],jets],
 First[#]<high && Last[#]=!=0&],First->Last,Total];
 If[parts===<||>,orderedLimitJet[high,high,{}],low=Min[Keys[parts]];orderedLimitJet[low,high,Table[Lookup[parts,k,0],{k,low,high-1}]]]
];
orderedLimitCoefficientSeries[e_,x_,n_Integer] := Catch[Module[{low=<||>,need=<||>,done=<||>,uses=<||>,inMult=<||>,kind,lower,require,series,product},
 WithCleanup[
 product[q_,m_] := With[{s=orderedLimitProductSeries[q,x,m]},
 If[Head[s]=!=SeriesData || s[[6]]=!=1,Throw[None,orderedLimitCoefficientSeries],orderedLimitJet[s[[4]],s[[5]],s[[3]]]]];
 kind[q_] := Which[FreeQ[q,x],1,scalarFunctionQ[q],7,Head[q]===Plus,2,Head[q]===Times,3,
 Head[q]===Power && IntegerQ[q[[2]]] && q[[2]]>=0,4,
 Head[q]===Power && FreeQ[q[[1]],x] && PolynomialQ[q[[2]],x] && Exponent[q[[2]],x]===1,5,True,6];
 lower[q_] := Lookup[low,Key[q],low[q]=Switch[kind[q],
 1,If[q===0,Infinity,0],2,Min[lower/@List@@q],3,Total[lower/@List@@q],
 4,q[[2]] lower[q[[1]]],5,0,7,lower[scalarFunctionBody[q]],
 6,Module[{m=n,s},While[True,s=product[q,m];If[s[[3]]=!={},Break[]];
 If[m>n+12,Throw[None,orderedLimitCoefficientSeries]];m+=4];s[[1]]]]];
 require[q_,r_,multQ_:False] := If[kind[q]=!=1,
 uses[q]=Lookup[uses,Key[q],0]+1;
 If[multQ,inMult[q]=True];
 If[r>Lookup[need,Key[q],-Infinity],need[q]=r;
 Switch[kind[q],2,Scan[require[#,r,False]&,List@@q],
 3,With[{fs=List@@q},With[{ls=lower/@fs},If[FreeQ[ls,Infinity],MapThread[require[#1,r-(Total[ls]-#2),True]&,{fs,ls}]]]],
 4,If[q[[2]]>0 && lower[q[[1]]]=!=Infinity,require[q[[1]],r-(q[[2]]-1) lower[q[[1]]],True]],
 7,require[scalarFunctionBody[q],r,multQ],_,Null]]];
 series[q_] := If[kind[q]===1,If[q===0,orderedLimitJet[Infinity,Infinity,{}],orderedLimitJet[0,Infinity,{q}]],
 Lookup[done,Key[q],done[q]=With[{r=Lookup[need,Key[q],n]},With[{jet=If[lower[q]>r,
 (* A node already above the requested order contributes zero with that
    full accuracy. Multiplying independently empty child jets instead
    adds their artificial lower bounds and can lower the known order of
    the product, then truncate unrelated pole coefficients in a sum. *)
 orderedLimitJet[r+1,r+1,{}],Switch[kind[q],
 2,orderedLimitJetSum[series/@List@@q,r],
 3,orderedLimitJetProduct[series/@List@@q,r],
 4,orderedLimitJetProduct[ConstantArray[series[q[[1]]],q[[2]]],r],
 5,If[r<0,orderedLimitJet[r+1,r+1,{}],With[{l=Coefficient[q[[2]],x] Log[q[[1]]]},
 orderedLimitJet[0,r+1,Table[q[[1]]^(q[[2]]/.x->0) l^j/j!,{j,0,r}]]]],
 6,product[q,r],
 7,series[scalarFunctionBody[q]]]]},
 (* Name jet coefficients only for nodes that are reused across parents or
    convolved inside a product/power, avoiding single-use intermediate definitions. *)
 If[Lookup[uses,Key[q],0]>1 || TrueQ[Lookup[inMult,Key[q],False]],
   ReplacePart[jet,3->(scalarFunctionDefine/@jet[[3]])],jet]]]]];
 If[lower[e]===Infinity,Return[orderedLimitJet[n+1,n+1,{}],Module]];
 require[e,n,False];With[{s=series[e]},orderedLimitJetSum[{s},n]],Clear[kind,lower,require,series,product,low,need,done,uses,inMult]]
],orderedLimitCoefficientSeries];
orderedLimitPowerSeries[e_,x_,n_Integer] := With[{s=orderedLimitCoefficientSeries[e,x,n]},
  If[s===None,None,SeriesData[x,0,s[[3]],s[[1]],s[[2]],1]]];

(* The Taylor series of a regular integral about v = 0 through v^m, under
   the integral sign: the coefficients of its innermost integrand, each
   under the same integrations. *)
orderedLimitIntegralSeries[ScalarIntegral[x_,d_,b_,o_],v_,m_] := With[{s=If[Head[b]===ScalarIntegral,
    orderedLimitIntegralSeries[b,v,m],Replace[orderedLimitPowerSeries[b,v,m],None:>orderedLimitSeries[b,{v,0,m}]]]},
  If[Head[s]===SeriesData,ReplacePart[s,3->Map[If[#===0,0,ScalarIntegral[x,d,#,o]]&,s[[3]]]],s]];

(* The series of one factor about v = 0 through v^m. A regular factor has
   regular Taylor coefficients. *)
(* A regular integral atom and its derivatives are declared holomorphic.
   With polynomial arguments, successive ordinary derivatives supply its
   Taylor jet directly; generic Series would rediscover that same regular
   function form for every distinct integral label. *)
orderedLimitAtomSeries[f_,v_,m_Integer] := If[m<0,SeriesData[v,0,{},m+1,m+1,1],
  SeriesData[v,0,MapIndexed[(#1/.v->0)/(First[#2]-1)!&,NestList[D[#,v]&,f,m]],0,m+1,1]];
orderedLimitFactorSeries[RegularFactor[f_],v_,m_] := With[{s=Which[
    Head[f]===ScalarIntegral,orderedLimitIntegralSeries[f,v,m],
    MatchQ[Head[f],_orderedLimitRegularAtom|Derivative[__Integer][_orderedLimitRegularAtom]] &&
      AllTrue[List@@f,PolynomialQ[#,v]&],orderedLimitAtomSeries[f,v,m],
    True,orderedLimitSeries[f,{v,0,m}]]},
  If[Head[s]===SeriesData,ReplacePart[s,3->Map[RegularFactor,s[[3]]]],s]];
orderedLimitFactorSeries[Power[f_RegularFactor,n_Integer?Positive],v_,m_] := orderedLimitFactorSeries[f,v,m]^n;
orderedLimitFactorSeries[f_?scalarFunctionQ,v_,m_] := orderedLimitPowerSeries[scalarFunctionBody[f],v,m];
(* Gamma at an affine argument has a logarithmic Taylor jet whose
   coefficients are PolyGamma. At a nonpositive integer, shift to 1
   first and retain the finite recurrence product, so poles and reciprocal
   zeros keep their exact orders. Integer powers have no branch choice. *)
orderedLimitGammaSeries[f_,v_,m_Integer] := Module[{a,k,z,b,coefficients},
  {a,k}=Replace[f,{Gamma[q_]:>{q,1},Power[Gamma[q_],n_Integer]:>{q,n},_:>{None,0}}];
  If[a===None,Return[None]];
  a=scalarFunctionEvaluate[a];
  If[!PolynomialQ[a,v] || Exponent[a,v]=!=1,Return[None]];
  z=Expand[a/.v->0];b=Coefficient[a,v];
  If[IntegerQ[z] && z<=0,
    Return[orderedLimitProductSeries[Gamma[1+b v]^k Times@@Table[(z+j+b v)^(-k),{j,0,-z}],v,m]]];
  If[m<0,Return[SeriesData[v,0,{},m+1,m+1,1]]];
  coefficients={1};
  Do[AppendTo[coefficients,Sum[k b^j PolyGamma[j-1,z] coefficients[[n-j+1]]/(j-1)!,{j,1,n}]/n],{n,1,m}];
  Gamma[z]^k SeriesData[v,0,coefficients,0,m+1,1]
];
orderedLimitFactorSeries[f:(_Gamma|Power[_Gamma,_Integer]),v_,m_] :=
  Replace[orderedLimitGammaSeries[f,v,m],None:>Series[scalarFunctionEvaluate[f],{v,0,m}]];
(* A nonlinear scalar factor handed to Series must expose its declared
   functions: an inverse whose defined base vanishes has a pole, rather
   than the Taylor series of an unknown function with a nonzero value.
   Only this factor is instantiated; polynomial sums use the shared jets.
   An infinite sum whose terms depend on v has no series of this module's
   form (None): Series keeps it as a constant and drops the poles of its
   terms. *)
orderedLimitInfiniteSumQ[e_,v_] := !FreeQ[e,s:Inactive[Sum][___]/;!FreeQ[s,v]];
orderedLimitFactorSeries[f_,v_,m_] := If[Head[f]===Plus,orderedLimitSeries[f,{v,0,m}],
  With[{value=scalarFunctionEvaluate[f]},If[orderedLimitInfiniteSumQ[value,v],None,Series[value,{v,0,m}]]]];

(* Laurent expansion of a product without passing its large polynomial
   factors to Series. If their lowest orders sum to p, the remaining
   meromorphic factors are needed only through n-p. When that expansion
   starts at q, a polynomial of order l is needed only through n-q-p+l.
   A zero polynomial factor already proves the product has no requested
   terms. None when the meromorphic factors have no Laurent series. *)
(* Route the visibly polynomial factors by their arithmetic structure.
   PolynomialQ may combine rational sums before answering; for a large
   meromorphic factor that work belongs to its series, not classification.
   A rational form with a removable denominator follows that series route. *)
orderedLimitPolynomialFormQ[e_,v_] := Which[
  e===v || FreeQ[e,v],True,
  MemberQ[{Plus,Times},Head[e]],AllTrue[List@@e,orderedLimitPolynomialFormQ[#,v]&],
  Head[e]===Power && IntegerQ[e[[2]]] && e[[2]]>=0,orderedLimitPolynomialFormQ[e[[1]],v],
  True,False];

orderedLimitProductSeries[e_,v_,n_Integer] := Module[{fs,free,dep,groups,coeffs,indices,orders,p,s,q,pieces},
  If[e===0,Return[SeriesData[v,0,{},n+1,n+1,1]]];
  fs=If[Head[e]===Times,List@@e,{e}];
  free=Times@@Select[fs,FreeQ[#,v]&];dep=Select[fs,!FreeQ[#,v]&];
  groups=GroupBy[dep,orderedLimitPolynomialFormQ[#,v]&];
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
   series, or by Series when it has none; None with an infinite sum that
   depends on c. The sum collects the coefficients
   of each power once: SeriesData arithmetic normalizes the coefficients at
   every addition. *)
orderedLimitSeries[e_,{c_,c0_,n_}] := Module[{shifted=If[c0===0,e,e/.c->c0+c],series,data,plain,high,parts},
  series=Map[Function[t,With[{s=orderedLimitProductSeries[t,c,n]},If[s===None,
      With[{value=scalarFunctionEvaluate[t]},If[orderedLimitInfiniteSumQ[value,c],None,Series[value,{c,0,n}]]],s]]],
    If[Head[shifted]===Plus,List@@shifted,{shifted}]];
  If[MemberQ[series,None],Return[None]];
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
  series=orderedLimitCoefficientSeries[value/.c->c+step["Point"],c,step["Order"]];
  If[series=!=None,Return[<|"Operation"->"Laurent","Variable"->c,"Point"->step["Point"],"Order"->step["Order"],
    "Coefficients"->Association@DeleteCases[MapIndexed[(series[[1]]+First[#2]-1)->#1&,series[[3]]],_->0]|>]];
  series=orderedLimitSeries[value,{c,step["Point"],step["Order"]}];
  If[Head[series]=!=SeriesData,
    Return[If[series=!=None && FreeQ[series,_SeriesData|c],<|"Operation"->"Laurent","Variable"->c,"Point"->step["Point"],
      "Order"->step["Order"],"Coefficients"-><|0->series|>|>,Failure["OrderedLimitLaurentUndetermined",<|"Step"->step|>]]]];
  If[series[[6]]=!=1,Return[Failure["OrderedLimitFractionalLaurent",<|"Step"->step|>]]];
  lowest=series[[4]];
  <|"Operation"->"Laurent","Variable"->c,"Point"->step["Point"],"Order"->step["Order"],
    "Coefficients"->Association@DeleteCases[MapIndexed[(lowest+First[#2]-1)->#1&,series[[3]]],_->0]|>
];

(* The zero polynomial of a denominator that is a rational function times
   Gamma factors. First express integer-shifted Gamma functions through the
   lowest member of their class. A sum such as Gamma[z]+2 Gamma[z+1] is
   then Gamma[z](1+2z). Gamma has no zeros; only the rational numerator
   supplies zero locations. Its Gamma poles are still considered by the
   ordinary argument scan, and the Laurent series removes canceled poles.
   A sum of genuinely different Gamma monomials has another zero problem. *)
orderedLimitDenominatorPolynomial[b_,p_Symbol] := Module[
 {arguments,offset,classes,rules,gammas,markers,numerator,coefficients,polynomial},
 offset[a_] := Floor[Total[Cases[If[Head[a]===Plus,List@@a,{a}],_Integer|_Rational]]];
 arguments=DeleteDuplicates@Cases[b,Gamma[a_]:>Expand[a],{0,Infinity}];
 classes=GatherBy[arguments,#-offset[#]&];
 rules=Flatten[Map[Function[class,With[{base=First@MinimalBy[class,offset]},
   Map[Function[a,With[{n=Expand[a-base]},Gamma[a]->Gamma[base]Times@@Table[base+j,{j,0,n-1}]]],class]]],classes],1];
 polynomial=b/.Gamma[a_]:>Gamma[Expand[a]]/.rules;
 gammas=DeleteDuplicates@Cases[polynomial,_Gamma,{0,Infinity}];
 markers=Table[Unique["gamma"],Length[gammas]];
 numerator=Numerator[Together[polynomial/.Thread[gammas->markers]]];
 If[markers=!={},
   If[!PolynomialQ[numerator,markers],Return[None]];
   coefficients=CoefficientRules[numerator,markers];
   If[Length[coefficients]=!=1,Return[None]];
   numerator=coefficients[[1,2]]];
 If[PolynomialQ[numerator,p],numerator,None]
];

(* Pole locations of e in p coinciding with point when the substitutions
   hold. Regular factors have none. *)
orderedLimitPoles[e_,p_Symbol,point_,later_List] := Module[{target=point/.later,singular=e/._RegularFactor->1,
    arguments,linear,locations={},offending,denominators,polynomial},
  offending=Head/@scalarFunctionCollect[singular,q:f_[args__]/;!FreeQ[{args},p] &&
    !scalarFunctionQ[q] && !MemberQ[{Plus,Times,Power,Gamma,PolyGamma,Log,Exp},f]];
  If[offending=!={},Return[Failure["OrderedLimitPolesUndetermined",<|"Functions"->DeleteDuplicates[offending]|>]]];
  If[scalarFunctionCollect[singular,Power[b_,k_]/;!FreeQ[b,p] && !IntegerQ[k]]=!={},
    Return[Failure["OrderedLimitPolesUndetermined",<|"BranchPoint"->p|>]]];
  (* Each distinct argument and denominator is solved once. *)
  arguments=DeleteDuplicates[scalarFunctionEvaluate[Last[#]]&/@
    scalarFunctionCollect[singular,(Gamma[a_]|PolyGamma[_,a_])/;!FreeQ[a,p]]];
  Do[If[!PolynomialQ[a,p] || Exponent[a,p]=!=1,Return[Failure["OrderedLimitPolesUndetermined",<|"Argument"->a|>],Module]];
    linear=Together[(a/.p->target)/.later];
    If[IntegerQ[linear] && linear<=0,AppendTo[locations,Together[(linear-(a/.p->0))/Coefficient[a,p]]]],{a,arguments}];
  (* 1/Gamma is entire: a reciprocal Gamma function has no pole *)
  denominators=DeleteDuplicates[scalarFunctionEvaluate[First[#]]&/@
    scalarFunctionCollect[singular,Power[b_,k_Integer?Negative]/;!FreeQ[b,p] && Head[b]=!=Gamma]];
  Do[polynomial=orderedLimitDenominatorPolynomial[b,p];
    If[polynomial===None,Return[Failure["OrderedLimitPolesUndetermined",<|"Denominator"->b|>],Module]];
    Do[If[Together[(r/.later)-target]===0,AppendTo[locations,Together[r]]],{r,Last/@Flatten[Solve[polynomial==0,p]]}],{b,denominators}];
  DeleteDuplicatesBy[locations,Together]
];

(* A principal part is linear. Assign each summand only to the candidate
   poles of its factors; sums and products inherit their factors' pole
   sets, including apparent poles that cancel. The residue series performs
   those cancellations. Each shared factor's pole set is found once.
   Regular factors are skipped structurally, so distinct regular atoms
   cannot spuriously cancel when the singular support is collected. *)
orderedLimitPoleTerms[e_,p_Symbol,point_,later_List] := Module[{memo=<||>,go,join,pairs},
 WithCleanup[
  join[sets_List] := If[AnyTrue[sets,FailureQ],SelectFirst[sets,FailureQ],DeleteDuplicates[Flatten[sets,1]]];
  go[q_] := Lookup[memo,Key[q],memo[q]=Which[
    FreeQ[q,p] || Head[q]===RegularFactor,{},
    scalarFunctionQ[q],go[scalarFunctionBody[q]],
    MemberQ[{Plus,Times},Head[q]],join[go/@List@@q],
    True,orderedLimitPoles[q,p,point,later]]];
  pairs=Map[Function[term,With[{locations=go[term]},
    If[FailureQ[locations],locations,{#,term}&/@locations]]],If[Head[e]===Plus,List@@e,{e}]];
  If[AnyTrue[pairs,FailureQ],SelectFirst[pairs,FailureQ],GroupBy[Flatten[pairs,1],First->Last,Total]],
  Clear[go,join,memo]]
];

(* A rational expression's order is exact. A regular factor supplies the
   lower bound zero; sums take the minimum and products add the bounds.
   Affine Gamma factors and their reciprocals supply exact pole/zero orders.
   Thus a summand with a nonnegative lower bound has no principal part.
   A form without such a bound remains in the ordinary Laurent calculation. *)
orderedLimitRationalFormQ[q_] := Which[AtomQ[q] || Head[q]===Rational,True,
  MemberQ[{Plus,Times},Head[q]],AllTrue[List@@q,orderedLimitRationalFormQ],
  Head[q]===Power && IntegerQ[q[[2]]],orderedLimitRationalFormQ[q[[1]]],True,False];
orderedLimitPoleFilter[terms_Association,p_Symbol] := Module[{go,affineGamma,rationalOrder,combine,memo=<||>,t},
 WithCleanup[
  combine[orders_List,operation_] := If[MemberQ[orders,None],None,operation[orders]];
  rationalOrder[q_,location_] := Module[{r=scalarFunctionEvaluate[q],shifted,n,d},
    If[!orderedLimitRationalFormQ[r] || !orderedLimitRationalFormQ[location],Return[None]];
    shifted=Together[r/.p->location+t];If[shifted===0,Return[Infinity]];
    n=Expand[Numerator[shifted]];d=Expand[Denominator[shifted]];
    Exponent[n,t,Min]-Exponent[d,t,Min]];
  affineGamma[a_,location_] := Module[{q=scalarFunctionEvaluate[a],z},
    If[!orderedLimitRationalFormQ[q] || !orderedLimitRationalFormQ[location] ||
      !orderedLimitPolynomialFormQ[q,p] || Exponent[q,p]=!=1,Return[None]];
    z=Together[q/.p->location];If[IntegerQ[z] && z<=0,-1,0]];
  go[q_,location_] := Which[q===0,Infinity,FreeQ[q,p] || Head[q]===RegularFactor,0,
    True,Lookup[memo,Key[{q,location}],memo[{q,location}]=Which[
      scalarFunctionQ[q],go[scalarFunctionBody[q],location],
      Head[q]===Plus,combine[go[#,location]&/@List@@q,Min],
      Head[q]===Times,combine[go[#,location]&/@List@@q,Total],
      Head[q]===Gamma,affineGamma[q[[1]],location],
      Head[q]===PolyGamma && IntegerQ[q[[1]]] && q[[1]]>=0,
        Replace[affineGamma[q[[2]],location],n_Integer:>(q[[1]]+1)n],
      Head[q]===Power && IntegerQ[q[[2]]] && Head[q[[1]]]===Gamma,
        Replace[affineGamma[q[[1,1]],location],n_Integer:>q[[2]]n],
      Head[q]===Power && IntegerQ[q[[2]]] && q[[2]]>0,
        Replace[go[q[[1]],location],n_ /; n=!=None:>q[[2]]n],
      Head[q]===Power && IntegerQ[q[[2]]] && q[[2]]<0,
        Replace[rationalOrder[q[[1]],location],n_ /; n=!=None:>q[[2]]n],
      Head[q]===Power && FreeQ[q[[1]],p] && orderedLimitPolynomialFormQ[q[[2]],p],0,
      Head[q]===Exp && orderedLimitPolynomialFormQ[q[[1]],p],0,
      True,rationalOrder[q,location]]]];
  Select[Association@KeyValueMap[Function[{location,value},location->Total[Select[
    If[Head[value]===Plus,List@@value,{value}],With[{order=go[#,location]},order===None || order<0]&]]],terms],#=!=0&],
  Clear[go,affineGamma,rationalOrder,combine,memo]]
];

(* The principal part at one pole. The parameter itself is a dummy local
   displacement during the series; all returned residues are free of it. *)
orderedLimitPrincipalPart[input_Association] := Module[
  {p=input["Parameter"],location=input["Location"],series},
  series=orderedLimitSeries[input["Expression"]/.p->location+p,{p,0,-1}];
  If[Head[series]=!=SeriesData,Return[{}]];
  Select[MapIndexed[<|"Location"->location,"Order"->-(series[[4]]+First[#2]-1),"Residue"->#1|>&,series[[3]]],
    #["Residue"]=!=0 && #["Order"]>0&]
];

orderedLimitPrincipal[e_,step_Association,later_List] := Module[
  {p=step["Parameter"],terms,inputs,parts,principal},
  terms=orderedLimitPoleTerms[e,p,step["Point"],orderedLimitSubstitutions[later]];
  If[FailureQ[terms],Return[terms]];
  terms=orderedLimitPoleFilter[terms,p];
  inputs=KeyValueMap[<|"Expression"->#2,"Parameter"->p,"Location"->#1|>&,terms];
  parts=Flatten[orderedLimitPrincipalPart/@inputs,1];
  principal=Total[(#["Residue"] (p-#["Location"])^-#["Order"])&/@parts];
  <|"Operation"->"PrincipalParts","Parameter"->p,"Point"->step["Point"],"Poles"->parts,"Remainder"->e-principal|>
];

(* The step that expands the residues of a pole of order k of a principal
   parts node in p. With the first later step in p at the point P, of order
   m (0 for a limit), and delta = P - location of lowest order q > 0 in the
   coordinate c of a Laurent step of order n, the part is
   r Sum[Binomial[-k, j] (p - P)^j delta^(-k-j)] about P: its coefficients
   through (p - P)^m hold through order n when r holds through n + q (k + m). *)
orderedLimitResidueStep[node_Association,pole_Association,step_Association,later_List] := Module[
  {c=Lookup[step,"Coordinate",step["Parameter"]],next,delta,q},
  next=SelectFirst[later,#["Parameter"]===node["Parameter"] && MemberQ[{"Laurent","Limit"},#["Operation"]]&,None];
  If[step["Operation"]=!="Laurent" || next===None,Return[step]];
  delta=Together[(next["Point"]-pole["Location"])/.step["Parameter"]->Lookup[step,"Relation",step["Parameter"]]];
  If[FreeQ[delta,c],Return[step]];
  q=orderedLimitSeries[delta,{c,step["Point"],12}];
  If[Head[q]=!=SeriesData || q[[3]]==={} || q[[4]]<=0,Return[step]];
  Append[step,"Order"->step["Order"]+Ceiling[q[[4]]/q[[6]] (pole["Order"]+Lookup[next,"Order",0])]]
];

(* With p fixed and generic, a pole denominator p - location(c) is regular
   and nonzero in c when location is polynomial in c. Thus the residues
   through order n suffice for the principal part through n. Expand E and
   the residues once and obtain the remainder from E - P, instead of
   expanding those same residues again inside the stored remainder. *)
orderedLimitSplitPrincipalQ[node_Association,step_Association] := Module[
  {p=node["Parameter"],c=Lookup[step,"Coordinate",step["Parameter"]],relation},
  relation=Lookup[step,"Relation",step["Parameter"]];
  step["Operation"]==="Laurent" && p=!=step["Parameter"] && p=!=c &&
    FreeQ[{relation,step["Point"]},p] && !AssociationQ[node["Remainder"]] &&
    AllTrue[node["Poles"],!AssociationQ[#["Residue"]] && FreeQ[#["Location"],p] &&
      orderedLimitPolynomialFormQ[#["Location"]/.step["Parameter"]->relation,c]&]
];

orderedLimitSubtractParts[original_Association,poles_List,p_,step_Association] := Module[
  {c=original["Variable"],point=original["Point"],n=original["Order"],parts,coefficients,location,rs,gs,low},
  parts=Map[Function[pole,
    rs=pole["Residue"]["Coefficients"];
    If[rs===<||>,<||>,
      low=Min[Keys[rs]];
      location=pole["Location"]/.step["Parameter"]->Lookup[step,"Relation",step["Parameter"]];
      gs=orderedLimitLaurent[(p-location)^(-pole["Order"]),
        <|"Parameter"->c,"Point"->point,"Order"->n-low|>];
      If[FailureQ[gs],gs,
        gs=gs["Coefficients"];
        Merge[Flatten[KeyValueMap[Function[{j,r},KeyValueMap[If[j+#1<=n,j+#1->r #2,Nothing]&,gs]],rs]],Total]]]],poles];
  If[AnyTrue[parts,FailureQ],Return[SelectFirst[parts,FailureQ]]];
  coefficients=Select[Merge[Prepend[Map[-#&,parts,{2}],original["Coefficients"]],Total],#=!=0&];
  Append[original,"Coefficients"->KeySort[coefficients]]
];

(* A moving-point Laurent series has independent fixed-point series, one
   for each coefficient of its parent. Their requested orders follow from
   the lowest order of the point displacement; only the final binomial
   combination couples them. *)
orderedLimitMovingData[node_Association,step_Association] := Module[
  {c=node["Variable"],c0=node["Point"],nc=node["Order"],x=Lookup[step,"Coordinate",step["Parameter"]],
    nx=step["Order"],p0,delta,q},
  p0=Together[step["Point"]/.c->c0];delta=Together[step["Point"]-p0];
  q=orderedLimitSeries[delta,{c,c0,12}];
  If[Head[q]=!=SeriesData || q[[3]]==={},Return[Failure["OrderedLimitLaurentUndetermined",<|"Step"->step|>]]];
  q=q[[4]];
  <|"Powers"->Keys[node["Coefficients"]],"Delta"->delta,
    "Inputs"->KeyValueMap[Function[{k,value},<|
      "Expression"->If[KeyExistsQ[step,"Relation"],value/.step["Parameter"]->step["Relation"],value],
      "Step"-><|"Operation"->"Laurent","Parameter"->x,"Point"->p0,"Order"->nx+Floor[(nc-k)/q]|>|>],node["Coefficients"]]|>
];
orderedLimitMovingAssemble[node_Association,step_Association,frame_Association,values_List] := Module[
  {c=node["Variable"],c0=node["Point"],nc=node["Order"],x=Lookup[step,"Coordinate",step["Parameter"]],
    nx=step["Order"],delta=frame["Delta"],rows,parts},
  rows=Flatten[MapThread[Function[{k,value},KeyValueMap[{k,#1,#2}&,value["Coefficients"]]],
    {frame["Powers"],values}],1];
  parts=Merge[Flatten[Table[Map[Function[row,Module[{k=row[[1]],m=row[[2]],ser},
      ser=orderedLimitSeries[(c-c0)^k delta^(m-j),{c,c0,nc}];
      If[Head[ser]=!=SeriesData,{},MapIndexed[{j,ser[[4]]+First[#2]-1}->row[[3]] Binomial[m,j] #1&,ser[[3]]]]]],rows],
    {j,0,nx}]],Total];
  parts=Select[parts,#=!=0&];
  Append[node,"Coefficients"->If[parts===<||>,<||>,Association@Map[Function[b,b-><|
      "Operation"->"Laurent","Variable"->x,"Point"->step["Point"],"Order"->nx,
      "Coefficients"->Association@SortBy[Normal@KeySelect[parts,#[[2]]===b&]/.Rule[{j_,_},v_]:>Rule[j,v],First]|>],
    Union[Keys[parts][[All,2]]]]]]
];

(* One step on a node; the later steps give the coincidence points and the
   orders the residues need. *)
orderedLimitApply[node_,step_Association,later_List] := Which[
  !AssociationQ[node] || !KeyExistsQ[node,"Operation"],
    Switch[step["Operation"],
      "Laurent",orderedLimitLaurent[node,step],
      "PrincipalParts",orderedLimitPrincipal[node,step,later],
      "Limit",With[{p=step["Parameter"],point=step["Point"]},
        With[{series=If[FreeQ[node,_RegularFactor],None,orderedLimitSeries[node,{p,point,0}]]},
          Limit[If[Head[series]===SeriesData,Normal[series],scalarFunctionEvaluate[node]],p->point]]]],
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
    Module[{plan=orderedLimitMovingData[node,step],values},
      If[FailureQ[plan],Return[plan,Module]];
      values=Map[orderedLimitApply[#["Expression"],#["Step"],{}]&,plan["Inputs"]];
      If[AnyTrue[values,FailureQ],Return[SelectFirst[values,FailureQ],Module]];
      orderedLimitMovingAssemble[KeyDrop[node,"Coefficients"],step,KeyTake[plan,{"Powers","Delta"}],values]],
  node["Operation"]==="Laurent",
    Module[{children=Map[orderedLimitApply[#,step,later]&,node["Coefficients"]]},
      If[AnyTrue[children,FailureQ],SelectFirst[Values[children],FailureQ],Append[node,"Coefficients"->children]]],
  node["Operation"]==="PrincipalParts",
    Module[{poles,remainder,original},
      poles=If[MemberQ[{"Limit","Laurent"},step["Operation"]] && step["Parameter"]===node["Parameter"],node["Poles"],
        Map[Append[#,"Residue"->orderedLimitApply[#["Residue"],orderedLimitResidueStep[node,#,step,later],later]]&,node["Poles"]]];
      remainder=If[orderedLimitSplitPrincipalQ[node,step],
        original=node["Remainder"]+Total[(#["Residue"]/(node["Parameter"]-#["Location"])^#["Order"])&/@node["Poles"]];
        original=orderedLimitApply[original,step,later];
        If[FailureQ[original],original,orderedLimitSubtractParts[original,poles,node["Parameter"],step]],
        orderedLimitApply[node["Remainder"],step,later]];
      Which[AnyTrue[poles,FailureQ[#["Residue"]]&],SelectFirst[Lookup[poles,"Residue"],FailureQ],
        FailureQ[remainder],remainder,
        True,Join[node,<|"Poles"->poles,"Remainder"->remainder|>]]],
  True,node
];

(* The tree of a value under its declared ordered limits. A Laurent step's
   relation also rewrites the points of the steps after it. *)
orderedLimitExpansion[value_,steps_List] := Block[{$orderedLimitSeriesCache=<||>},Module[{tree=value,list=steps,current},
  Do[current=list[[i]];
    tree=orderedLimitApply[tree,current,Drop[list,i]];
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
  rules=Map[Function[s,Module[{canonical,args},
      canonical=integralCanonicalBound[s];
      args=Select[parameters,!FreeQ[s,#]&];
      If[!KeyExistsQ[atoms,canonical],With[{r=orderedLimitRegularAtom[Length[atoms]+1]},
        atoms[canonical]=r;table[r]=<|"Integral"->canonical,"Parameters"->args|>]];
      RegularFactor[s]->RegularFactor[atoms[canonical]@@args]]],
    DeleteDuplicates@Cases[e,RegularFactor[s_ScalarIntegral]:>s,{0,Infinity}]];
  (* The integrals are exact expression keys. Compiling thousands of large
     nested integrals as separate pattern rules is needlessly expensive;
     one structural rule looks up the already numbered expression. *)
  rules=Association[rules];
  {e/.s:RegularFactor[_ScalarIntegral]:>Lookup[rules,Key[s]],table}];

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
  Derivative[n__][r_orderedLimitRegularAtom/;KeyExistsQ[values,r]][pt___]:>
    With[{value=(Times@@Factorial[{n}]) values[r][{pt}][{n}]},value/;True],
  (r_orderedLimitRegularAtom/;KeyExistsQ[values,r])[pt___]:>
    With[{value=values[r][{pt}][ConstantArray[0,Length[{pt}]]]},value/;True]};

(* A function on the leaves of a tree. *)
orderedLimitLeafMap[f_,node_] := Which[
  AssociationQ[node] && node["Operation"]==="Laurent",Append[node,"Coefficients"->Map[orderedLimitLeafMap[f,#]&,node["Coefficients"]]],
  AssociationQ[node] && node["Operation"]==="PrincipalParts",
    Join[node,<|"Poles"->Map[Append[#,"Residue"->orderedLimitLeafMap[f,#["Residue"]]]&,node["Poles"]],
      "Remainder"->orderedLimitLeafMap[f,node["Remainder"]]|>],
  True,f[node]];

(* The summands of e as a linear combination: a sum is its terms, and a
   product in which one sum holds more than half of the leaves is that sum
   with the other factors on each term. No other product is distributed. *)
orderedLimitLinearSummands[e_] := Which[
  Head[e]===Plus,Join@@(orderedLimitLinearSummands/@List@@e),
  Head[e]===Times,With[{sums=Select[List@@e,Head[#]===Plus&]},
    If[sums==={},{e},With[{sum=First[MaximalBy[sums,LeafCount]]},
      If[2 LeafCount[sum]<=LeafCount[e],{e},
        With[{rest=DeleteCases[e,sum,{1},1]},Join@@(orderedLimitLinearSummands[rest #]&/@List@@sum)]]]]],
  True,{e}];

(* The tree of a sum from the trees of its summands under the same steps:
   every step is linear, so equal Laurent powers add, the residues of equal
   poles add, the remainders add, and leaves add. *)
orderedLimitTreeSum[trees_List] := Which[
  AllTrue[trees,AssociationQ[#] && #["Operation"]==="Laurent"&],
    Append[First[trees],"Coefficients"->KeySort[Merge[Lookup[trees,"Coefficients"],orderedLimitTreeSum]]],
  AllTrue[trees,AssociationQ[#] && #["Operation"]==="PrincipalParts"&],
    Join[First[trees],<|"Poles"->KeyValueMap[<|"Location"->#1[[1]],"Order"->#1[[2]],"Residue"->orderedLimitTreeSum[#2]|>&,
        GroupBy[Join@@Lookup[trees,"Poles"],({Together[#["Location"]],#["Order"]}&)->(#["Residue"]&)]],
      "Remainder"->orderedLimitTreeSum[Lookup[trees,"Remainder"]]|>],
  True,Total[trees]];

(* The logarithm of a real x whose factors have signs known under the facts,
   on the principal branch: the logarithms of the absolute values of its
   factors, a rational content as logarithms of primes, plus I Pi when x is
   negative. Another argument keeps its logarithm. *)
orderedLimitRealLog[x_,facts_] := Module[{r,factors,content,signs},
  Which[
    (IntegerQ[x] || Head[x]===Rational) && x>0,Return[Total[#[[2]] Log[#[[1]]]&/@FactorInteger[x]]],
    (IntegerQ[x] || Head[x]===Rational) && x<0,Return[Total[#[[2]] Log[#[[1]]]&/@FactorInteger[-x]]+I Pi]];
  r=Together[x];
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
   (orderedLimitRealLog), and each leaf is collected in the Taylor
   coefficients of its regular atoms, its logarithms, polylogarithmic, zeta
   and PolyGamma constants, EulerGamma and Sqrt[Pi], every coefficient over a
   common denominator. Imaginary parts that cancel do not appear. A declared
   scalar function at its arguments is its definition in this form, taken
   once with the functions it calls already in this form: the shared
   coefficients of an expansion are never written out before they combine.
   Single-use scalar functions are inlined directly into their sole caller,
   and when realLogsReadyQ is True (e.g. summing already real-form trees),
   redundant Log decomposition passes are skipped. *)
orderedLimitRealForm[tree_,facts_,realLogsReadyQ_:False] := Module[
  {logs=<||>,values=<||>,refCount=<||>,seen=<||>,hasSFs,countSF,log,real,value,expandRaw,collectCoeff,taylor,constant,root},
  hasSFs=AssociationQ[$scalarFunctions] && $scalarFunctions=!=<||>;
  If[hasSFs,
    countSF[e_] := Scan[Function[c,
      refCount[c]=Lookup[refCount,Key[c],0]+1;
      If[!KeyExistsQ[seen,c],seen[c]=True;countSF[scalarFunctionBody[c]]]],
      Cases[e,_?scalarFunctionQ,{0,Infinity}]];
    orderedLimitLeafMap[(countSF[#];Null)&,tree]];
  log[x_] := Lookup[logs,Key[x],logs[x]=orderedLimitRealLog[x,facts]];
  expandRaw[e_] := If[!hasSFs,
    If[TrueQ[realLogsReadyQ],e,e/.Log[x_]:>log[x]],
    Module[{hasSFLog=!FreeQ[e,Log[x_]/;!FreeQ[x,_?scalarFunctionQ]],
            step1=If[TrueQ[realLogsReadyQ],e,e/.Log[x_]/;FreeQ[x,_?scalarFunctionQ]:>log[x]]},
      If[FreeQ[step1,_?scalarFunctionQ],step1,
        With[{sub=step1/.c_?scalarFunctionQ:>value[c]},
          If[hasSFLog,sub/.Log[x_]:>log[x],sub]]]]];
  (* Without non-rational denominators (other than root = Sqrt[Pi]), Expand
     cancels imaginary parts and combines rational-symbol coefficients in C
     without calling Together on every constant monomial. *)
  collectCoeff[f_,cVars_List] := With[{fn=If[
      FreeQ[f,Power[b_/;b=!=root && !IntegerQ[b] && Head[b]=!=Rational,_?Negative]],Expand,Together]},
    If[cVars==={},fn[f],Collect[f,cVars,fn]]];
  real[f0_] := Module[{f=f0,atoms,constants,hasPi,rules,cVars,res},
    If[NumericQ[f] && FreeQ[f,_Log|_PolyLog|_Zeta|_PolyGamma|EulerGamma|Pi],Return[f]];
    atoms=If[FreeQ[f,_orderedLimitRegularAtom],{},
      DeleteDuplicates@Cases[f,Derivative[__][_orderedLimitRegularAtom][___]|_orderedLimitRegularAtom[___],{0,Infinity}]];
    constants=DeleteDuplicates@Cases[f,_Log|_PolyLog|_Zeta|_PolyGamma|EulerGamma,{0,Infinity}];
    hasPi=!FreeQ[f,Pi];
    If[atoms==={} && constants==={} && !hasPi,Return[collectCoeff[f,{}]]];
    cVars=Join[Array[constant,Length[constants]],If[hasPi,{root},{}]];
    rules=Join[Thread[atoms->Array[taylor,Length[atoms]]],Thread[constants->Array[constant,Length[constants]]]];
    If[rules=!={},f=f/.Dispatch[rules]];
    If[hasPi,f=f/.Power[Pi,p_]:>root^(2 p)/.Pi->root^2];
    (* a leaf can hold thousands of Taylor coefficients, and collecting in
       them one after another nests as deep: their monomials are grouped in
       one pass over the terms, and each coefficient is collected in the
       few other constants *)
    res=If[atoms==={},
      collectCoeff[f,cVars],
      f=Expand[f,_taylor];
      f=GroupBy[Map[Function[term,With[{factors=If[Head[term]===Times,List@@term,{term}]},
          Times@@Select[factors,!FreeQ[#,_taylor]&]->Times@@Select[factors,FreeQ[#,_taylor]&]]],
        If[Head[f]===Plus,List@@f,{f}]],First->Last,collectCoeff[Total[#],cVars]&];
      Total[KeyValueMap[#1 #2&,f]]];
    If[hasPi,res=res/.root->Sqrt[Pi]];
    If[rules=!={},res=res/.Dispatch[Reverse/@rules]];
    res];
  value[q_] := If[Lookup[refCount,Key[q],0]<=1,
    expandRaw[scalarFunctionBody[q]],
    Lookup[values,Key[q],values[q]=real[expandRaw[scalarFunctionBody[q]]]]];
  orderedLimitLeafMap[real[expandRaw[#]]&,tree]
];

ClearAll[OrderedLimitExpansion,OrderedLimitRealForm,OrderedLimitTreeSum,OrderedLimitRegularAtoms,
  OrderedLimitLinearSummands,OrderedLimitLeafMap,OrderedLimitMonomialParts,OrderedLimitAtomValues,OrderedLimitAtomIndices];
OrderedLimitExpansion::usage = "OrderedLimitExpansion[expr, steps] applies the declared Laurent, PrincipalParts and Limit steps in order and returns a tree of exact coefficients.";
OrderedLimitRealForm::usage = "OrderedLimitRealForm[tree, assumptions] puts the leaves of an ordered-limit tree into real form under assumptions, resolving scalar function definitions in scope.";
OrderedLimitTreeSum::usage = "OrderedLimitTreeSum[{tree1, ...}] adds a nonempty list of trees produced by the same ordered limits, summing matching Laurent coefficients and pole residues.";
OrderedLimitRegularAtoms::usage = "OrderedLimitRegularAtoms[expr, steps] replaces regular scalar integrals by atoms and returns {expression, atoms}. The table records the integral and its dependent parameters for each atom.";
OrderedLimitLinearSummands::usage = "OrderedLimitLinearSummands[expr] returns the linear summands used to schedule ordered expansion, preserving products except for a dominant sum factor.";
OrderedLimitLeafMap::usage = "OrderedLimitLeafMap[f, tree] applies f to every exact leaf, retaining the Laurent and principal-part nodes.";
OrderedLimitMonomialParts::usage = "OrderedLimitMonomialParts[expr, regulator, coordinates] returns monomial -> coefficient rules, distributing regulator-dependent arithmetic. regulator and coordinates can be patterns such as Alternatives of the corresponding symbols.";
OrderedLimitAtomIndices::usage = "OrderedLimitAtomIndices[tree, atoms] returns an association atom -> (point -> list of Taylor multi-indices) for the coefficients required in tree.";
OrderedLimitAtomValues::usage = "OrderedLimitAtomValues[tree, values] inserts the Taylor coefficients values[atom][point][index] and converts them to derivatives where required.";
OrderedLimitExpansion[expr_,steps_List] := orderedLimitExpansion[expr,steps];
OrderedLimitRealForm[tree_,assumptions_] := orderedLimitRealForm[tree,assumptions];
OrderedLimitTreeSum[trees:{__}] := orderedLimitTreeSum[trees];
OrderedLimitRegularAtoms[expr_,steps_List] := orderedLimitRegularAtoms[expr,steps];
OrderedLimitLinearSummands[expr_] := orderedLimitLinearSummands[expr];
OrderedLimitLeafMap[f_,tree_] := orderedLimitLeafMap[f,tree];
OrderedLimitMonomialParts[expr_,regulator_,coordinates_] := orderedLimitMonomialParts[expr,regulator,coordinates];
OrderedLimitAtomIndices[tree_,atoms_Association] := orderedLimitAtomIndices[tree,atoms];
OrderedLimitAtomValues[tree_,values_Association] := orderedLimitAtomValues[tree,values];
