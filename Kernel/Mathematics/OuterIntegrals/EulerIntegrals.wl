(* Euler-type integrals over the unit cube (stage 06),
     Integrate[c N(x) Prod_j P_j(x)^e_j, x in [0, 1]^n],
   N and P_j polynomials, the exponents e_j linear in the regulators. A
   piece is <|"Variables" -> x, "Terms" -> {term..}|>, a sum of terms
   <|"Coefficient", "Numerator", "Factors" -> {{P, e}..}|> on one cube; the
   integral is the sum over the pieces.

   Factorization: x_i and 1 - x_i factors are the monomials at the two ends
   of x_i; every other factor (a unit) has no zero inside the cube and
   vanishes on its boundary only on faces x_S = v_S on which it vanishes
   identically, decided exactly.

   Ordered Mellin integration: when the units have same-sign Bernstein
   coefficients, their initial forms have no zero in the positive angular
   domains. Integrate the original cube in a linearly reducible order as
   an iterated finite part, and add the resonant radial Taylor coefficients
   on every boundary ray. The pivot is the last supported coordinate in
   that order. Its other coordinates range over the entire positive
   orthant, compactified to a cube; only the prefix before the pivot is
   continued recursively. This supplies endpoint and overlapping-face
   poles without introducing sector interfaces. Every node retains the
   induced order. Separable cubes instead have their exact Gamma value.

   Sectors, for cubes outside that form: at a face x_S = v_S, |S| >= 2,
   where units vanish, the rays of
   a resolution of these units give the scaling exponents |w| + d_w of each
   term (eulerRayExponent). Where one is nonpositive at the point of the
   ordered limits for some term, the whole piece is cut into the primary
   sectors of a smallest set of local coordinates on which a unit that is
   not a monomial times a unit vanishes; each sector is mapped onto the
   cube. A coordinate of that set whose other end is singular is first
   split at 1/2. This is repeated until no face diverges: then every
   singularity at the point lies on the coordinate faces. The maps are
   changes of variables of the whole sum; no term is divided or
   differentiated. The interface y_i = y_j of the two sectors of a pair
   brings letters that the piece before the map does not have; when
   neither sector needs further resolution, the piece is linearly
   reducible with one of the pair innermost and a sector is not, the two
   sectors are glued: their leaves in all variables are integrated in the
   local coordinates of the piece, the inner variable piecewise at the
   interface, where their main densities cancel (eulerGlueLeaves).

   Merging: the resolved pieces of one dimension are terms on one cube with
   canonical variables, and their sum is one integrand.

   Expansion: the terms are classed by the non-integer parts of their end
   exponents; each class is one integrand with its common end monomials.
   At an end whose exponent a is a negative integer at the point, the Taylor
   term k = -1 - a of the whole class, whose integral 1/(a + k + 1) has a
   pole there, is subtracted and integrated exactly, a term in the remaining
   variables. The other powers of the end are not subtracted: for a power
   other than -1 at the point the finite part at the end of the integral of
   the expanded integrand is the expansion of its meromorphic continuation.
   Taylor coefficients are taken from truncated power series of the
   expression tree. All leaves of one dimension, with their exact
   prefactors, are expanded jointly in the regulators through the declared
   order, and their distinct parts are integrated together by multiple
   polylogarithms in one linearly reducible variable order
   (Polylogarithms.wl), each with finite parts at the ends. Rational leaves,
   including polynomials in admissible real logarithms, with coordinate endpoint
   poles can first have their complete principal
   parts integrated exactly; the regular remainders admit coupled product
   coordinates without changing those finite parts. *)
ClearAll[eulerPositional,eulerBernsteinSign,eulerSign,eulerFactorize,eulerExponentInteger,eulerStrata,eulerFaceZerosQ,eulerLocal,eulerStrip,eulerMonomialUnitQ,
  eulerResolutionRays,eulerRayExponent,eulerUnits,eulerCheckZeros,eulerDivergentFaces,eulerMapTerms,eulerSectors,eulerResolve,eulerUnitsReducibleQ,eulerChain,eulerChainIntervals,eulerRename,
  $eulerSigns,$eulerZeros];

(* The cube variables by position: a decision about a polynomial on the
   cube depends only on it in these. *)
eulerPositional[n_Integer] := eulerPositional[n]=Table[Symbol["EFTrix`Private`eulerPosition$"<>ToString[i]],{i,n}];

(* The sign of a polynomial with Bernstein coefficients of one sign, not
   all zero, on the cube: it has that sign in the open cube. With
   x = z/(1 + z) and the factors (1 + z_i)^deg_i the Bernstein coefficients
   are the coefficients in z up to positive factors. None otherwise. *)
eulerBernsteinSign[q_,y_List] := Module[{z=Table[Unique["z"],{Length[y]}],r,cs},
  r=Together[(q/.Thread[y->z/(1+z)]) Times@@MapThread[(1+#1)^Exponent[q,#2]&,{z,y}]];
  If[!PolynomialQ[r,z],Return[None]];
  cs=Last/@CoefficientRules[r,z];
  Which[AllTrue[cs,TrueQ[#>=0]&] && AnyTrue[cs,TrueQ[#>0]&],1,
    AllTrue[cs,TrueQ[#<=0]&] && AnyTrue[cs,TrueQ[#<0]&],-1,
    True,None]];

(* The sign of a polynomial without zero in the open cube: from its
   Bernstein coefficients, or else read at its centre after an exact
   decision that it has no zero inside; 0 when it vanishes inside. The
   decisions are kept in $eulerSigns, by the polynomial in positional
   variables. *)
eulerSign[p_,x_List] := If[AssociationQ[$eulerSigns],
  With[{y=eulerPositional[Length[x]]},With[{q=p/.Thread[x->y]},
    Lookup[$eulerSigns,Key[q],$eulerSigns[q]=Module[{b},Which[
      FreeQ[q,Alternatives@@y],Sign[q],
      (b=eulerBernsteinSign[q,y])=!=None,b,
      Quiet[FindInstance[q==0 && And@@(0<#<1&/@y),y,Reals]]=!={},0,
      True,Sign[q/.Thread[y->1/2]]]]]]],
  Block[{$eulerSigns=<||>},eulerSign[p,x]]];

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
  (* Extract explicit endpoint monomials without factoring the polynomial
     numerator. Its remaining zeros are accounted for by the polynomial
     endpoint jets and face degrees. Expanding and factoring its scalar
     parameters here needlessly destroys a compact candidate density. *)
  list=Map[If[Head[#]===Power && IntegerQ[#[[2]]],{#[[1]],#[[2]]},{#,1}]&,
    If[Head[numerator]===Times,List@@numerator,{numerator}]];numerator=1;
  Do[With[{p=f[[1]],e=f[[2]]},Which[
      MemberQ[x,p],low[p]+=e,
      MatchQ[Expand[1-p],Alternatives@@x],high[Expand[1-p]]+=e,
      True,numerator=numerator p^e]],{f,list}];
  units=Select[Normal@GroupBy[units,First->Last,Total[#]&],Expand[Last[#]]=!=0&];
  <|"Variables"->x,"Coefficient"->c,"Numerator"->numerator,"Low"->low,"High"->high,
    "Units"->(List@@@units)|>
];


(* The integer part of an exponent: exponents belong to the same class
   precisely when they differ by an explicit integer; no parameter
   specialization is used. *)
eulerExponentInteger[e_] := With[{a=Expand[e]},
  Floor[Total[Cases[If[Head[a]===Plus,List@@a,{a}],_Integer|_Rational]]]];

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
  Quiet[FindInstance[u==0 && And@@(0<=#<=1&/@x) &&
      And@@Map[Function[F,Or@@(x[[#]]!=F[[2,#]]&/@F[[1]])],faces],x,Reals]]==={});

(* A polynomial in the local coordinates at a face, y_i = x_i for v_i = 0
   and 1 - x_i for v_i = 1, written in the same symbols. Expand only in
   these coordinates; scalar coefficient algebra does not enter the
   monomial support used for the face degrees. *)
eulerLocal[p_,x_List,v_List] := Expand[p/.Thread[x->MapThread[If[#2===0,#1,1-#1]&,{x,v}]],Alternatives@@x];

(* A polynomial divided by its monomial content; whether it is a monomial
   times a polynomial not vanishing at the origin. *)
eulerStrip[q_,u_List] := With[{e=CoefficientRules[Expand[q],u][[All,1]]},Expand[q/Times@@(u^(Min/@Transpose[e]))]];
eulerMonomialUnitQ[q_,u_List] := With[{e=CoefficientRules[Expand[q],u][[All,1]]},MemberQ[e,Min/@Transpose[e]]];

(* The rays of a resolution of the polynomials vanishing at the origin:
   primary sectors u_i -> u_j u_i over a smallest set of coordinates whose
   vanishing makes a polynomial vanish, until each is a monomial times a
   unit; a chart's rays are the exponent vectors of its coordinates. With
   the coordinate rays they span a fan on whose cones every scaling degree
   below is linear. Each chart acts injectively on monomial exponents, so
   coefficients cannot cancel in a chart. Carry only their supports;
   removing monomial content subtracts the componentwise minimum. *)
eulerResolutionRays[ps_List,u_List] := Module[{go,strip,n=Length[u],zero},
  zero=ConstantArray[0,n];
  strip[support_] := With[{low=Min/@Transpose[support]},Sort[(#-low)&/@support]];
  go[qs_,m_,depth_] := With[{bad=SelectFirst[qs,!MemberQ[#,zero]&,None]},
    Which[
      bad===None,Transpose[m],
      depth>12,Throw[None,eulerIntegrate],
      True,With[{s=SelectFirst[Subsets[Range[n],{1,n}],
          Function[set,AllTrue[bad,Total[#[[set]]]>0&]]]},
        DeleteDuplicates[Join@@Map[Function[j,Module[{mm=m},
          mm[[All,j]]=Total[m[[All,s]],{2}];
          go[strip/@Map[Function[support,Map[Function[e,
            ReplacePart[e,j->Total[e[[s]]]]],support]],qs],mm,depth+1]]],s]]]]];
  DeleteDuplicates[#/(GCD@@#)&/@Join[
    go[strip[CoefficientRules[Expand[#],u][[All,1]]]&/@ps,IdentityMatrix[n],0],IdentityMatrix[n]]]
];


(* The exponent |w| + d_w of a term along w at the face x = v: the
   w-weighted exponents of the ends meeting the face plus the w-degrees at v
   of its units and numerator, degree[p, v, w] the w-degree of the lowest
   part of p at v. The integral converges in that direction at the point of
   the ordered limits when it is positive. *)
eulerRayExponent[t_Association,{v_List,w_List},degree_] := With[{x=t["Variables"]},
  Total[w]+Sum[If[w[[i]]===0,0,w[[i]] If[v[[i]]===0,t["Low"],t["High"]][x[[i]]]],{i,Length[x]}]+
    Total[#[[2]] degree[#[[1]],v,w]&/@t["Units"]]+degree[t["Numerator"],v,w]];

eulerUnits[terms_List] := DeleteDuplicates[Join@@(#["Units"][[All,1]]&/@terms)];

(* Every unit vanishes on the closed cube only on the faces on which it
   vanishes identically; otherwise the piece is not of this form. A unit
   with Bernstein coefficients of one sign vanishes exactly where all its
   Bernstein polynomials with nonzero coefficient do, a union of faces on
   which it vanishes identically. The decisions are kept in $eulerZeros, by
   the unit in positional variables. *)
eulerCheckZeros[terms_List,x_List] := Module[{units=eulerUnits[terms],strata,y=eulerPositional[Length[x]]},
  strata=eulerStrata[units,x];
  Do[With[{u=units[[k]]/.Thread[x->y]},If[!TrueQ[Lookup[$eulerZeros,Key[u],$eulerZeros[u]=
        eulerBernsteinSign[u,y]=!=None || eulerFaceZerosQ[u,y,If[strata==={},{},Pick[strata[[All,1]],strata[[All,2,k]]]]]]],
      Throw[None,eulerIntegrate]]],{k,Length[units]}]];

(* The faces x_S = v_S, |S| >= 2, on which units vanish, with the rays of a
   resolution of these units there along which some term diverges at the
   point: {{S, v}, rays}, faces with fewer coordinates first. *)
eulerDivergentFaces[terms_List,x_List,val0_] := Module[{units=eulerUnits[terms],cache=<||>,degree,faces},
  degree[p_,at_,weight_] := Which[
    FreeQ[p,Alternatives@@x],0,
    Head[p]===Times,Total[degree[#,at,weight]&/@List@@p],
    Head[p]===Power && IntegerQ[p[[2]]],p[[2]] degree[p[[1]],at,weight],
    True,Min[weight.#&/@Lookup[cache,Key[{p,at}],cache[{p,at}]=CoefficientRules[eulerLocal[p,x,at],x][[All,1]]]]];
  faces=Map[Function[F,Module[{S=F[[1,1]],v=F[[1,2]],rays},
    rays=ReplacePart[ConstantArray[0,Length[x]],Thread[S->#]]&/@
      eulerResolutionRays[eulerLocal[#,x,v]&/@Pick[units,F[[2]]],x[[S]]];
    {F[[1]],Select[rays,Function[w,Count[w,_?Positive]>1 &&
      AnyTrue[terms,val0[eulerRayExponent[#,{v,w},degree]]<=0&]]]}]],eulerStrata[units,x]];
  SortBy[Select[faces,#[[2]]=!={}&],Length[#[[1,1]]]&]
];

(* Terms after the change of variables x -> x /. rules with the Jacobian
   factor, factorized again. *)
eulerMapTerms[terms_List,x_List,rules_List,jacobian_] := With[{all=Thread[x->(x/.rules)]},
  eulerFactorize/@Map[Function[t,<|"Variables"->x,"Coefficient"->t["Coefficient"],"Numerator"->(t["Numerator"]/.all),
    "Factors"->Join[{{jacobian,1}},Map[{#/.all,t["Low"][#]}&,x],Map[{(1-#)/.all,t["High"][#]}&,x],
      {#[[1]]/.all,#[[2]]}&/@t["Units"]]|>],terms]];

(* The terms of one cube as resolved pieces, each a list of terms on the
   cube with no divergent face. At the first divergent face, in local
   coordinates y_i = x_i (v_i = 0) or 1 - x_i (v_i = 1), a unit that is
   not a monomial times a unit vanishes when the coordinates of a smallest
   set s do; sector j of s, where y_j is the largest of them, is mapped
   onto the cube by y_i -> y_j y_i (i in s, i != j), Jacobian
   y_j^(|s| - 1), the new coordinates of s being the local ones. A
   coordinate of s whose other end is singular at the point, or is a
   direction of divergence of a face there, is first split at 1/2, each
   half mapped onto the cube with Jacobian 1/2. Interfaces of these maps,
   y_i = y_j and x_i = 1/2, bring letters that the piece before them does
   not have: when a piece is linearly reducible with z innermost, its
   resolution has a piece that is not, and every map below it moves only
   z and at most one other coordinate a, the pieces below it are glued
   along z (eulerChain). None beyond twelve levels. *)
eulerSectors[x_List,terms_List,val0_,depth_Integer] := #["Piece"]&/@eulerResolve[x,terms,val0,depth];

(* The resolved pieces with "Map": the coordinates of the piece passed in
   as functions of the coordinates of the resolved piece. *)
eulerResolve[x_List,terms_List,val0_,depth_Integer] := Module[{faces,S,v,bad,s,far,branches,children},
  If[terms==={},Return[{}]];
  If[depth>12,Throw[None,eulerIntegrate]];
  eulerCheckZeros[terms,x];
  faces=eulerDivergentFaces[terms,x,val0];
  If[faces==={},Return[{<|"Piece"->terms,"Map"->x|>}]];
  {S,v}=faces[[1,1]];
  bad=SelectFirst[Select[eulerLocal[#,x,v]&/@eulerUnits[terms],(#/.Thread[x[[S]]->0])===0&],
    !eulerMonomialUnitQ[#,x[[S]]]&];
  s=SelectFirst[Subsets[S,{1,Length[S]}],Function[set,Expand[eulerStrip[bad,x[[S]]]/.Thread[x[[set]]->0]]===0]];
  far=Select[s,Function[i,AnyTrue[terms,val0[If[v[[i]]===0,#["High"],#["Low"]][x[[i]]]]<=-1&] ||
    AnyTrue[faces,#[[1,2,i]]=!=v[[i]] && AnyTrue[#[[2]],Function[w,w[[i]]>0]]&]]];
  (* {rules, Jacobian} of each branch *)
  branches=If[far=!={},With[{i=First[far]},{{x[[i]]->#},1/2}&/@If[v[[i]]===0,{x[[i]]/2,1-x[[i]]/2},{1-x[[i]]/2,x[[i]]/2}]],
    Map[Function[j,{Map[Function[i,x[[i]]->With[{e=If[i===j,x[[j]],x[[j]] x[[i]]]},If[v[[i]]===0,e,1-e]]],s],
      x[[j]]^(Length[s]-1)}],s]];
  children=Join@@Map[Function[br,Map[<|#,"Map"->((x/.br[[1]])/.Thread[x->#["Map"]])|>&,
    eulerResolve[x,eulerMapTerms[terms,x,br[[1]],br[[2]]],val0,depth+1]]],branches];
  eulerChain[x,terms,children]
];

(* Linear reducibility of the units of terms with prefix as the first
   variables; the last variable may have letters of any degree. *)
eulerUnitsReducibleQ[terms_List,x_List,prefix_List] := Module[{sets=<||>,reduce,full},
  reduce[p_] := Lookup[sets,Key[p],sets[p]=If[p==={},
    eulerIrreducible[Join[eulerUnits[terms],x,1-x],x],
    With[{r=reduce[Most[p]]},If[r===None,None,eulerReduce[r,Last[p],x]]]]];
  full[p_] := If[Length[p]===Length[x],{},reduce[p]];
  If[prefix=!={} && full[prefix]===None,False,eulerOrderSearch[x,prefix,full,#&]=!=None]];

(* The pieces below a linearly reducible piece glued along its coordinate
   z = x_b: when a plain piece below is not reducible and their maps move
   only z and at most one other coordinate a, at fixed a each piece k
   covers an interval (c_(k-1), c_k) of z, and with 0 = c_0 < .. < c_m = 1
     <|"Glue" -> <|"Inner" -> b, "Outer" -> a or None,
       "Pieces" -> {<|"Terms", "Map", "Interval" -> {c_(k-1), c_k}|>..}|>|>
   in that order (eulerGlueLeaves). The pieces otherwise unchanged. *)
eulerChain[x_List,terms_List,children_List] := Module[{plain,moved,b,a,pieces},
  plain=Select[children,ListQ[#["Piece"]]&];
  If[Length[children]<2 || Length[plain]<Length[children] || AllTrue[plain,eulerUnitsReducibleQ[#["Piece"],x,{}]&],Return[children]];
  moved=Union@@Map[Function[c,Flatten[Position[MapThread[#1=!=#2&,{c["Map"],x}],True]]],children];
  If[Length[moved]>2,Return[children]];
  b=SelectFirst[moved,eulerUnitsReducibleQ[terms,x,{x[[#]]}]&,None];
  If[b===None,Return[children]];
  a=SelectFirst[DeleteCases[moved,b],True&,None];
  pieces=eulerChainIntervals[children,x,b,a];
  If[pieces===None,children,{<|"Piece"-><|"Glue"-><|"Inner"->b,"Outer"->a,"Pieces"->pieces|>|>,"Map"->x|>}]
];

(* The interval of z = x_b at fixed a = x_a that each piece covers, from
   the images of the faces u_b, u_a = 0, 1 of its cube; the pieces ordered
   so that consecutive intervals meet and cover (0, 1) for every a in
   (0, 1), decided exactly. None otherwise. *)
eulerChainIntervals[children_List,x_List,b_,a_] := Module[{aa=Unique["chain"],ends,lessQ,chain,rest,next},
  (* ForAll holds its variable: inject the symbol itself *)
  lessQ[p_,q_] := With[{v=aa},TrueQ[Resolve[ForAll[v,0<v<1,Together[p]<=Together[q]],Reals]]];
  ends[c_] := Module[{zmap=c["Map"][[b]],amap=If[a===None,aa,c["Map"][[a]]],cands},
    cands=DeleteDuplicates[Together/@Flatten[Table[Module[{fz=zmap/.x[[side[[1]]]]->side[[2]],fa=amap/.x[[side[[1]]]]->side[[2]],other},
      other=If[a===None,{},DeleteCases[{x[[b]],x[[a]]},x[[side[[1]]]]]];
      Which[
        a===None,If[FreeQ[fz,Alternatives@@x],{fz},{}],
        FreeQ[fa,Alternatives@@other],{},
        True,With[{sol=Solve[fa==aa,other]},If[Length[sol]===1,{fz/.sol[[1]]},{}]]]],
      {side,Tuples[{DeleteCases[{b,a},None],{0,1}}]}]]];
    cands=Select[cands,FreeQ[#,Alternatives@@x]&];
    If[Length[cands]<2,None,{SelectFirst[cands,Function[p,AllTrue[cands,lessQ[p,#]&]],None],
      SelectFirst[cands,Function[p,AllTrue[cands,lessQ[#,p]&]],None]}]];
  rest=Map[Function[c,<|c,"Interval"->ends[c]|>],children];
  If[MemberQ[rest[[All,"Interval"]],None|{___,None,___}],Return[None]];
  chain={};next=0;
  While[rest=!={},
    With[{k=SelectFirst[Range[Length[rest]],Together[rest[[#,"Interval",1]]-next]===0&,None]},
      If[k===None,Return[None,Module]];
      AppendTo[chain,rest[[k]]];next=rest[[k,"Interval",2]];rest=Delete[rest,k]]];
  If[Together[next-1]=!=0,Return[None]];
  Map[<|"Terms"->#["Piece"],"Map"->#["Map"],"Interval"->(#["Interval"]/.aa->If[a===None,aa,x[[a]]])|>&,chain]
];

(* A factorized term in the variables y instead of x. *)
eulerRename[t_Association,x_List,y_List] := With[{r=Thread[x->y]},
  <|t,"Variables"->y,"Numerator"->(t["Numerator"]/.r),"Low"->AssociationThread[y,Lookup[t["Low"],x]],
    "High"->AssociationThread[y,Lookup[t["High"],x]],"Units"->(t["Units"]/.r)|>];

ClearAll[eulerPowers,eulerExpression,eulerEndpointPolynomials,eulerEndpointLeading,eulerEndpointRegularValue,eulerEndpointValue,eulerEndpointJet,eulerExpand,eulerExpandSubtraction,eulerExpandTerms,eulerUnsubtracted,
  eulerPieceTerms,eulerPieceCount,eulerPieceRename,eulerChainTransport,eulerGlueLeaves,eulerIrreducible,eulerReduce,eulerOrderSearch,eulerProductSeries,eulerLambdaSeries,eulerCoefficient0,eulerBetaValue,eulerBetaCoordinates,eulerLeafOrder,eulerLeaves,eulerZeroTreeQ,eulerClasses,eulerLimitPoint,eulerTruncation,
  eulerClassGroups,eulerClass,eulerIntegrate];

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
    q===v,at,
    MemberQ[{Times,Plus},Head[q]],Map[go,q],
    Head[q]===Power && FreeQ[q[[2]],v],
      With[{b=go[q[[1]]]},If[!(IntegerQ[q[[2]]] && q[[2]]>0) && Expand[b]===0,Throw[None,eulerEndpointRegularValue],b^q[[2]]]],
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

(* The Taylor coefficients of e through order n at the end at of v, in
   powers of v (at = 0) or 1 - v (at = 1), from truncated power series of
   its subexpressions: products by truncated convolution, a power with
   exponent p free of v by Miller's recurrence
     P_m = Sum[((p + 1) i - m) b_i P_(m - i), {i, 1, m}]/(m b_0),
   which needs a base not identically zero at the end. Logarithms use
   b (Log[b])' = b' with the same nonzero-base condition. None otherwise. *)
eulerEndpointJet[e_,v_,at_,n_Integer] := Catch[Module[{memo=<||>,jet,multiply,zero=ConstantArray[0,n+1]},
  multiply[a_List,b_List] := Table[Total[Table[If[a[[i+1]]===0 || b[[j-i+1]]===0,0,a[[i+1]] b[[j-i+1]]],{i,0,j}]],{j,0,n}];
  jet[q_] := Lookup[memo,Key[q],memo[q]=Which[
    FreeQ[q,v],ReplacePart[zero,1->q],
    q===v,Take[Join[{at,1-2 at},zero],n+1],
    Head[q]===Plus,Total[jet/@List@@q],
    Head[q]===Times,Fold[multiply,jet/@List@@q],
    Head[q]===Power && IntegerQ[q[[2]]] && q[[2]]>=0,
      Module[{base=jet[q[[1]]],r=ReplacePart[zero,1->1]},
        Do[r=multiply[r,r];If[bit===1,r=multiply[r,base]],{bit,IntegerDigits[q[[2]],2]}];r],
    Head[q]===Power && FreeQ[q[[2]],v],
      Module[{b=jet[q[[1]]],p=q[[2]],r=zero},
        If[Together[b[[1]]]===0,Throw[None,eulerEndpointJet]];
        r[[1]]=b[[1]]^p;
        Do[r[[m+1]]=Total[Table[If[b[[i+1]]===0,0,((p+1) i-m) b[[i+1]] r[[m-i+1]]],{i,1,m}]]/(m b[[1]]),{m,1,n}];r],
    Head[q]===Log,
      Module[{b=jet[q[[1]]],r=zero},
        If[Together[b[[1]]]===0,Throw[None,eulerEndpointJet]];
        r[[1]]=Log[b[[1]]];
        Do[r[[m+1]]=(m b[[m+1]]-Total[Table[(m-i) b[[i+1]] r[[m-i+1]],{i,1,m-1}]])/(m b[[1]]),{m,1,n}];r],
    True,Throw[None,eulerEndpointJet]]];
  jet[e]],eulerEndpointJet];

(* Endpoint expansion, one variable at a time, of the integrand g times the
   monomials x^a (1 - x)^b of the variables still to be expanded: a list of
   {exact prefactor, integrand, leaf variables}. At each end of a variable
   v whose exponent is a negative integer at the point (val0), the Taylor
   term k = -1 - a of g times the monomial of the other end is subtracted:
   its integral 1/(a + k + 1) times a coefficient in the other variables
   goes on as a new term, and v stays a leaf variable of the subtracted
   integrand. The coefficient comes from the truncated power series, or,
   when a base vanishes at the end, from the derivative at the end
   (eulerEndpointValue). A zero integrand has no pieces.
   A subtracted term is a pure monomial v^(-1 + regulators) in a leaf
   variable v times a function free of v, whose finite part at v = 0 (the
   coefficient of t^0 with Log t -> 0, as the polylogarithmic integration
   takes it) vanishes at every order of the regulators. A leaf integrated
   by polylogarithms is therefore the end monomials M times g without its
   subtractions, whose letters are those of g; a separable leaf keeps them,
   since its exact Gamma value continues the pole of the subtracted
   term. *)
eulerExpand[g_,x_List,leaf_List,low_Association,high_Association,val0_] :=
 eulerExpandTerms[g,x,leaf,low,high,val0,eulerEndpointPolynomials[],eulerUnsubtracted[g]];
(* The same leaves; the leaf in all variables of x is
   {1, M g - T, x, T}, M the end monomials, T its subtracted Taylor terms
   (the full leaf is linear in g). *)
eulerExpandSubtraction[g_,x_List,low_Association,high_Association,val0_] :=
 eulerExpandTerms[g,x,{},low,high,val0,eulerEndpointPolynomials[],0];
eulerExpandTerms[0,_,_,_,_,_,_,_eulerUnsubtracted] := {};
eulerExpandTerms[g_,{},leaf_List,_Association,_Association,_,_,eulerUnsubtracted[u_]] :=
  {If[leaf==={} || eulerBetaValue[g,leaf]=!=None,{1,g,leaf},{1,u,leaf}]};
eulerExpandTerms[g_,{},leaf_List,_Association,_Association,_,_,sub_] := {{1,g,leaf,sub}};
eulerExpandTerms[g_,x_List,leaf_List,low_Association,high_Association,val0_,polynomial_,sub_] := Module[
  {v=First[x],rest=Rest[x],a=Expand[low[First[x]]],b=Expand[high[First[x]]],k0,k1,taylor,c,d,remainder,out={},t},
  k0=If[!NumericQ[a] && IntegerQ[val0[a]] && val0[a]<=-1,-1-val0[a],None];
  k1=If[!NumericQ[b] && IntegerQ[val0[b]] && val0[b]<=-1,-1-val0[b],None];
  remainder=v^a (1-v)^b g;
  t=If[Head[sub]===eulerUnsubtracted,eulerUnsubtracted[v^a (1-v)^b First[sub]],v^a (1-v)^b sub];
  If[k0===None && k1===None,Return[eulerExpandTerms[remainder,rest,Append[leaf,v],low,high,val0,polynomial,t]]];
  (* derivatives give exponents in other forms; the integrand has them expanded *)
  taylor[h_,at_,k_] := With[{jet=eulerEndpointJet[h,v,at,k]},If[jet=!=None,eulerPowers[jet[[k+1]]],
    eulerEndpointValue[If[k===0,h,eulerPowers[(1-2 at)^k D[h,{v,k}]/k!]],v,at,val0,polynomial]]];
  If[k0=!=None,
    c=taylor[(1-v)^b g,0,k0];remainder=remainder-v^(a+k0) c;If[Head[t]=!=eulerUnsubtracted,t=t+v^(a+k0) c];
    out=Join[out,{#[[1]]/(a+k0+1),#[[2]],#[[3]]}&/@eulerExpandTerms[c,rest,leaf,low,high,val0,polynomial,eulerUnsubtracted[c]]]];
  If[k1=!=None,
    d=taylor[v^a g,1,k1];remainder=remainder-(1-v)^(b+k1) d;If[Head[t]=!=eulerUnsubtracted,t=t+(1-v)^(b+k1) d];
    out=Join[out,{#[[1]]/(b+k1+1),#[[2]],#[[3]]}&/@eulerExpandTerms[d,rest,leaf,low,high,val0,polynomial,eulerUnsubtracted[d]]]];
  Join[out,eulerExpandTerms[remainder,rest,Append[leaf,v],low,high,val0,polynomial,t]]
];

(* Linear reducibility of a variable order: the irreducible polynomials -
   units and the ends x_i, 1 - x_i - are linear in the variable whose turn
   comes; after it, they are replaced by their coefficients A, B of
   p = A + B v and the compatibilities A_p B_q - A_q B_p of each pair,
   factored (eulerReduce; None when one is not linear in v). *)
(* Expand a factor and its negative once for a common sign-independent
   key. Keep the original first representative without pairwise expansion. *)
eulerIrreducible[ps_List,x_List] := DeleteDuplicatesBy[Flatten[Map[Function[p,
  Select[FactorList[p][[All,1]],!FreeQ[#,Alternatives@@x]&]],ps]],
  Function[p,First[Sort[{Expand[p],Expand[-p]}]]]];
eulerReduce[set_List,v_,x_List] := With[{linear=Select[set,!FreeQ[#,v]&]},
  If[!AllTrue[linear,PolynomialQ[#,v] && Exponent[#,v]===1&],None,
    eulerIrreducible[Join[Select[set,FreeQ[#,v]&],Flatten[CoefficientList[#,v]&/@linear],
      Map[Function[pair,Coefficient[pair[[1]],v,0] Coefficient[pair[[2]],v,1]-
        Coefficient[pair[[2]],v,0] Coefficient[pair[[1]],v,1]],Subsets[linear,{2}]]],x]]];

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

(* The product series of OrderedLimits.wl; a product without a Laurent
   series is not of this form. *)
eulerProductSeries[e_,v_,n_Integer] := With[{s=orderedLimitProductSeries[e,v,n]},If[s===None,Throw[None,eulerIntegrate],s]];

(* The Laurent series of e in x through x^n over its expression tree: sums
   and products are combined as truncated series and never distributed; a
   power b^(e0 + x e1) with b free of x is b^e0 Sum[(x e1 Log[b])^j/j!];
   every other factor depending on x by its product series. Each node is
   expanded through the order its cofactors leave: lower bounds of the
   orders of the nodes give the order each node is needed through, the
   largest over its places. Kinds: 1 free of x, 2 sum, 3 product,
   4 nonnegative integer power, 5 power b^(e0 + x e1), 6 other. *)
eulerLambdaSeries[e_,x_,n_Integer] := Module[{low=<||>,need=<||>,done=<||>,kind,lower,require,series},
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
      While[True,s=eulerProductSeries[q,x,m];If[s[[3]]=!={},Break[]];If[m>n+12,Throw[None,eulerIntegrate]];m+=4];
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
    6,eulerProductSeries[q,x,r]]]]];
  If[lower[e]===Infinity,Return[SeriesData[x,0,{},n+1,n+1,1]]];
  require[e,n];
  With[{s=series[e]},If[Head[s]===SeriesData,s,SeriesData[x,0,{s},0,n+1,1]]]
];

(* Extract the constant Laurent coefficient from the product series.
   This avoids asking SeriesCoefficient to resolve the full product again. *)
eulerCoefficient0[e_,v_,point_] := If[point===0,
  SeriesCoefficient[eulerProductSeries[e,v,0],0],
  Module[{t},SeriesCoefficient[eulerProductSeries[e/.v->point+t,t,0],0]]
];

(* Exact separable Euler integrals; no choice of a MPL order is needed. *)
eulerBetaValue[h_,x_List] := Catch[Module[
 {bases=Join[x,1-x],powers,rules,poly,coeffs,result,atom,parts,factors,lo,hi,scale,weights,args},
 powers=DeleteDuplicates@Cases[h,Power[b_,p_]/;!FreeQ[b,Alternatives@@x] && !(IntegerQ[p]&&p>=0):>{b,p},{0,Infinity}];
 If[!AllTrue[powers,MemberQ[bases,First[#]] && FreeQ[Last[#],Alternatives@@x]&],Throw[None,eulerBetaValue]];
 rules=Map[Function[bp,With[{b=First[bp],p=Last[bp],i=First@FirstPosition[bases,First[bp]]},HoldPattern[Power[b,p]]->atom[i,p]]],powers];
 poly=h/.rules;If[!PolynomialQ[poly,x],Throw[None,eulerBetaValue]];
 coeffs=eulerPolynomialCoefficients[poly,x];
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

(* Coordinates absent from every unit are independent Beta integrals after
   the finite polynomial numerator is expanded in those coordinates. Take
   their exact meromorphic continuation before regulator expansion or Mellin
   finite parts. In particular, an identically zero Gamma ratio removes its
   term without expanding unrelated coordinates. This applies only to the
   original cube, never to finite-part nodes whose poles are already split. *)
eulerBetaCoordinates[terms_List,x_List] := Module[{free,remaining,reduced,admissible},
  admissible[t_,v_] := PolynomialQ[t["Numerator"],v] &&
      !With[{b=Expand[1+t["High"][v]]},IntegerQ[b] && b<=0] &&
      AllTrue[Keys[eulerPolynomialCoefficients[t["Numerator"],{v}]],Function[k,
        !With[{a=Expand[1+t["Low"][v]+First[k]]},IntegerQ[a] && a<=0]]];
  free=Select[x,Function[v,FreeQ[eulerUnits[terms],v] && AllTrue[terms,admissible[#,v]&]]];
  If[free==={} || Length[free]===Length[x],Return[{x,terms}]];
  remaining=DeleteCases[x,Alternatives@@free];
  reduced=Flatten[Map[Function[t,Map[Function[cr,
    With[{lo=Expand/@(1+Lookup[t["Low"],free]+First[cr]),hi=Expand/@(1+Lookup[t["High"],free])},
      Join[t,<|"Variables"->remaining,"Numerator"->Last[cr],
        "Coefficient"->t["Coefficient"] Times@@MapThread[Gamma[#1] Gamma[#2]/Gamma[Expand[#1+#2]]&,{lo,hi}],
        "Low"->KeyDrop[t["Low"],free],"High"->KeyDrop[t["High"],free]|>]]],
    eulerPolynomialCoefficients[t["Numerator"],free]]],terms],1];
  {remaining,Select[reduced,#["Coefficient"]=!=0 && #["Numerator"]=!=0&]}
];

(* Prefer linearly reducible orders from the power bases of h, then let
   the integration decide the remaining orders. Failed integration orders
   are recorded so that later searches do not retry them. Keep the
   callback in a local symbol to avoid capturing its bound names in the
   delayed definition of attempt. *)
eulerLeafOrder[h_,vars_List,try_,product_:None] := Module[{tried=<||>,attempt,value,bases,sets=<||>,reduce,action=try},
 attempt[o_] := If[KeyExistsQ[tried,o],None,tried[o]=True;action[o]];
 bases=DeleteDuplicates@Cases[h,Power[p_,a_]/;!FreeQ[p,Alternatives@@vars] && !(IntegerQ[a]&&a>=0):>p,{0,Infinity}];
 reduce[prefix_] := Lookup[sets,Key[prefix],sets[prefix]=If[prefix==={},
   eulerIrreducible[Join[bases,vars,1-vars],vars],
   With[{s=reduce[Most[prefix]]},If[s===None,None,eulerReduce[s,Last[prefix],vars]]]]];
 value=eulerOrderSearch[vars,{},reduce,attempt];If[value=!=None,Return[value]];
 (* Compatibility polynomials overestimate the letters of the actual
    result. After the strict searches fail, let the integration itself
    decide the last variable; earlier reductions and tried orders stay. *)
 value=eulerOrderSearch[vars,{},If[Length[#]===Length[vars],{},reduce[#]]&,attempt];
 If[value=!=None,Return[value]];
 (* A convergent representation in product coordinates keeps the
    same finite part and a linear alphabet. Try it before introducing
    quadratic covers in orders that failed polynomial reduction. *)
 If[product=!=None,value=product[];If[value=!=None,Return[value]]];
 (* A compatibility polynomial can also overestimate an earlier step.
    Try the remaining orders against the actual integrand. *)
 eulerOrderSearch[vars,{},{}&,attempt]
];

ClearAll[eulerClosedCubeUnitQ,eulerEndpointFiniteLeaves,eulerProductLeafIntegral,eulerProductIntegrate];

(* A polynomial with one-sign Bernstein coefficients and nonzero corner
   values is a unit on the closed cube. This is the form needed below:
   every pole of the rational density must be a coordinate endpoint pole. *)
eulerClosedCubeUnitQ[p_,x_List] := With[{sign=eulerBernsteinSign[p,x]},
  MemberQ[{-1,1},sign] && AllTrue[Tuples[{0,1},Length[x]],
    TrueQ[sign*(p/.Thread[x->#])>0]&]];

(* Remove all endpoint principal parts before changing coupled coordinates.
   Rational coefficients with closed-cube units, times polynomials in
   real logarithms of positive rational functions, have commuting endpoint
   projections when each logarithm
   is an endpoint logarithm or its nonconstant factors stay nonzero on
   every pole face in a variable on which that factor depends. Zeros on
   other boundary faces give only integrable logarithms. Each projection leaves
   an integrable remainder and the exact moments of x^k Log[x]^j:
   (-1)^j j!/(k+1)^(j+1) for k != -1, and zero for k = -1.
   Repeating this in every variable gives absolutely convergent integrals
   of lower-dimensional densities in the same class. Their sum is the original
   iterated finite part, including power poles at both ends. The regulator
   poles already supplied by eulerExpand or the Mellin nodes are untouched. *)
eulerEndpointFiniteLeaves[e_,x_List] := Module[{r,logs,atoms,factors,ends,logParts,logBases,poleFaces,
  states,next,part,z,l,principal,moment},
  logs=DeleteDuplicates@Cases[e,Log[p_]/;!FreeQ[p,Alternatives@@x]:>Log[p],{0,Infinity}];
  atoms=Table[Unique["endpointLog"],{Length[logs]}];r=Together[e/.Thread[logs->atoms]];
  If[!PolynomialQ[Numerator[r],Join[x,atoms]] || !PolynomialQ[Denominator[r],x] ||
    !FreeQ[Denominator[r],Alternatives@@atoms],Return[None]];
  ends=Join[x,-x,1-x,x-1];
  factors=Select[eulerIrreducible[{Denominator[r]},x],!MemberQ[ends,#]&];
  If[!AllTrue[factors,eulerClosedCubeUnitQ[#,x]&],Return[None]];
  logParts=Together/@(First/@logs);
  If[!AllTrue[Join[Numerator/@logParts,Denominator/@logParts],PolynomialQ[#,x]&],Return[None]];
  If[!AllTrue[logParts,
    TrueQ[eulerBernsteinSign[Numerator[#],x] eulerBernsteinSign[Denominator[#],x]===1]&],Return[None]];
  logBases=Select[eulerIrreducible[Join[Numerator/@logParts,Denominator/@logParts],x],!MemberQ[ends,#]&];
  poleFaces=Select[Flatten[Table[{{v,0},{v,1}},{v,x}],1],
    Together[Denominator[r]/.First[#]->Last[#]]===0&];
  If[!AllTrue[logBases,Function[p,MemberQ[{-1,1},eulerBernsteinSign[p,x]] &&
    AllTrue[Select[poleFaces,!FreeQ[p,First[#]]&],
      eulerClosedCubeUnitQ[Together[p/.First[#]->Last[#]],DeleteCases[x,First[#]]]&]]],Return[None]];
  r=r/.Thread[atoms->logs];
  part[f_,v_,at_] := Module[{pole,g,coeffs,terms},
    (* Logarithms alone have no negative-power principal part. At an end
       without a rational pole, no series computation is needed. *)
    pole=Exponent[Denominator[f]/.v->at+(1-2at) z,z,Min];
    If[pole===0,Return[{0,0}]];
    g=Together[z^pole (f/.v->at+(1-2at) z)];
    (* For positive rational arguments and z>0, separate their exact
       endpoint monomial from the logarithm. The remaining Taylor jet
       needs only pole terms, not a general-purpose Laurent expansion. *)
    g=g/.Log[p_]/;!FreeQ[p,z]:>With[{b=Together[p]},
      With[{k=Exponent[Numerator[b],z,Min]-Exponent[Denominator[b],z,Min]},
        k l+Log[Together[b/z^k]]]];
    coeffs=eulerEndpointJet[g,z,0,pole-1];
    terms=Select[MapIndexed[{First[#2]-1-pole,#1}&,coeffs],Last[#]=!=0&];
    {Total[#[[2]] z^#[[1]]&/@terms]/.l->Log[z]/.z->If[at===0,v,1-v],
      Total[Map[Function[kc,If[First[kc]===-1,0,
        With[{c=Last[kc]},Sum[Coefficient[c,l,j] (-1)^j j!/(First[kc]+1)^(j+1),
          {j,0,Exponent[c,l]}]]]],terms]]}];
  states={{r,x}};
  Do[next={};
    Do[If[!MemberQ[state[[2]],v],AppendTo[next,state],
      With[{p=part[state[[1]],v,0]+part[state[[1]],v,1]},
        principal=Together[state[[1]]-First[p]];moment=Together[Last[p]];
        If[principal=!=0,AppendTo[next,{principal,state[[2]]}]];
        If[moment=!=0,AppendTo[next,{moment,DeleteCases[state[[2]],v]}]]]],{state,states}];
    states=KeyValueMap[{Together[Total[#2]],#1}&,GroupBy[next,Last->First]],{v,x}];
  Select[states,First[#]=!=0&]
];

(* An absolutely convergent rational cube, including admissible real logarithms,
   may use coupled coordinates.
   For a pair (a,b), t=a b followed by b=t+(1-t)s maps the triangular
   domain 0<t<b<1 back to a cube, with Jacobian (1-t)/(t+(1-t)s).
   Use the same symbols for t,s. Repeating the map with a fixed anchor a
   and each further variable makes a the product of that entire subset;
   compose both the maps and their Jacobians. Coefficients and all pairwise resultants,
   not just the initial denominators, must stay linear until the last
   variable, whose roots are algebraic constants. No finite-part coordinate
   correction is needed after the endpoint projections above. *)
eulerProductLeafIntegral[e_,x_List] := Module[{order,integrate,sets,reduce,bases,value,rules,jac,mapped,step,logs},
  If[x==={},Return[e]];
  order[h_] := Module[{},
    sets=<||>;logs=Together/@DeleteDuplicates@Cases[h,Log[p_]/;!FreeQ[p,Alternatives@@x]:>p,{0,Infinity}];
    bases=eulerIrreducible[Join[{Denominator[Together[h]]},Numerator/@logs,Denominator/@logs,x,1-x],x];
    reduce[prefix_] := Lookup[sets,Key[prefix],sets[prefix]=If[prefix==={},bases,
      With[{s=reduce[Most[prefix]]},If[s===None,None,eulerReduce[s,Last[prefix],x]]]]];
    eulerOrderSearch[x,{},If[Length[#]===Length[x],{},reduce[#]]&,#&]];
  integrate[h_] := With[{o=order[h]},If[o===None,None,
    With[{v=mplIntegrate[{h},o]},If[ListQ[v],First[v],v]]]];
  value=integrate[e];If[value=!=None,Return[value]];
  Do[rules=Thread[x->x];jac=1;
    Do[With[{a=First[product]},
      step={a->a/(a+(1-a)b),b->a+(1-a)b};
      rules=(First[#]->Together[Last[#]/.step])&/@rules;
      jac=Factor[Together[(jac/.step)*(1-a)/(a+(1-a)b)]]],{b,Rest[product]}];
    mapped=Factor[Together[(e/.rules) jac]];
    value=integrate[mapped];If[value=!=None,Return[value,Module]],
    {product,Join@@Table[Join@@(Permutations/@Subsets[x,{k}]),{k,2,Length[x]}]}];
  None
];

eulerProductIntegrate[components_List,x_List] := Module[{values={},leaves,value},
  Do[leaves=eulerEndpointFiniteLeaves[c,x];If[leaves===None,Return[None,Module]];
    value=Map[eulerProductLeafIntegral[First[#],Last[#]]&,leaves];
    If[MemberQ[value,None],Return[None,Module]];
    If[AnyTrue[value,FailureQ],Return[SelectFirst[value,FailureQ],Module]];
    AppendTo[values,Total[value]],{c,components}];
  values
];

(* The integrals of c_i h_i over the same leaf variables, c_i the factor
   free of them, as one sum. Separable endpoint powers have an exact Gamma
   value; the other leaves are expanded jointly in the regulators of the
   ordered limits through the sum of the declared Laurent orders: the
   coordinates of the Laurent steps and the deviation of each
   principal-part parameter from its point scale with lambda; a
   coefficient step contributes only its zeroth power. Each h_i is expanded
   to the order the leading power of c_i leaves, its coefficients split by
   their factors in the regulators; a part whose factor, times c_i, has no
   ordered-limit expansion is omitted. The distinct parts of all leaves are
   integrated together by multiple polylogarithms, preferring linearly
   reducible orders (eulerLeafOrder); when the union does not integrate,
   in groups of leaves whose letters keep a linearly
   reducible order. Rational leaves, including admissible real logarithms,
   with only coordinate endpoint poles
   also use exact principal-part subtraction and coupled product charts.
   The series are taken over the expression trees (eulerLambdaSeries).
   None when none of these mathematical forms integrates a leaf. *)
ClearAll[eulerLeaves];
eulerLeaves[pairs_List,leaf_List,steps_List,fixedOrder_:Automatic] := Catch[Module[
  {lambda,laurent,fixed,deviations,scale,order,series,lead,regulators,split,back,contributesQ,
   exact={},rest={},expansions,spaces,ids,integrated},
  (* A Mellin node is a finite part in a prescribed order. Its endpoint
     poles belong to its descendants, so Gamma continuation here would
     count them twice. A zero-dimensional node remains exact. *)
  If[fixedOrder==={} && leaf==={},Return[Total[Times@@@pairs]]];
  Do[With[{beta=If[leaf==={} || fixedOrder=!=Automatic,None,eulerBetaValue[pair[[2]],leaf]]},
    If[beta=!=None,AppendTo[exact,pair[[1]] beta],AppendTo[rest,pair]]],{pair,pairs}];
  If[rest==={},Return[Total[exact]]];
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
  series[e_,n_] := eulerLambdaSeries[scale[e],lambda,n];
  lead[s_] := If[s[[3]]==={},s[[5]],s[[4]]];
  (* a coefficient as {regulator factor, part in the leaf variables}: the
     parts are integrated with numeric coefficients, each once *)
  regulators=Alternatives@@Join[deviations,Map[Lookup[#,"Coordinate",#["Parameter"]]&,laurent]];
  split[e_] := orderedLimitMonomialParts[e,regulators,Alternatives@@leaf];
  (* back to the regulators *)
  back[e_] := e/.lambda->1/.MapThread[#2->#1["Parameter"]-#1["Point"]&,{fixed,deviations}]/.
    Map[If[KeyExistsQ[#,"Relation"],#["Coordinate"]->(#["Coordinate"]/.Solve[#["Relation"]==#["Parameter"],#["Coordinate"]][[1]]),
      Nothing]&,laurent];
  (* a part with regulator factor kappa in the coefficient of lambda^k
     contributes when the ordered limits of c kappa, the coefficient steps
     taking the zeroth power, are not zero. A remainder of order zero is
     not 1; negative powers of O[lambda] attempt to invert an empty series,
     so its order is constructed explicitly. *)
  contributesQ[sc_,kappa_,k_] := Module[{e=back[Normal[sc+SeriesData[lambda,0,{},order-k+1,order-k+1,1]] lambda^k kappa],tree},
    Do[e=eulerCoefficient0[e,step["Parameter"],step["Point"]],{step,Select[steps,#["Operation"]==="Coefficient"&]}];
    tree=orderedLimitExpansion[e,Select[steps,#["Operation"]=!="Coefficient"&]];
    FailureQ[tree] || !eulerZeroTreeQ[tree]];
  (* {sc, sh, contributing parts of each coefficient of sh} of each leaf *)
  expansions=Map[Function[pair,Module[{sh=series[pair[[2]],order-lead[series[pair[[1]],order]]],sc},
    sc=series[pair[[1]],order-lead[sh]];
    {sc,sh,If[leaf==={},{},MapIndexed[Function[{e,k},Select[split[e],contributesQ[sc,First[#],sh[[4]]+First[k]-1]&]],sh[[3]]]]}]],rest];
  If[leaf=!={},
    spaces=DeleteDuplicates[Last/@Flatten[expansions[[All,3]],2]];
    ids=AssociationThread[spaces,Range[Length[spaces]]];
    integrated=If[spaces==={},{},If[fixedOrder===Automatic,
      eulerLeafOrder[Total[rest[[All,2]]],leaf,mplIntegrate[spaces,#]&],mplIntegrate[spaces,fixedOrder]]];
    If[integrated===None && fixedOrder=!=Automatic,
      integrated=eulerProductIntegrate[spaces,leaf];If[integrated===None,Throw[None,eulerLeaves]]];
    If[integrated===None,
      (* leaves in groups whose letters keep a linearly reducible order,
         each group in one integration; a group that does not integrate
         gives its leaves their own orders *)
      integrated=ConstantArray[0,Length[spaces]];
      Module[{own,letters,reducibleQ,groups={},integrateParts},
        own=Map[DeleteDuplicates[Last/@Flatten[#[[3]],1]]&,expansions];
        letters=Map[eulerIrreducible[Join[DeleteDuplicates@Cases[#,Power[p_,a_]/;!FreeQ[p,Alternatives@@leaf] && !(IntegerQ[a]&&a>=0):>p,
          {0,Infinity}],leaf,1-leaf],leaf]&,own];
        reducibleQ[set_] := reducibleQ[set]=Module[{sets=<||>,reduce},
          reduce[prefix_] := Lookup[sets,Key[prefix],sets[prefix]=If[prefix==={},set,
            With[{r=reduce[Most[prefix]]},If[r===None,None,eulerReduce[r,Last[prefix],leaf]]]]];
          eulerOrderSearch[leaf,{},reduce,#&]=!=None];
        Do[If[own[[i]]=!={},With[{k=SelectFirst[Range[Length[groups]],reducibleQ[Union[groups[[#,2]],letters[[i]]]]&,None]},
            If[k===None,AppendTo[groups,{{i},letters[[i]]}],groups[[k]]={Append[groups[[k,1]],i],Union[groups[[k,2]],letters[[i]]]}]]],
          {i,Length[own]}];
        integrateParts[parts_] := eulerLeafOrder[Total[parts],leaf,mplIntegrate[parts,#]&,
          Function[eulerProductIntegrate[parts,leaf]]];
        Do[With[{parts=DeleteDuplicates[Join@@own[[g[[1]]]]]},With[{values=integrateParts[parts]},
            If[values=!=None,integrated[[Lookup[ids,parts]]]=values,
              Do[With[{v=integrateParts[own[[i]]]},If[v===None,Throw[None,eulerLeaves]];integrated[[Lookup[ids,own[[i]]]]]=v],
                {i,g[[1]]}]]]],{g,groups}]]];
    expansions=Map[Function[ex,ReplacePart[ex,{2,3}->Map[Function[group,
      Total[Map[First[#] integrated[[ids[Last[#]]]]&,group]]],ex[[3]]]]],expansions]];
  Total[exact]+Total[back[Normal[#[[1]] #[[2]]]]&/@expansions]
],eulerLeaves];

ClearAll[eulerDensity,eulerRationalParts,eulerRawTerms,eulerPolynomialCoefficients,eulerMergeTerms,
  eulerRadialTerms,eulerFaceRays,eulerMellinNodes,eulerMellinIntegrate];

(* The density with its scalar prefactor kept separate for joint expansion. *)
eulerDensity[t_Association] := t["Numerator"] Times@@Join[
  KeyValueMap[#1^Expand[#2]&,t["Low"]],KeyValueMap[(1-#1)^Expand[#2]&,t["High"]],
  (#[[1]]^Expand[#[[2]]]&/@t["Units"])];

(* A rational coefficient as a compact numerator with a factored denominator:
   sums use the least common denominator, and products keep their numerators
   factored. The numerator keeps the factors it shares with the denominators,
   so this form only constructs and compares candidate cubes; what is
   integrated comes from outerCubeNormalTerms and eulerRawTerms. *)
eulerRationalParts[e_,x_List] := Catch[Module[{fraction,denominator,combine},
 denominator[d_Association] := Times@@KeyValueMap[Power,d];
 combine[rs_List] := Module[{common},
   common=Merge[Last/@rs,Max];
   {Total[Map[Function[r,r[[1]] denominator[Merge[{common,Map[-#&,r[[2]]]},Total]]],rs]],common}];
 fraction[q_] := fraction[q]=Which[
   FreeQ[q,Alternatives@@x] || PolynomialQ[q,x],{q,<||>},
   Head[q]===Plus,combine[fraction/@List@@q],
   Head[q]===Times,With[{rs=fraction/@List@@q},{Times@@rs[[All,1]],Merge[rs[[All,2]],Total]}],
   Head[q]===Power && IntegerQ[q[[2]]],With[{r=fraction[q[[1]]],m=q[[2]]},If[m>=0,
     {r[[1]]^m,Map[m #&,r[[2]]]},
     With[{fl=FactorList[r[[1]]]},With[{own=Select[fl,!FreeQ[First[#],Alternatives@@x]&]},
       {denominator[r[[2]]]^(-m) (Times@@Power@@@Complement[fl,own])^m,
        Association[Rule@@@({First[#],-m Last[#]}&/@own)]}]]]],
   True,Throw[None,eulerRationalParts]];
 fraction[e]
],eulerRationalParts];

(* Polynomial Taylor numerators may change sign. Distribute only sums of
   nonpolynomial factors and factorize their power bases, leaving those
   numerators out of unit sign decisions. *)
eulerRawTerms[e_,x_List] := Module[{go,multiply,rows},
  multiply[a_,b_] := Flatten[Outer[Function[{p,q},
    {p[[1]] q[[1]],p[[2]] q[[2]],Join[p[[3]],q[[3]]]}],a,b,1],1];
  go[q_] := Which[
    q===0,{},FreeQ[q,Alternatives@@x],{{q,1,{}}},PolynomialQ[q,x],{{1,q,{}}},
    Head[q]===Times,Fold[multiply,{{1,1,{}}},go/@List@@q],
    Head[q]===Plus,Join@@(go/@List@@q),
    Head[q]===Power && IntegerQ[q[[2]]] && q[[2]]>0,
      With[{b=Together[q[[1]]]},multiply[go[Numerator[b]^q[[2]]],go[Denominator[b]^-q[[2]]]]],
    Head[q]===Power && FreeQ[q[[2]],Alternatives@@x],{{1,1,{List@@q}}},
    True,Throw[None,eulerMellinIntegrate]];
  rows=go[e];
  Select[Map[Function[row,With[{f=eulerFactorize[<|"Variables"->x,"Coefficient"->row[[1]],
      "Numerator"->1,"Factors"->row[[3]]|>]},<|f,"Numerator"->f["Numerator"] row[[2]]|>]],rows],
    #["Coefficient"]=!=0 && #["Numerator"]=!=0&]
];

(* Sparse coefficient arithmetic in the cube coordinates. Scalar
   subexpressions remain coefficients; sums merge equal monomials and
   products convolve only their exponent vectors. This avoids expanding
   products of parameter expressions inside the polynomial engine. *)
eulerPolynomialCoefficients[e_,x_List] := Module[{coefficient,multiply,power,zero=ConstantArray[0,Length[x]],result},
 multiply[a_Association,b_Association] := Select[Merge[Flatten[Outer[
   Function[{p,q},(p[[1]]+q[[1]])->p[[2]] q[[2]]],Normal[a],Normal[b],1],1],Total],#=!=0&];
 power[a_Association,n_Integer] := Module[{out=<|zero->1|>},
   Do[out=multiply[out,out];If[bit===1,out=multiply[out,a]],{bit,IntegerDigits[n,2]}];out];
 coefficient[q_] := coefficient[q]=Which[
   FreeQ[q,Alternatives@@x],<|zero->q|>,
   MemberQ[x,q],<|UnitVector[Length[x],First@FirstPosition[x,q]]->1|>,
   Head[q]===Plus,Merge[coefficient/@List@@q,Total],
   Head[q]===Times,Fold[multiply,<|zero->1|>,coefficient/@List@@q],
   Head[q]===Power && IntegerQ[q[[2]]] && q[[2]]>=0,power[coefficient[q[[1]]],q[[2]]],
   True,Throw[None,eulerMellinIntegrate]];
 result=coefficient[e];ReverseSortBy[Normal@Select[result,#=!=0&],First]
];

(* Combine integer shifts before regulator expansion. Normalize scalar
   zeros before choosing a common prefactor, and clear the denominators
   of its ratios so that a Taylor coefficient cannot introduce a pole.
   Normalize products factor by factor and integer powers by their bases:
   shared scalar subexpressions are reduced once, without expanding their
   products back into polynomials. Reduce the terms of a sum before its
   common normalization. Noninteger powers keep their branch structure. *)
eulerMergeTerms[terms_List] := Module[{scalar,ts,x,units,bases,exponents,groups,ratio,output},
  scalar[q_] := scalar[q]=With[{p=q/.Gamma[a_]:>Gamma[Expand[a]]},Which[
    Head[p]===Times,Times@@(scalar/@List@@p),
    Head[p]===Power && IntegerQ[p[[2]]],scalar[p[[1]]]^p[[2]],
    Head[p]===Plus,Factor[Together[scalar/@p]],
    True,Factor[Together[p]]]];
  ts=Select[Map[<|#,"Coefficient"->scalar[#["Coefficient"]]|>&,terms],
    #["Coefficient"]=!=0 && #["Numerator"]=!=0&];
  If[ts==={},Return[{}]];
  x=First[ts]["Variables"];units=eulerUnits[ts];bases=Join[x,1-x,units];
  exponents=Map[Function[t,Expand/@Join[Lookup[t["Low"],x],Lookup[t["High"],x],
    Lookup[Association[Rule@@@t["Units"]],units,0]]],ts];
  groups=GatherBy[Range[Length[ts]],Function[i,
    Expand[exponents[[i]]-(eulerExponentInteger/@exponents[[i]])]]];
  ratio[a_,b_] := ratio[a,b]=scalar[a/b];
  output=Map[Function[indices,Module[{es,ints,common,c,numerator,rs,den},
    es=exponents[[indices]];ints=Map[eulerExponentInteger,es,{2}];
    common=Expand[es[[1]]-ints[[1]]]+Min/@Transpose[ints];c=ts[[First[indices]]]["Coefficient"];
    rs=ratio[ts[[#]]["Coefficient"],c]&/@indices;den=Fold[PolynomialLCM,1,Denominator/@rs];
    c=c/den;rs=scalar[den #]&/@rs;
    numerator=Total[MapThread[Function[{i,powers,coefficient},
      coefficient ts[[i]]["Numerator"] Times@@(bases^powers)],{indices,Expand[#-common]&/@es,rs}]];
    numerator=If[x==={},scalar[numerator],
      Total[Times@@(x^First[#]) scalar[Last[#]]&/@eulerPolynomialCoefficients[numerator,x]]];
    <|"Variables"->x,"Coefficient"->c,"Numerator"->numerator,
      "Low"->AssociationThread[x,Take[common,Length[x]]],
      "High"->AssociationThread[x,Take[common,{Length[x]+1,2 Length[x]}]],
      "Units"->Select[Transpose[{units,Drop[common,2 Length[x]]}],Last[#]=!=0&]|>
  ]],groups];
  Select[output,#["Numerator"]=!=0&]
];

(* A primitive integer ray w at a cube face, with pivot distance r^w_p,
   has radial measure w_p r^(alpha-1) dr. Only k=-alpha at the limit
   point is resonant; its exact integral is w_p/(alpha+k). The numerator
   stays polynomial, while generalized powers use Miller's recurrence.
   All other supported coordinates are ratios on (0,Infinity), not
   sector-restricted angles. Their upper endpoints supply infinity faces. *)
eulerRadialTerms[t_Association,at_List,w_List,pivot_Integer,val0_] := Module[
  {x=t["Variables"],r,angular,rules,factors,mapped,polynomial,degrees,alpha,k,
   multiply,powerJet,jets,coefficient,compact,terms},
  angular=DeleteCases[Flatten[Position[w,_?Positive]],pivot];
  rules=Table[x[[i]]->If[w[[i]]===0,x[[i]],
    at[[i]]+(1-2 at[[i]]) r^w[[i]] If[i===pivot,1,x[[i]]]],{i,Length[x]}];
  factors=Select[Join[KeyValueMap[{#1,#2}&,t["Low"]],KeyValueMap[{1-#1,#2}&,t["High"]],
    t["Units"],{{t["Numerator"],1}}],Last[#]=!=0&];
  mapped=factors[[All,1]]/.rules;polynomial=eulerEndpointPolynomials[];
  degrees=First[polynomial[#,r,0]]&/@Most[mapped];
  alpha=Expand[Total[w]+degrees.Most[factors[[All,2]]]];k=-val0[alpha];
  If[!IntegerQ[k] || k<0,Return[{}]];
  multiply[a_,b_] := Table[Total[Table[a[[i+1]] b[[j-i+1]],{i,0,j}]],{j,0,k}];
  powerJet[b_,p_] := Module[{out=ConstantArray[0,k+1]},
    out[[1]]=b[[1]]^Expand[p];
    Do[out[[m+1]]=Total[Table[((p+1) i-m) b[[i+1]] out[[m-i+1]],{i,1,m}]]/(m b[[1]]),{m,1,k}];out];
  jets=MapThread[Function[{p,d,exponent},With[{jet=eulerEndpointJet[p,r,0,d+k]},
    If[jet===None,Throw[None,eulerMellinIntegrate]];
    powerJet[Take[jet,{d+1,d+k+1}],exponent]]],
    {Most[mapped],degrees,Most[factors[[All,2]]]}];
  jets=Append[jets,eulerEndpointJet[Last[mapped],r,0,k]];
  If[Last[jets]===None,Throw[None,eulerMellinIntegrate]];
  coefficient=eulerPowers[Last[Fold[multiply,Prepend[ConstantArray[0,k],1],jets]]];
  If[coefficient===0,Return[{}]];
  (* A nonzero resonant coefficient needs a regulator transverse to its
     pole; otherwise this Mellin representation is not defined. *)
  If[Expand[alpha+k]===0,Throw[None,eulerMellinIntegrate]];
  compact=(coefficient/.(x[[#]]->x[[#]]/(1-x[[#]])&/@angular)) Times@@((1-x[[#]])^-2&/@angular);
  terms=eulerRawTerms[compact,Delete[x,pivot]];
  Map[<|#,"Coefficient"->t["Coefficient"] w[[pivot]] #["Coefficient"]/(alpha+k)|>&,terms]
];

(* Restrict the complete boundary fan to the active prefix. Rays whose
   support is a proper subface are included once at their actual face. *)
eulerFaceRays[terms_List,x_List,active_List] := Module[{units,strata,faces,rays,coordinates},
  If[active==={},Return[{}]];
  units=eulerUnits[terms];strata=Select[eulerStrata[units,x],AllTrue[x[[#[[1,1]]]],MemberQ[active,#]&]&];
  faces=Map[Function[f,With[{s=f[[1,1]],at=f[[1,2]]},
    {f[[1]],Select[ReplacePart[ConstantArray[0,Length[x]],Thread[s->#]]&/@
      eulerResolutionRays[eulerLocal[#,x,at]&/@Pick[units,f[[2]]],x[[s]]],Count[#,_?Positive]>1&]}]],strata];
  rays=DeleteDuplicates[Flatten[Map[Function[f,Map[Function[w,With[{s=Flatten[Position[w,_?Positive]]},
    {ReplacePart[ConstantArray[0,Length[x]],Thread[s->f[[1,2,s]]]],w}]],f[[2]]]],faces],1]];
  coordinates=Flatten[Table[With[{i=First[FirstPosition[x,v]]},
    Table[{ReplacePart[ConstantArray[0,Length[x]],i->b],UnitVector[Length[x],i]},{b,0,1}]],{v,active}],1];
  DeleteDuplicates[Join[coordinates,Select[rays,AllTrue[Pick[x,Last[#],_?Positive],MemberQ[active,#]&]&]]]
];

(* P_j is continued integration and F_j endpoint finite part. Telescoping
     P_n...P_1 = F_n...F_1 + Sum F_n...F_(j+1) (P_j-F_j) P_(j-1)...P_1
   requires the full continued prefix in each residue. Recursing on only
   the prefix before the last supported coordinate constructs those
   residues, including overlaps and higher poles, with strictly decreasing
   active dimension. The last integration variable may have algebraic
   constant letters, so only its preceding reductions must be linear.
   Build the finite-part nodes before integration so
   that an incompatible induced order can be retried on the whole tree.
   Same-sign Bernstein coefficients are a sufficient form condition;
   positivity inside the cube alone does not exclude hidden initial zeros. *)
eulerMellinNodes[terms_List,order_List,active_List,val0_] := Module[{x,set,rays,children},
  If[terms==={},Return[{}]];
  x=First[terms]["Variables"];
  If[!AllTrue[eulerUnits[terms],eulerBernsteinSign[#,x]=!=None&],Throw[None,eulerMellinIntegrate]];
  set=Fold[If[#1===None,None,eulerReduce[#1,#2,x]]&,
    eulerIrreducible[Join[eulerUnits[terms],x,1-x],x],If[order==={},{},Most[order]]];
  If[set===None,Throw[None,eulerMellinIntegrate]];
  rays=eulerFaceRays[terms,x,active];
  children=Map[Function[ray,Module[{v,pivot,ts,prefix},
    v=Last[Select[active,MemberQ[Pick[x,ray[[2]],_?Positive],#]&]];
    pivot=First[FirstPosition[x,v]];prefix=TakeWhile[active,#=!=v&];
    ts=eulerMergeTerms[Join@@(eulerRadialTerms[#,ray[[1]],ray[[2]],pivot,val0]&/@terms)];
    eulerMellinNodes[ts,DeleteCases[order,v],prefix,val0]]],rays];
  Prepend[Join@@children,{terms,order}]
];

eulerMellinIntegrate[terms_List,x_List,steps_List,val0_] := Catch[Module[{beta,sets=<||>,reduce,attempt},
  If[terms==={},Return[0]];
  beta=eulerBetaValue[Total[#["Coefficient"] eulerDensity[#]&/@terms],x];
  If[beta=!=None,Return[beta]];
  If[!AllTrue[eulerUnits[terms],eulerBernsteinSign[#,x]=!=None&],Return[None]];
  reduce[prefix_] := Lookup[sets,Key[prefix],sets[prefix]=If[prefix==={},
    eulerIrreducible[Join[eulerUnits[terms],x,1-x],x],
    With[{s=reduce[Most[prefix]]},If[s===None,None,eulerReduce[s,Last[prefix],x]]]]];
  attempt[order_] := Catch[Module[{nodes,value,total=0},
    nodes=eulerMellinNodes[terms,order,order,val0];
    Do[value=eulerLeaves[{#["Coefficient"],eulerDensity[#]}&/@node[[1]],node[[2]],steps,node[[2]]];
      If[value===None,Throw[None,eulerMellinIntegrate]];total+=value,{node,nodes}];total
  ],eulerMellinIntegrate];
  eulerOrderSearch[x,{},reduce,attempt]
],eulerIntegrate|eulerMellinIntegrate];

(* The integral of a sum of pieces is the sum of the integrals of its
   cubes; eulerCubeIntegrate integrates one cube on its own, its multiple
   polylogarithms at 1 written as standard constants where they reduce. *)
ClearAll[eulerCubeIntegrate];
eulerCubeIntegrate[piece_Association,steps_List] := Block[{$mplIntegrals=<||>},
  With[{value=eulerIntegrate[{piece},steps]},If[value===None,None,mplStandard[value]]]];

(* An ordered-limit tree with no nonzero leaf. *)
eulerZeroTreeQ[tree_] := Which[
  AssociationQ[tree] && tree["Operation"]==="Laurent",AllTrue[Values[tree["Coefficients"]],eulerZeroTreeQ],
  AssociationQ[tree] && tree["Operation"]==="PrincipalParts",
    AllTrue[Lookup[tree["Poles"],"Residue",{}],eulerZeroTreeQ] && eulerZeroTreeQ[tree["Remainder"]],
  True,TrueQ[Simplify[tree==0]]];


(* The point of the ordered limits: the value of every parameter there. *)
eulerLimitPoint[steps_List] := Module[{rules={}},
  Do[Switch[step["Operation"],
      "Laurent"|"Coefficient",AppendTo[rules,step["Parameter"]->(Lookup[step,"Relation",step["Parameter"]]/.
        Lookup[step,"Coordinate",step["Parameter"]]->step["Point"])],
      "PrincipalParts"|"Limit",AppendTo[rules,step["Parameter"]->step["Point"]]],{step,steps}];
  rules=DeleteDuplicatesBy[rules,First];
  (First[#]->(Last[#]//.rules))&/@rules
];


(* Terms on one cube by the non-integer parts of their end exponents, each
   class one integrand {g, a, b}: the sum of its terms without the common
   end monomials x^a (1 - x)^b, a and b the smallest exponents of the class,
   the integer differences kept as monomials of g. *)
eulerClassGroups[terms_List,x_List] := GatherBy[terms,Function[t,
  With[{et=Expand/@Join[Lookup[t["Low"],x],Lookup[t["High"],x]]},
    Expand[et-(eulerExponentInteger/@et)]]]];

(* One class at a time, so callers can persist a completed class before
   forming or expanding the next one. *)
eulerClass[terms_List,x_List] := Module[
  {e=Map[Expand/@Join[Lookup[#["Low"],x],Lookup[#["High"],x]]&,terms],integers,common},
  integers=Map[eulerExponentInteger,e,{2}];
  common=Expand[e[[1]]-integers[[1]]]+Min/@Transpose[integers];
  {Total[MapThread[Function[{t,et},eulerExpression[t] Times@@MapThread[Power,{Join[x,1-x],Expand[et-common]}]],{terms,e}]],
    AssociationThread[x,Take[common,Length[x]]],AssociationThread[x,Drop[common,Length[x]]]}];

eulerClasses[terms_List,x_List] := eulerClass[#,x]&/@eulerClassGroups[terms,x];

(* A resolved piece: terms on one cube, or glued pieces (eulerChain). *)
eulerPieceTerms[p_List] := p;
eulerPieceTerms[p_Association] := Join@@p["Glue"]["Pieces"][[All,"Terms"]];
eulerPieceCount[p_List] := 1;
eulerPieceCount[p_Association] := Length[p["Glue"]["Pieces"]];
eulerPieceRename[p_List,x_List,y_List] := eulerRename[#,x,y]&/@p;
eulerPieceRename[p_Association,x_List,y_List] := With[{r=Thread[x->y]},<|"Glue"-><|p["Glue"],
  "Pieces"->Map[<|"Terms"->(eulerRename[#,x,y]&/@#["Terms"]),"Map"->(#["Map"]/.r),"Interval"->(#["Interval"]/.r)|>&,p["Glue"]["Pieces"]]|>|>];

(* The full leaf R = M g - T and T of one glued piece in the coordinates
   of the piece it is glued in: u_b, u_a from its map, divided by the
   Jacobian, a monomial times a constant. None otherwise. *)
eulerChainTransport[{r_,t_},map_List,x_List,b_,a_] := Module[{u=Table[Unique["chain"],{Length[x]}],keys,mu,sol,jac,content},
  keys=DeleteCases[{b,a},None];mu=map/.Thread[x->u];
  sol=Solve[Thread[x[[keys]]==mu[[keys]]],u[[keys]]];
  If[Length[sol]=!=1,Throw[None,eulerIntegrate]];
  jac=Together[Det[D[mu[[keys]],{u[[keys]]}]]];content=FactorTermsList[jac];
  If[Length[content]=!=2 || Length[CoefficientRules[Numerator[Last[content]],u]]=!=1 || Length[CoefficientRules[Denominator[Last[content]],u]]=!=1,
    Throw[None,eulerIntegrate]];
  (#/.Thread[x->u]/.First[sol]/.Thread[u[[Complement[Range[Length[x]],keys]]]->x[[Complement[Range[Length[x]],keys]]]])/
    (Abs[First[content]] Last[content]/.First[sol])&/@{r,t}];

(* The leaves of glued pieces: the leaves of lower dimension of each piece
   as they are, and one leaf in all variables of the piece they are glued
   in, {1, h, {z, a, ..}}. With the full leaves R_k = F - T_k of the pieces
   in the order of z, F the integrand of that piece,
     Sum[Integrate[R_k, {z, c_(k-1), c_k}]]
       = FP Integrate[R_m, {z, 0, 1}] + Sum[P[R_k - R_(k+1)](c_k), k < m],
   P the regularized primitive in z (Reg_0 P = 0), R_k - R_(k+1) =
   T_(k+1) - T_k free of the letters of F:
     h = mplGlue["Full", z] R_m + Sum[mplGlue["Interface", z, c_k] (T_(k+1) - T_k)]. *)
eulerGlueLeaves[p_Association,x_List,val0_] := Module[{glue=p["Glue"],b,a,pieces,lower,full,h,m},
  b=glue["Inner"];a=glue["Outer"];pieces=glue["Pieces"];m=Length[pieces];
  {lower,full}=Transpose@Map[Function[pc,With[{leaves=Join@@Map[eulerExpandSubtraction[#[[1]],x,#[[2]],#[[3]],val0]&,eulerClasses[pc["Terms"],x]]},
    {Select[leaves,Length[#]===3&],eulerChainTransport[Total[Join[{{0,0}},Cases[leaves,{1,r_,_,t_}:>{r,t}]]],pc["Map"],x,b,a]}]],pieces];
  h=mplGlue["Full",x[[b]]] full[[m,1]]+
    Sum[mplGlue["Interface",x[[b]],pieces[[k,"Interval",2]]] (full[[k+1,2]]-full[[k,2]]),{k,m-1}];
  Join[Join@@lower,{{1,h,Join[x[[DeleteCases[{b,a},None]]],Delete[x,List/@DeleteCases[{b,a},None]]]}}]
];

(* The statement of the expansion that gives the value. *)
eulerTruncation=<|"Definition"->"EulerIntegrals","Remainder"->
  "Separable Euler integrals are continued exactly as Gamma ratios. For cubes whose units have same-sign Bernstein coefficients and whose ordered Mellin nodes are linearly reducible, the original cube is integrated as an iterated endpoint finite part in one fixed order. Resonant radial Taylor coefficients on all boundary rays contribute exact factors w_p/(alpha+k), with the entire positive angular domain and recursive continuation of the prefix before the last supported coordinate; these terms supply endpoint, overlap and higher poles. The remaining cubes are resolved into sectors with singularities on coordinate faces, where resonant endpoint Taylor terms are subtracted and integrated exactly. Finite-part nodes do not use Gamma continuation. Rational finite-part leaves, including polynomials in positive rational logarithms smooth along their dependent pole faces, may have all coordinate endpoint principal parts integrated exactly; their absolutely convergent remainders use coupled product coordinates when the polynomial reductions are linear until the final variable. Leaf integrands, with their exact prefactors, are expanded jointly in the coordinates of the Laurent steps and the deviations of the other parameters from their points through the declared Laurent orders under the integral; terms of higher joint order, and parts whose ordered limits vanish, are omitted.",
  "Constants"->"Multiple polylogarithms G(a_1..a_n; 1) = Integrate[G(a_2..a_n; t)/(t - a_1), {t, 0, 1}], G(; t) = 1, with a letter a in (0, 1) taken at a - I 0, are written through standard constants and HarmonicPolyLog[w, 1] where their letters lie in {0, ±1}, {0, 1, 2} or {0, 1/2, 1}; any other one remains mplG[{a_1..a_n}, 1]."|>;

(* The integral of a sum of pieces through the declared ordered limits.
   Try exact Gamma integration and the ordered Mellin form on each cube.
   Other cubes are resolved, merged by dimension and expanded at their
   ends; glued leaves retain their required first variable. None when
   neither mathematical form integrates. No stage files are read here. *)
eulerIntegrate[pieces_List,steps_List] := Catch[Block[{$eulerSigns=<||>,$eulerZeros=<||>,$orderedLimitSeriesCache=<||>},Module[
  {point=eulerLimitPoint[steps],val0,canonical,prepared,pending={},values={},value,resolved,merged,leaves},
  val0[e_] := With[{v=Together[e/.point]},If[NumericQ[v] && Im[v]==0,v,Throw[None,eulerIntegrate]]];
  canonical=Table[executionSymbol["y"],{Max[0,Length/@pieces[[All,"Variables"]]]}];
  prepared=Map[Function[p,With[{x=p["Variables"]},{x,
    eulerFactorize/@Select[Map[Append[#,"Variables"->x]&,p["Terms"]],
      #["Coefficient"]=!=0 && #["Numerator"]=!=0&]}]],pieces];
  prepared=eulerBetaCoordinates[#[[2]],#[[1]]]&/@prepared;
  Do[value=eulerMellinIntegrate[p[[2]],p[[1]],steps,val0];
    If[value===None,AppendTo[pending,p],AppendTo[values,value]],{p,prepared}];
  resolved=Join@@Map[Function[p,{p[[1]],#}&/@eulerSectors[p[[1]],p[[2]],val0,0]],pending];
  merged=GroupBy[Select[resolved,ListQ[Last[#]]&],Length[First[#]]&,Function[ps,With[{y=Take[canonical,Length[ps[[1,1]]]]},
    Join@@Map[Function[p,eulerRename[#,p[[1]],y]&/@p[[2]]],ps]]]];
  (* each glued leaf is its own group: the letters of two glued pieces
     need not share a reducible order *)
  leaves=Join[{#,0}&/@Join@@KeyValueMap[Function[{n,terms},With[{y=Take[canonical,n]},
      Join@@Map[eulerExpand[#[[1]],y,{},#[[2]],#[[3]],val0]&,eulerClasses[terms,y]]]],merged],
    Join@@MapIndexed[Function[{p,k},With[{y=Take[canonical,Length[p[[1]]]]},
      {#,If[FreeQ[#[[2]],_mplGlue],0,First[k]]}&/@eulerGlueLeaves[eulerPieceRename[p[[2]],p[[1]],y],y,val0]]],
      Select[resolved,AssociationQ[Last[#]]&]]];
  Total[values]+Total@KeyValueMap[Function[{key,group},With[{value=eulerLeaves[group,Take[canonical,First[key]],steps]},
      If[value===None,Throw[None,eulerIntegrate],value]]],
    GroupBy[leaves,{Length[#[[1,3]]],#[[2]]}&,Map[Function[l,{l[[1,1]],l[[1,2]]/.Thread[l[[1,3]]->Take[canonical,Length[l[[1,3]]]]]}]]]]
]],eulerIntegrate];
