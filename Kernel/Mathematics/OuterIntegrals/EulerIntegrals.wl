(* Euler-type integrals over the unit cube (stage 06),
     Integrate[c N(x) Prod_j P_j(x)^e_j, x in [0, 1]^n],
   N and P_j polynomials, the exponents e_j linear in the parameters and
   regulators. A
   piece is <|"Variables" -> x, "Terms" -> {term..}|>, a sum of terms
   <|"Coefficient", "Numerator", "Factors" -> {{P, e}..}|> on one cube; the
   integral is the sum over the pieces.

   Factorization: x_i and 1 - x_i factors are the monomials at the two ends
   of x_i; every other factor (a unit) has no zero inside the cube and
   vanishes on its boundary only on faces x_S = v_S on which it vanishes
   identically, decided exactly.

   Ordered Mellin integration: when the units have same-sign Bernstein
   coefficients, their initial forms have no zero in the positive angular
   domains. Fubini polynomial reduction intersects the singularity bounds
   of the defined integration orders, indexed by eliminated variable sets.
   Integrate the original cube in a linearly reducible order as
   an iterated finite part, and add the resonant radial Taylor coefficients
   on every boundary ray: the coordinate rays and, at each face where units
   vanish, the facet normals of their Newton polyhedron in its local
   coordinates. The pivot is the last supported coordinate in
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
   other than -1 at the point the finite part at the end is the meromorphic
   continuation.

   Value: an exact decomposition. Every pole in the parameters and
   regulators is in an exact prefactor; the rest is a sum of regular
   integrals RegularFactor[ScalarIntegral[...]] of the leaves, all
   parameters and regulators symbolic: the iterated endpoint finite part at
   the point of the ordered limits, flat when the variable order is free,
   nested in the order of a Mellin node otherwise (eulerRegularLeaves), each
   distinct regular integral once (eulerCollectRegular). The
   ordered limits act afterwards, and the Taylor coefficients they need are
   integrated by multiple polylogarithms at integer exponents
   (eulerLeafIntegrate, Polylogarithms.wl), in one linearly reducible
   variable order, each with finite parts at the ends. Rational leaves,
   including polynomials in admissible real logarithms, with coordinate
   endpoint poles can first have their complete principal parts integrated
   exactly; the regular remainders admit coupled product coordinates without
   changing those finite parts.

   Half-line variables: a piece may declare "Domains" -> <|v -> "HalfLine"|>
   for variables on (0, Infinity), such as projective Schwinger parameters,
   whose units have coefficients of one sign in them. Their end Infinity
   has local coordinate 1/v (eulerInvertTerm) where the cube has 1 - v; its
   faces join the boundary fan, the angular coordinates of their rays stay
   on the half-line, and the leaves are integrated on (0, Infinity)
   (Polylogarithms.wl). Such a piece has the ordered Mellin form or none. *)
ClearAll[eulerPositional,eulerBernsteinSign,eulerSign,eulerHalfLine,eulerFactorize,eulerExponentInteger,eulerStrata,eulerFaceZerosQ,eulerLocal,eulerStrip,eulerMonomialUnitQ,
  eulerResolutionRays,eulerSupportResolutionRays,eulerNewtonRays,eulerNewtonMinimal,eulerNewtonRaysValue,eulerRayExponent,eulerUnits,eulerCheckZeros,eulerDivergentFaces,eulerMapTerms,eulerSectors,eulerResolve,eulerUnitsReducibleQ,eulerChain,eulerChainIntervals,eulerRename,
  $eulerSigns,$eulerZeros,$eulerNewtonRays];

(* The cube variables by position: a decision about a polynomial on the
   cube depends only on it in these. *)
eulerPositional[n_Integer] := eulerPositional[n]=Table[Symbol["EFTrix`Private`eulerPosition$"<>ToString[i]],{i,n}];

(* The sign of a polynomial with Bernstein coefficients of one sign, not
   all zero, on the cube: it has that sign in the open cube. With
   x = z/(1 + z) and the factors (1 + z_i)^deg_i the Bernstein coefficients
   are the coefficients in z up to positive factors. A variable of half on
   the half-line keeps its own coefficients. None otherwise. *)
eulerBernsteinSign[q_,y_List,half_List:{}] := Module[{u=Complement[y,half],z,r,cs},
  z=Table[Unique["z"],{Length[u]}];
  r=Together[(q/.Thread[u->z/(1+z)]) Times@@MapThread[(1+#1)^Exponent[q,#2]&,{z,u}]];
  If[!PolynomialQ[r,Join[z,half]],Return[None]];
  cs=Last/@CoefficientRules[r,Join[z,half]];
  Which[AllTrue[cs,TrueQ[#>=0]&] && AnyTrue[cs,TrueQ[#>0]&],1,
    AllTrue[cs,TrueQ[#<=0]&] && AnyTrue[cs,TrueQ[#<0]&],-1,
    True,None]];

(* The sign of a polynomial without zero in the open domain: from its
   Bernstein coefficients, or else read at its centre (1/2 on the cube, 1
   on the half-line) after an exact decision that it has no zero inside; 0
   when it vanishes inside. The decisions are kept in $eulerSigns, by the
   polynomial in positional variables and its half-line positions. *)
eulerSign[p_,x_List,half_List:{}] := If[AssociationQ[$eulerSigns],
  With[{y=eulerPositional[Length[x]],h=Flatten[Position[x,Alternatives@@half,{1},Heads->False]]},
    With[{q=p/.Thread[x->y],yh=y[[h]]},
    Lookup[$eulerSigns,Key[{q,h}],$eulerSigns[{q,h}]=Module[{b},Which[
      FreeQ[q,Alternatives@@y],Sign[q],
      (b=eulerBernsteinSign[q,y,yh])=!=None,b,
      Quiet[FindInstance[q==0 && And@@(If[MemberQ[yh,#],0<#,0<#<1]&/@y),y,Reals]]=!={},0,
      True,Sign[q/.Thread[y->(If[MemberQ[yh,#],1,1/2]&/@y)]]]]]]],
  Block[{$eulerSigns=<||>},eulerSign[p,x,half]]];

(* The variables of a term on the half-line (0, Infinity): those its
   "Domains" declare "HalfLine"; the others are on (0, 1). *)
eulerHalfLine[t_Association] := Select[t["Variables"],Lookup[Lookup[t,"Domains",<||>],#,"Unit"]==="HalfLine"&];

(* Factors merged by irreducible polynomial, each factor in the variables
   oriented positive inside the cube (a factor without zero in the open cube
   has one sign there), so that a power with a symbolic exponent splits into
   a constant power and powers of positive bases; monomial exponents at the
   ends:
   <|"Variables","Coefficient","Numerator","Low"->a,"High"->b,"Units"->{{U,e}..}|>. *)
eulerFactorize[term_Association] := Module[{x=term["Variables"],c=term["Coefficient"],numerator=term["Numerator"],
   low,high,units={},list,half=eulerHalfLine[term],unit,ends},
  unit=Alternatives@@Complement[x,half];ends=1-Complement[x,half];
  low=AssociationThread[x,0];high=AssociationThread[x,0];
  list=Flatten[Map[Function[pe,Module[{fl=FactorList[pe[[1]]],own,signs},
    own=Select[Rest[fl],!FreeQ[#[[1]],Alternatives@@x]&];
    signs=eulerSign[#[[1]],x,half]&/@own;
    If[MemberQ[signs,0],Throw[None,eulerIntegrate]];
    Prepend[MapThread[{#2 #1[[1]],#1[[2]] pe[[2]]}&,{own,signs}],
      {Times@@Power@@@Complement[fl,own] Times@@MapThread[#2^#1[[2]]&,{own,signs}],pe[[2]]}]]],term["Factors"]],1];
  Do[With[{p=f[[1]],e=f[[2]]},Which[
      FreeQ[p,Alternatives@@x],c=c p^e,
      MemberQ[x,p],low[p]+=e,
      MemberQ[x,-p],low[-p]+=e;c=c (-1)^e,
      MemberQ[ends,p],high[Expand[1-p]]+=e,
      MatchQ[Expand[p+1],unit],high[Expand[p+1]]+=e;c=c (-1)^e,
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
      MemberQ[ends,p],high[Expand[1-p]]+=e,
      True,numerator=numerator p^e]],{f,list}];
  (* Keep common parameter factors, particularly Gamma factors and their
     poles, out of coordinate valuations and Taylor jets. This is content
     extraction on the expression graph, without expanding its polynomial. *)
  With[{content=eulerFreeContent[numerator,x]},c=c First[content];numerator=Last[content]];
  units=Select[Normal@GroupBy[units,First->Last,Total[#]&],Expand[Last[#]]=!=0&];
  <|"Variables"->x,"Coefficient"->c,"Numerator"->numerator,"Low"->low,"High"->high,
    "Units"->(List@@@units),"Domains"->Lookup[term,"Domains",<||>]|>
];


(* The integer part of an exponent: exponents belong to the same class
   precisely when they differ by an explicit integer; no parameter
   specialization is used. *)
eulerExponentInteger[e_] := With[{a=Expand[e]},
  Floor[Total[Cases[If[Head[a]===Plus,List@@a,{a}],_Integer|_Rational]]]];

(* The faces x_S = v_S of the cube, |S| >= 2, on which a unit vanishes
   identically, each with the units that do: {{S, v}, vanishes}, v_i = 0 off
   S, vanishes[[k]] for unit k. Without units there is none. *)
eulerStrata[{},_List,___] := {};
eulerStrata[units_List,x_List,half_List:{}] := Flatten[Table[With[{v=ReplacePart[ConstantArray[0,Length[x]],Thread[S->vs]]},
    With[{vanishes=(Together[If[FreeQ[vs,Infinity],#/.Thread[x[[S]]->vs],eulerLocal[#,x,v]/.Thread[x[[S]]->0]]]===0&)/@units},
      If[Or@@vanishes,{{{S,v},vanishes}},{}]]],
  {S,Select[Subsets[Range[Length[x]]],Length[#]>=2&]},
  {vs,Tuples[If[MemberQ[half,x[[#]]],{0,Infinity},{0,1}]&/@S]}],2];

(* A unit vanishes on the closed cube only on the faces on which it vanishes
   identically. *)
eulerFaceZerosQ[u_,x_List,faces_List] := (
  Quiet[FindInstance[u==0 && And@@(0<=#<=1&/@x) &&
      And@@Map[Function[F,Or@@(x[[#]]!=F[[2,#]]&/@F[[1]])],faces],x,Reals]]==={});

(* A polynomial in the local coordinates at a face, y_i = x_i for v_i = 0,
   1 - x_i for v_i = 1 and 1/x_i for v_i = Infinity, there times y_i to
   its degree, written in the same symbols. Expand only in these
   coordinates; scalar coefficient algebra does not enter the monomial
   support used for the face degrees. *)
eulerLocal[p_,x_List,v_List] := With[{far=Pick[x,v,Infinity]},
  Expand[If[far==={},p/.Thread[x->MapThread[If[#2===0,#1,1-#1]&,{x,v}]],
    Together[(p/.Thread[x->MapThread[Which[#2===0,#1,#2===1,1-#1,True,1/#1]&,{x,v}]]) Times@@(far^(Exponent[p,#]&/@far))]],
    Alternatives@@x]];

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
eulerResolutionRays[ps_List,u_List] := eulerSupportResolutionRays[CoefficientRules[Expand[#],u][[All,1]]&/@ps,Length[u]];
eulerSupportResolutionRays[supports_List,n_Integer] := Module[{go,strip,zero},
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
  DeleteDuplicates[#/(GCD@@#)&/@Join[go[strip/@supports,IdentityMatrix[n],0],IdentityMatrix[n]]]
];


(* The inner facet normals of the Newton polyhedron conv(supports of the
   product) + R_+^n at the origin of the n coordinates, with the
   coordinate rays: the rays of its normal fan, on whose cones the scaling
   degree of every polynomial is linear. The polynomials have coefficients
   of one sign, so no initial form vanishes in the open orthant. The fan
   depends only on the minimal points of the product's support, a set in
   canonical order: within one integration ($eulerNewtonRays) equal
   minimal points take the fan computed once. *)
eulerNewtonRays[supports_List,n_Integer] := If[n===1,{{1}},With[{minimal=eulerNewtonMinimal[supports,n]},
  If[AssociationQ[$eulerNewtonRays],
    Lookup[$eulerNewtonRays,Key[{n,minimal}],$eulerNewtonRays[{n,minimal}]=eulerNewtonRaysValue[minimal,n]],
    eulerNewtonRaysValue[minimal,n]]]];
(* A dominated exponent stays dominated after every Minkowski sum. Prune
   each support and each partial sum before taking the next one. In
   increasing total degree a new distinct point cannot dominate an earlier
   point, so only the retained minimal points need comparison; ties in
   total degree keep the canonical order. *)
eulerNewtonMinimal[supports_List,n_Integer] := Module[{pareto},
  pareto[points_List] := Fold[Function[{front,p},
    If[AnyTrue[front,And@@Thread[#<=p]&],front,Append[front,p]]],
    {},SortBy[DeleteDuplicates[points],Total]];
  Fold[pareto[Flatten[Outer[Plus,#1,#2,1],1]]&,{ConstantArray[0,n]},pareto/@supports]];
(* The inequalities w.x >= t that hold on conv(A) + R_+^n with t >= 0 are
   the points of the cone
     C = {(w, t): w >= 0, t >= 0, a.w - t >= 0 for every a in A};
   its extreme rays with t > 0 are the facets of the polyhedron, those with
   t = 0 coordinate rays. They are enumerated by the double description
   method (Fukuda and Prodon, Double description method revisited, 1996):
   from the orthant of (w, t) the inequalities of the points are added one
   at a time, in canonical order. A ray on the wrong side of the new
   hyperplane is dropped, and each adjacent pair of rays on its two sides
   gives the ray of their plane on it. Every ray carries the set of the
   inequalities tight on it (a bit each), and two extreme rays are adjacent
   precisely when no third one is tight on all the inequalities tight on
   both; this is the complete list of extreme rays at every step. All
   arithmetic is on integers: products, differences and division by the
   greatest common divisor. The rays are returned as primitive integer
   vectors in canonical order. *)
eulerNewtonRaysValue[minimal_List,n_Integer] := Module[{rays=IdentityMatrix[n+1],tight,values,next,common},
  tight=Table[BitXor[2^(n+1)-1,2^(i-1)],{i,n+1}];
  MapIndexed[Function[{a,k},With[{bit=2^(n+First[k])},
    values=rays.Append[a,-1];
    next=Association[MapThread[If[#3<0,Nothing,#1->If[#3===0,BitOr[#2,bit],#2]]&,{rays,tight,values}]];
    Do[common=BitAnd[tight[[i]],tight[[j]]];
      If[Count[tight,_?(BitAnd[#,common]===common&)]===2,
        next[#/(GCD@@#)&[values[[i]] rays[[j]]-values[[j]] rays[[i]]]]=BitOr[common,bit]],
      {i,Flatten[Position[values,_?Positive,{1}]]},{j,Flatten[Position[values,_?Negative,{1}]]}];
    rays=Keys[next];tight=Values[next]]],Sort[minimal]];
  Union[IdentityMatrix[n],#/(GCD@@#)&/@rays[[All,;;n]]]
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
      AnyTrue[terms,!TrueQ[Re[val0[eulerRayExponent[#,{v,w},degree]]]>0]&]]]}]],eulerStrata[units,x]];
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
  far=Select[s,Function[i,AnyTrue[terms,!TrueQ[Re[val0[If[v[[i]]===0,#["High"],#["Low"]][x[[i]]]]]>-1]&] ||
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
eulerUnitsReducibleQ[terms_List,x_List,prefix_List] :=
 eulerFubiniReduction[Join[eulerUnits[terms],x,1-x],x,Function[reduce,Module[{full},
  full[p_] := If[Length[p]===Length[x],{},reduce[p]];
  If[AnyTrue[Range[Length[prefix]],full[Take[prefix,#]]===None&],False,eulerOrderSearch[x,prefix,full,#&]=!=None]]]];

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

ClearAll[eulerPowers,eulerExpression,eulerEndpointPolynomials,eulerPointValue,eulerNonzeroQ,eulerEndpointLeading,eulerEndpointRegularValue,eulerEndpointValue,eulerEndpointJet,eulerExpand,eulerExpandSubtraction,eulerExpandTerms,eulerUnsubtracted,
  eulerPieceRename,eulerChainTransport,eulerGlueLeaves,eulerIrreducible,eulerReduce,eulerFubiniReduction,eulerOrderSearch,eulerProductSeries,eulerCoefficient0,eulerBetaValue,eulerBetaCoordinates,eulerLeafOrder,eulerSingularParts,eulerScalelessQ,eulerFreeContent,eulerRegularLeaves,eulerCollectRegular,eulerGlueForm,eulerLeafIntegrate,eulerClasses,eulerLimitPoint,eulerTruncation,
  eulerClassGroups,eulerClass,eulerExactPowerValue,eulerIntegrate];

(* Exponents in expanded form, so that a power whose exponent vanishes is 1. *)
eulerPowers[e_] := e//.Power[q_,p_]/;!NumericQ[p] && p=!=Expand[p]:>Power[q,Expand[p]];

(* The integrand of a factorized term without the monomials at the ends;
   exponents in expanded form, so that powers of a base combine. *)
eulerExpression[f_Association] := f["Coefficient"] f["Numerator"] Times@@(#[[1]]^Expand[#[[2]]]&/@f["Units"]);

(* A polynomial DAG in one endpoint coordinate. Other variables remain
   coefficient expressions. Shared nodes have integer ids; only requested
   low-order coefficients are formed. A nonzero exact value certifies a
   leading coefficient. A coefficient that vanishes at the test point
   signals cancellation: the original polynomial is then normalized in its
   local endpoint coordinate once, before constructing more jets, so its
   cancellations expose the actual leading monomial without producing large
   vanishing Taylor coefficients. A coefficient whose value there is not
   rational, or a pole, says nothing about cancellation and is decided
   exactly on its own. The normalized graph is
   shared by the leading-order and Taylor callbacks. The callback owns
   the polynomial lookups for one expansion: the leading order and
   coefficient, and the jet {c_0, .., c_n} of a polynomial through order n
   from the same nodes. Explicit cleanup breaks the
   recursive local definitions, including on Throw or Abort: Temporary
   symbols that reference themselves otherwise retain their memo tables. *)
eulerEndpointPolynomials[use_] := Module[
 {cache=<||>,ids=<||>,nodes=<||>,jets=<||>,normalized=<||>,next=0,build,multiply,jet,leading,root,id,children,lo,hi,type,payload,entry,base,unit,r,m,upper,raw},
 (* Private scratch symbols are localized once here. Recursive Block
    calls restore their values without renaming every large argument. *)
 WithCleanup[
 (* Nodes: {kind, data, lower degree, upper degree}; kinds 0..4 are
    coefficients, the endpoint coordinate, sums, products and powers. *)
 build[q_,v_,at_] := Lookup[ids,Key[{q,v,at}],Block[{id=++next,children,lo,hi,type,payload},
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
 jet[id_Integer,k_Integer] := Lookup[jets,Key[{id,k}],jets[{id,k}]=Block[{entry=nodes[id],base,unit,r},
  unit=Prepend[ConstantArray[0,k],1];
  If[entry[[3]]>k,Return[ConstantArray[0,k+1]]];
  Switch[entry[[1]],
   0,Prepend[ConstantArray[0,k],entry[[2]]],
   1,Take[Join[entry[[2]],ConstantArray[0,k]],k+1],
   2,Total[jet[#,k]&/@entry[[2]]],
   3,Fold[multiply[#1,jet[#2,k],k]&,unit,entry[[2]]],
   4,base=jet[entry[[2,1]],k];r=unit;
     Do[r=multiply[r,r,k];If[bit===1,r=multiply[r,base,k]],{bit,IntegerDigits[entry[[2,2]],2]}];r]]];
 (* A finite bound asks only whether a polynomial has a coefficient at
    or below that order. Infinity then means none in the requested range,
    without constructing an irrelevant higher leading coefficient. A
    coefficient is nonzero when its exact value at an integer point is a
    nonzero rational (eulerPointValue). A nonliteral coefficient that is
    zero there first normalizes the original polynomial in
    v = at + (1 - 2 at) z, written with v as the local coordinate z.
    Subsequent jets reuse this polynomial at zero; they do not expand the
    canceled original expression again. Remaining coefficient zero
    decisions, including those of coefficients with a non-rational value
    at the point, are exact rational normal forms. An order taken too low loses a resonant residue. Without
    coefficient (False) only the order is returned. *)
 root[e_,v_,at_] := Lookup[normalized,Key[{e,v,at}],build[e,v,at]];
 leading[e_,v_,at_,bound_:Infinity,coefficientQ_:True] := (Lookup[cache,Key[{e,v,at,bound,coefficientQ}],cache[{e,v,at,bound,coefficientQ}]=Block[{id,m,upper,raw,value,local,normal=KeyExistsQ[normalized,{e,v,at}]},
  id=root[e,v,at];If[nodes[id][[3]]===Infinity,Return[{Infinity,<||>}]];
  m=nodes[id][[3]];upper=Min[bound,nodes[id][[4]]];
  While[m<=upper,
    raw=Last[jet[id,m]];value=eulerPointValue[raw];
    If[MatchQ[value,_Integer|_Rational] && value=!=0,Break[]];
    If[value===0 && raw=!=0 && !normal,
      local=Together[e/.v->(at+(1-2at) v)];
      id=build[local,v,0];normalized[{e,v,at}]=id;normal=True;
      m=nodes[id][[3]];upper=Min[bound,nodes[id][[4]]];Continue[]];
    If[Together[raw]=!=0,Break[]];m++];
  Which[m>upper,{Infinity,<||>},!coefficientQ,{m,<||>},True,{m,<|m->Cancel[raw]|>}]]]);
 use[leading,jet[root[#1,#2,#3],#4]&],Clear[build,multiply,jet,leading,root,normalized,cache,ids,nodes,jets]]
];

(* The exact value of an expression with the i-th distinct non-System
   symbol at the 100 + i-th prime. A nonzero rational value certifies that
   the expression is not zero (eulerNonzeroQ); a zero, a non-rational value
   or a pole there decides nothing. *)
eulerPointValue[e_] := Module[{symbols},
  symbols=Select[DeleteDuplicates[If[AtomQ[e],{e},Level[e,{-1},Heads->False]]],MatchQ[#,_Symbol] && Context[#]=!="System`"&];
  Quiet[e/.Dispatch[Thread[symbols->Prime[Range[Length[symbols]]+100]]]]];
eulerNonzeroQ[e_] := With[{value=eulerPointValue[e]},MatchQ[value,_Integer|_Rational] && value=!=0];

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
 eulerEndpointPolynomials[Function[polynomial,eulerExpandTerms[g,x,leaf,low,high,val0,polynomial,eulerUnsubtracted[g]]]];
(* The same leaves; the leaf in all variables of x is
   {1, M g - T, x, T}, M the end monomials, T its subtracted Taylor terms
   (the full leaf is linear in g). *)
eulerExpandSubtraction[g_,x_List,low_Association,high_Association,val0_] :=
 eulerEndpointPolynomials[Function[polynomial,eulerExpandTerms[g,x,{},low,high,val0,polynomial,0]]];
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

(* Fubini reduction of the singular polynomials of a continued integral:
     S_I = Intersection[(S_(I\{v}))_v, v in I],
   using only defined reductions linear in v (Panzer, arXiv:1506.07243,
   Definition 3.6.10). Different orders bound the same integral on its
   convergence domain, hence also its meromorphic continuation. FactorList
   removes scalar contents; a common sign makes intersections exact.
   Each subset is computed once, on demand, within this reduction only.
   The callback's reduction function accepts an ORDERED prefix: its last variable
   must be linear in the preceding subset, even if another order defines
   the same final subset. It selects orders; it neither changes densities
   nor permutes iterated finite parts or their endpoint corrections. *)
eulerFubiniReduction[polynomials_List,x_List,use_] := Module[{sets=<||>,subset,canonical},
 WithCleanup[
  canonical[ps_List] := Sort[DeleteDuplicates[First[Sort[{Expand[#],Expand[-#]}]]&/@ps]];
  sets[{}]=canonical[eulerIrreducible[polynomials,x]];
  subset[s_List] := Lookup[sets,Key[s],sets[s]=Module[{result=None,prior,next},
    Do[prior=subset[DeleteCases[s,v]];If[prior===None,Continue[]];
      next=eulerReduce[prior,v,x];If[next===None,Continue[]];
      next=canonical[next];result=If[result===None,next,Intersection[result,next]];
      If[result==={},Break[]],{v,s}];result]];
  use[Function[prefix,If[prefix==={},sets[{}],
    With[{prior=subset[Sort[Most[prefix]]],v=Last[prefix]},
      If[prior===None || !AllTrue[prior,FreeQ[#,v] || (PolynomialQ[#,v] && Exponent[#,v]===1)&],
        None,subset[Sort[prefix]]]]]]],Clear[subset,canonical,sets]]
];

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

(* Extract the constant Laurent coefficient from the product series.
   This avoids asking SeriesCoefficient to resolve the full product again. *)
eulerCoefficient0[e_,v_,_] /; FreeQ[e,v] := e;
eulerCoefficient0[ConditionalExpression[e_,condition_],v_,point_] /; FreeQ[condition,v] :=
  ConditionalExpression[eulerCoefficient0[e,v,point],condition];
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
  (* a half-line variable outside every unit has no convergent Euler form *)
  If[terms=!={} && AnyTrue[eulerHalfLine[First[terms]],FreeQ[eulerUnits[terms],#]&],Throw[None,eulerIntegrate]];
  free=Select[Complement[x,If[terms==={},{},eulerHalfLine[First[terms]]]],
    Function[v,FreeQ[eulerUnits[terms],v] && AllTrue[terms,admissible[#,v]&]]];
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
eulerLeafOrder[h_,vars_List,try_,product_:None] := Module[{tried=<||>,attempt,bases,action=try},
 attempt[o_] := If[KeyExistsQ[tried,o],None,tried[o]=True;action[o]];
 bases=DeleteDuplicates@Cases[h,Power[p_,a_]/;!FreeQ[p,Alternatives@@vars] && !(IntegerQ[a]&&a>=0):>p,{0,Infinity}];
 eulerFubiniReduction[Join[bases,vars,1-vars],vars,Function[reduce,Module[{value},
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
 eulerOrderSearch[vars,{},{}&,attempt]]]]
];

ClearAll[eulerClosedCubeUnitQ,eulerEndpointFiniteLeaves,eulerEndpointSubtract,
  eulerProductLeafIntegral,eulerProductIntegrate,eulerConvergentIntegral,eulerRationalPeriod,eulerLogPeriod,eulerBoundaryLeafIntegrate];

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
eulerEndpointFiniteLeaves[e_,x_List] := Module[{r,logs,atoms,factors,ends,logParts,logBases,poleFaces},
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
  eulerEndpointSubtract[r/.Thread[atoms->logs],x]
];

(* Exact one-coordinate principal parts and their finite-part moments.
   The product and boundary-period routes establish their own forms before
   using these leaves; this operation does not change coordinates. *)
eulerEndpointSubtract[e_,x_List] := Module[{r=Together[e],states,next,part,z,l,principal,moment},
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
   compose both the maps and their Jacobians. The Fubini bounds on the
   singular polynomials must stay linear until the last variable, whose
   roots are algebraic constants. No finite-part coordinate
   correction is needed after the endpoint projections above. *)
eulerProductLeafIntegral[e_,x_List] := Module[{order,integrate,bases,value,rules,jac,mapped,step,logs},
  If[x==={},Return[e]];
  order[h_] := Module[{},
    logs=Together/@DeleteDuplicates@Cases[h,Log[p_]/;!FreeQ[p,Alternatives@@x]:>p,{0,Infinity}];
    bases=eulerIrreducible[Join[{Denominator[Together[h]]},Numerator/@logs,Denominator/@logs,x,1-x],x];
    eulerFubiniReduction[bases,x,Function[reduce,
      eulerOrderSearch[x,{},If[Length[#]===Length[x],{},reduce[#]]&,#&]]]];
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

ClearAll[eulerMobiusInverse,eulerCubeMobiusQ,eulerGramCoordinates,eulerGramDirectCoordinates,eulerLogarithmicCollect];
eulerMobiusInverse[f_,v_,z_] := With[{r=Together[f]},
 Together[(Coefficient[Numerator[r],v,0]-z Coefficient[Denominator[r],v,0])/
   (z Coefficient[Denominator[r],v,1]-Coefficient[Numerator[r],v,1])]];
eulerCubeMobiusQ[f_,v_,coordinates_List] := Module[{r=Together[f],ends},
 If[!PolynomialQ[Numerator[r],v] || !PolynomialQ[Denominator[r],v] ||
   Max[Exponent[Numerator[r],v],Exponent[Denominator[r],v]]>1,Return[False]];
 ends=Together/@{r/.v->0,r/.v->1};
 Sort[ends]==={0,1} && MemberQ[{-1,1},eulerSign[Denominator[r],coordinates]]
];
(* Decompactifying v gives t^2+[A(1-u)+C u]t+B u(1-u).
   With z=u/(1-u), w=t/(1-u), its Gram determinant is
   (w+A)(w+C z)-(A C-B)z. The unit coordinates
   p=A/(w+A), q=C z/(w+C z) leave 1-mu p q,
   mu=1-B/(A C). If mu is a product of two cube Mobius coordinates,
   the whole determinant is multilinear. This recognizes the polynomial,
   rather than the names or origin of its integration coordinates. *)
eulerGramDirectCoordinates[polynomial_,x_List] := Module[
 {t,u,v,rest,pulled,leading,normalized,cs,a,b,c,mu,g,hfun,r,s,
  variables,h,k,p,q,sm,rm,base,aa,cc,w,z,mapping,jac,at},
 If[Length[x]=!=4 || !PolynomialQ[polynomial,x],Return[None]];
 Do[v=last;u=first;rest=Complement[x,{u,v}];
  If[Exponent[polynomial,v]=!=2,Continue[]];
  pulled=Cancel[(1+t)^2(polynomial/.v->t/(1+t))];
  If[!PolynomialQ[pulled,t],Continue[]];leading=Coefficient[pulled,t,2];
  If[leading===0 || !FreeQ[leading,u],Continue[]];
  normalized=Cancel[pulled/leading];cs=Together/@CoefficientList[normalized,t];
  If[Length[cs]=!=3 || cs[[3]]=!=1,Continue[]];
  a=Together[cs[[2]]/.u->0];c=Together[cs[[2]]/.u->1];b=Cancel[cs[[1]]/(u(1-u))];
  If[!FreeQ[{a,b,c},Alternatives[u,v]] || Together[cs[[2]]-a(1-u)-c u]=!=0,Continue[]];
  If[!AllTrue[{a,b,c},eulerSign[#,rest]===1&],Continue[]];
  mu=Factor[Together[1-b/(a c)]];
  Do[{r,s}=pair;
   If[Together[mu/.r->0]=!=0,Continue[]];g=Together[mu/.r->1];
   If[!FreeQ[g,r] || !eulerCubeMobiusQ[g,s,rest],Continue[]];
   hfun=Cancel[mu/g];If[!eulerCubeMobiusQ[hfun,r,rest] || Together[hfun/.r->0]=!=0,Continue[]];
   variables=Table[Unique["gram"],4];{h,k,p,q}=variables;
   sm=eulerMobiusInverse[g,s,k];rm=Cancel[eulerMobiusInverse[hfun,r,h]/.s->sm];
   base={r->rm,s->sm};aa=Factor[a/.base];cc=Factor[c/.base];
   w=aa(1-p)/p;z=w q/(cc(1-q));
   mapping=Join[base,{u->z/(1+z),v->w/(1+z+w)}];
   mapping=Thread[x->Together/@(x/.mapping)];
   jac=Factor[Det[Outer[D,Last/@mapping,variables]]];at=jac/.Thread[variables->ConstantArray[1/2,4]];
   If[!MemberQ[{-1,1},Sign[at]],Continue[]];jac=Sign[at]jac;
   Return[<|"OriginalVariables"->x,"Variables"->variables,"Map"->mapping,"Jacobian"->jac|>,Module],
  {pair,Permutations[rest]}],
 {last,x},{first,DeleteCases[x,last]}];None
];

(* A stick-breaking square parametrizes three simplex coordinates. Their
   permutations are rational automorphisms of the open square. Try these
   equivalent charts when a determinant's product coordinates are hidden
   by a different simplex order. Clear only the coordinate denominator;
   factors independent of the two Gram coordinates do not change the
   determinant form. *)
eulerGramCoordinates[polynomial_,x_List] := Module[{value,r,s,faces,pre,pulled,parts,jac,chart,mapping},
 value=eulerGramDirectCoordinates[polynomial,x];If[value=!=None,Return[value]];
 Do[{r,s}=pair;faces={r,(1-r)s,(1-r)(1-s)};
  Do[If[permutation===faces,Continue[]];
   pre={r->First[permutation],s->Together[permutation[[2]]/(1-First[permutation])]};
   pulled=Numerator[Together[polynomial/.pre]];
   parts=Select[First/@FactorList[pulled],!FreeQ[#,Alternatives@@Complement[x,pair]]&];
   Do[chart=eulerGramDirectCoordinates[part,x];If[chart===None,Continue[]];
    mapping=Thread[x->Together/@((x/.pre)/.chart["Map"])];
    jac=Factor[Det[Outer[D,Last/@pre,pair]]];
    jac=Sign[jac/.Thread[pair->{1/2,1/2}]]jac;
    Return[Join[chart,<|"Map"->mapping,"Jacobian"->Factor[Together[(jac/.chart["Map"])chart["Jacobian"]]]|>],Module],
   {part,parts}],{permutation,Permutations[faces]}],{pair,Subsets[x,{2}]}];None
];

(* Keep the rational coefficient of each real logarithmic factor intact. *)
eulerLogarithmicCollect[e_,x_List] := Module[{logs,linear,out={},argument,factors,c,canonical},
 canonical[p_] := First@Sort[{Expand[p],Expand[-p]}];
 logs=DeleteDuplicates@Cases[e,_Log,{0,Infinity}];linear=outerLinearReferences[e,logs];
 If[!AssociationQ[linear],Return[None]];
 Do[c=Last[row];If[First[row]===0,AppendTo[out,0->c];Continue[]];
  argument=Together[First[row][[1]]/.Abs[p_]:>p];
  factors=Join[FactorList[Numerator[argument]],{First[#],-Last[#]}&/@FactorList[Denominator[argument]]];
  Do[If[FreeQ[First[f],Alternatives@@x],
    If[Abs[First[f]]=!=1,AppendTo[out,Log[Abs[First[f]]]->Last[f] c]],
    AppendTo[out,Log[Abs[canonical[First[f]]]]->Last[f] c]],{f,factors}],
 {row,List@@@Normal[linear]}];
 Select[Factor[Together[#]]&/@Merge[Association/@out,Total],#=!=0&]
];

(* Endpoint principal parts and their exact moments are retained before
   coupled coordinates are used. A rational remainder is admitted only when
   every denominator-fan boundary ray has strictly positive weighted degree.
   The private integral head carries those absolutely convergent densities
   within this calculation; the leaf returns only their evaluated MPLs. *)
ClearAll[eulerRationalPeriod];
eulerRationalPeriod[e_,x_List] := Module[{leaves,values={},term,rays,cache,degree,variables},
 WithCleanup[
  If[x==={},Return[e]];
  If[!PolynomialQ[Numerator[Together[e]],x] || !PolynomialQ[Denominator[Together[e]],x],Return[None]];
  leaves=eulerEndpointSubtract[e,x];
  Do[variables=Last[leaf];If[variables==={},AppendTo[values,First[leaf]];Continue[]];
   term=eulerFactorize[<|"Variables"->variables,"Coefficient"->1,
    "Numerator"->Numerator[First[leaf]],"Factors"->{{Denominator[First[leaf]],-1}}|>];
   If[!AllTrue[term["Units"],MemberQ[{-1,1},eulerBernsteinSign[First[#],variables]]&],Return[None,Module]];
   cache=<||>;
   degree[p_,at_,w_] := Lookup[cache,Key[{p,at,w}],cache[{p,at,w}]=
    Min[Dot[#,w]&/@(First/@CoefficientRules[eulerLocal[p,variables,at],variables])]];
   rays=eulerFaceRays[{term},variables,variables];
   If[!AllTrue[rays,TrueQ[eulerRayExponent[term,#,degree]>0]&],Return[None,Module]];
   AppendTo[values,eulerConvergentIntegral[variables,First[leaf]]],{leaf,leaves}];
  Total[values],Clear[degree,cache]]
];

(* For 0 < p <= C,
     Log[p] = Log[C] - Integrate[(C-p)/(C(1-t)+t p),{t,0,1}].
   Bernstein coefficients supply the exact upper bound C. Coordinate
   factors already have the MPL path; an irreducible noncoordinate factor
   has nonzero generic restrictions on coordinate faces. Its logarithmic
   identity and these face restrictions therefore have the same endpoint
   projections. Absolute convergence of the resulting rational leaves
   permits coupled changes of coordinates after the new t coordinate is integrated. *)
eulerLogPeriod[r_,p_,x_List] := Module[{q=Together[p],factors,signs,values={},polynomial,data,c,t,value,part},
  factors=Join[FactorList[Numerator[q]],{First[#],-Last[#]}&/@FactorList[Denominator[q]]];
  signs=eulerSign[First[#],x]&/@factors;
  If[!AllTrue[signs,MemberQ[{-1,1},#]&] ||
      Times@@MapThread[#1^Last[#2]&,{signs,factors}]=!=1,Return[None]];
  Do[polynomial=signs[[i]] factors[[i,1]];
    If[polynomial===1,Continue[]];
    If[FreeQ[polynomial,Alternatives@@x],
      value=eulerRationalPeriod[r,x];If[value===None,Return[None,Module]];
      value=Log[polynomial] value,
      data=bernsteinPolynomialData[polynomial,x,False];
      If[data===None,value=None,
        c=data["Scale"];t=Unique["logEuler"];
        value=eulerRationalPeriod[Factor[Together[r(c-polynomial)/(c(1-t)+t polynomial)]],Append[x,t]]];
      If[value===None,
        part=r Log[polynomial];value=eulerLeafOrder[part,x,mplIntegrate[{part},#]&];
        If[!ListQ[value],Return[None,Module]];
        AppendTo[values,factors[[i,2]] First[value]];Continue[]];
      If[c===1,value=-value,
        With[{constant=eulerRationalPeriod[r,x]},If[constant===None,Return[None,Module]];
          value=Log[c] constant-value]]];
    AppendTo[values,factors[[i,2]] value],{i,Length[factors]}];
  Total[values]
];

(* Integrate the affine logarithm auxiliary coordinate first. Collect all
   convergent remainders jointly before changing coordinates, so rational
   and logarithmic cancellations remain available to the MPL integrator.
   The boundary periods are intermediates, never terminal special functions. *)
eulerBoundaryLeafIntegrate[e_,x_List] := Module[
 {value,periods,linear,known,terms={},coordinates,aux,density,words,groups,logarithms,polynomials,chart,mapped,result,values={},logs},
  value=eulerLeafOrder[e,x,mplIntegrate[{e},#]&];If[ListQ[value],Return[First[value]]];
  logs=DeleteDuplicates@Cases[e,_Log,{0,Infinity}];linear=outerLinearReferences[e,logs];
  If[!AssociationQ[linear],Return[None]];
  linear=Factor[Together[#]]&/@linear;
  Do[value=If[First[pair]===0,eulerRationalPeriod[Last[pair],x],
      eulerLogPeriod[Last[pair],First[pair][[1]],x]];
    If[value===None,Return[None,Module]];AppendTo[values,value],{pair,List@@@Normal[linear]}];

 value=Total[values];values={};
 periods=DeleteDuplicates@Cases[value,_eulerConvergentIntegral,{0,Infinity}];
 linear=outerLinearReferences[value,periods];known=Lookup[linear,0,0];
 Do[coordinates=First[pair][[1]];aux=Complement[coordinates,x];
  If[Length[aux]>1,Return[None,Module]];
  density=If[aux==={},First[pair][[2]],
   Block[{$mplCoordinateMaps=AssociationThread[coordinates,coordinates],$mplDomains=<||>,$mplFinalIntegration=False},
    mplIntegrateVariable[First[pair][[2]],First[aux]]]];
  If[density===$Failed,Return[None,Module]];
  words=DeleteDuplicates@Cases[density,mplG[w_List,1]:>w,{0,Infinity}];
  If[!AllTrue[words,Length[#]===1&],Return[None,Module]];
  density=density/.mplG[{a_},1]:>If[MemberQ[{0,1},a],0,Log[Abs[Together[1-1/a]]]];
  AppendTo[terms,{Last[pair]density,Complement[coordinates,aux]}],{pair,Select[List@@@Normal[linear],First[#]=!=0&]}];
 groups=GroupBy[terms,Last->First,Total];
 Do[coordinates=First[group];linear=eulerLogarithmicCollect[Last[group],coordinates];
  If[linear===None,Return[None,Module]];
  density=Total[KeyValueMap[If[#1===0,#2,#1 #2]&,linear]];
  logarithms=DeleteCases[Keys[linear],0]/.Log[p_]:>p/.Abs[p_]:>p;
  polynomials=DeleteDuplicates@Flatten[Join[First/@FactorList[Numerator[Together[#]]],First/@FactorList[Denominator[Together[#]]]]&/@logarithms];
  polynomials=Select[polynomials,Function[p,AnyTrue[coordinates,Exponent[p,#]>1&]]];chart=None;
  Do[chart=eulerGramCoordinates[p,coordinates];If[chart=!=None,Break[]],{p,polynomials}];
  If[chart===None,result=eulerLeafOrder[density,coordinates,mplIntegrate[{density},#]&],
   mapped=Total[KeyValueMap[Function[{basis,c},With[{coefficient=Factor[Together[(c/.chart["Map"])chart["Jacobian"]]]},
     If[basis===0,coefficient,coefficient Log[Abs[Factor[Together[(basis[[1]]/.Abs[p_]:>p)/.chart["Map"]]]]]]]],linear]];
   linear=eulerLogarithmicCollect[mapped,chart["Variables"]];mapped=Total[KeyValueMap[If[#1===0,#2,#1 #2]&,linear]];
   result=eulerLeafOrder[mapped,chart["Variables"][[{4,3,1,2}]],mplIntegrate[{mapped},#]&]];
  If[!ListQ[result],Return[None,Module]];AppendTo[values,First[result]],{group,List@@@Normal[groups]}];
 known+Total[values]
];

(* h as a linear combination Sum[G_j h_j] in the objects of h that are free
   of the variables and can be singular in the parameters: Gamma and
   PolyGamma functions, and powers whose exponent is not a positive integer,
   with their sums and products where these are free of the variables. They
   can stand as factors of terms of a sum inside h, as the numerators of
   merged terms do. <|G_j -> h_j|>: sums, products and positive integer
   powers that hold such an object are distributed, through the scalar
   functions that name them, and nothing else is. *)
eulerSingularParts[h_,variables_List] := Module[{go,multiply,singular,holds,free,memo=<||>},
 WithCleanup[
  free=FreeQ[#,Alternatives@@variables]&;
  singular=(g:(_Gamma|_PolyGamma|Power[_,e_/;!(IntegerQ[e]&&e>0)]))/;free[g];
  holds[q_] := Lookup[memo,Key[q],memo[q]=scalarFunctionCollect[q,singular]=!={}];
  multiply[a_,b_] := Merge[Flatten[Outer[Function[{u,v},First[u] First[v]->Last[u] Last[v]],Normal[a],Normal[b],1]],Total];
  go[q_] := Which[
    !holds[q],<|1->q|>,
    free[q],<|q->1|>,
    scalarFunctionQ[q],go[scalarFunctionBody[q]],
    Head[q]===Times,Fold[multiply,<|1->1|>,go/@(List@@q)],
    Head[q]===Plus,Merge[go/@(List@@q),Total],
    Head[q]===Power && IntegerQ[q[[2]]] && q[[2]]>0,With[{a=go[q[[1]]]},Nest[multiply[#,a]&,<|1->1|>,q[[2]]]],
    True,<|1->q|>];
  Select[go[h],#=!=0&],Clear[go,multiply,holds,free,memo]]
];

(* h is homogeneous in the variable v, h(t v) = t^d h(v): the degree is
   additive over products, multiplied by an exponent free of v, shared by
   the terms of a sum, and followed through the scalar functions by their
   bodies, each visited once; any other dependence on v has none. The
   iterated endpoint finite part over v on the half-line of such an h, and
   of each coefficient of its expansion in the parameters (powers of Log[v]
   times the same power of v), is zero. *)
eulerScalelessQ[h_,v_] := Module[{degree,memo=<||>},
  degree[q_] := Lookup[memo,Key[q],memo[q]=Which[
    FreeQ[q,v],0,
    q===v,1,
    scalarFunctionQ[q],degree[scalarFunctionBody[q]],
    Head[q]===Times,With[{d=degree/@(List@@q)},If[MemberQ[d,None],None,Total[d]]],
    Head[q]===Power && FreeQ[q[[2]],v],With[{d=degree[q[[1]]]},If[d===None,None,d q[[2]]]],
    Head[q]===Plus,With[{d=degree/@(List@@q)},
      If[!MemberQ[d,None] && AllTrue[Rest[d],Expand[#-First[d]]===0&],First[d],None]],
    True,None]];
  degree[h]=!=None];

(* h = g h' with g free of the variables: the factors of a product free of
   them, and of a sum the factors all its terms hold, each base to its
   lowest power, with the rational content and the sign of the first term;
   through products, positive integer powers and sums, each part visited
   once and nothing expanded. A factor is a rational number and powers of
   bases, a sum as a base with the sign that makes its first term positive,
   so that 4 - D and D - 4 are one base; a quotient is taken on these
   powers, never as a ratio of expressions. Merged numerators carry the
   cleared denominators of their coefficient ratios as such common factors,
   zeros at the point of the ordered limits against poles of the
   coefficient: left inside a regular integral they hide its first Taylor
   orders, and the expansion has to go as many orders deeper. *)
eulerFreeContent[h_,variables_List] := Module[{free,factor,product,common,quotient,value,go,memo=<||>},
 WithCleanup[
  free=FreeQ[#,Alternatives@@variables]&;
  (* {rational number, <|base -> integer power|>} *)
  factor[f_] := Which[
    MatchQ[f,_Integer|_Rational],{f,<||>},
    Head[f]===Times,product[factor/@(List@@f)],
    Head[f]===Power && IntegerQ[f[[2]]],With[{t=factor[f[[1]]]},{t[[1]]^f[[2]],f[[2]] #&/@t[[2]]}],
    Head[f]===Plus && MatchQ[First[f],_?Negative|Times[_?Negative,___]],{-1,<|-f->1|>},
    True,{1,<|f->1|>}];
  product[ts_List] := {Times@@ts[[All,1]],Select[Merge[ts[[All,2]],Total],#=!=0&]};
  common[ts_List] := {Sign[ts[[1,1]]] GCD@@ts[[All,1]],
    Select[Merge[ts[[All,2]],If[Length[#]===Length[ts],Min[#],0]&],#=!=0&]};
  quotient[t_,g_] := {t[[1]]/g[[1]],Select[Merge[{t[[2]],-#&/@g[[2]]},Total],#=!=0&]};
  value[t_] := t[[1]] Times@@KeyValueMap[Power,t[[2]]];
  go[q_] := Lookup[memo,Key[q],memo[q]=Which[
    free[q],{factor[q],1},
    Head[q]===Times,With[{parts=go/@(List@@q)},{product[parts[[All,1]]],Times@@parts[[All,2]]}],
    Head[q]===Power && IntegerQ[q[[2]]] && q[[2]]>0,With[{part=go[q[[1]]]},
      {{part[[1,1]]^q[[2]],q[[2]] #&/@part[[1,2]]},part[[2]]^q[[2]]}],
    Head[q]===Plus,With[{parts=go/@(List@@q)},With[{g=common[parts[[All,1]]]},
      {g,Total[MapThread[value[quotient[#1,g]] #2&,{parts[[All,1]],parts[[All,2]]}]]}]],
    True,{{1,<||>},q}]];
  With[{part=go[h]},{value[part[[1]]],part[[2]]}],
  Clear[free,factor,product,common,quotient,value,go,memo]]
];

(* The leaves of a cube as an exact decomposition: c_i times the regular
   integral of h_i over the leaf variables, flat when the variable order is
   free, nested in the given order otherwise, its first variable innermost.
   Separable flat leaves have their exact Gamma value; a Mellin node is a
   finite part in a prescribed order whose endpoint poles belong to its
   descendants, so Gamma continuation there would count them twice. A
   zero-dimensional leaf is exact. A regular factor cannot carry a pole at
   the point: the objects of h_i that are free of the leaf variables and can
   be singular (Gamma factors of the inner integrals, also inside the sum of
   a merged numerator) multiply c_i (eulerSingularParts), as do the other
   factors of h_i free of the leaf variables, those common to the terms of
   its sums included (eulerFreeContent): integrands that differ by such a
   factor are one regular integral. A regular integral whose integrand is
   homogeneous in a half-line variable is zero and is left out
   (eulerScalelessQ). *)
eulerRegularLeaves[pairs_List,leaf_List,order_,domains_Association] := Module[{bounds,integral,split,half,exact={},rest={}},
  If[leaf==={},Return[Total[Times@@@pairs]]];
  bounds[v_] := If[Lookup[domains,v,"Unit"]==="HalfLine",{0,Infinity},{0,1}];
  integral[h_] := RegularFactor[If[order===Automatic,ScalarIntegral[leaf,bounds/@leaf,h,<||>],
    Fold[ScalarIntegral[{#2},{bounds[#2]},#1,<||>]&,h,order]]];
  split[{c_,h_}] := With[{part=eulerFreeContent[h,leaf]},{c part[[1]],part[[2]]}];
  Do[With[{beta=If[order===Automatic,eulerBetaValue[pair[[2]],leaf],None]},
    If[beta=!=None,AppendTo[exact,pair[[1]] beta],
      rest=Join[rest,KeyValueMap[split[{pair[[1]] #1,#2}]&,eulerSingularParts[pair[[2]],leaf]]]]],{pair,pairs}];
  half=Select[leaf,Lookup[domains,#,"Unit"]==="HalfLine"&];
  rest=Select[rest,Function[pair,NoneTrue[half,eulerScalelessQ[pair[[2]],#]&]]];
  Total[exact]+Total[KeyValueMap[Total[#2] integral[#1]&,GroupBy[rest,Last->First]]]];


(* A linear combination of regular integrals with each distinct integral
   once: the coefficients of equal integrals are added. Sums and products
   with one factor that holds a regular integral are distributed onto it;
   every other term stays as it is. Plus adds only numeric coefficients, so
   without this the same integral recurs under symbolic coefficients from
   different Mellin nodes, cubes or summands. *)
eulerCollectRegular[e_] := Module[{go,reaped,renamed,integrals,shared=scalarFunctionShare[e]},
  (* Collect and rename the compact integrands, so repeated polynomial
     bodies are not traversed again at every integral binder. *)
  integrals=DeleteDuplicates@Cases[shared,_RegularFactor,{0,Infinity}];
  renamed=shared/.Dispatch[(#->integralCanonicalBound[#])&/@integrals];
  integrals=Cases[renamed,_RegularFactor,{0,Infinity}];
  (* Without repetitions there is nothing to collect: in particular a
     common coefficient times a sum must keep that coefficient once. *)
  If[DuplicateFreeQ[integrals],Return[renamed]];
  go[x_,c_] := Which[
    FreeQ[x,RegularFactor],Sow[c x,"Rest"],
    Head[x]===Plus,Scan[go[#,c]&,List@@x],
    Head[x]===RegularFactor,Sow[{x,c},eulerCollectRegular],
    Head[x]===Times,With[{split=GroupBy[List@@x,FreeQ[#,RegularFactor]&]},
      If[Length[split[False]]===1,go[First[split[False]],c Times@@(scalarFunctionDefine/@Lookup[split,True,{}])],Sow[c x,"Rest"]]],
    True,Sow[c x,"Rest"]];
  reaped=Last[Reap[go[renamed,1],{eulerCollectRegular,"Rest"}]];
  Total[Join@@reaped[[2]]]+Total[KeyValueMap[scalarFunctionDefine[Total[#2]] #1&,GroupBy[Join@@reaped[[1]],First->Last]]]];

(* A glued leaf Sum[R_k Boole[c_(k-1) < z < c_k]] in the form the
   polylogarithms integrate piecewise along z (eulerGlueLeaves), or h
   itself. *)
eulerGlueForm[h_] := Module[{pieces,z,m},
  pieces=Cases[If[Head[h]===Plus,List@@h,{h}],r_.*Boole[Less[lo_,v_,hi_]]:>{{lo,hi,v},r}];
  If[pieces==={},Return[h]];
  pieces=SortBy[KeyValueMap[{#1,Total[#2]}&,GroupBy[pieces,First->Last]],#[[1,1]]&];
  z=pieces[[1,1,3]];m=Length[pieces];
  mplGlue["Full",z] pieces[[m,2]]+Sum[mplGlue["Interface",z,pieces[[k,1,2]]] (pieces[[k,2]]-pieces[[k+1,2]]),{k,m-1}]];

(* The Taylor coefficients of a regular integral at a point of the
   parameters it depends on: for each multi-index n the integral of the
   coefficient of Product[(p_i - point_i)^n_i] of its integrand. The
   parameters scale as point + lambda dv, the integrand is expanded over its
   expression tree (orderedLimitPowerSeries) through the largest total order
   and split by its monomials in dv; the parts, at integer exponents, are
   integrated together by multiple polylogarithms, in the order of a nested
   integral or else preferring linearly reducible orders (eulerLeafOrder);
   rational leaves, including admissible real logarithms, with only
   coordinate endpoint poles also use exact principal-part subtraction and
   coupled product charts. <|n -> value|>, or None when none of these forms
   integrates. *)
eulerLeafIntegrate[s_ScalarIntegral,params_List,point_List,indices_List,functions_Association] := Block[
  {$scalarFunctions=functions,$scalarFunctionLocalTable=<||>,$scalarFunctionLocalCount=0,
   $mplIntegrals=<||>,$eulerSigns=<||>,$eulerZeros=<||>,$orderedLimitSeriesCache=<||>},Catch[Module[
  {lambda,dv=Table[Unique["dv"],{Length[params]}],levels={},body=s,vars,order,domains,h,series,parts,
   wanted,spaces,integrated,values},
  While[Head[body]===ScalarIntegral,AppendTo[levels,body[[{1,2}]]];body=body[[3]]];
  (* the polylogarithms integrate in symbols *)
  vars=Table[Unique["leaf"],{Length[Join@@levels[[All,1]]]}];
  body=body/.Thread[(Join@@levels[[All,1]])->vars];
  order=If[Length[levels]===1 && Length[vars]>1,Automatic,Reverse[vars]];
  domains=Association@MapThread[If[Last[#2]===Infinity,#1->"HalfLine",Nothing]&,{vars,Join@@levels[[All,2]]}];
  h=eulerGlueForm[body];
  series=orderedLimitPowerSeries[h/.Thread[params->point+lambda dv],lambda,Max[Total/@indices]];
  If[series===None,Throw[None,eulerLeafIntegrate]];
  parts=Association@Table[d->Association[orderedLimitMonomialParts[SeriesCoefficient[series,d],
      Alternatives@@dv,Alternatives@@vars]],{d,Union[Total/@indices]}];
  (* Only the requested coefficients reach rational/MPL integration, after
     the parameter point and Taylor indices have removed unused terms.
     Normalize each shared arithmetic node once at these integer exponents. *)
  wanted=Map[scalarFunctionEvaluate[#,{},Function[q,If[MemberQ[{Plus,Times,Power},Head[q]],Factor[Together[q]],q]]]&,
    AssociationMap[Lookup[parts[Total[#]],Times@@(dv^#),0]&,indices]];
  spaces=DeleteCases[DeleteDuplicates[Values[wanted]],0];
  integrated=If[spaces==={},{},If[order===Automatic,
    eulerLeafOrder[Total[spaces],vars,mplIntegrate[spaces,#,domains]&,Function[eulerProductIntegrate[spaces,vars]]],
    With[{v=mplIntegrate[spaces,order,domains]},
      If[v===None && !MemberQ[domains,"HalfLine"],eulerProductIntegrate[spaces,vars],v]]]];
  If[integrated===None && order===Automatic && domains===<||>,
    integrated=eulerBoundaryLeafIntegrate[#,vars]&/@spaces;
    If[MemberQ[integrated,None],integrated=None]];
  If[integrated===None || FailureQ[integrated],Throw[integrated,eulerLeafIntegrate]];
  values=AssociationThread[spaces,integrated];
  mplStandard/@Map[If[#===0,0,values[#]]&,wanted]
],eulerLeafIntegrate]];

(* The finished ordered expansion of summands that share regular integrals,
   these integrals as atoms: <|"Expression", "Atoms" -> <|r -> <|"Integral",
   "Parameters"|>|>, "Steps", "Assumptions", "Functions"|>. The expansion names its scalar coefficients
   only within a summand; the tree in real form has one coefficient for each
   Taylor coefficient of an atom at a leaf, and the item's tree holds the
   integrated values. *)
ClearAll[eulerOrderedExpansion];
eulerOrderedExpansion[input_Association] := Module[
  {facts=input["Assumptions"],atoms=input["Atoms"],trees,tree,needs,values},
  (* every step is linear: each summand is expanded with its own scalar
     definitions, which end with its tree in real form *)
  trees=Map[Function[summand,Block[{$scalarFunctions=input["Functions"],
      $scalarFunctionLocalTable=<||>,$scalarFunctionLocalCount=0},
      With[{expanded=orderedLimitExpansion[summand,input["Steps"]]},
        If[FailureQ[expanded],Return[expanded,Module],orderedLimitRealForm[expanded,facts]]]]],
    orderedLimitLinearSummands[input["Expression"]]];
  If[FailureQ[trees],Return[trees]];
  tree=If[Length[trees]===1,First[trees],orderedLimitRealForm[orderedLimitTreeSum[trees],facts,True]];
  needs=orderedLimitAtomIndices[tree,atoms];
  If[needs===<||>,Return[tree]];
  values=Association@KeyValueMap[Function[{r,byPoint},r->Association@KeyValueMap[Function[{point,indices},
      point->Replace[eulerLeafIntegrate[atoms[r]["Integral"],atoms[r]["Parameters"],point,indices,input["Functions"]],
        None->Failure["LeafIntegrationUnavailable",<||>]]],byPoint]],needs];
  With[{failed=SelectFirst[Join@@(Values/@Values[values]),FailureQ]},If[FailureQ[failed],Return[failed,Module]]];
  orderedLimitRealForm[orderedLimitAtomValues[tree,values],facts]
];

ClearAll[IntegrateOrderedLimitItem,IntegrateOrderedLimitLeaf];
IntegrateOrderedLimitItem::usage = "IntegrateOrderedLimitItem[item] expands a group of summands that share regular integrals and integrates the Taylor coefficients required by the tree. item has keys \"Expression\", \"Atoms\", \"Steps\", \"Assumptions\" and \"Functions\".";
IntegrateOrderedLimitLeaf::usage = "IntegrateOrderedLimitLeaf[integral, parameters, point, indices, functions] returns an association from Taylor multi-index to the corresponding integrated coefficient of a regular ScalarIntegral, or None if its analytic form cannot be integrated.";
IntegrateOrderedLimitItem[item_Association] := eulerOrderedExpansion[item];
IntegrateOrderedLimitLeaf[integral_ScalarIntegral,parameters_List,point_List,indices_List,functions_Association] :=
  eulerLeafIntegrate[integral,parameters,point,indices,functions];

ClearAll[eulerDensity,eulerRationalParts,eulerRawTerms,eulerPolynomialCoefficients,eulerMergeTerms,
  eulerInvertTerm,eulerRadialPolyRules,eulerRadialRulesJet,eulerRadialTerms,eulerFaceRays,eulerMellinRayOrder,eulerMellinShift,eulerUnregulatedFace,eulerMellinNodes,eulerMellinIntegrate,$eulerRadialPolyCache];
$eulerRadialPolyCache=None;

(* The density with its scalar prefactor kept separate for joint expansion. *)
eulerDensity[t_Association] := t["Numerator"] Times@@Join[
  KeyValueMap[#1^Expand[#2]&,t["Low"]],KeyValueMap[(1-#1)^Expand[#2]&,t["High"]],
  (#[[1]]^Expand[#[[2]]]&/@t["Units"])];

(* A rational coefficient as a compact numerator with a factored denominator:
   sums use the least common denominator, and products keep their numerators
   factored. The numerator keeps the factors it shares with the denominators,
   so both candidate cubes and radial coefficients retain their compact
   polynomial numerators. Endpoint valuations account for any cancellations
   against the denominator before constructing a resonant coefficient. *)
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

(* A sparse module over rational functions of the integration coordinates.
   A key is the noninteger part of each power of a positive polynomial
   base; integer shifts remain in its rational coefficient. Add coefficients
   within a key before multiplying classes, never distributing rational
   sums into a Cartesian term list. Factorization orients the power bases
   before exponents are combined, preserving their branches. Polynomial
   numerators can change sign and do not enter unit sign decisions. Shared
   arithmetic nodes and signature products are visited once per conversion.
   Scalar content stays outside the numerator, including its parameter poles. *)
eulerRawTerms[e_,x_List,domains_Association:<||>] := Module[
 {variables=x,domain=domains,rational,memo=<||>,kinds=<||>,atoms=<||>,keys=<||>,go,
  canonical,signature,multiply,power,atom,rows},
 WithCleanup[
  rational[q_] := Lookup[kinds,Key[q],kinds[q]=Which[
    AtomQ[q],True,
    MemberQ[{Plus,Times},Head[q]],AllTrue[List@@q,rational],
    Head[q]===Power,IntegerQ[q[[2]]] && rational[q[[1]]] || FreeQ[q,Alternatives@@variables],
    True,FreeQ[q,Alternatives@@variables]]];
  canonical[pairs_List] := Module[{combined,integers,residual},
    combined=SortBy[Normal@GroupBy[pairs,First->Last,Total],First];
    combined={First[#],Expand[Last[#]]}&/@combined;
    integers=eulerExponentInteger/@combined[[All,2]];
    residual=Select[MapThread[{First[#1],Expand[Last[#1]-#2]}&,{combined,integers}],Last[#]=!=0&];
    {residual,Times@@MapThread[First[#1]^#2&,{combined,integers}]}];
  signature[a_List,b_List] := Lookup[keys,Key[{a,b}],keys[{a,b}]=canonical[Join[a,b]]];
  multiply[a_Association,b_Association] := If[a===<||> || b===<||>,<||>,
    Select[Merge[Flatten[Outer[Function[{p,q},With[{s=signature[First[p],First[q]]},
      First[s]->Last[s] Last[p] Last[q]]],Normal[a],Normal[b],1],1],Total],#=!=0&]];
  power[a_Association,n_Integer] := Module[{out=<|{}->1|>},
    Do[out=multiply[out,out];If[bit===1,out=multiply[out,a]],{bit,IntegerDigits[n,2]}];out];
  atom[b_,p_] := Lookup[atoms,Key[{b,p}],atoms[{b,p}]=Module[{f,s},
    If[!rational[b],Throw[None,eulerMellinIntegrate]];
    f=eulerFactorize[<|"Variables"->variables,"Coefficient"->1,"Numerator"->1,
      "Factors"->{{b,p}},"Domains"->domain|>];
    s=canonical[Join[Normal[f["Low"]]/.Rule->List,
      KeyValueMap[{1-#1,#2}&,f["High"]],f["Units"]]];
    <|First[s]->Last[s] f["Coefficient"] f["Numerator"]|>]];
  go[q_] := Lookup[memo,Key[q],memo[q]=Which[
    q===0,<||>,rational[q],<|{}->q|>,
    Head[q]===Plus,Select[Merge[go/@List@@q,Total],#=!=0&],
    Head[q]===Times,Fold[multiply,<|{}->1|>,go/@List@@q],
    Head[q]===Power && IntegerQ[q[[2]]] && q[[2]]>0,power[go[q[[1]]],q[[2]]],
    Head[q]===Power && FreeQ[q[[2]],Alternatives@@variables],atom[q[[1]],q[[2]]],
    True,Throw[None,eulerMellinIntegrate]]];
  rows=go[e];
  KeyValueMap[Function[{s,coefficient},With[{r=eulerRationalParts[coefficient,variables]},
    If[r===None,Throw[None,eulerMellinIntegrate]];
    With[{content=eulerFreeContent[First[r],variables]},
    With[{f=eulerFactorize[<|"Variables"->variables,"Coefficient"->First[content],"Numerator"->1,
      "Factors"->Join[KeyValueMap[{#1,-#2}&,Last[r]],s],"Domains"->domain|>]},
      If[f["Coefficient"]===0 || First[r]===0,Nothing,
        <|f,"Numerator"->f["Numerator"] Last[content]|>]]]]],rows],
  Clear[rational,memo,kinds,atoms,keys,go,canonical,signature,multiply,power,atom]]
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
   common normalization. Keep the common polynomial numerator in its
   product and sum form: expanding in every coordinate is unnecessary for
   this exact merge. Endpoint valuations and jets extract only the local
   coefficients they need. Noninteger powers keep their branch structure. *)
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
    If[x==={},numerator=scalar[numerator]];
    <|"Variables"->x,"Coefficient"->c,"Numerator"->numerator,
      "Low"->AssociationThread[x,Take[common,Length[x]]],
      "High"->AssociationThread[x,Take[common,{Length[x]+1,2 Length[x]}]],
      "Units"->Select[Transpose[{units,Drop[common,2 Length[x]]}],Last[#]=!=0&],
      "Domains"->Lookup[First[ts],"Domains",<||>]|>
  ]],groups];
  Select[output,#["Numerator"]=!=0&]
];

(* A term at Infinity, in the local coordinate 1/v:
   v^a P(v)^e N(v) dv becomes
   v^(-a - 2 - e dP - dN) Prev(v)^e Nrev(v) dv.
   Any degree upper bounds dP and dN give this exact identity. Reverse
   sums by shifting each reversed summand to the largest bound, products
   by adding bounds, and integer powers by multiplying them. This retains
   shared products instead of expanding coefficient polynomials. Possible
   leading cancellations only add endpoint monomials, exactly compensated
   by the low exponent and handled by the endpoint valuation. *)
eulerInvertTerm[t_Association,vs_List] := Module[
 {low=t["Low"],units=t["Units"],numerator=t["Numerator"],reverse,memo=<||>,rows,d},
 WithCleanup[
 reverse[p_,v_] := Lookup[memo,Key[{p,v}],memo[{p,v}]=Block[{rows,d},Which[
  FreeQ[p,v],{p,0},p===v,{1,1},
  Head[p]===Plus,rows=reverse[#,v]&/@List@@p;d=Max[rows[[All,2]]];
    {Total[(v^(d-#[[2]]) #[[1]])&/@rows],d},
  Head[p]===Times,rows=reverse[#,v]&/@List@@p;{Times@@rows[[All,1]],Total[rows[[All,2]]]},
  Head[p]===Power,rows=reverse[p[[1]],v];{rows[[1]]^p[[2]],p[[2]]rows[[2]]}]]];
 Do[Module[{n=reverse[numerator,v],us=reverse[#[[1]],v]&/@units},
   low[v]=Expand[-low[v]-2-Total[MapThread[#1[[2]] #2[[2]]&,{units,us}]]-n[[2]]];
   units=MapThread[{#2[[1]],#1[[2]]}&,{units,us}];numerator=n[[1]]],{v,vs}];
 <|t,"Low"->low,"Units"->units,"Numerator"->numerator|>,Clear[reverse,memo]]
];

(* Sparse coordinate monomial table of a polynomial numerator, cached per
   {numerator, x} across the rays of one cube integration via Hold[num, x]
   (avoiding List-key part-assignment semantics in Associations). *)
eulerRadialPolyRules[num_,x_List] := Module[{key=Hold[num,x],res},
  If[AssociationQ[$eulerRadialPolyCache] && KeyExistsQ[$eulerRadialPolyCache,key],
    Return[$eulerRadialPolyCache[key]]];
  res=If[PolynomialQ[num,x],CoefficientRules[num,x],$Failed];
  If[AssociationQ[$eulerRadialPolyCache],$eulerRadialPolyCache[key]=res];
  res
];

(* Truncated radial Taylor layers in r through r^maxK of a polynomial given by
   its coordinate monomial rules under x_i -> at_i + (1 - 2 at_i) r^{w_i} y_i.
   Monomials are grouped by (r-degree, remaining x-exponents) so hidden
   cancellations among merged terms reduce only on scalar parameter
   coefficients instead of calling Together on the full multivariate polynomial. *)
eulerRadialRulesJet[rules_List,x_List,at_List,w_List,pivot_Integer,maxK_Integer] := Module[
  {moving=Flatten[Position[w,_?Positive]],zeroAt,oneAt,exps,coeffs,hasNeg,
   baseDegs,keep,keptExps,keptCoeffs,reaped,oneExpCache=<||>,getOneExp,nOne,pos1},
  If[rules==={},Return[AssociationThread[Range[0,maxK],ConstantArray[<||>,maxK+1]]]];
  zeroAt=Select[moving,at[[#]]===0&];
  oneAt=Select[moving,at[[#]]===1&];
  exps=rules[[All,1]];coeffs=rules[[All,2]];
  hasNeg=!FreeQ[coeffs,Power[_,_Integer?Negative]];
  baseDegs=If[zeroAt==={},ConstantArray[0,Length[exps]],exps[[All,zeroAt]].w[[zeroAt]]];
  keep=Flatten[Position[baseDegs,d_/;d<=maxK,{1},Heads->False]];
  If[keep==={},Return[AssociationThread[Range[0,maxK],ConstantArray[<||>,maxK+1]]]];
  keptExps=exps[[keep]];keptCoeffs=coeffs[[keep]];baseDegs=baseDegs[[keep]];
  keptExps[[All,pivot]]=0;
  nOne=Length[oneAt];
  getOneExp[eVec_List,remK_Integer] := Lookup[oneExpCache,Key[{eVec,remK}],oneExpCache[Key[{eVec,remK}]]=Module[
    {cur={{0,ConstantArray[0,nOne],1}},e,wi},
    Do[
      e=eVec[[pos]];wi=w[[oneAt[[pos]]]];
      If[e>0,
        cur=Join@@Map[Function[st,
          Table[
            With[{d1=st[[1]]+j wi},
              If[d1<=remK,
                {d1,If[oneAt[[pos]]===pivot,st[[2]],ReplacePart[st[[2]],pos->j]],
                 st[[3]] Binomial[e,j] (-1)^j},
                Nothing]],
            {j,0,Min[e,Quotient[remK-st[[1]],wi]]}]],cur]],
      {pos,nOne}];
    cur]];
  reaped=Reap[
    Which[
      nOne===0,
        Do[Sow[keptExps[[idx]]->keptCoeffs[[idx]],baseDegs[[idx]]],{idx,Length[keep]}],
      nOne===1,
        pos1=oneAt[[1]];
        With[{eCol=exps[[keep,pos1]],isPiv=(pos1===pivot),w1=w[[pos1]]},
          Do[
            With[{d0=baseDegs[[idx]],c0=keptCoeffs[[idx]],baseE=keptExps[[idx]],e=eCol[[idx]]},
              If[e===0,
                Sow[baseE->c0,d0],
                Do[
                  With[{eOut=If[isPiv,baseE,ReplacePart[baseE,pos1->j]]},
                    Sow[eOut->c0 Binomial[e,j] (-1)^j,d0+j w1]],
                  {j,0,Min[e,Quotient[maxK-d0,w1]]}]]],
            {idx,Length[keep]}]],
      True,
        With[{oneMat=exps[[keep,oneAt]]},
          Do[
            With[{d0=baseDegs[[idx]],c0=keptCoeffs[[idx]],baseE=keptExps[[idx]],
                  terms=getOneExp[oneMat[[idx]],maxK-baseDegs[[idx]]]},
              Do[
                Module[{eOut=baseE},
                  eOut[[oneAt]]=trm[[2]];
                  Sow[eOut->c0 trm[[3]],d0+trm[[1]]]],
                {trm,terms}]],
            {idx,Length[keep]}]]],
    Range[0,maxK]][[2]];
  Association@Table[
    deg->With[{rs=Flatten[reaped[[deg+1]],1]},
      If[rs==={},<||>,
        Select[Map[Function[s,
          With[{ex=If[Head[s]===Plus,Expand[s],s]},
            If[ex===0,0,
              If[!hasNeg,ex,With[{tt=Together[ex]},If[tt===0,0,tt]]]]]],
          Merge[rs,Total]],#=!=0&]]],
    {deg,0,maxK}]
];

(* A primitive integer ray w at a cube face, with pivot distance r^w_p,
   has radial measure w_p r^(alpha-1) dr. Only k=-alpha at the limit
   point is resonant; its exact integral is w_p/(alpha+k). The numerator
   stays polynomial, while generalized powers use Miller's recurrence.
   All other supported coordinates are ratios on (0,Infinity), not
   sector-restricted angles. Their upper endpoints supply infinity faces.
   A face at Infinity of half-line variables is the face at 0 of their
   local coordinates (eulerInvertTerm). On a cube the angular coordinates
   are mapped back onto it; with half-line variables they stay on the
   half-line. *)
eulerRadialTerms[t0_Association,at0_List,w_List,pivot_Integer,val0_] := eulerEndpointPolynomials[Function[{polynomial,taylor},Module[
  {x=t0["Variables"],half=eulerHalfLine[t0],t,at,r,angular,rules,factors,mapped,degrees,numeratorDegree,alpha,k,
   multiply,powerJet,jets,coefficient,compact,terms,domains,r0,val0r,polyRules,radJet,numJetList},
  t=If[FreeQ[at0,Infinity],t0,eulerInvertTerm[t0,Pick[x,at0,Infinity]]];
  at=at0/.Infinity->0;
  angular=DeleteCases[Flatten[Position[w,_?Positive]],pivot];
  rules=Table[x[[i]]->If[w[[i]]===0,x[[i]],
    at[[i]]+(1-2 at[[i]]) r^w[[i]] If[i===pivot,1,x[[i]]]],{i,Length[x]}];
  factors=Select[Join[KeyValueMap[{#1,#2}&,t["Low"]],KeyValueMap[{1-#1,#2}&,t["High"]],
    t["Units"],{{t["Numerator"],1}}],Last[#]=!=0&];
  mapped=Most[factors[[All,1]]]/.rules;
  degrees=First[polynomial[#,r,0,Infinity,False]]&/@mapped;
  (* The mapped numerator is polynomial, hence its valuation is a
     nonnegative integer. If the remaining factors already have no
     resonant Taylor order, no numerator can create one. Decide this
     before constructing the large numerator's endpoint polynomial. *)
  alpha=Expand[Total[w]+degrees.Most[factors[[All,2]]]];k=-val0[alpha];
  If[!IntegerQ[k] || k<0,Return[{}]];
  (* Include the polynomial numerator's exact valuation before forming
     jets. Fast-path an r=0 numerator certified nonzero at a prime point so
     k=0 stays in compact factored form; when r=0 vanishes on a large
     polynomial numerator, resolve hidden cancellations via the cached sparse
     coordinate monomial table instead of calling Together on the full mapped
     numerator. *)
  r0=t["Numerator"]/.(rules/.r->0);
  val0r=If[r0===0 || !FreeQ[r0,Indeterminate|ComplexInfinity|DirectedInfinity],0,eulerPointValue[r0]];
  Which[
    MatchQ[val0r,_Integer|_Rational] && val0r=!=0 && k===0,
      numeratorDegree=0;numJetList={r0},
    MatchQ[val0r,_Integer|_Rational] && val0r=!=0,
      numeratorDegree=0;numJetList=taylor[t["Numerator"]/.rules,r,0,k],
    LeafCount[t["Numerator"]]>500 && ListQ[polyRules=eulerRadialPolyRules[t["Numerator"],x]],
      radJet=eulerRadialRulesJet[polyRules,x,at,w,pivot,k];
      numeratorDegree=SelectFirst[Range[0,k],radJet[#]=!=<||>&,Infinity];
      If[numeratorDegree===Infinity,Return[{}]];
      alpha=Expand[alpha+numeratorDegree];k=-val0[alpha];
      If[!IntegerQ[k] || k<0,Return[{}]];
      numJetList=Table[If[radJet[m]===<||>,0,FromCoefficientRules[Normal[radJet[m]],x]],{m,numeratorDegree,numeratorDegree+k}],
    True,
      With[{mappedNum=t["Numerator"]/.rules},
        numeratorDegree=First[polynomial[mappedNum,r,0,k,False]];
        If[numeratorDegree===Infinity,Return[{}]];
        alpha=Expand[alpha+numeratorDegree];k=-val0[alpha];
        If[!IntegerQ[k] || k<0,Return[{}]];
        numJetList=Take[taylor[mappedNum,r,0,numeratorDegree+k],{numeratorDegree+1,numeratorDegree+k+1}]]];
  multiply[a_,b_] := Table[Total[Table[a[[i+1]] b[[j-i+1]],{i,0,j}]],{j,0,k}];
  (* [r^m] (b_0 + Sum[b_i r^i])^p, summed over the partitions of m into
     parts i with b_i nonzero, n parts of which n_i equal i:
       p (p - 1) ... (p - n + 1)/Prod[n_i!] b_0^(p - n) Prod[b_i^n_i].
     Miller's recurrence gives the same coefficients, but each of them
     nests all lower ones, so its expression tree doubles with every order. *)
  powerJet[b_,p_] := With[{parts=Select[Range[k],b[[#+1]]=!=0&]},
    Prepend[Table[Total[Map[Function[partition,With[{n=Length[partition],tally=Tally[partition]},
        Product[Expand[p-i],{i,0,n-1}]/Times@@(Last[#]!&/@tally) b[[1]]^Expand[p-n]*
          Times@@(b[[First[#]+1]]^Last[#]&/@tally)]],IntegerPartitions[m,All,parts]]],{m,1,k}],
      b[[1]]^Expand[p]]];
  jets=MapThread[Function[{p,d,exponent},With[{jet=eulerEndpointJet[p,r,0,d+k]},
    If[jet===None,Throw[None,eulerMellinIntegrate]];
    powerJet[Take[jet,{d+1,d+k+1}],exponent]]],
    {mapped,degrees,Most[factors[[All,2]]]}];
  jets=Append[jets,numJetList];
  coefficient=eulerPowers[Last[Fold[multiply,Prepend[ConstantArray[0,k],1],jets]]];
  If[coefficient===0,Return[{}]];
  (* A nonzero resonant coefficient needs a regulator transverse to its
     pole; otherwise this Mellin representation is not defined. *)
  If[Expand[alpha+k]===0,Throw[{at0,w},eulerUnregulatedFace]];
  {compact,domains}=If[half==={},
    {(coefficient/.(x[[#]]->x[[#]]/(1-x[[#]])&/@angular)) Times@@((1-x[[#]])^-2&/@angular),<||>},
    {coefficient,AssociationThread[Delete[x,pivot],
      If[MemberQ[angular,#] || MemberQ[half,x[[#]]],"HalfLine","Unit"]&/@Delete[Range[Length[x]],pivot]]}];
  terms=eulerRawTerms[compact,Delete[x,pivot],domains];
  Map[<|#,"Coefficient"->t["Coefficient"] w[[pivot]] #["Coefficient"]/(alpha+k)|>&,terms]
]]];

(* Half-line IBP, first in the independent-exponent convergence domain:
     Integral v^a F(v) dv = -Integral v^(a+1) F'(v) dv/(a+1).
   Its meromorphic identity remains valid after restricting the exponents.
   At an unregulated face choose an unscaled active half-line coordinate
   whose leading numerator and unit polynomials are independent of it.
   Differentiation then strictly raises the degree at that face. At every
   other face v d/dv preserves or raises the degree, so successive shifts
   cannot reintroduce a resolved divergence. Only polynomial numerators
   and integer exponent shifts change; the original fan stays a refinement.
   A zero a+1 is not divided out. If no such coordinate exists this form
   supplies no shift. This is a mathematical route, not a prescription for
   an otherwise undefined pole. *)
eulerMellinShift[terms_List,active_List,{at_List,w_List},val0_] := Module[
  {x=First[terms]["Variables"],local,initial,leading,candidates,v,shift},
  local=eulerInvertTerm[#,Pick[x,at,Infinity]]&/@terms;
  initial[p_] := Module[{cs=CoefficientRules[Expand[p],x],degrees},
    degrees=(First[#].w)&/@cs;
    Total[Last[#] Times@@(x^First[#])&/@Pick[cs,degrees,Min[degrees]]]];
  leading=Map[initial/@Join[{#["Numerator"]},#["Units"][[All,1]]]&,local];
  candidates=Select[Intersection[active,eulerHalfLine[First[terms]],Pick[x,w,0]],
    Function[q,AllTrue[terms,Expand[#["Low"][q]+1]=!=0&&!FreeQ[#["Units"][[All,1]],q]&]&&FreeQ[leading,q]]];
  If[candidates==={},Return[None]];
  (* Prefer a coordinate whose origin also needs continuation; use the
     differentiated unit size to choose among equal endpoint degrees. *)
  v=First[SortBy[candidates,Function[q,{Min[val0[#["Low"][q]]&/@terms],
    Total[LeafCount[Factor[D[#,q]]]&/@eulerUnits[terms]]}]]];
  shift[t_] := Module[{a=t["Low"][v],low=t["Low"],us=t["Units"],n=t["Numerator"],result},
    low[v]=a+1;
    result={<|t,"Coefficient"->-t["Coefficient"]/(a+1),"Low"->low,"Numerator"->D[n,v]|>};
    Do[AppendTo[result,<|t,"Coefficient"->-t["Coefficient"] us[[i,2]]/(a+1),"Low"->low,
      "Units"->ReplacePart[us,{i,2}->us[[i,2]]-1],"Numerator"->Expand[n D[us[[i,1]],v]]|>],{i,Length[us]}];
    Select[result,#["Numerator"]=!=0&]];
  eulerMergeTerms[Join@@(shift/@terms)]
];

(* Restrict the complete boundary fan to the active prefix. Rays whose
   support is a proper subface are included once at their actual face. The
   units here have Bernstein coefficients of one sign, so at every face, at
   0, 1 or Infinity, the rays are the facet normals of the Newton
   polyhedron of the units vanishing there in its local coordinates
   (eulerNewtonRays): its normal fan linearizes every degree, and it does
   not depend on the order of the factors. Only the faces
   of active coordinates are formed (the strata of eulerStrata within the
   active prefix, in its order). At a face whose coordinates are at 0 or
   Infinity distinct monomials stay distinct (eulerLocal maps exponents
   injectively), so a unit vanishes there exactly when no exponent vector
   has 0 at each coordinate at 0 and the degree at each coordinate at
   Infinity, and the local supports are the transformed exponents; a face
   with a coordinate at 1 is decided on the polynomials. *)
eulerFaceRays[terms_List,x_List,active_List] := Module[{units,strata,faces,rays,coordinates,half=eulerHalfLine[First[terms]],
    n=Length[x],positions,supports,degrees,local,vanishQ},
  If[active==={},Return[{}]];
  units=eulerUnits[terms];
  positions=Flatten[Position[x,Alternatives@@active,{1},Heads->False]];
  supports=CoefficientRules[Expand[#],x][[All,1]]&/@units;
  degrees=Max/@Transpose[#]&/@supports;
  (* the exponents of a unit at the face v, Infinity coordinates reflected
     about its degree *)
  local[k_,v_] := With[{far=Flatten[Position[v,Infinity,{1}]]},
    If[far==={},supports[[k]],With[{shift=ReplacePart[ConstantArray[0,n],Thread[far->degrees[[k,far]]]],
        sign=ReplacePart[ConstantArray[1,n],Thread[far->-1]]},(shift+sign #)&/@supports[[k]]]]];
  vanishQ[k_,S_,vs_,v_] := If[!MemberQ[vs,1],
    !MemberQ[supports[[k,All,S]],MapThread[If[#1===0,0,#2]&,{vs,degrees[[k,S]]}]],
    Together[If[FreeQ[vs,Infinity],units[[k]]/.Thread[x[[S]]->vs],eulerLocal[units[[k]],x,v]/.Thread[x[[S]]->0]]]===0];
  strata=Flatten[Table[With[{v=ReplacePart[ConstantArray[0,n],Thread[S->vs]]},
      With[{vanishes=Table[vanishQ[k,S,vs,v],{k,Length[units]}]},If[Or@@vanishes,{{{S,v},vanishes}},{}]]],
    {S,Select[Subsets[positions],Length[#]>=2&]},
    {vs,Tuples[If[MemberQ[half,x[[#]]],{0,Infinity},{0,1}]&/@S]}],2];
  faces=Map[Function[f,With[{s=f[[1,1]],at=f[[1,2]]},
    {f[[1]],Select[ReplacePart[ConstantArray[0,n],Thread[s->#]]&/@
      eulerNewtonRays[Map[If[!MemberQ[at,1],DeleteDuplicates[local[#,at][[All,s]]],
          CoefficientRules[Expand[eulerLocal[units[[#]],x,at]],x[[s]]][[All,1]]]&,Flatten[Position[f[[2]],True]]],Length[s]],
      Count[#,_?Positive]>1&]}]],strata];
  rays=DeleteDuplicates[Flatten[Map[Function[f,Map[Function[w,With[{s=Flatten[Position[w,_?Positive]]},
    {ReplacePart[ConstantArray[0,Length[x]],Thread[s->f[[1,2,s]]]],w}]],f[[2]]]],faces],1]];
  coordinates=Flatten[Table[With[{i=First[FirstPosition[x,v]]},
    Table[{ReplacePart[ConstantArray[0,Length[x]],i->b],UnitVector[Length[x],i]},{b,If[MemberQ[half,v],{0,Infinity},{0,1}]}]],{v,active}],1];
  DeleteDuplicates[Join[coordinates,Select[rays,AllTrue[Pick[x,Last[#],_?Positive],MemberQ[active,#]&]&]]]
];

(* A polynomial numerator shifts a radial exponent only by an integer,
   including at infinity. Thus an identically unregulated resonant pole
   can occur only when the endpoint and unit contributions already give
   an integer constant. Examine these rays first, before forming ordinary
   residues that an IBP shift would discard. This is only an ordering:
   eulerRadialTerms still tests the actual numerator and residue. Preserve
   the relative order in both classes, so the first nonzero unregulated
   face and every resulting shift stay the same. Integer exponent shifts
   do not change this partition, so it also applies after each IBP. *)
eulerMellinRayOrder[terms_List,rays_List] := Module[
  {x=First[terms]["Variables"],cache=<||>,degree,alpha,priority},
  degree[p_,at_,w_] := Module[{support,far=Pick[x,at,Infinity]},
    support=Lookup[cache,Key[{p,at}],cache[{p,at}]=First/@CoefficientRules[eulerLocal[p,x,at],x]];
    Min[Dot[#,w]&/@support]-Total[(w[[First@FirstPosition[x,#]]] Exponent[p,#])&/@far]];
  alpha[t_,{at_,w_}] := Expand[Total[w]+Sum[w[[i]] Switch[at[[i]],
      0,t["Low"][x[[i]]],1,t["High"][x[[i]]],Infinity,-t["Low"][x[[i]]]-2],{i,Length[x]}]+
    Total[(#[[2]] degree[#[[1]],at,w])&/@t["Units"]]];
  priority=Map[Function[ray,AnyTrue[terms,IntegerQ[alpha[#,ray]]&]],rays];
  Join[Pick[rays,priority,True],Pick[rays,priority,False]]
];

(* P_j is continued integration and F_j endpoint finite part. Telescoping
     P_n...P_1 = F_n...F_1 + Sum F_n...F_(j+1) (P_j-F_j) P_(j-1)...P_1
   requires the full continued prefix in each residue. Recursing on only
   the prefix before the last supported coordinate constructs those
   residues, including overlaps and higher poles, with strictly decreasing
   active dimension. The last integration variable may have algebraic
   constant letters, so only its preceding reductions must be linear.
   Fubini bounds select the continued integral's candidate order; every
   finite-part node and its descendants retain that induced order and all
   endpoint corrections. Each residue has its own polynomial reduction.
   Build the finite-part nodes before integration so
   that an incompatible induced order can be retried on the whole tree.
   Same-sign Bernstein coefficients are a sufficient form condition;
   positivity inside the cube alone does not exclude hidden initial zeros. *)
eulerMellinNodes[terms_List,order_List,active_List,val0_] := If[terms==={},{},
 With[{x=First[terms]["Variables"],half=eulerHalfLine[First[terms]]},
  eulerFubiniReduction[Join[eulerUnits[terms],x,1-Complement[x,half]],x,Function[reduce,
    eulerMellinNodes[terms,order,active,val0,reduce]]]]];
eulerMellinNodes[terms_List,order_List,active_List,val0_,reduce_] := Module[{x,half,rays,children,ts=terms,radials,face,shifted},
  If[terms==={},Return[{}]];
  x=First[terms]["Variables"];half=eulerHalfLine[First[terms]];
  If[!AllTrue[eulerUnits[terms],eulerBernsteinSign[#,x,half]=!=None&],Throw[None,eulerMellinIntegrate]];
  If[AnyTrue[Range[Max[0,Length[order]-1]],reduce[Take[order,#]]===None&],Throw[None,eulerMellinIntegrate]];
  rays=eulerMellinRayOrder[terms,eulerFaceRays[terms,x,active]];
  While[True,
    face=None;
    radials=Catch[Map[Function[ray,Module[{v,pivot,prefix},
      v=Last[Select[active,MemberQ[Pick[x,ray[[2]],_?Positive],#]&]];
      pivot=First[FirstPosition[x,v]];prefix=TakeWhile[active,#=!=v&];
      {eulerMergeTerms[Join@@(eulerRadialTerms[#,ray[[1]],ray[[2]],pivot,val0]&/@ts)],
        DeleteCases[order,v],prefix}]],rays],eulerUnregulatedFace,(face=#1;{})&];
    If[face===None,Break[]];
    shifted=eulerMellinShift[ts,active,face,val0];
    If[shifted===None,Throw[None,eulerMellinIntegrate]];
    ts=shifted;If[ts==={},Return[{}]]];
  children=eulerMellinNodes[#[[1]],#[[2]],#[[3]],val0]&/@radials;
  Prepend[Join@@children,{ts,order}]
];

eulerMellinIntegrate[terms_List,x_List,val0_] := Catch[Module[{beta,half},
  If[terms==={},Return[0]];
  half=eulerHalfLine[First[terms]];
  If[half==={},
    beta=eulerBetaValue[Total[#["Coefficient"] eulerDensity[#]&/@terms],x];
    If[beta=!=None,Return[beta]]];
  If[!AllTrue[eulerUnits[terms],eulerBernsteinSign[#,x,half]=!=None&],Return[None]];
  eulerFubiniReduction[Join[eulerUnits[terms],x,1-Complement[x,half]],x,Function[reduce,Module[{attempt},
  attempt[order_] := Catch[Total[Map[eulerRegularLeaves[{#["Coefficient"],eulerDensity[#]}&/@#[[1]],#[[2]],#[[2]],
      Lookup[First[#[[1]]],"Domains",<||>]]&,eulerMellinNodes[terms,order,order,val0,reduce]]],eulerMellinIntegrate];
  (* Only the reductions preceding the last variable must be linear;
     its letters are algebraic constants. eulerMellinNodes checks these
     same prefixes, and the leaf integrator handles the final letters. *)
  eulerOrderSearch[x,{},Function[prefix,If[Length[prefix]===Length[x],{},reduce[prefix]]],attempt]]]]
],eulerIntegrate|eulerMellinIntegrate];

(* Exact cube moments after endpoint resolution. A coefficient operation
   commutes with this integral on its open convergence domain when the
   coefficient has no pole and the endpoint powers remain integrable there.
   Keep the endpoint parameters symbolic. The emitted convergence conditions state
   that domain separately from the continued value; regulator limits do not
   impose the starting domain at the continuation point.
   Poles of the coefficient still use the endpoint finite-part calculation.
   No later step expands an infinite moment sum, so the parameters of those
   steps must not occur in it; otherwise the cube uses that calculation too. *)
eulerExactPowerValue[terms_List,x_List,steps_List] := Catch[Module[
  {points,expanded,coefficient,series,values={},conditions={},result,low,high,units,variable,point},
  points=Select[steps,#["Operation"]==="Coefficient"&];
  expanded=Lookup[Complement[steps,points],"Parameter",{}];
  Do[coefficient=t["Coefficient"]t["Numerator"];
    low=Lookup[t["Low"],x];high=Lookup[t["High"],x];units=t["Units"];
    Do[variable=step["Parameter"];point=step["Point"];
      series=orderedLimitProductSeries[coefficient/.variable->point+variable,variable,0];
      If[series===None || series[[4]]<0,Throw[None,eulerExactPowerValue]];
      coefficient=SeriesCoefficient[series,0];
      {low,high,units}={low,high,units}/.variable->point,{step,points}];
    result=bernsteinBetaIntegral[x,low,high,coefficient,units];
    If[result===None || !FreeQ[result["Value"],s:Inactive[Sum][___]/;!FreeQ[s,Alternatives@@expanded]],
      Throw[None,eulerExactPowerValue]];
    AppendTo[values,result["Value"]];conditions=Join[conditions,result["Conditions"]],{t,terms}];
  Sow[conditions,eulerConvergence];
  Total[values]
],eulerExactPowerValue];

(* The integral of a sum of pieces is the sum of the integrals of its
   cubes; eulerCubeIntegrate decomposes one cube on its own. *)
ClearAll[eulerCubeIntegrate,eulerConvergence,eulerPieceContent];

(* A piece with its integration variables renamed to y and its common
   parameter-only coefficient taken outside the integral. Equal returned
   pieces are the same mathematical integral, independently of their source.
   Coefficients stay exact, including poles in the declared parameters. *)
eulerPieceContent[piece_Association,y_List] := Module[
  {x=piece["Variables"],terms,coefficient,rules},
  rules=Thread[x->y];
  terms=Select[piece["Terms"],#["Coefficient"]=!=0 && #["Numerator"]=!=0&];
  coefficient=If[terms==={},0,First[terms]["Coefficient"]];
  {coefficient,<|"Variables"->y,
    "Domains"->AssociationThread[y,Lookup[Lookup[piece,"Domains",<||>],x,"Unit"]],
    "Terms"->Map[Function[t,<|"Coefficient"->Together[t["Coefficient"]/coefficient],
      "Numerator"->(t["Numerator"]/.rules),
      "Factors"->SortBy[t["Factors"]/.rules,First]|>],terms]|>}
];

eulerCubeIntegrate[piece_Association,steps_List] := Block[{$scalarFunctions=<||>},
  With[{result=Reap[eulerIntegrate[{piece},steps],eulerConvergence]},
    If[First[result]===None || FailureQ[First[result]],First[result],
      With[{value=scalarFunctionShare[First[result]]},
        <|"Value"->value,"Functions"->integralReferencedFunctions[value,$scalarFunctions],
          "Conditions"->If[Last[result]==={},{},Join@@First[Last[result]]]|>]]]];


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

(* A resolved piece: terms on one cube, or glued pieces (eulerChain),
   renamed to other variables. *)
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
   in, {1, h, {z, a, ..}}, with the full leaves R_k = F - T_k of the pieces
   in the order of z, F the integrand of that piece:
     h = Sum[R_k Boole[c_(k-1) < z < c_k]],
   the sum of the integrals over the intervals, in which the main density F
   cancels at the interfaces. Its polylogarithms are
     FP Integrate[R_m, {z, 0, 1}] + Sum[P[R_k - R_(k+1)](c_k), k < m],
   P the regularized primitive in z (Reg_0 P = 0), R_k - R_(k+1) =
   T_(k+1) - T_k free of the letters of F (eulerGlueForm). *)
eulerGlueLeaves[p_Association,x_List,val0_] := Module[{glue=p["Glue"],b,a,pieces,lower,full,h,m},
  b=glue["Inner"];a=glue["Outer"];pieces=glue["Pieces"];m=Length[pieces];
  {lower,full}=Transpose@Map[Function[pc,With[{leaves=Join@@Map[eulerExpandSubtraction[#[[1]],x,#[[2]],#[[3]],val0]&,eulerClasses[pc["Terms"],x]]},
    {Select[leaves,Length[#]===3&],eulerChainTransport[Total[Join[{{0,0}},Cases[leaves,{1,r_,_,t_}:>{r,t}]]],pc["Map"],x,b,a]}]],pieces];
  h=Sum[full[[k,1]] Boole[pieces[[k,"Interval",1]]<x[[b]]<pieces[[k,"Interval",2]]],{k,m}];
  Join[Join@@lower,{{1,h,Join[x[[DeleteCases[{b,a},None]]],Delete[x,List/@DeleteCases[{b,a},None]]]}}]
];

(* The statement of the decomposition that gives the value. *)
eulerTruncation=<|"Definition"->"EulerIntegrals","Remainder"->
  "The value is exact; nothing is expanded or truncated. Separable Euler integrals are continued exactly as Gamma ratios. Resolved cubes with nonnegative Bernstein coefficients and positive corner coefficients also have exact simultaneous Beta-moment sums, retaining all endpoint and unit exponents; their starting convergence conditions are recorded separately from the meromorphically continued value, and the infinite sums are not truncated. For cubes whose units have same-sign Bernstein coefficients and whose ordered Mellin nodes are linearly reducible, the original cube is an iterated endpoint finite part in one fixed order, and the resonant radial Taylor coefficients on all boundary rays contribute exact factors w_p/(alpha+k), with the entire positive angular domain and recursive continuation of the prefix before the last supported coordinate; these terms supply endpoint, overlap and higher poles. An unregulated radial face can first be improved by half-line integration by parts in an active coordinate whose leading unit polynomials and numerator at that face are independent of it; the identity is continued from independent exponents, keeping its exact rational prefactor and every differentiated term. The remaining cubes are resolved into sectors with singularities on coordinate faces, where resonant endpoint Taylor terms are subtracted and integrated exactly. Every pole in the parameters and regulators is in these exact factors. The rest is a sum of regular integrals RegularFactor[ScalarIntegral[...]]: the iterated endpoint finite part at the point of the declared ordered limits, in which at each end of each integration variable the terms whose exponent is exactly -1 there, with any power of the logarithm, are dropped and every other power is continued; a nested integral keeps its order, its innermost variable first. A glued leaf Sum[R_k Boole[c_(k-1) < z < c_k]] is the sum of its integrals over the intervals along z."|>;

(* The integral of a sum of pieces through the declared ordered limits.
   Add terms of the same fractional-power class before radial differentiation:
   each class is one rational coefficient, so its cancellations and its
   endpoint jets are computed once. Keep single terms unchanged. A merged
   term is factorized again from its end monomials and units with nonzero
   exponents: a half-line variable has no factor 1 - x. Try exact
   Gamma integration and the ordered Mellin form on each cube.
   Other cubes are resolved, merged by dimension and expanded at their
   ends; glued leaves retain their required first variable. None when
   neither mathematical form integrates. No stage files are read here. *)
eulerIntegrate[pieces_List,steps_List] := Catch[Block[{$eulerSigns=<||>,$eulerZeros=<||>,$eulerNewtonRays=<||>,$eulerRadialPolyCache=<||>,$orderedLimitSeriesCache=<||>},Module[
  {point=eulerLimitPoint[steps],val0,canonical,prepared,pending={},values={},value,resolved,remaining={},merged,leaves},
  val0[e_] := Together[e/.point];
  canonical=Table[executionSymbol["y"],{Max[0,Length/@pieces[[All,"Variables"]]]}];
  prepared=Map[Function[p,With[{x=p["Variables"]},{x,
    eulerFactorize/@Select[Map[Join[#,<|"Variables"->x,"Domains"->Lookup[p,"Domains",<||>]|>]&,p["Terms"]],
      #["Coefficient"]=!=0 && #["Numerator"]=!=0&]}]],pieces];
  prepared=Map[Function[p,{p[[1]],If[Length[p[[2]]]<2,p[[2]],
    Map[Function[t,eulerFactorize[Append[t,"Factors"->Select[Join[
      KeyValueMap[{#1,#2}&,t["Low"]],KeyValueMap[{1-#1,#2}&,t["High"]],t["Units"]],#[[2]]=!=0&]]]],
      eulerMergeTerms[p[[2]]]]]}],prepared];
  prepared=eulerBetaCoordinates[#[[2]],#[[1]]]&/@prepared;
  Do[value=eulerMellinIntegrate[p[[2]],p[[1]],val0];
    If[value===None,AppendTo[pending,p],AppendTo[values,value]],{p,prepared}];
  (* sectors are cube maps: a piece with half-line variables has the
     ordered Mellin form or none *)
  If[AnyTrue[pending,#[[2]]=!={} && eulerHalfLine[First[#[[2]]]]=!={}&],Throw[None,eulerIntegrate]];
  resolved=Join@@Map[Function[p,{p[[1]],#}&/@eulerSectors[p[[1]],p[[2]],val0,0]],pending];
  Do[value=If[ListQ[p[[2]]],eulerExactPowerValue[p[[2]],p[[1]],steps],None];
    If[value===None,AppendTo[remaining,p],AppendTo[values,value]],{p,resolved}];
  resolved=remaining;
  merged=GroupBy[Select[resolved,ListQ[Last[#]]&],Length[First[#]]&,Function[ps,With[{y=Take[canonical,Length[ps[[1,1]]]]},
    Join@@Map[Function[p,eulerRename[#,p[[1]],y]&/@p[[2]]],ps]]]];
  (* each glued leaf is its own group: the letters of two glued pieces
     need not share a reducible order *)
  leaves=Join[{#,0}&/@Join@@KeyValueMap[Function[{n,terms},With[{y=Take[canonical,n]},
      Join@@Map[eulerExpand[#[[1]],y,{},#[[2]],#[[3]],val0]&,eulerClasses[terms,y]]]],merged],
    Join@@MapIndexed[Function[{p,k},With[{y=Take[canonical,Length[p[[1]]]]},
      {#,If[FreeQ[#[[2]],_Boole],0,First[k]]}&/@eulerGlueLeaves[eulerPieceRename[p[[2]],p[[1]],y],y,val0]]],
      Select[resolved,AssociationQ[Last[#]]&]]];
  eulerCollectRegular[Total[values]+Total@KeyValueMap[Function[{key,group},eulerRegularLeaves[group,Take[canonical,First[key]],Automatic,<||>]],
    GroupBy[leaves,{Length[#[[1,3]]],#[[2]]}&,Map[Function[l,{l[[1,1]],l[[1,2]]/.Thread[l[[1,3]]->Take[canonical,Length[l[[1,3]]]]]}]]]]]
]],eulerIntegrate];
