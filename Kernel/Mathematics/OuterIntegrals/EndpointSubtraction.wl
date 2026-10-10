(* One-dimensional outer integrals of master functions by endpoint
   subtraction (stage 06). On a cell (l, u) of its support, with
   x = l + (u - l) xi, a master function of depth at most one is
     M(xi) = Phi(xi) (C + I(xi)),  I(xi) = Reg Integrate[omega, {corner, xi}],
   Phi and C read from its definition piece, the corner (xi = 0 or 1) from
   the radial integral of its tangential primitive, and omega =
   Phi^-1 sum_j A_kj M_j from its differential equation along the line, the
   lower masters M_j elementary on the cell. Every factor is a sum of terms
   kappa xi^a (1 - xi)^b with exact exponents.

   For the integrand Q(xi) M(xi) the part Q Phi C is a sum of Beta
   functions. In Q I every term of its expansions at xi -> 0 and xi -> 1
   whose exponent is at most -1 at the point of the declared ordered limits
   is subtracted and integrated exactly over (0, 1). The rest is analytic at
   that point: the parameters with a principal-part or limit step take their
   point, the Laurent steps are taken under the integral in their order, and
   each coefficient, a rational function times harmonic polylogarithms, is
   integrated exactly (HarmonicPolylogarithms.wl). The value is the exact
   endpoint part plus the remainder through the declared orders; the
   truncation is stated with it. Another form is not of this module (None). *)
ClearAll[outerPowerTerms,outerLinePiece,outerLineMaster,outerLocalTerms,outerLimitPoint,outerSeriesSteps,
  outerLineIntegral];

(* kappa xi^a (1 - xi)^b terms {kappa, a, b} of an expression, or None. *)
outerPowerTerms[e_,xi_Symbol,assumptions_] := Module[{terms,monomials},
  terms=If[Head[#]===Plus,List@@#,{#}]&[Expand[outerPositivePowers[e,assumptions]]];
  monomials=outerChamberMonomial[#,xi,assumptions]&/@terms;
  If[MemberQ[monomials,None],None,monomials]
];

(* The piece of a function reference valid on the cell, in its bound
   variables, or None. *)
outerLinePiece[r_,functions_Association,assumptions_] := Module[{def=functions[Head[r]],pieces},
  pieces=If[Head[def[[2]]]===Piecewise,def[[2,1]],{{def[[2]],True}}];
  SelectFirst[pieces,TrueQ[Simplify[#[[2]]/.Thread[def[[1]]->List@@r],assumptions]]&,None]
];

(* Phi, C, omega (power terms in xi) and corner of a reference on a cell,
   or None. *)
outerLineMaster[r_,functions_Association,identities_Association,x_Symbol,{l_,u_},xi_Symbol,facts_] := Module[
  {def=functions[Head[r]],bound,arguments=List@@r,assumptions=facts&&l<x<u,piece,body,factors,iterated,phi,constant,
   radial,corner,moving,cornerX,derivative,offDiagonal,lower,omega,line},
  bound=def[[1]];
  piece=outerLinePiece[r,functions,assumptions];
  If[piece===None,Return[None]];
  body=piece[[1]];
  factors=If[Head[body]===Times,List@@body,{body}];
  iterated=Select[factors,!FreeQ[#,ScalarIntegral|Inactive]&];
  line[e_] := e/.Thread[bound->arguments]/.x->l+(u-l) xi;
  If[iterated==={},Return[<|"Phi"->line[body],"C"->1,"Omega"->{},"Corner"->None|>]];
  If[Length[iterated]=!=1 || Head[First[iterated]]=!=Plus,Return[None]];
  phi=Times@@DeleteCases[factors,First[iterated]];
  constant=Total[Select[List@@First[iterated],FreeQ[#,ScalarIntegral|Inactive]&]];
  (* the corner: the radial path of the primitive at its start *)
  radial=Cases[First[iterated],Inactive[Limit][ScalarIntegral[{v_},_,integrand_,_],_]:>{v,integrand},{0,Infinity}];
  If[Length[radial]=!=1,Return[None]];
  corner=DeleteDuplicates@Cases[radial[[1,2]],g_Symbol[a___]/;KeyExistsQ[functions,g]:>({a}/.radial[[1,1]]->0),{0,Infinity}];
  If[Length[corner]=!=1,Return[None]];
  moving=Select[Range[Length[arguments]],!FreeQ[arguments[[#]],x]&];
  cornerX=DeleteDuplicates[Together[x/.Solve[arguments[[#]]==First[corner][[#]],x]]&/@moving];
  If[!MatchQ[cornerX,{{_}}],Return[None]];
  corner=Which[Together[cornerX[[1,1]]-l]===0,0,Together[cornerX[[1,1]]-u]===0,1,True,Return[None]];
  (* the off-diagonal part of the differential equation along the line *)
  derivative=Total[Map[Function[i,With[{g=Head[r]},With[{rhs=Cases[identities[g],HoldPattern[ForAll[b_,_,
        Equal[Derivative[n__][g][___],rhs_]]]/;{n}===UnitVector[Length[b],i]:>(rhs/.Thread[b->bound])]},
      If[Length[rhs]=!=1,Return[None,Module],D[arguments[[i]],x] First[rhs]]]]],moving]];
  offDiagonal=derivative/.Head[r][___]->0;
  lower=DeleteDuplicates@Cases[offDiagonal,g_Symbol[___]/;KeyExistsQ[functions,g],{0,Infinity}];
  offDiagonal=offDiagonal/.Thread[bound->arguments];
  Do[With[{p=outerLinePiece[g/.Thread[bound->arguments],functions,assumptions]},
      If[p===None || !FreeQ[p,ScalarIntegral|Inactive],Return[None,Module]];
      offDiagonal=offDiagonal/.(g/.Thread[bound->arguments])->(p[[1]]/.Thread[functions[Head[g]][[1]]->List@@(g/.Thread[bound->arguments])])],
    {g,lower}];
  omega=(u-l) offDiagonal/(phi/.Thread[bound->arguments])/.x->l+(u-l) xi;
  <|"Phi"->line[phi],"C"->line[constant],"Omega"->omega,"Corner"->corner|>
];

(* Expansion of power terms at the endpoint e (0 or 1) to order n, as
   {coefficient, exponent} of xi (e = 0) or of 1 - xi (e = 1). *)
outerLocalTerms[terms_List,e_,n_Integer] := Flatten[Map[Function[t,Table[
  If[e===0,{t[[1]] (-1)^m Binomial[t[[3]],m],t[[2]]+m},{t[[1]] (-1)^m Binomial[t[[2]],m],t[[3]]+m}],{m,0,n}]],terms],1];

(* The point of the ordered limits: the value of every parameter there. *)
outerLimitPoint[steps_List] := Module[{rules={}},
  Do[Switch[step["Operation"],
      "Laurent",AppendTo[rules,step["Parameter"]->(Lookup[step,"Relation",step["Parameter"]]/.
        Lookup[step,"Coordinate",step["Parameter"]]->step["Point"])],
      "PrincipalParts"|"Limit",AppendTo[rules,step["Parameter"]->step["Point"]]],{step,steps}];
  rules=DeleteDuplicatesBy[rules,First];
  (First[#]->(Last[#]//.rules))&/@rules
];

(* The Laurent steps under the integral, the parameters of the other steps at
   their points: a list of {coordinate exponents, coefficient}. *)
outerSeriesSteps[e_,steps_List] := Module[{laurent=Select[steps,#["Operation"]==="Laurent"&],fixed,expr},
  fixed=Cases[steps,s_/;MemberQ[{"PrincipalParts","Limit"},s["Operation"]]:>(s["Parameter"]->s["Point"])];
  expr=e/.fixed;
  Fold[Function[{acc,step},Module[{c=Lookup[step,"Coordinate",step["Parameter"]]},
    Flatten[Map[Function[item,With[{s=Series[If[KeyExistsQ[step,"Relation"],item[[2]]/.step["Parameter"]->step["Relation"],item[[2]]],
        {c,step["Point"],step["Order"]}]},
      If[Head[s]=!=SeriesData,{{Append[item[[1]],0],s}},
        MapIndexed[{Append[item[[1]],s[[4]]+First[#2]-1],#1}&,s[[3]]]]]],acc],1]]],{{{},expr}},laurent]
];

(* <|"Exact", "Remainder", "Conditions", "Truncation"|> of
   Integrate[f, {x, l, u}] with f linear in the reference r, or None; its
   value is Exact + Remainder. *)
outerLineIntegral[f_,x_Symbol,{l_,u_},r_,functions_Association,identities_Association,facts_,steps_List] := Catch[Module[
  {xi=executionSymbol["xi"],t=executionSymbol["t"],assumptions,master,marker,coefficient,q,qTerms,
   omegaTerms,elementary,point,val0,corner,full,beta,localI,order,localF,select,e0,e1,f0,f1,singular,iSingular,
   iRegular,integrand,laurent,poles,orders,regular,remainder,conditions,coordinates,monomial},
  assumptions=facts && 0<xi<1;
  master=outerLineMaster[r,functions,identities,x,{l,u},xi,facts];
  If[master===None,Throw[None,outerLineIntegral]];
  coefficient=f/.r->marker;
  If[(coefficient/.marker->0)=!=0 || Exponent[coefficient,marker]=!=1,Throw[None,outerLineIntegral]];
  q=(u-l) (coefficient/.marker->1/.x->l+(u-l) xi) master["Phi"];
  qTerms=outerPowerTerms[q,xi,assumptions];
  If[qTerms===None,Throw[None,outerLineIntegral]];
  beta[{k_,a_,b_}] := k Gamma[a+1] Gamma[b+1]/Gamma[a+b+2];
  elementary=master["C"] Total[beta/@qTerms];
  conditions=Flatten[{Re[#[[2]]]>-1,Re[#[[3]]]>-1}&/@qTerms];
  If[master["Omega"]==={},Throw[<|"Exact"->elementary,"Remainder"->0,"Conditions"->conditions,"Truncation"->{}|>,
    outerLineIntegral]];
  omegaTerms=outerPowerTerms[master["Omega"],xi,assumptions];
  If[omegaTerms===None,Throw[None,outerLineIntegral]];
  point=outerLimitPoint[steps];
  val0[e_] := With[{v=Together[e/.point]},If[NumericQ[v] && Im[v]==0,v,Throw[None,outerLineIntegral]]];
  corner=master["Corner"];
  full=Total[beta/@omegaTerms];
  (* local terms of I at an endpoint: {coefficient, exponent} *)
  localI[e_,n_] := Module[{own=outerLocalTerms[omegaTerms,e,n]},
    If[AnyTrue[own,Together[#[[2]]+1]===0&],Throw[None,outerLineIntegral]];
    Join[If[e===corner,{},{{If[e===1,1,-1] full,0}}],
      {If[e===0,1,-1] #[[1]]/(#[[2]]+1),#[[2]]+1}&/@own]];
  order[e_] := Max[0,Floor[-1-Min[val0[#[[2]]]&/@outerLocalTerms[qTerms,e,0]]-
    Min[val0[#[[2]]]&/@localI[e,0]]]];
  localF[e_] := Module[{n=order[e]},
    Normal@GroupBy[Flatten[Outer[{#1[[1]] #2[[1]],Expand[#1[[2]]+#2[[2]]]}&,outerLocalTerms[qTerms,e,n],localI[e,n],1],1],
      Last->First,Total]];
  select[terms_] := Select[terms,val0[First[#]]<=-1&];
  e0=select[localF[0]];e1=select[localF[1]];
  f0=Total[(Last[#] xi^First[#])&/@e0];f1=Total[(Last[#] (1-xi)^First[#])&/@e1];
  conditions=Join[conditions,Re[First[#]]>-1&/@Join[e0,e1]];
  (* I = I_singular + I_regular: the singular local terms at the corner are
     exact, the rest is expanded under the integral *)
  singular=Select[outerLocalTerms[omegaTerms,corner,Max[0,Floor[-1-Min[val0[#[[2]]]&/@outerLocalTerms[omegaTerms,corner,0]]]]],
    val0[#[[2]]]<=-1&];
  iSingular=Total[If[corner===0,#[[1]] xi^(#[[2]]+1)/(#[[2]]+1),-#[[1]] (1-xi)^(#[[2]]+1)/(#[[2]]+1)]&/@singular];
  (* the order of the regular part follows the poles of q at the point *)
  q=Total[#[[1]] xi^#[[2]] (1-xi)^#[[3]]&/@qTerms];
  laurent=outerSeriesSteps[q,steps];
  poles=Max[0,-Min[Last/@laurent[[All,1]]]];
  orders=Map[Append[#,"Order"->#["Order"]+If[#===Last[Select[steps,#["Operation"]==="Laurent"&]],poles,0]]&,steps];
  integrand=Total[#[[1]] xi^#[[2]] (1-xi)^#[[3]]&/@omegaTerms];
  integrand=If[corner===0,integrand/.xi->t,integrand/.xi->1-t]-
    Total[If[corner===0,#[[1]] t^#[[2]],#[[1]] t^#[[2]]]&/@singular];
  coordinates=Lookup[#,"Coordinate",#["Parameter"]]&/@Select[steps,#["Operation"]==="Laurent"&];
  monomial[exponents_List] := Times@@MapThread[Power,{coordinates,exponents}];
  iRegular=Total@Map[Function[item,With[{p=Catch[hplPrimitive[item[[2]],t],hplPrimitive]},
      If[p===$Failed,Throw[None,outerLineIntegral]];
      monomial[item[[1]]] If[corner===0,p/.t->xi,-(p/.hplH[w_,t]:>(hplReflect[w]/.hplY->xi)/.t->1-xi)]]],
    outerSeriesSteps[integrand,orders]];
  regular=outerSeriesSteps[q (iSingular+iRegular)-f0-f1,steps];
  remainder=Total@Map[Function[item,With[{v=hplIntegrate01[item[[2]],xi]},
      If[v===$Failed,Throw[None,outerLineIntegral]];
      v monomial[item[[1]]]]],regular];
  (* the coordinates of the Laurent steps back in their parameters *)
  remainder=remainder/.Flatten[Cases[steps,step_/;step["Operation"]==="Laurent" && KeyExistsQ[step,"Relation"]:>
    (step["Coordinate"]->(step["Coordinate"]/.Solve[step["Relation"]==step["Parameter"],step["Coordinate"]][[1]]))]];
  <|"Exact"->elementary+Total[Last[#]/(First[#]+1)&/@e0]+Total[Last[#]/(First[#]+1)&/@e1],"Remainder"->remainder,
    "Conditions"->conditions,"Truncation"->{<|"Definition"->"EndpointSubtraction","Remainder"->
      "The part of the integral left after the exact endpoint terms is given by the Laurent steps of the ordered limits taken under the integral through their declared orders, the parameters of the other steps at their points."|>}|>
],outerLineIntegral];
