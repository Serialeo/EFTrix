(* Outer integrals of master functions as Euler-type integrals over unit
   cubes (stage 06), formed for a whole integrand at once.

   Bodies. The integrand is linear in the references to master functions
   with an integral in their definition; a reference f[a(x)] uses its
   piece p on the support: f = Phi_p (C_p + I_p), Phi_p and C_p read from
   the definition, and
     I_p(a) = Integrate[Sum_i a_i'(t) omega_i(a(t)), {t, 0, t_x}], a(t_x) = a,
   along a path from the corner of the radial integral of the definition,
   omega_i = Phi^-1 sum_j A_ij M_j from the differential equations, Phi of the
   piece at t. A master M_j with an integral of its own is again Phi_j
   (C_j + I_j) at a(t), I_j along the same path from 0 to t. So omega is a sum
   over its sources, the masters without an integral and the terms Phi_j C_j;
   sources whose ratio is no rational function are linearly independent over
   the rational functions, so the part of omega from each class of sources
   with rational ratios is closed by itself and has its own path.
   A path is either along one argument a_k = lambda x_m, a_k(t) = lambda t
   with t_x = x_m, or a weighted ray of the variables, x_i(t) = t^W_i x_i with
   t_x = 1, W a facet normal of the Newton polyhedron at x = 0 of the support
   polynomials. It is admissible for a class when it stays in the support of
   the function and every exponent of t in omega, in any direction, is a
   positive integer or no integer: the class then adds nothing to the
   constant of f/Phi_p at t -> 0, nor at the corner. One path admissible for
   every class of every reference is taken first; otherwise each class takes
   the path admissible for the most classes. When a class has none, this form
   does not apply (None).
   The integrand is so the sum of an elementary body over the variables (the
   terms free of the references and Phi_p C_p) and primitive bodies over the
   variables and t_1 > .. > t_d for d nested integrals; master functions
   without an integral are substituted, and every Piecewise is the sum of its
   pieces with Boole factors, where the conditions of the support, which hold
   along the path, are omitted.

   Normal forms. The coefficients of the references (and the part free of
   them) are put in normal form each on its own before the bodies are
   formed: a sum over products of powers with non-integer exponents, each
   with a coefficient numerator/denominator without common factor, the
   integer parts of the exponents in it. Coefficients with different
   denominators are never combined. The exact normal form of rational
   expressions ($outerRationalNormal) is bound by the integration that runs
   the stage.

   Auxiliary regulator. Rational parts of the terms can have poles that
   cancel only in the sum (poles of reduction coefficients), also between
   the bodies after the x' integral. Every term is multiplied by the same
   R = Prod |P|^delta over the irreducible denominator and branch factors P
   in the outer variables. The integral of the whole sum times R is analytic at delta =
   0, its value there is the integral, and so the value is the delta^0
   coefficient of the sum of the integrals of the separate cells and
   sectors, whatever they are.

   Cells. The terms of each body are grouped by their support (Boole
   factors) and the signs of the factors P with a zero on it. Each
   group's support is cut into cylindrical cells (Support.wl) in an order
   of the variables, x' included, whose bounds are rational, first the
   order in which its terms need the fewest sectors; each cell is mapped to
   the unit cube by x_j = l_j + (u_j - l_j) s_j, or for an unbounded
   interval x_j = l_j/(1 - s_j) when l_j > 0 (scales stay common factors)
   and l_j + s_j/(1 - s_j) otherwise. Its summands, distributed over their
   powers with non-integer exponents only, rational parts in normal form
   and those with the same powers, monomials and denominator factors
   combined, are the terms of one piece (EulerIntegrals.wl).
   Each group is integrated in the first of its orders in which every cube
   of its cells integrates, each cube on its own. Another form is not of
   this module (None). *)
ClearAll[outerMasterPieces,outerConjuncts,outerMasterSupport,outerMasterRow,outerLowerMasters,outerLocalExponent,outerSources,outerSourceClasses,outerRayPhi,outerRayOrder,outerRayExponents,outerPathAdmissibleQ,
  outerArgumentPaths,outerPointwise,outerLinearReferences,outerPathStart,outerPathConstant,outerMasterTerms,outerEulerBodies,outerBooleGroups,outerPowerAtomForm,outerPowerAtoms,outerPowerAtom,outerRationalPowers,outerRationalFactors,outerNormalForms,outerSignatureParts,
  outerDenominators,outerCubeMap,outerSupportCubeIntegral,outerCubeTerms,outerCubeNormalTerms,
  outerSkeletons,outerLinearInnermostQ,outerEulerRegulator,outerEulerChambers,outerEulerPieces,outerEulerCandidatePieces,
  outerEulerRanking,outerEulerPlan,outerConstantIntegralQ,outerConstantEulerPlan,outerCubeIntegralQ,outerEndWeights,outerEulerValue,outerEulerPlanValue,outerEulerIntegral];

(* The exact normal form of a list of rational expressions; the integration
   of stage 06 binds it to its configured backend. *)
$outerRationalNormal=Function[expressions,Together/@expressions];

(* {condition, Phi, C, iterated} of each piece in the bound variables. *)
outerMasterPieces[g_,functions_Association] := Module[{def=functions[g],pieces},
  pieces=If[Head[def[[2]]]===Piecewise,def[[2,1]],{{def[[2]],True}}];
  Map[Function[piece,Module[{body=piece[[1]],factors,iterated},
    factors=If[Head[body]===Times,List@@body,{body}];
    iterated=Select[factors,!FreeQ[#,ScalarIntegral|Inactive]&];
    Which[
      iterated==={},<|"Condition"->piece[[2]],"Phi"->body,"C"->1,"Iterated"->False|>,
      Length[iterated]===1 && Head[First[iterated]]===Plus,
        <|"Condition"->piece[[2]],"Phi"->Times@@DeleteCases[factors,First[iterated]],
          "C"->Total[Select[List@@First[iterated],FreeQ[#,ScalarIntegral|Inactive]&]],"Iterated"->True,
          "Radial"->First@Cases[First[iterated],Inactive[Limit][ScalarIntegral[{v_},_,integrand_,_],_]:>{v,integrand},
            {0,Infinity}]|>,
      True,Throw[None,outerEulerBodies]]]],pieces]
];

(* The exponent alpha of v -> 0 in expr ~ v^alpha, from the orders of
   vanishing of its factors. The zero expression has infinite order. *)
outerLocalExponent[expr_,v_] := Module[{f=Together[expr],order},
  If[f===0,Return[Infinity]];
  order[p_] := Which[
    FreeQ[p,v],0,
    MatchQ[p,Power[_,_]],order[p[[1]]] p[[2]],
    PolynomialQ[p,v],Min[Exponent[#,v]&/@If[Head[#]===Plus,List@@#,{#}]&[Expand[p]]],
    True,Throw[None,outerEulerBodies]];
  Total[order/@If[Head[f]===Times,List@@f,{f}]]
];

(* The relations of a condition, without real domains and sets of measure
   zero; the support of a master function: the relations every piece shares. *)
outerConjuncts[c_] := With[{p=c/.{Element[_,Reals]->True,_Unequal->True}},DeleteCases[If[Head[p]===And,List@@p,{p}],True]];
outerMasterSupport[g_,functions_Association] := Intersection@@(outerConjuncts[#["Condition"]]&/@outerMasterPieces[g,functions]);

(* Row i of the differential equation of a master in its bound variables,
   without its diagonal term; 0 for an argument without an equation. The
   masters in the rows, their arguments bound variables. *)
outerMasterRow[g_,i_Integer,functions_Association,identities_Association] := With[{bound=functions[g][[1]]},
  First[Cases[identities[g],HoldPattern[ForAll[b_,_,Equal[Derivative[n__][g][___],rhs_]]]/;
    {n}===UnitVector[Length[b],i]:>(rhs/.Thread[b->bound])],0]/.g[___]->0];
outerLowerMasters[g_,functions_Association,identities_Association] := With[{bound=functions[g][[1]]},With[{lower=DeleteDuplicates@Cases[
    outerMasterRow[g,#,functions,identities]&/@Range[Length[bound]],h_Symbol[___]/;KeyExistsQ[functions,h],{0,Infinity}]},
  If[AllTrue[lower,SubsetQ[bound,List@@#]&],lower,Throw[None,outerEulerBodies]]]];

(* The sources of a master function, heads of masters: itself (its value
   without an integral, or its term Phi C) and those of the masters on which
   it depends; in classes with rational ratios, by the powers with non-integer
   exponents of their factors Phi. *)
outerSources[g_,functions_Association,identities_Association] := Union[{g},
  If[NoneTrue[outerMasterPieces[g,functions],#["Iterated"]&],{},Join@@Map[outerSources[Head[#],functions,identities]&,outerLowerMasters[g,functions,identities]]]];
outerSourceClasses[g_,functions_Association,identities_Association] := Module[{bound=functions[g][[1]],key},
  key[h_] := Module[{phi=First[outerMasterPieces[h,functions]]["Phi"]/.Thread[functions[h][[1]]->Take[bound,Length[functions[h][[1]]]]],powers},
    powers=Flatten[Map[Function[q,{#[[1]],#[[2]] q[[2]]}&/@FactorList[Together[q[[1]]]]],Cases[If[Head[phi]===Times,List@@phi,{phi}],_Power]],1];
    Sort[Select[Normal[Map[Expand[#-eulerExponentInteger[#]]&,GroupBy[Select[powers,!NumericQ[First[#]]&],First->Last,Total]]],Last[#]=!=0&]]];
  Values[GroupBy[DeleteCases[outerSources[g,functions,identities],g],key]]];

(* Along a_i -> t^w_i a_i, t -> 0: the exponents of the factors Phi of the
   pieces of a master, the least order of the coefficients of a master h in
   the logarithmic components of its equations, and the exponents of its
   part from the source m. *)
outerRayPhi[g_,weights_List,functions_Association] := With[{t=executionSymbol["t"],bound=functions[g][[1]]},
  DeleteDuplicates[outerLocalExponent[#["Phi"]/.Thread[bound->t^weights bound],t]&/@Select[outerMasterPieces[g,functions],#["Phi"]=!=0&]]];
outerRayOrder[g_,h_,weights_List,functions_Association,identities_Association] := With[{t=executionSymbol["t"],bound=functions[g][[1]]},
  Min[Table[outerLocalExponent[bound[[i]] D[outerMasterRow[g,i,functions,identities],h]/.Thread[bound->t^weights bound],t],{i,Length[bound]}]]];
outerRayExponents[g_,m_,weights_List,functions_Association,identities_Association] := If[g===m,outerRayPhi[g,weights,functions],
  Join@@Map[Function[h,outerRayOrder[g,h,weights,functions,identities]+
      outerRayExponents[Head[h],m,List@@h/.Thread[functions[g][[1]]->weights],functions,identities]],
    Select[outerLowerMasters[g,functions,identities],MemberQ[outerSources[Head[#],functions,identities],m]&]]];

(* Whether the part of a master from the source m can be integrated along
   a_i(t) = t^w_i a_i: the corner of the radial integral of every master with
   an integral has a_i = 0 for w_i != 0, the path stays in its support
   (decided exactly), and every exponent of t in its form omega is a positive
   integer or no integer. *)
outerPathAdmissibleQ[g_,m_,weights_List,functions_Association,identities_Association] := g===m || Module[
  {bound=functions[g][[1]],t=executionSymbol["t"],own=Select[outerMasterPieces[g,functions],#["Iterated"]&],support,lower,phi},
  lower=Select[outerLowerMasters[g,functions,identities],MemberQ[outerSources[Head[#],functions,identities],m]&];
  AllTrue[own,Function[piece,With[{corner=First@Cases[piece["Radial"][[2]],h_Symbol[a___]/;KeyExistsQ[functions,h]:>
      ({a}/.piece["Radial"][[1]]->0),{0,Infinity}]},And@@MapThread[#1===0 || #2===0&,{weights,corner}]]]] &&
  (phi=outerRayPhi[g,weights,functions];
   AllTrue[outerRayExponents[g,m,weights,functions,identities],Function[e,AllTrue[Together[e-phi],
     If[IntegerQ[#],#>0,!FreeQ[#,_Symbol]]&]]]) &&
  (support=outerMasterSupport[g,functions];
   AllTrue[support,pbRealInstance[And@@support && 0<t<1 && Not[#/.Thread[bound->t^weights bound]],
     analyticExpressionScalarSymbols[{support,t}]]==={}&]) &&
  AllTrue[lower,outerPathAdmissibleQ[Head[#],m,List@@#/.Thread[bound->weights],functions,identities]&]
];

(* The candidate paths of a reference with arguments a(x), <|"Weights" ->
   exponents of t in a(t), "Arguments" -> a(t)|>: for a variable x_m the
   arguments lambda x_m, one at a time, for weights W of the variables the ray,
   when every argument is homogeneous on it. *)
outerArgumentPaths[args_List,x_Symbol,variables_List,t_] := Map[Function[k,
    <|"Weights"->UnitVector[Length[args],k],"Arguments"->ReplacePart[args,k->Together[args[[k]]/x] t]|>],
  Select[Range[Length[args]],!FreeQ[args[[#]],x] && FreeQ[Together[args[[#]]/x],Alternatives@@variables]&]];
outerArgumentPaths[args_List,rules_List,variables_List,t_] := With[{ratios=Together[(args/.rules)/args]},
  If[AllTrue[ratios,FreeQ[#,Alternatives@@variables] && MatchQ[#,1|t|Power[t,_Integer]]&],
    {<|"Weights"->(Exponent[#,t]&/@ratios),"Arguments"->(args/.rules)|>},{}]];

(* Master functions without an integral in their definition, substituted
   by it. *)
outerPointwise[e_,functions_Association] := With[{elementary=Select[Keys[functions],FreeQ[functions[#][[2]],ScalarIntegral|Inactive]&]},
  e//.r:(g_Symbol[___]/;MemberQ[elementary,g]):>functions[g]@@r];

(* The integrand as <|0 -> the part free of the references, r -> its
   coefficient|>; None when it is not linear in them. *)
outerLinearReferences[f_,refs_List] := Catch[Module[{pattern=Alternatives@@refs,go},
  go[e_] := Which[
    MemberQ[refs,e],<|e->1|>,
    FreeQ[e,pattern],<|0->e|>,
    Head[e]===Plus,Merge[go/@List@@e,Total],
    Head[e]===Times,With[{dependent=Select[List@@e,!FreeQ[#,pattern]&]},
      If[Length[dependent]=!=1,Throw[None,outerLinearReferences]];
      With[{c=Times@@Select[List@@e,FreeQ[#,pattern]&]},c #&/@go[First[dependent]]]],
    True,Throw[None,outerLinearReferences]];
  go[f]],outerLinearReferences];

(* The condition of a piece at the start of the path a_i(t) = t^w_i a_i,
   a_i > 0 where w_i != 0: each polynomial by its lowest term in t, without
   its monomial factor. *)
outerPathStart[condition_,bound_List,weights_List] := Module[{t=executionSymbol["t"],moving=Pick[bound,Unitize[weights],1]},
  And@@outerConjuncts[condition]/.Greater[p_,q_]:>With[{e=Expand[(p-q)/.Thread[bound->t^weights bound]]},
    With[{lowest=Coefficient[e,t,Min[Exponent[e,t,List]]]},
      Expand[lowest/Times@@(moving^(Min/@Transpose[First/@CoefficientRules[lowest,moving]]))]>0]]];

(* The constant of a piece, reconstructed along the path: that of the piece
   the path starts in. The path crosses the walls between pieces. A piece
   that does not reach the start holds the constant of a corner on its own
   moving boundary, which the path already contains. *)
outerPathConstant[piece_Association,own_List,bound_List,weights_List] := With[{p=And@@outerConjuncts[piece["Condition"]]},
  Total[Map[Function[q,With[{s=outerPathStart[q["Condition"],bound,weights]},Which[
      q["C"]===0 || outerScaleEmptyQ[p && s,True],0,
      outerScaleEmptyQ[p && !s,True],q["C"],
      True,q["C"] Boole[s]]]],own]]];

(* The part of a master function at arguments a = a(t_(d-1)) from the given
   sources, as <|{} -> elementary part, {t_d} -> integrand, {t_d, t_(d+1)} ->
   ..|> for the path a(t). The support relations of the masters at the points
   t_d are sown (outerMasterTerms): they hold along the path. *)
outerMasterTerms[g_,sources_List,args_List,at_,weights_List,depth_Integer,times_,functions_Association,identities_Association] := Module[
  {bound=functions[g][[1]],pieces=outerMasterPieces[g,functions],own,point,t,row,lower,phi,result},
  own=Select[pieces,#["Iterated"]&];
  If[own==={},Return[If[MemberQ[sources,g],<|{}->g@@args|>,<||>]]];
  t=times[depth];point=at/.times[0]->t;
  row=Sum[If[weights[[i]]===0,0,D[point[[i]],t] outerMasterRow[g,i,functions,identities]],{i,Length[bound]}];
  lower=Select[outerLowerMasters[g,functions,identities],!FreeQ[row,#] && IntersectingQ[outerSources[Head[#],functions,identities],sources]&];
  result=If[lower==={},<||>,
    Sow[Select[outerMasterSupport[g,functions]/.Thread[bound->point],!FreeQ[#,t]&],outerMasterTerms];
    phi=Piecewise[{#["Phi"],#["Condition"]}&/@own,0]/.Thread[bound->args];
    Map[phi (Piecewise[{1/#["Phi"],#["Condition"]}&/@pieces,0]/.Thread[bound->point]) #&,
      Merge[Map[Function[h,With[{c=List@@h/.Thread[bound->#]&,w=List@@h/.Thread[bound->weights]},
        KeyMap[Prepend[#,t]&,Map[(D[row,h]/.Thread[bound->point]) #&,
          outerMasterTerms[Head[h],sources,c[point],c[at],w,depth+1,times,functions,identities]]]]],lower],Total]]];
  If[MemberQ[sources,g],Merge[{<|{}->(Piecewise[{If[#["Iterated"],#["Phi"] outerPathConstant[#,own,bound,weights],#["Phi"]],#["Condition"]}&/@pieces,0]/.
    Thread[bound->args])|>,result},Total],result]
];

(* The elementary body and the primitive bodies,
   {<|"Variables","Inner","Condition","Integrand"|>..}; None for another form. *)
outerEulerBodies[f_,variables_List,domains_Association,functions_Association,identities_Association] := Catch[Module[
  {iterated,refs,linear,domain,moving,symbols=<||>,times,polynomials,rays,candidates,classes,admissible,chosen,terms,held,explicit},
  (* A discrete analytic sum is already a function value, outside this
     module's rational-power and iterated-master Euler representation. *)
  If[!FreeQ[f,s:Inactive[Sum][___]/;!FreeQ[s,Alternatives@@variables]],Throw[None,outerEulerBodies]];
  domain=And@@(domains[#][[1]]<#<domains[#][[2]]&/@variables);
  iterated=Select[Keys[functions],!FreeQ[functions[#][[2]],ScalarIntegral|Inactive]&];
  refs=DeleteDuplicates@Cases[f,g_Symbol[___]/;MemberQ[iterated,g],{0,Infinity}];
  linear=outerLinearReferences[f,refs];
  If[linear===None,Throw[None,outerEulerBodies]];
  (* each coefficient in normal form on its own: coefficients with different
     denominators are not combined *)
  linear=AssociationThread[Keys[linear],outerNormalForms[outerPointwise[#,functions]&/@Values[linear]]];
  (* the path variables t_d of candidate p, t_0 a placeholder, d first *)
  times[p_][d_] := Lookup[symbols,Key[{p,d}],symbols[{p,d}]=executionSymbol["x"]];
  (* the candidates {path, t_x}: along a variable, in the order of the
     arguments, then the rays *)
  moving=DeleteDuplicates@Cases[List@@@refs,Alternatives@@variables,Infinity];
  polynomials=DeleteDuplicates[Expand[Numerator[Together[Subtract@@#]]]&/@
    Join@@Map[outerMasterSupport[Head[#],functions]/.Thread[functions[Head[#]][[1]]->List@@#]&,refs]];
  rays=If[refs==={} || !AllTrue[polynomials,PolynomialQ[#,moving]&],{},
    SortBy[Select[eulerNewtonRays[First/@CoefficientRules[#,moving]&/@Select[polynomials,!FreeQ[#,Alternatives@@moving]&],Length[moving]],Count[#,0]<Length[#]-1&],Total]];
  candidates=Join[{#,#}&/@moving,MapIndexed[{Thread[moving->times[Length[moving]+First[#2]][0]^#1 moving],1}&,rays]];
  (* {reference, class of sources}; the constants of the pieces of one
     function belong to one path *)
  classes=Join@@Map[Function[r,{r,#}&/@If[Count[outerMasterPieces[Head[r],functions],_?(#["Iterated"]&)]===1,
    outerSourceClasses[Head[r],functions,identities],{DeleteCases[outerSources[Head[r],functions,identities],Head[r]]}]],refs];
  (* the arguments along candidate p for a class, None when not admissible *)
  admissible[p_,{r_,sources_}] := admissible[p,{r,sources}]=SelectFirst[outerArgumentPaths[List@@r,candidates[[p,1]],variables,times[p][0]],Function[path,
    TrueQ[Catch[AllTrue[sources,outerPathAdmissibleQ[Head[r],#,path["Weights"],functions,identities]&],outerEulerBodies]]],None];
  chosen=SelectFirst[Range[Length[candidates]],Function[p,AllTrue[classes,admissible[p,#]=!=None&]],None];
  chosen=If[chosen=!=None,ConstantArray[chosen,Length[classes]],
    With[{order=SortBy[Range[Length[candidates]],Function[p,-Count[admissible[p,#]&/@classes,_Association]]]},
      Map[Function[c,SelectFirst[order,admissible[#,c]=!=None&,None]],classes]]];
  If[MemberQ[chosen,None],Throw[None,outerEulerBodies]];
  {terms,held}=Reap[MapThread[Function[{c,p},With[{r=c[[1]],path=admissible[p,c]},Map[linear[r] #&,
      outerMasterTerms[Head[r],If[c===First[Select[classes,First[#]===r&]],Prepend[c[[2]],Head[r]],c[[2]]],List@@r,path["Arguments"],path["Weights"],1,times[p],functions,identities]]]],
    {classes,chosen}],outerMasterTerms];
  terms=Merge[Prepend[terms,<|{}->Lookup[linear,0,0]|>],Total];
  held=Union[Flatten[held]];
  explicit[e_] := outerPointwise[e,functions]/.HoldPattern[Piecewise[ps_,d_]]:>
    Piecewise[{#[[1]],And@@Complement[outerConjuncts[#[[2]]],held]}&/@ps,d];
  terms=KeyValueMap[Function[{inner,integrand},With[{end=If[inner==={},None,candidates[[FirstCase[Keys[symbols],k_/;symbols[k]===First[inner]][[1]],2]]]},
    <|"Variables"->Join[variables,inner],"Inner"->inner,"Condition"->domain && And@@MapThread[0<#2<#1&,{Most[Prepend[inner,end]],inner}],
      "Integrand"->explicit[integrand]|>]],KeyTake[terms,SortBy[Keys[terms],Length]]];
  (* every master function is now explicit *)
  If[!FreeQ[terms[[All,"Integrand"]],g_Symbol[___]/;KeyExistsQ[functions,g]],Throw[None,outerEulerBodies]];
  Select[terms,#["Integrand"]=!=0&]
],outerEulerBodies];

(* The terms of an integrand by their support: {{conditions..}, integrand}
   pairs, every Piecewise the sum of its pieces with Boole factors. A
   branch excludes every earlier branch, preserving first-match order. *)
outerBooleGroups[e_] := Module[{b,terms},
  b=e//.HoldPattern[Piecewise[pieces_,default_]]:>Module[{covered=False,parts},
    parts=Map[Function[piece,With[{condition=piece[[2]] && !covered},
      covered=covered || piece[[2]];piece[[1]] Boole[condition]]],pieces];
    Total[parts]+If[default===0,0,default Boole[!covered]]];
  terms=If[Head[#]===Plus,List@@#,{#}]&[Expand[b,_Boole]];
  KeyValueMap[List,GroupBy[terms,Function[t,Sort@DeleteDuplicates@Cases[t,Boole[c_]:>c,{0,Infinity}]],
    Total[#/.Boole[_]->1]&]]
];

(* A power b^p of a non-integer exponent as b^n outerPowerAtom[b, p - n], n
   the integer part of p; for a positive rational b the product of the
   powers of its prime factors, for a product of positive numbers the
   product of their powers. *)
outerPowerAtomForm[b_,p_] := Which[
  MatchQ[b,_Integer|_Rational] && b>0 && FactorInteger[b]=!={{b,1}},Times@@(outerPowerAtomForm[#[[1]],#[[2]] p]&/@FactorInteger[b]),
  Head[b]===Times && AllTrue[List@@b,NumericQ[#] && TrueQ[#>0]&],Times@@(outerPowerAtomForm[#,p]&/@List@@b),
  True,With[{n=eulerExponentInteger[p]},b^n outerPowerAtom[b,Expand[p-n]]]];
outerPowerAtoms[e_] := e/.Power[b_,p_]/;!IntegerQ[p]:>outerPowerAtomForm[b,p];

(* The explicit factors of a rational product, without expanding powers. *)
outerRationalPowers[q_] := Map[If[Head[#]===Power && IntegerQ[#[[2]]],List@@#,{#,1}]&,
  If[Head[q]===Times,List@@q,{q}]];

(* Rational normalization in factored form. Products and integer powers
   normalize their factors and bases, without expanding their products.
   A sum first takes out the common powers of its explicit factors; only
   the remaining sum needs a common numerator and denominator. Factoring
   these before restoring the common factors cancels factors across the
   product as well. When the remaining sum has no denominator and its
   normal form cancels no factor of the common denominator, the sum as
   given and its expanded, factored numerator are the same fraction over the
   same denominator; the smaller is kept. A sum of products of polynomials
   that cancels nothing thus stays a product form, while a sum that cancels
   is expanded. Nonrational subexpressions stay atoms, as in the rational
   backend. Shared subexpressions are normalized once per call. *)
(* Collect all distinct sum remainders across the input graph first so they
   reach $outerRationalNormal in a single batch instead of one process per sum. *)
outerRationalFactors[expressions_List] := Module[{seen=<||>,plusData=<||>,rests={},collect,uniqueRests,normMap,normal,factors,factored,symbolic},
  factors[q_] := Association[Rule@@@outerRationalPowers[q]];
  factored[q_] := (Times@@Power@@@FactorList[Numerator[q]])/
    (Times@@Power@@@FactorList[Denominator[q]]);
  symbolic[q_] := Sort@Select[outerRationalPowers[Denominator[q]],!NumericQ[First[#]]&];
  collect[q_] := If[!KeyExistsQ[seen,q],seen[q]=True;
    Which[
      Head[q]===Times,Scan[collect,List@@q],
      Head[q]===Power && IntegerQ[q[[2]]],collect[q[[1]]],
      Head[q]===Plus,Module[{terms=List@@q,fs,bases,common,rest},
        fs=factors/@terms;bases=Union@@(Keys/@fs);
        common=Times@@Map[Function[b,b^Min[Lookup[#,Key[b],0]&/@fs]],bases];
        rest=Total[terms/common];
        plusData[q]={common,rest};AppendTo[rests,rest];
        collect[common]],
      True,Null]];
  Scan[collect,expressions];
  uniqueRests=DeleteDuplicates[rests];
  normMap=If[uniqueRests==={},<||>,AssociationThread[uniqueRests,$outerRationalNormal[uniqueRests]]];
  normal[q_] := normal[q]=Which[
    Head[q]===Times,Times@@(normal/@List@@q),
    Head[q]===Power && IntegerQ[q[[2]]],normal[q[[1]]]^q[[2]],
    Head[q]===Plus,Module[{common,rest,r,whole,numerator},
      {common,rest}=plusData[q];
      r=Lookup[normMap,Key[rest]];
      whole=normal[common];numerator=factored[r];
      If[NumericQ[Denominator[r]] && symbolic[whole numerator]===symbolic[whole] &&
          LeafCount[rest]<LeafCount[numerator],whole rest,whole numerator]],
    True,q];
  normal/@expressions
];

(* Expressions in normal form: the sum over the products of their powers
   with non-integer exponents of the coefficients of these products, each
   coefficient numerator/denominator without common factor
   (outerRationalFactors), the integer parts of the exponents in it, with
   products and powers kept factored in both numerator and denominator. *)
outerNormalForms[expressions_List] := Module[{whole,factors,atomQ,parts,coefficients},
  whole=outerRationalFactors[outerPowerAtoms/@expressions];
  (* the coefficients of the products of powers over the common denominator;
     powers inside other functions stay in the coefficients *)
  factors[t_] := If[Head[t]===Times,List@@t,{t}];
  atomQ[q_] := MatchQ[q,_outerPowerAtom|Power[_outerPowerAtom,_]];
  parts=Map[Function[r,KeyValueMap[{#1,#2}&,GroupBy[If[Head[#]===Plus,List@@#,{#}]&[Expand[Numerator[r],_outerPowerAtom]],
      (Times@@Select[factors[#],atomQ]&)->(Times@@Select[factors[#],!atomQ[#]&]&),Total[#]/Denominator[r]&]]],whole];
  coefficients=outerRationalFactors[Join@@parts[[All,All,2]]];
  MapThread[Function[{ps,cs},Total[ps[[All,1]] cs]/.outerPowerAtom[b_,a_]:>b^a],
    {parts,TakeList[coefficients,Length/@parts]}]
];

(* An expression as <|product of powers with non-integer exponents whose
   bases depend on the variables -> its coefficient|>: sums and products
   are distributed over these powers only, the integer parts of the
   exponents in the coefficients. *)
outerSignatureParts[e_,variables_List] := Module[{symbolic,go,times,canonical},
  symbolic[q_] := Head[q]===Power && !IntegerQ[q[[2]]] && !FreeQ[q[[1]],Alternatives@@variables];
  times[a_,b_] := Merge[Flatten[Outer[#1[[1]] #2[[1]]->#1[[2]] #2[[2]]&,Normal[a],Normal[b],1]],Total];
  go[q_] := Which[
    FreeQ[q,_?symbolic],<|1->q|>,
    symbolic[q],With[{n=eulerExponentInteger[q[[2]]]},<|q[[1]]^Expand[q[[2]]-n]->q[[1]]^n|>],
    Head[q]===Plus,Merge[go/@List@@q,Total],
    Head[q]===Times,Fold[times,<|1->1|>,go/@List@@q],
    Head[q]===Power && IntegerQ[q[[2]]] && q[[2]]>0,With[{a=go[q[[1]]]},Nest[times[#,a]&,<|1->1|>,q[[2]]]],
    True,Throw[None,outerSignatureParts]];
  (* products of powers of one base may have gained an integer part *)
  canonical[k_] := With[{shift=Times@@(#[[1]]^eulerExponentInteger[#[[2]]]&/@Cases[If[Head[k]===Times,List@@k,{k}],_Power])},
    k/shift->shift];
  Catch[Merge[KeyValueMap[With[{c=canonical[#1]},c[[1]]->c[[2]] #2]&,go[e]],Total],outerSignatureParts]
];

(* The irreducible singular and branch factors that depend on the outer
   variables only. A symbolic or non-integer power can be singular at an
   interior zero even when its exponent is not a negative number. *)
outerDenominators[e_,variables_List,inner_List] := DeleteDuplicates[Select[Flatten[
    Cases[e,Power[b_,k_]/;(!IntegerQ[k] || k<0) && !FreeQ[b,Alternatives@@variables]:>
      FactorList[Together[b]][[All,1]],{0,Infinity}]],
  !FreeQ[#,Alternatives@@variables] && FreeQ[#,Alternatives@@inner]&],Expand[#1-#2]===0 || Expand[#1+#2]===0&];

(* {cube variables, map, Jacobian} of a cylindrical cell in its order: a
   finite interval maps affinely, (l, Infinity) by x = l/(1 - s) for l > 0
   and by x = l + s/(1 - s) otherwise. *)
outerCubeMap[cell_Association,order_List,facts_] := Module[{s=Table[executionSymbol["s"],{Length[order]}],rules={},jacobian=1},
  Do[With[{b=cell["Bounds"][order[[j]]],x=order[[j]]},
      Which[
        FreeQ[b,Infinity],AppendTo[rules,x->(b[[1]]+(b[[2]]-b[[1]]) s[[j]]/.rules)];jacobian=jacobian*(b[[2]]-b[[1]]/.rules),
        FreeQ[b[[1]],Infinity] && b[[2]]===Infinity && outerSignOn[b[[1]],facts && cell["Condition"]]===1,
          AppendTo[rules,x->(b[[1]]/.rules)/(1-s[[j]])];jacobian=jacobian (b[[1]]/.rules)/(1-s[[j]])^2,
        FreeQ[b[[1]],Infinity] && b[[2]]===Infinity,AppendTo[rules,x->(b[[1]]/.rules)+s[[j]]/(1-s[[j]])];
          jacobian=jacobian/(1-s[[j]])^2,
        True,Throw[None,outerEulerPieces]]],{j,Length[order]}];
  {s,rules,jacobian}
];

(* A density on cylindrical support can be put on unit cubes before a
   rational-power integration form applies. In particular an analytic sum
   remains inside the integral: this map neither exchanges its order with
   integration nor expands its indices. The same cell maps and Jacobians
   serve the rational Euler pieces below. *)
outerSupportCubeIntegral[split_Association,variables_List,domains_Association,properties_,facts_] :=
 Catch[Module[{support,cells},
  If[TrueQ[split["Support"]] && AllTrue[Lookup[domains,variables],#==={0,1}&],
    Return[ScalarIntegral[variables,Lookup[domains,variables],
      ConditionalExpression[split["Integrand"],split["Validity"]],properties]]];
  support=split["Support"] && And@@(domains[#][[1]]<#<domains[#][[2]]&/@variables);
  cells=outerSupportCells[support,variables,facts];If[cells===None,Return[None]];
  Total[Map[Function[cell,With[{map=outerCubeMap[cell,variables,facts]},
    ScalarIntegral[map[[1]],ConstantArray[{0,1},Length[variables]],
      map[[3]] integralRenameBound[ConditionalExpression[split["Integrand"],split["Validity"]],map[[2]]],
      integralRenameBound[properties,map[[2]]]]]],cells]]
 ],outerEulerPieces];

(* The terms of a candidate cube {integrand, cube variables, map, Jacobian,
   regulator factors} that rank it, its rational numerator compact and its
   denominator factored. Only distinct noninteger power signatures are
   distributed. Full normal forms in the coordinates and all scalar
   parameters can be much larger than these exact densities; they are not
   needed to construct or compare candidates. The chosen cube is integrated
   from outerCubeNormalTerms. *)
outerCubeTerms[c_List] := Module[{parts,x=c[[2]],jacobian=c[[4]],regulator=c[[5]]},
  parts=outerSignatureParts[c[[1]]/.c[[3]],x];
  If[parts===None,Throw[None,outerEulerPieces]];
  Select[KeyValueMap[Function[{sig,coefficient},With[{r=eulerRationalParts[jacobian coefficient,x]},
    If[r===None,Throw[None,outerEulerPieces]];
    <|"Coefficient"->1,"Numerator"->r[[1]],"Factors"->Join[KeyValueMap[{#1,-#2}&,r[[2]]],
      Flatten[{{Numerator[Together[#[[1]]]],#[[2]]},{Denominator[Together[#[[1]]]],-#[[2]]}}&/@
        Cases[If[Head[sig]===Times,List@@sig,{sig}],_Power],1],regulator]|>]],parts],
    #["Numerator"]=!=0&]
];

(* The terms of the chosen cube, {integrand, cube variables, map, Jacobian,
   regulator factors}, with the factors of the regulator. The summands of its
   integrand are distributed over its powers with non-integer exponents in the
   cube variables only; the rational part of each is put in normal form and its
   monomial factors s_j and 1 - s_j taken out; summands with the same powers,
   the same monomials and the same irreducible factors in their denominators
   are combined into one term in normal form over their common denominator.
   Denominators with different factors are not combined, so that no factor
   multiplies numerators it does not divide (endpoint powers that cancel only
   between groups or bodies stay when all are combined, and the numerators
   grow). The parts of the cube are local values: the cube as a pattern
   argument would enter the definitions below literally, its whole integrand
   evaluated again on every call. *)
outerCubeNormalTerms[c_List] := Module[{integrand=c[[1]],x=c[[2]],map=c[[3]],jacobian=c[[4]],regulator=c[[5]],
    parts,normalize,split,groups,sums,combined},
  parts=Join@@Map[With[{p=outerSignatureParts[#/.map,x]},If[p===None,Throw[None,outerEulerPieces],Normal[p]]]&,
    If[Head[integrand]===Plus,List@@integrand,{integrand}]];
  (* Split integer shifts off non-integer constant powers before rational
     normalization so powers like 2^(k + a) share one base instead of becoming
     separate rational backend variables. *)
  normalize[es_List] := outerRationalFactors[outerPowerAtoms/@es]/.outerPowerAtom[b_,a_]:>b^a;
  (* {key, rational part without the monomials}: the powers, the monomials
     s_j^m and (s_j - 1)^n of the numerator and the irreducible factors of
     the denominator *)
  split[sig_,r_] := Module[{fl=outerRationalPowers[Numerator[r]],mono},
    mono=Select[fl,MemberQ[Join[x,1-x,x-1],Expand[#[[1]]]]&];
    {{Sort@Cases[If[Head[sig]===Times,List@@sig,{sig}],_Power],Sort[mono],
      Sort[Select[outerRationalPowers[Denominator[r]][[All,1]],!FreeQ[#,Alternatives@@x]&]]},
     (Times@@Power@@@Complement[fl,mono])/Denominator[r]}];
  groups=GroupBy[Select[MapThread[split,{parts[[All,1]],normalize[jacobian #&/@parts[[All,2]]]}],#[[2]]=!=0&],First->Last];
  (* only summands with the same key are combined, in normal form, the
     numerator factored as for a single summand: expanded, its scalar factors
     multiply every monomial *)
  sums=DeleteDuplicates@Select[Values[groups],Length[#]>1&];
  sums=AssociationThread[sums,normalize[Total/@sums]];
  combined=Map[If[Length[#]===1,First[#],Lookup[sums,Key[#]]]&,Values[groups]];
  Select[MapThread[Function[{key,rational},<|"Coefficient"->1,"Numerator"->Numerator[rational],
      "Factors"->Join[{{Denominator[rational],-1}},key[[2]],
        Flatten[{{Numerator[Together[#[[1]]]],#[[2]]},{Denominator[Together[#[[1]]]],-#[[2]]}}&/@key[[1]],1],regulator]|>],
    {Keys[groups],combined}],#["Numerator"]=!=0&]
];

(* The power skeletons of the terms of an integrand: the bases in the
   variables with their exponents other than positive integers, each term
   with the powers of all its factors and sums; terms with the same bases
   are one skeleton with the most singular exponent of each base at the
   point (val0). The lower envelope of the real parts is a symbolic
   estimate when parameters remain free. These skeletons only rank
   variable orders; they never replace the exponents of the integral. *)
outerSkeletons[e_,variables_List,val0_] := Values@GroupBy[Map[Function[t,
    Normal@GroupBy[Cases[t,Power[b_,p_]/;!FreeQ[b,Alternatives@@variables] && !(IntegerQ[p] && p>0):>{b,p},{0,Infinity}],
      First->Last,Min[Re[val0[#]]&/@#]&]],
  If[Head[e]===Plus,List@@e,{e}]],Sort[Keys[#]]&,
  Function[group,List@@@Normal@Merge[Association/@group,Min]]];

(* Whether every irreducible factor of the relations of a support condition
   that holds the innermost variable of an order is linear in it. Otherwise
   that variable is bounded by algebraic roots, and the cylindrical
   decomposition in such an order can exhaust memory. *)
outerLinearInnermostQ[condition_,order_List] := With[{v=Last[order]},
  AllTrue[Cases[condition,(Less|Greater|LessEqual|GreaterEqual|Inequality)[args__]/;!FreeQ[{args},v],{0,Infinity}],
    Function[relation,AllTrue[Differences[DeleteCases[List@@relation,Less|Greater|LessEqual|GreaterEqual]],
      Function[d,With[{r=Together[d]},
        AllTrue[Join[FactorList[Numerator[r]],FactorList[Denominator[r]]],Exponent[#[[1]],v]<=1&]]]]]]];

(* |P|^delta for each singular or branch factor P on a cube: P of fixed sign there, the
   sign of its factors in the cube variables and of its constant under the
   facts; None when a sign is not fixed. *)
outerEulerRegulator[regulator_Association,s_List,rules_List] := Catch[Map[Function[p,
  With[{m=Together[p/.rules]},Module[{fl=FactorList[m],own,sign},
    own=Select[fl,!FreeQ[#[[1]],Alternatives@@s]&];
    sign=outerSignOn[Times@@Power@@@Complement[fl,own],regulator["Facts"]] Times@@(eulerSign[#[[1]],s]^#[[2]]&/@own);
    If[sign===0,Throw[None,outerEulerRegulator]];{sign m,regulator["Delta"]}]]],regulator["Denominators"]],outerEulerRegulator];

(* The support groups of an integrand f over the variables, each with its
   candidate variable orders, and the regulator; None for another form.
   A group is <|"Integrand" -> {condition, integrand}, "Candidates" ->
   {{cost, order, cells}..}|>, the orders whose cells have rational bounds:
   first those evaluated, by the fewest overlapping zero faces of their
   power skeletons, then their unit-polynomial size and number of cells,
   then the others, their
   cells None until needed. Only orders whose innermost variable enters the
   support condition linearly are candidates (outerLinearInnermostQ). The
   count uses the power skeletons of the terms (their numerators omitted,
   the most singular exponent of each base). The regulator, the
   singular and branch factors P with the facts and delta, gives the factors of
   Prod |P|^delta on a cell's cube (outerEulerRegulator). *)
outerEulerChambers[f_,variables_List,domains_Association,facts_,functions_Association,identities_Association,delta_,steps_List] :=
 Catch[Block[{$eulerSigns=<||>,$eulerZeros=<||>},Module[
  {bodies,chambers,denominators,clean,regulator,cost,point,val0},
  bodies=outerEulerBodies[f,variables,domains,functions,identities];
  If[bodies===None,Throw[None,outerEulerChambers]];
  clean[c_] := c/.{Element[_,Reals]->True,_Unequal->True};
  point=eulerLimitPoint[steps];
  val0[e_] := Together[e/.point];
  (* the support groups of each body, {body, condition, integrand}; groups
     that differ by sets of measure zero only are one *)
  chambers=Join@@Map[Function[b,KeyValueMap[{b,#1,#2}&,GroupBy[outerBooleGroups[b["Integrand"]],
    clean[b["Condition"] && And@@#[[1]]]&,Total[#[[All,2]]]&]]],bodies];
  (* Sign refinement leaves the integrands and their power skeletons unchanged.
     Retain each symbolic skeleton for the candidate costs below. *)
  chambers=Append[#,outerSkeletons[#[[3]],#[[1]]["Variables"],val0]]&/@chambers;
  denominators=outerDenominators[chambers[[All,3]],variables,Join@@bodies[[All,"Inner"]]];
  (* a singular or branch factor with a zero on a support refines it by its
     sign, one factor at a time: an empty branch has no descendants *)
  chambers=Join@@Map[Function[c,Fold[Function[{kept,p},Join@@Map[Function[k,
      If[outerPolynomialSign[p,k[[2]],facts]=!=0 || outerScaleEmptyQ[p==0 && k[[2]],facts],{k},
        Select[{k[[1]],k[[2]] && # p>0,k[[3]],k[[4]]}&/@{1,-1},!outerScaleEmptyQ[#[[2]],facts]&]]],kept]],{c},denominators]],chambers];
  regulator=<|"Denominators"->denominators,"Facts"->facts,"Delta"->delta|>;
  (* Structural overlap score: resolving sectors is the integration's
     work, not a prerequisite for ranking its coordinate orders. *)
  cost[skeletons_,cells_,order_] := Catch[Total[Map[Function[cell,
    Module[{s,rules,jacobian,terms,units,faces},
      {s,rules,jacobian}=outerCubeMap[cell,order,facts];
      terms=eulerFactorize/@Map[<|"Variables"->s,"Coefficient"->1,"Numerator"->1,
        "Factors"->Join[{{jacobian,1}},{#[[1]]/.rules,#[[2]]}&/@#,
          Replace[outerEulerRegulator[regulator,s,rules],None:>Throw[None,outerEulerChambers]]]|>&,skeletons];
      units=eulerUnits[terms];faces=eulerStrata[units,s];
      {Length[faces],Total[LeafCount/@units],1}]],cells]],eulerIntegrate];
  (* orders are evaluated in the order of the permutations, up to six,
     until one has no overlapping zero face; the others stay candidates whose cells are
     formed when needed *)
  <|"Regulator"->regulator,"Facts"->facts,"Chambers"->Map[Function[c,Module[{skeletons=c[[4]],
      evaluated={},later={},done=False},
    Do[If[done || Length[evaluated]>=6,AppendTo[later,{{Infinity},order,None}];Continue[]];
      With[{cells=outerSupportCells[c[[2]],order,facts]},
        If[cells===None || !FreeQ[Map[#["Bounds"]&,cells],Power[_,_Rational]|Root],Continue[]];
        With[{k=If[cells==={},{0,0,0},cost[skeletons,cells,order]]},If[k=!=None,
          AppendTo[evaluated,{k,order,cells}];done=k[[1]]===0]]],
      {order,Select[Permutations[c[[1]]["Variables"]],outerLinearInnermostQ[c[[2]],#]&]}];
    (* a chamber without candidates integrates only if its support is empty *)
    If[evaluated==={},
      If[outerScaleEmptyQ[c[[2]],facts],Return[Nothing,Module],Throw[None,outerEulerChambers]]];
    <|"Integrand"->c[[2;;3]],"Candidates"->Join[SortBy[evaluated,First],later]|>]],chambers]|>
]],outerEulerChambers];


(* The pieces of groups on the cells of their candidates, {group,
   candidate} each, one cube each cell; the cells of a candidate not yet
   evaluated are formed here, None when they are not of cell form with
   rational bounds. A piece is its variables, the size of its ranking terms
   (outerCubeTerms) and its cube without the integrand, {cube variables, map,
   Jacobian, regulator factors}: the integrand is its group's. *)
outerEulerPieces[pairs_List,regulator_Association,facts_] := Catch[Module[{cubes},
  cubes=Join@@Map[Function[pair,Module[{integrand=pair[[1]]["Integrand"],order=pair[[2,2]],cells=pair[[2,3]]},
    If[cells===None,cells=outerSupportCells[integrand[[1]],order,facts];
      If[cells===None || !FreeQ[Map[#["Bounds"]&,cells],Power[_,_Rational]|Root],Throw[None,outerEulerPieces]]];
    Map[With[{m=outerCubeMap[#,order,facts]},{integrand[[2]],m[[1]],m[[2]],m[[3]],
      Replace[outerEulerRegulator[regulator,m[[1]],m[[2]]],None:>Throw[None,outerEulerPieces]]}]&,cells]]],pairs];
  Map[<|"Variables"->#[[2]],"Size"->LeafCount[<|"Variables"->#[[2]],"Terms"->outerCubeTerms[#]|>],"Cube"->Rest[#]|>&,cubes]],outerEulerPieces];

(* The cubes of candidate k of a group, None when its cells do not form
   them. Resource limits belong to the executing item, not to this
   mathematical form decision. *)
outerEulerCandidatePieces[chamber_Association,k_Integer,regulator_Association,facts_] :=
  outerEulerPieces[{{chamber,chamber["Candidates"][[k]]}},regulator,facts];

(* The order in which the candidates of a group are integrated, from the
   cubes of its evaluated candidates ({k, pieces or None} each): those
   formed first, by the size of
   their cubes, the smallest first, and by their order of cost when equal;
   then, their cubes Missing until needed, the candidates not evaluated,
   in their order. The skeletons that rank
   the candidates omit the numerators, which the cell maps can make much
   larger in one order than in another. *)
outerEulerRanking[formed_List,count_Integer] := With[{ready=Select[formed,ListQ[#[[2]]]&]},
  Join[SortBy[ready,{Total[#["Size"]&/@#[[2]]],#[[1]]}&],
    {#,Missing[]}&/@Complement[Range[count],formed[[All,1]]]]];

(* The Euler integrals of f over the variables through the declared ordered
   limits, as data: delta, the steps of the limits, the regulator and the
   groups with their candidate orders; None for another form. Since the
   regulator is the same function for all groups and cubes, the integral is
   linear in them: each group is integrated in the first of its candidates,
   in the order of outerEulerRanking, in which every cube integrates, each
   cube on its own (eulerCubeIntegrate), and the value is the delta^0
   coefficient of the sum over the groups (outerEulerValue). *)
outerEulerPlan[f_,variables_List,domains_Association,facts_,functions_Association,identities_Association,limits_List] :=
 Module[{delta=executionSymbol["delta"],steps,data},
  steps=Prepend[limits,<|"Operation"->"Coefficient","Parameter"->delta,"Point"->0|>];
  data=outerEulerChambers[f,variables,domains,facts,functions,identities,delta,steps];
  If[data===None,Return[None]];
  <|"Delta"->delta,"Steps"->steps,"Regulator"->data["Regulator"],"Facts"->facts,
    "Chambers"->(<|"Chamber"->#|>&/@data["Chambers"])|>
];

(* A constant cube integral: more than one variable on the unit cube and one
   product of powers of polynomials in the variables alone, as the parametric
   charts of masters without invariants give (ParametricBoundaries.wl). *)
outerConstantIntegralQ[ScalarIntegral[x_List,{{0,1}..},f_,_]] := Length[x]>1 && AllTrue[If[Head[f]===Times,List@@f,{f}],
  Function[q,With[{b=If[Head[q]===Power,q[[1]],q]},PolynomialQ[b,x] && Complement[analyticExpressionScalarSymbols[b],x]==={}]]];
outerConstantIntegralQ[_] := False;

(* The ends of the variables x with their weights in a regulator. *)
outerEndWeights[x_List] := MapIndexed[{#1,3^(First[#2]-1)}&,Flatten[{#,1-#}&/@x]];

(* Its plan. Overlapping faces of such an integral can have exponents that
   differ by integers at every dimension, and one exponent delta on all
   factors keeps their differences. The regulator is Prod x_j^(c delta)
   (1-x_j)^(c' delta) with the weights successive powers of 3: no two sums
   of distinct weights agree. *)
outerConstantEulerPlan[ScalarIntegral[x_List,_,f_,_],facts_,limits_List] := Module[{delta,box=And@@(0<#<1&/@x)},
  If[limits==={},Return[None]];
  delta=executionSymbol["delta"];
  <|"Delta"->delta,"Steps"->Prepend[limits,<|"Operation"->"Coefficient","Parameter"->delta,"Point"->0|>],
    "Regulator"-><|"Denominators"->Power@@@outerEndWeights[x],"Facts"->facts,"Delta"->delta|>,"Facts"->facts,
    "Chambers"->{<|"Chamber"-><|"Integrand"->{box,f},"Candidates"->{{{0,0,0},x,outerSupportCells[box,x,facts]}}|>|>}|>
];

(* An integral given on the unit cube with powers of polynomials in the
   variables, its properties stating that they are positive (DecayCut.wl).
   Its ends can have exponents that differ by integers at every value of the
   parameters; it has the plan of a constant cube integral. *)
outerCubeIntegralQ[ScalarIntegral[x_List,{{0,1}..},_,properties_]] := With[{c=Lookup[properties,"ConvergenceConditions",{}]},
  c=!={} && AllTrue[c,MatchQ[#,Greater[b_,0]/;PolynomialQ[b,x] && Complement[analyticExpressionScalarSymbols[b],x]==={}]&]];
outerCubeIntegralQ[_] := False;
(* The delta^0 coefficient of the sum of the values of the groups, term by
   term: products need no full series. *)
outerEulerValue[values_List,delta_] := With[{value=Total[values]},
  Total[eulerCoefficient0[#,delta,0]&/@If[Head[value]===Plus,List@@value,{value}]]];

(* The value of a plan evaluated in place, or None. *)
outerEulerPlanValue[plan_Association,functions_Association] := Block[{$scalarFunctions=functions},Module[{values,value},
  values=Map[Function[group,Module[{chamber=group["Chamber"],queue,pieces,cubes},
    queue=outerEulerRanking[Map[{#,outerEulerCandidatePieces[chamber,#,plan["Regulator"],plan["Facts"]]}&,
      Select[Range[Length[chamber["Candidates"]]],chamber["Candidates"][[#,3]]=!=None&]],Length[chamber["Candidates"]]];
    Do[pieces=If[MissingQ[candidate[[2]]],outerEulerCandidatePieces[chamber,candidate[[1]],plan["Regulator"],plan["Facts"]],candidate[[2]]];
      If[pieces===None,Continue[]];
      cubes=eulerCubeIntegrate[<|"Variables"->#["Variables"],
        "Terms"->outerCubeNormalTerms[Prepend[#["Cube"],chamber["Integrand"][[2]]]]|>,plan["Steps"]]&/@pieces;
      If[!MemberQ[cubes,None],
        $scalarFunctions=Join[$scalarFunctions,Sequence@@(#["Functions"]&/@cubes)];
        Return[{Total[#["Value"]&/@cubes],Join@@(#["Conditions"]&/@cubes)},Module]],{candidate,queue}];
    None]],plan["Chambers"]];
  If[MemberQ[values,None],None,Sow[Join@@values[[All,2]],eulerConvergence];
    value=outerEulerValue[values[[All,1]],plan["Delta"]];
    Sow[integralReferencedFunctions[value,$scalarFunctions],scalarFunctionDefinitions];value]]];

(* The Euler integrals of f over the variables evaluated in place, or None. *)
outerEulerIntegral[f_,variables_List,domains_Association,facts_,functions_Association,identities_Association,limits_List] :=
  With[{plan=outerEulerPlan[f,variables,domains,facts,functions,identities,limits]},
    If[plan===None,None,outerEulerPlanValue[plan,functions]]];
