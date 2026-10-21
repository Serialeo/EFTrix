(* Outer integrals of master functions as Euler-type integrals over unit
   cubes (stage 06), formed for a whole integrand at once.

   Bodies. The integrand is linear in the references to master functions
   with an integral in their definition; a reference f[a(x)] uses its
   piece p on the support: f = Phi_p (C_p + I_p), Phi_p and C_p read from
   the definition. The primitive I_p is taken along one argument a_k that
   is 0 at the corner of the radial integral, along which the path from
   a_k = 0 stays in the support of the function, and on whose face the
   other components of the one-form have no term of order zero (their
   exponents there are not integers):
     I_p(a) = Integrate[omega_k(a with a_k -> tau), {tau, 0, a_k}],
   omega_k = Phi^-1 sum_j A_kj M_j from the differential equation, Phi of
   the piece at tau, the lower masters elementary. With a_k = lambda x_m
   this adds a variable x' in (0, x_m), one for all references along x_m.
   The integrand is the sum of an elementary body over the variables (the
   terms free of the references and Phi_p C_p) and a primitive body over
   the variables and x' (Phi_p lambda omega_k); master functions without an
   integral are substituted, and every Piecewise is the sum of its pieces
   with Boole factors.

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
   R = Prod |P|^delta over the irreducible denominators P in the outer
   variables. The integral of the whole sum times R is analytic at delta =
   0, its value there is the integral, and so the value is the delta^0
   coefficient of the sum of the integrals of the separate cells and
   sectors, whatever they are.

   Cells. The terms of each body are grouped by their support (Boole
   factors) and the signs of the denominators P with a zero on it. Each
   group's support is cut into cylindrical cells (Support.wl) in an order
   of the variables, x' included, whose bounds are rational, first the
   order in which its terms need the fewest sectors; each cell is mapped to
   the unit cube by x_j = l_j + (u_j - l_j) s_j, or for an unbounded
   interval x_j = l_j/(1 - s_j) when l_j > 0 (scales stay common factors)
   and l_j + s_j/(1 - s_j) otherwise. Its summands, distributed over their
   powers with non-integer exponents only, rational parts in normal form
   and those with the same powers, monomials and denominator factors
   combined, are the terms of one piece (EulerIntegrals.wl).
   The pieces of all groups are integrated together; when they do not
   integrate, each group separately, in the first of its orders in which
   it does. Another form is not of this module (None). *)
ClearAll[outerMasterPieces,outerElementaryValue,outerLocalExponent,outerPrimitiveDirection,outerPointwise,outerLinearReferences,
  outerEulerBodies,outerBooleGroups,outerPowerAtomForm,outerPowerAtoms,outerPowerAtom,outerNormalForms,outerSignatureParts,
   outerDenominators,outerCubeMap,outerCubePowerFactors,outerCubeTerms,
  outerSkeletons,outerLinearInnermostQ,outerEulerChambers,outerEulerPieces,outerEulerIntegral];

(* The exact normal form of a list of rational expressions; the integration
   of stage 06 binds it to its configured backend. *)
$outerRationalNormal=Function[expressions,Together/@expressions];

(* The first piece of an elementary master function at its arguments. *)
outerElementaryValue[r_,functions_Association] := With[{def=functions[Head[r]]},
  If[!FreeQ[def,ScalarIntegral|Inactive],Throw[None,outerEulerBodies]];
  If[Head[def[[2]]]===Piecewise,def[[2,1,1,1]],def[[2]]]/.Thread[def[[1]]->List@@r]];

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

(* The exponent alpha of v -> 0 in expr ~ v^alpha (nonzero), from the
   orders of vanishing of its factors. *)
outerLocalExponent[expr_,v_] := Module[{f=Together[expr],order},
  order[p_] := Which[
    FreeQ[p,v],0,
    MatchQ[p,Power[_,_]],order[p[[1]]] p[[2]],
    PolynomialQ[p,v],Min[Exponent[#,v]&/@If[Head[#]===Plus,List@@#,{#}]&[Expand[p]]],
    True,Throw[None,outerEulerBodies]];
  Total[order/@If[Head[f]===Times,List@@f,{f}]]
];

(* The first argument index k, in the order of the moving arguments, of the
   primitive and the derivative along it: 0 at the corner of the radial
   integral, the path from a_k = 0 in the support (decided exactly), and the
   other components of omega have non-integer exponents at a_k -> 0. *)
outerPrimitiveDirection[g_,piece_Association,functions_Association,identities_Association,moving_List] := Module[
  {bound=functions[g][[1]],corner,derivative,support,inside,direction},
  corner=First@DeleteDuplicates@Cases[piece["Radial"][[2]],h_Symbol[a___]/;KeyExistsQ[functions,h]:>
    ({a}/.piece["Radial"][[1]]->0),{0,Infinity}];
  derivative[i_] := First@With[{f=g},Cases[identities[g],HoldPattern[ForAll[b_,_,Equal[Derivative[n__][f][___],rhs_]]]/;
    {n}===UnitVector[Length[b],i]:>(rhs/.Thread[b->bound])]];
  (* the support of the function: the conditions every piece shares, up to
     sets of measure zero *)
  support=And@@Intersection@@Map[DeleteCases[Flatten[{#["Condition"]/.{Element[_,Reals]->True,_Unequal->True}}/.And->List],True]&,
    outerMasterPieces[g,functions]];
  (* the path from a_k = 0 stays in the support *)
  inside[k_] := With[{tau=executionSymbol["tau"]},TrueQ@TimeConstrained[
    Simplify[Resolve[ForAll@@{tau,0<tau<bound[[k]],support/.bound[[k]]->tau},Reals],support],$outerSupportLimits["Seconds"],False]];
  direction=SelectFirst[moving,Function[k,corner[[k]]===0 && inside[k] && AllTrue[DeleteCases[moving,k],Function[j,
    With[{alpha=outerLocalExponent[(derivative[j]/.g[___]->0/.
        h_Symbol[c___]/;KeyExistsQ[functions,h]:>outerElementaryValue[h[c],functions])/piece["Phi"],bound[[k]]]},
      !IntegerQ[alpha] && !FreeQ[alpha,_Symbol]]]]],None];
  If[direction===None,Throw[None,outerEulerBodies]];
  {direction,derivative[direction]}
];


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

(* The elementary body and the primitive body,
   {<|"Variables","Inner","Condition","Integrand"|>..}; None for another form. *)
outerEulerBodies[f_,variables_List,domains_Association,functions_Association,identities_Association] := Catch[Module[
  {iterated,refs,linear,domain,elementary,primitive={},path=None,xprime,bodies},
  domain=And@@(domains[#][[1]]<#<domains[#][[2]]&/@variables);
  iterated=Select[Keys[functions],!FreeQ[functions[#][[2]],ScalarIntegral|Inactive]&];
  refs=DeleteDuplicates@Cases[f,g_Symbol[___]/;MemberQ[iterated,g],{0,Infinity}];
  linear=outerLinearReferences[f,refs];
  If[linear===None,Throw[None,outerEulerBodies]];
  (* each coefficient in normal form on its own: coefficients with different
     denominators are not combined *)
  linear=AssociationThread[Keys[linear],outerNormalForms[outerPointwise[#,functions]&/@Values[linear]]];
  elementary={Lookup[linear,0,0]};
  Do[Module[{g=Head[r],args=List@@r,c=linear[r],bound,pieces,own,moving,directions,k,rhs,xm,lambda,at},
    bound=functions[g][[1]];pieces=outerMasterPieces[g,functions];
    AppendTo[elementary,c (Piecewise[{If[#["Iterated"],#["Phi"] #["C"],#["Phi"]],#["Condition"]}&/@pieces,0]/.Thread[bound->args])];
    own=Select[pieces,#["Iterated"]&];
    If[own=!={},
      moving=Select[Range[Length[args]],!FreeQ[args[[#]],Alternatives@@variables]&];
      directions=DeleteDuplicates[outerPrimitiveDirection[g,#,functions,identities,moving]&/@own];
      If[Length[directions]=!=1,Throw[None,outerEulerBodies]];
      {k,rhs}=First[directions];
      xm=Select[variables,!FreeQ[args[[k]],#]&];
      If[Length[xm]=!=1,Throw[None,outerEulerBodies]];xm=First[xm];
      If[path===None,path=xm;xprime=executionSymbol["x"]];
      If[path=!=xm,Throw[None,outerEulerBodies]];
      lambda=Together[args[[k]]/xm];
      If[!FreeQ[lambda,Alternatives@@variables],Throw[None,outerEulerBodies]];
      (* omega on each piece at the point a_k -> lambda x' *)
      at=ReplacePart[args,k->lambda xprime];
      AppendTo[primitive,c lambda (Piecewise[{#["Phi"],#["Condition"]}&/@own,0]/.Thread[bound->args])
        (Piecewise[{(rhs/.g[___]->0)/#["Phi"],#["Condition"]}&/@pieces,0]/.Thread[bound->at])]]],
    {r,refs}];
  bodies={<|"Variables"->variables,"Inner"->{},"Condition"->domain,"Integrand"->outerPointwise[Total[elementary],functions]|>};
  If[primitive=!={},AppendTo[bodies,<|"Variables"->Append[variables,xprime],"Inner"->{xprime},"Condition"->domain && 0<xprime<path,
    "Integrand"->outerPointwise[Total[primitive],functions]|>]];
  (* every master function is now explicit *)
  If[!FreeQ[bodies[[All,"Integrand"]],g_Symbol[___]/;KeyExistsQ[functions,g]],Throw[None,outerEulerBodies]];
  Select[bodies,#["Integrand"]=!=0&]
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

(* Expressions in normal form: the sum over the products of their powers
   with non-integer exponents of the coefficients of these products, each
   coefficient numerator/denominator without common factor
   ($outerRationalNormal), the integer parts of the exponents in it and its
   denominator factored. *)
outerNormalForms[expressions_List] := Module[{whole,factors,atomQ,parts,coefficients},
  whole=$outerRationalNormal[outerPowerAtoms/@expressions];
  (* the coefficients of the products of powers over the common denominator;
     powers inside other functions stay in the coefficients *)
  factors[t_] := If[Head[t]===Times,List@@t,{t}];
  atomQ[q_] := MatchQ[q,_outerPowerAtom|Power[_outerPowerAtom,_]];
  parts=Map[Function[r,KeyValueMap[{#1,#2}&,GroupBy[If[Head[#]===Plus,List@@#,{#}]&[Expand[Numerator[r],_outerPowerAtom]],
      (Times@@Select[factors[#],atomQ]&)->(Times@@Select[factors[#],!atomQ[#]&]&),Total[#]/Denominator[r]&]]],whole];
  coefficients=$outerRationalNormal[Join@@parts[[All,All,2]]];
  coefficients=Numerator[#]/Times@@Power@@@FactorList[Denominator[#]]&/@coefficients;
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

(* The irreducible denominators that depend on the outer variables only. *)
outerDenominators[e_,variables_List,inner_List] := DeleteDuplicates[Select[Flatten[
    Cases[e,Power[b_,k_?Negative]/;!FreeQ[b,Alternatives@@variables]:>FactorList[Together[b]][[All,1]],{0,Infinity}]],
  !FreeQ[#,Alternatives@@variables] && FreeQ[#,Alternatives@@inner]&],Expand[#1-#2]===0 || Expand[#1+#2]===0&];

(* {cube variables, map, Jacobian} of a cylindrical cell in its order: a
   finite interval maps affinely, (l, Infinity) by x = l/(1 - s) for l > 0
   and by x = l + s/(1 - s) otherwise. Negative half-lines use
   x = u - (1 - s)/s; the real line uses the difference of the two
   half-line maps. Each map carries its full positive Jacobian. *)
outerCubeMap[cell_Association,order_List,facts_] := Module[{s=Table[executionSymbol["s"],{Length[order]}],rules={},jacobian=1},
  Do[With[{b=cell["Bounds"][order[[j]]],x=order[[j]]},
      Which[
         FreeQ[b,_DirectedInfinity],AppendTo[rules,x->(b[[1]]+(b[[2]]-b[[1]]) s[[j]]/.rules)];jacobian=jacobian (b[[2]]-b[[1]]/.rules),
         FreeQ[b[[1]],_DirectedInfinity] && b[[2]]===Infinity && outerSignOn[b[[1]],facts && cell["Condition"]]===1,
          AppendTo[rules,x->(b[[1]]/.rules)/(1-s[[j]])];jacobian=jacobian (b[[1]]/.rules)/(1-s[[j]])^2,
         FreeQ[b[[1]],_DirectedInfinity] && b[[2]]===Infinity,AppendTo[rules,x->(b[[1]]/.rules)+s[[j]]/(1-s[[j]])];
          jacobian=jacobian/(1-s[[j]])^2,
         b[[1]]===-Infinity && FreeQ[b[[2]],_DirectedInfinity],
           AppendTo[rules,x->(b[[2]]/.rules)-(1-s[[j]])/s[[j]]];jacobian=jacobian/s[[j]]^2,
         b==={-Infinity,Infinity},AppendTo[rules,x->s[[j]]/(1-s[[j]])-(1-s[[j]])/s[[j]]];
           jacobian=jacobian (1/(1-s[[j]])^2+1/s[[j]]^2),
        True,Throw[None,outerEulerPieces]]],{j,Length[order]}];
  {s,rules,jacobian}
];

(* A noninteger power may be split over a real positive denominator only.
   Move a fixed negative denominator sign to the numerator first. *)
outerCubePowerFactors[Power[base_,power_],variables_List] := Module[
  {r=Together[base],numerator,denominator,sign},
  numerator=Numerator[r];denominator=Denominator[r];
  If[denominator===1,Return[{{numerator,power}}]];
  If[IntegerQ[power],Return[{{numerator,power},{denominator,-power}}]];
  sign=outerSignOn[denominator,And@@Join[Thread[variables>0],Thread[variables<1]]];
  If[sign===0,Throw[None,outerEulerPieces]];
  {{sign numerator,power},{sign denominator,-power}}
];

(* The terms of integrands on the cubes of cells, {integrand, cube
   variables, map, Jacobian, regulator factors} each, every term with the
   factors of the regulator. The summands of an integrand are distributed
   over its powers with non-integer exponents in the cube variables only;
   the rational part of each is put in normal form and its monomial factors
   s_j and 1 - s_j taken out; summands with the same powers, the same
   monomials and the same irreducible factors in their denominators are
   combined into one term in normal form over their common denominator.
   Denominators with different factors are not combined, so that no factor
   multiplies numerators it does not divide (endpoint powers that cancel
   only between groups or bodies stay when all are combined, and the
   numerators grow). The normal forms of all cubes are taken together. *)
outerCubeTerms[cubes_List] := Module[{parts,rationals,split,groups,sums,combined},
  parts=Map[Function[c,Join@@Map[With[{p=outerSignatureParts[#/.c[[3]],c[[2]]]},If[p===None,Throw[None,outerEulerPieces],Normal[p]]]&,
    If[Head[c[[1]]]===Plus,List@@c[[1]],{c[[1]]}]]],cubes];
  rationals=TakeList[$outerRationalNormal[Join@@MapThread[Function[{ps,c},c[[4]] #&/@ps[[All,2]]],{parts,cubes}]],Length/@parts];
  (* {key, rational part without the monomials}: the powers, the monomials
     s_j^m and (s_j - 1)^n of the numerator and the irreducible factors of
     the denominator *)
  split[s_][sig_,r_] := Module[{fl=FactorList[Numerator[r]],mono},
    mono=Select[fl,MemberQ[Join[s,1-s,s-1],Expand[#[[1]]]]&];
    {{Sort@Cases[If[Head[sig]===Times,List@@sig,{sig}],_Power],Sort[mono],
      Sort[Select[FactorList[Denominator[r]][[All,1]],!FreeQ[#,Alternatives@@s]&]]},
     (Times@@Power@@@Complement[fl,mono])/Denominator[r]}];
  groups=MapThread[Function[{ps,rs,c},GroupBy[Select[MapThread[split[c[[2]]],{ps[[All,1]],rs}],#[[2]]=!=0&],First->Last]],
    {parts,rationals,cubes}];
  (* only summands with the same key are combined, in normal form *)
  sums=DeleteDuplicates@Select[Join@@Values/@groups,Length[#]>1&];
  sums=AssociationThread[sums,$outerRationalNormal[Total/@sums]];
  combined=Map[If[Length[#]===1,First[#],Lookup[sums,Key[#]]]&,Values[#]]&/@groups;
  MapThread[Function[{g,cs,c},Select[MapThread[Function[{key,rational},<|"Coefficient"->1,"Numerator"->Numerator[rational],
      "Factors"->Join[{{Denominator[rational],-1}},key[[2]],
         Flatten[outerCubePowerFactors[#,c[[2]]]&/@key[[1]],1],c[[5]]]|>],
    {Keys[g],cs}],#["Numerator"]=!=0&]],{groups,combined,cubes}]
];

(* The power skeletons of the terms of an integrand: the bases in the
   variables with their exponents other than positive integers, each term
   with the powers of all its factors and sums; terms with the same bases
   are one skeleton with the most singular exponent of each base at the
   point (val0). They only rank variable orders. *)
outerSkeletons[e_,variables_List,val0_] := Values@GroupBy[Map[Function[t,
    Normal@GroupBy[Cases[t,Power[b_,p_]/;!FreeQ[b,Alternatives@@variables] && !(IntegerQ[p] && p>0):>{b,p},{0,Infinity}],
      First->Last,First[MinimalBy[#,val0]]&]],
  If[Head[e]===Plus,List@@e,{e}]],Sort[Keys[#]]&,
  Function[group,List@@@Normal@Merge[Association/@group,First[MinimalBy[#,val0]]&]]];

(* Whether every irreducible factor of the relations of a support condition
   that holds the innermost variable of an order is linear in it. Otherwise
   that variable is bounded by algebraic roots, and the cylindrical
   decomposition in such an order can exhaust memory. *)
outerLinearInnermostQ[condition_,order_List] := With[{v=Last[order]},
  AllTrue[Cases[condition,(Less|Greater|LessEqual|GreaterEqual|Inequality)[args__]/;!FreeQ[{args},v],{0,Infinity}],
    Function[relation,AllTrue[Differences[DeleteCases[List@@relation,Less|Greater|LessEqual|GreaterEqual]],
      Function[d,With[{r=Together[d]},
        AllTrue[Join[FactorList[Numerator[r]],FactorList[Denominator[r]]],Exponent[#[[1]],v]<=1&]]]]]]];

(* The support groups of an integrand f over the variables, each with its
   candidate variable orders, and the regulator; None for another form.
   A group is <|"Integrand" -> {condition, integrand}, "Candidates" ->
   {{cost, order, cells}..}|>, the orders whose cells have rational bounds:
   first those evaluated, by the fewest sectors its terms need
   (EulerIntegrals.wl), then the fewest units and cells (singularities that
   are coordinate faces in an order need no sector), then the others, their
   cells None until needed. Only orders whose innermost variable enters the
   support condition linearly are candidates (outerLinearInnermostQ). The
   count uses the power skeletons of the terms (their numerators omitted,
   the most singular exponent of each base). The regulator gives the
   factors of Prod |P|^delta on a cell's cube. *)
outerEulerChambers[f_,variables_List,domains_Association,facts_,functions_Association,identities_Association,delta_,steps_List] :=
 Catch[Block[{$eulerSigns=<||>,$eulerZeros=<||>},Module[
  {bodies,chambers,denominators,cutting,regulator,cost,point,val0},
  bodies=outerEulerBodies[f,variables,domains,functions,identities];
  If[bodies===None,Throw[None,outerEulerChambers]];
  point=eulerLimitPoint[steps];
  val0[e_] := With[{v=Together[e/.point]},If[NumericQ[v] && Im[v]==0,v,Throw[None,outerEulerChambers]]];
  (* Keep parameter restrictions: a parameter equality is not a
     measure-zero subset of the integration coordinates. *)
  chambers=Join@@Map[Function[b,KeyValueMap[{b,#1,#2}&,GroupBy[outerBooleGroups[b["Integrand"]],
    Simplify[b["Condition"] && And@@#[[1]],facts && Element[b["Variables"],Reals]]&,Total[#[[All,2]]]&]]],bodies];
  denominators=outerDenominators[chambers[[All,3]],variables,Join@@bodies[[All,"Inner"]]];
  (* the denominators with a zero on a support refine it by their signs *)
  cutting=Select[denominators,Function[p,!AllTrue[chambers,outerScaleEmptyQ[p==0 && #[[2]],facts]&]]];
  chambers=Join@@Map[Function[c,Map[{c[[1]],c[[2]] && And@@MapThread[#1 #2>0&,{#,cutting}],c[[3]]}&,Tuples[{1,-1},Length[cutting]]]],chambers];
  (* |P| on a cell: P of fixed sign there, the sign of its factors in the
     cube variables and of its constant under the facts *)
  regulator[s_,rules_] := Map[Function[p,With[{m=Together[p/.rules]},Module[{fl=FactorList[m],own,sign},
    own=Select[fl,!FreeQ[#[[1]],Alternatives@@s]&];
    sign=outerSignOn[Times@@Power@@@Complement[fl,own],facts] Times@@(eulerSign[#[[1]],s]^#[[2]]&/@own);
    If[sign===0,Throw[None,outerEulerChambers]];{sign m,delta}]]],denominators];
  (* {sectors, units, cells} of the skeletons on the cells of an order *)
  cost[skeletons_,cells_,order_] := Catch[Total[Map[Function[cell,
    Module[{s,rules,jacobian,terms,sectors},
      {s,rules,jacobian}=outerCubeMap[cell,order,facts];
      terms=eulerFactorize/@Map[<|"Variables"->s,"Coefficient"->1,"Numerator"->1,
        "Factors"->Join[{{jacobian,1}},{#[[1]]/.rules,#[[2]]}&/@#,regulator[s,rules]]|>&,skeletons];
      sectors=eulerSectors[s,terms,val0,0];
      {Total[eulerPieceCount/@sectors],Length[eulerUnits[Join@@(eulerPieceTerms/@sectors)]],1}]],cells]],eulerIntegrate];
  (* orders are evaluated in the order of the permutations, up to six,
     until one needs no sector; the others stay candidates whose cells are
     formed when needed *)
  <|"Regulator"->regulator,"Facts"->facts,"Chambers"->Map[Function[c,Module[{skeletons=outerSkeletons[c[[3]],c[[1]]["Variables"],val0],
      evaluated={},later={},done=False},
    Do[If[done || Length[evaluated]>=6,AppendTo[later,{{Infinity},order,None}];Continue[]];
      With[{cells=outerSupportCells[c[[2]],order,facts]},
        If[cells===None || !FreeQ[Map[#["Bounds"]&,cells],Power[_,_Rational]|Root],Continue[]];
        With[{k=If[cells==={},{0,0,0},cost[skeletons,cells,order]]},If[k=!=None,
          AppendTo[evaluated,{k,order,cells}];done=k[[1]]===k[[3]]]]],
      {order,Select[Permutations[c[[1]]["Variables"]],outerLinearInnermostQ[c[[2]],#]&]}];
    If[evaluated==={},Throw[None,outerEulerChambers]];
    <|"Integrand"->c[[2;;3]],"Candidates"->Join[SortBy[evaluated,First],later]|>]],chambers]|>
]],outerEulerChambers];

(* The pieces of groups on the cells of their candidates, {group,
   candidate} each, one cube each cell; the cells of a candidate not yet
   evaluated are formed here, None when they are not of cell form with
   rational bounds. *)
outerEulerPieces[pairs_List,regulator_,facts_] := Catch[Module[{cubes},
  cubes=Join@@Map[Function[pair,Module[{integrand=pair[[1]]["Integrand"],order=pair[[2,2]],cells=pair[[2,3]]},
    If[cells===None,cells=outerSupportCells[integrand[[1]],order,facts];
      If[cells===None || !FreeQ[Map[#["Bounds"]&,cells],Power[_,_Rational]|Root],Throw[None,outerEulerPieces]]];
    Map[Function[cell,With[{m=outerCubeMap[cell,order,facts],
        support=And@@Select[If[Head[cell["Condition"]]===And,List@@cell["Condition"],{cell["Condition"]}],
          FreeQ[#,Alternatives@@order]&]},
      {integrand[[2]],m[[1]],m[[2]],m[[3]],regulator[m[[1]],m[[2]]],Boole[Simplify[support,facts]]}]],cells]]],pairs];
  MapThread[Function[{cube,terms},<|"Variables"->cube[[2]],
    "Terms"->(Append[#,"Coefficient"->cube[[6]] #["Coefficient"]]&/@terms)|>],
    {cubes,outerCubeTerms[cubes]}]],outerEulerPieces];

(* The integral of f over the variables through the declared ordered limits
   as a sum of Euler integrals, or None; the regular value at delta=0 of the
   regulated sum. The groups are integrated together in their first
   orders. Since the regulator is the same function for all of them, the
   delta^0 coefficient is also the sum over the groups integrated
   separately: when the whole does not integrate, each group is, in the
   first of its orders in which it does. The integrals share their
   polylogarithmic integrals ($mplIntegrals). *)
outerEulerIntegral[f_,variables_List,domains_Association,facts_,functions_Association,identities_Association,limits_List] :=
 Module[{delta=executionSymbol["delta"],steps,data,value,series,poles},
  steps=Prepend[limits,<|"Operation"->"Coefficient","Parameter"->delta,"Point"->0|>];
  data=outerEulerChambers[f,variables,domains,facts,functions,identities,delta,steps];
  If[data===None,Return[None]];
  value=With[{pieces=outerEulerPieces[{#,First[#["Candidates"]]}&/@data["Chambers"],data["Regulator"],facts]},
    If[pieces===None,None,Block[{$mplIntegrals=<||>},eulerIntegrate[pieces,steps]]]];
  If[value===None,value=Catch[Total[Map[Function[chamber,
    Module[{v=None},
      Do[With[{pieces=outerEulerPieces[{{chamber,candidate}},data["Regulator"],facts]},
          If[pieces=!=None,v=Block[{$mplIntegrals=<||>},eulerIntegrate[pieces,steps]]]];
        If[v=!=None,Break[]],{candidate,chamber["Candidates"]}];
      If[v===None,Throw[None,outerEulerIntegral],v]]],data["Chambers"]]],outerEulerIntegral]];
  If[value===None,Return[None]];
  (* The auxiliary cutoff has no finite-part prescription. A genuine pole
     has no regular value; physical regulators in its residue stay exact. *)
  series=orderedLimitLaurent[value,<|"Parameter"->delta,"Point"->0,"Order"->0|>];
  If[FailureQ[series],Return[None]];
  poles=Values@KeySelect[series["Coefficients"],#<0&];
  If[!AllTrue[poles,TrueQ[Simplify[#==0,facts]]&],Return[None]];
  Lookup[series["Coefficients"],0,0]];
