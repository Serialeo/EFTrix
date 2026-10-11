(* Outer integrals of master functions as Euler-type integrals over unit
   cubes (stage 06). A term linear in a master function f[a(x)] uses its
   piece p on the support: f = Phi_p (C_p + I_p), Phi_p and C_p read from
   the definition. The primitive I_p is taken along one argument a_k that is
   0 at the corner of the radial integral, along which the path from a_k = 0
   stays in the support of the function, and on whose face the other
   components of the one-form have no term of order zero (their exponents
   there are not integers):
     I_p(a) = Integrate[omega_k(a with a_k -> tau), {tau, 0, a_k}],
   omega_k = Phi^-1 sum_j A_kj M_j from the differential equation, Phi of
   the piece at tau, the lower masters elementary. With a_k = lambda x_m
   this adds a variable x' in (0, x_m). The support of every piece is cut
   into cylindrical cells (Support.wl) in the first variable order whose
   bounds are rational, each mapped to a unit cube by
   x_j = l_j + (u_j - l_j) s_j, or for an unbounded interval x_j = l_j/(1 -
   s_j) when l_j > 0 (scales stay common factors) and l_j + s_j/(1 - s_j)
   otherwise; the integrand, grouped by its powers with
   symbolic exponents, becomes Euler terms (EulerIntegrals.wl). Another form
   is not of this module (None). *)
ClearAll[outerMasterPieces,outerElementaryValue,outerLocalExponent,outerPrimitiveDirection,outerCubeTerms,outerEulerTerms,
  outerEulerIntegral];

(* The first piece of an elementary master function at its arguments. *)
outerElementaryValue[r_,functions_Association] := With[{def=functions[Head[r]]},
  If[!FreeQ[def,ScalarIntegral|Inactive],Throw[None,outerEulerTerms]];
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
      True,Throw[None,outerEulerTerms]]]],pieces]
];

(* The exponent alpha of v -> 0 in expr ~ v^alpha (nonzero), from the
   orders of vanishing of its factors. *)
outerLocalExponent[expr_,v_] := Module[{f=Together[expr],order},
  order[p_] := Which[
    FreeQ[p,v],0,
    MatchQ[p,Power[_,_]],order[p[[1]]] p[[2]],
    PolynomialQ[p,v],Min[Exponent[#,v]&/@If[Head[#]===Plus,List@@#,{#}]&[Expand[p]]],
    True,Throw[None,outerEulerTerms]];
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
  If[direction===None,Throw[None,outerEulerTerms]];
  {direction,derivative[direction]}
];

(* Euler terms of an integrand on one cylindrical cell: x_j = l_j + (u_j -
   l_j) s_j in the order of the cell; terms grouped by their powers with
   symbolic exponents, each group's rational part combined (a group whose
   parts cancel has no term), each multiplied by the auxiliary regulator
   Prod[s_j^delta (1 - s_j)^delta]. *)
outerCubeTerms[integrand_,cell_Association,order_List,facts_,delta_] := Module[{s=Table[executionSymbol["s"],{Length[order]}],
   rules={},jacobian=1,e,terms,signature,groups},
  (* a finite interval maps affinely, (l, Infinity) by x = l/(1 - s) for
     l > 0 and by x = l + s/(1 - s) otherwise *)
  Do[With[{b=cell["Bounds"][order[[j]]],x=order[[j]]},
      Which[
        FreeQ[b,Infinity],AppendTo[rules,x->(b[[1]]+(b[[2]]-b[[1]]) s[[j]]/.rules)];jacobian=jacobian (b[[2]]-b[[1]]/.rules),
        FreeQ[b[[1]],Infinity] && b[[2]]===Infinity && outerSignOn[b[[1]],facts && cell["Condition"]]===1,
          AppendTo[rules,x->(b[[1]]/.rules)/(1-s[[j]])];jacobian=jacobian (b[[1]]/.rules)/(1-s[[j]])^2,
        FreeQ[b[[1]],Infinity] && b[[2]]===Infinity,AppendTo[rules,x->(b[[1]]/.rules)+s[[j]]/(1-s[[j]])];
          jacobian=jacobian/(1-s[[j]])^2,
        True,Throw[None,outerEulerTerms]]],{j,Length[order]}];
  e=integrand/.rules;
  (* distribute over the sums that hold powers with symbolic exponents only *)
  terms=If[Head[#]===Plus,List@@#,{#}]&[Expand[e,Power[b_,p_]/;!FreeQ[b,Alternatives@@s] && !IntegerQ[p]]];
  signature[t_] := Sort@Cases[If[Head[t]===Times,List@@t,{t}],Power[b_,p_]/;!FreeQ[b,Alternatives@@s] && !IntegerQ[p]];
  groups=GroupBy[terms,signature,Together[jacobian Total[#/.Power[b_,p_]/;!FreeQ[b,Alternatives@@s] && !IntegerQ[p]->1]]&];
  KeyValueMap[Function[{sig,rational},If[rational===0,Nothing,<|"Variables"->s,"Coefficient"->1,
    "Numerator"->Numerator[rational],
    "Factors"->Join[{{Denominator[rational],-1}},
      Flatten[{{Numerator[Together[#[[1]]]],#[[2]]},{Denominator[Together[#[[1]]]],-#[[2]]}}&/@sig,1],
      {#,delta}&/@s,{1-#,delta}&/@s]|>]],groups]
];

(* Euler terms of an integrand f over the variables, linear in the master
   functions it refers to, its supports carried by Boole factors; None when
   a part is not of this form. *)
outerEulerTerms[f_,variables_List,domains_Association,facts_,functions_Association,identities_Association,delta_] :=
 Catch[Module[{reference,terms,groups,domain,cells,parts={}},
  domain=And@@(domains[#][[1]]<#<domains[#][[2]]&/@variables);
  reference=g_Symbol[___]/;KeyExistsQ[functions,g];
  (* distribute over the sums that hold master functions or supports only *)
  terms=If[Head[#]===Plus,List@@#,{#}]&[Expand[f,reference|_Boole]];
  groups=GroupBy[terms,{With[{r=DeleteDuplicates@Cases[#,reference,{0,Infinity}]},
      Which[r==={},None,Length[r]===1,First[r],True,Throw[None,outerEulerTerms]]],
    Sort@DeleteDuplicates@Cases[#,_Boole,{0,Infinity}]}&,Total];
  (* one integrand with its support condition and variables, on the cells of
     the first variable order whose bounds are rational *)
  cells[integrand_,condition_,vars_] := Module[{found=None,order,permutation=Range[Length[vars]]},
    (* orders are tried in the order of Permutations, each formed only when
       the previous one failed *)
    While[permutation=!=None,
      order=vars[[permutation]];found=outerSupportCells[condition,order,facts];
      If[found=!=None && FreeQ[#["Bounds"]&/@found,Power[_,_Rational]|Root],Break[]];
      found=None;permutation=ibpFamilyNextPermutation[permutation]];
    If[found===None,Throw[None,outerEulerTerms]];
    Join@@(outerCubeTerms[integrand,#,order,facts,delta]&/@found)];
  KeyValueMap[Function[{key,sum},Module[{r=key[[1]],support=domain && And@@(First/@key[[2]]),integrand=sum/.Thread[key[[2]]->1]},
    If[r===None,parts=Join[parts,cells[integrand,support,variables]],
    Module[{g=Head[r],args=List@@r,bound,coefficient,pieces,moving},
      bound=functions[g][[1]];coefficient=integrand/.r->1;
      pieces=outerMasterPieces[g,functions];
      moving=Select[Range[Length[args]],!FreeQ[args[[#]],Alternatives@@variables]&];
      Do[Module[{cond=p["Condition"]/.Thread[bound->args],phi=p["Phi"]/.Thread[bound->args]},
        If[!p["Iterated"] || p["C"]=!=0,
          parts=Join[parts,cells[coefficient phi If[p["Iterated"],p["C"]/.Thread[bound->args],1],support && cond,variables]]];
        If[p["Iterated"],Module[{k,rhs,xm,lambda,xprime=executionSymbol["x"]},
          {k,rhs}=outerPrimitiveDirection[g,p,functions,identities,moving];
          xm=Select[variables,!FreeQ[args[[k]],#]&];
          If[Length[xm]=!=1,Throw[None,outerEulerTerms]];xm=First[xm];
          lambda=Together[args[[k]]/xm];
          If[!FreeQ[lambda,Alternatives@@variables],Throw[None,outerEulerTerms]];
          (* omega on each side at the point x_m -> x' *)
          Do[Module[{at=args/.xm->xprime,omega,lower,lowerPieces,markers,linear,base,piece},
              omega=(rhs/.g[___]->0)/q["Phi"]/.Thread[bound->at];
              lower=DeleteDuplicates@Cases[omega,h_Symbol[___]/;KeyExistsQ[functions,h],{0,Infinity}];
              (* lower masters elementary, piece by piece *)
              lowerPieces=Map[Function[h,With[{def=functions[Head[h]]},
                If[!FreeQ[def,ScalarIntegral|Inactive],Throw[None,outerEulerTerms]];
                If[Head[def[[2]]]===Piecewise,def[[2,1]],{{def[[2]],True}}]]],lower];
              piece[h_,pc_] := pc/.Thread[functions[Head[h]][[1]]->List@@h];
              base=support && cond && (q["Condition"]/.Thread[bound->at]) && 0<xprime<xm;
              markers=Table[executionSymbol["lower"],Length[lower]];
              linear=omega/.Thread[lower->markers];
              If[AllTrue[Flatten[Outer[D[linear,#1,#2]&,markers,markers]],#===0&],
                (* omega is linear in the lower masters: each term takes the
                   pieces of its own master only, and the terms on one piece
                   condition are integrated together *)
                KeyValueMap[Function[{condition,integrand},
                    parts=Join[parts,cells[coefficient phi lambda integrand,base && condition,Append[variables,xprime]]]],
                  GroupBy[DeleteCases[Join[{{True,linear/.Thread[markers->0]}},
                      Flatten[Table[With[{c=D[linear,markers[[i]]]},If[c===0,{},
                        Map[With[{value=piece[lower[[i]],#]},{value[[2]],c value[[1]]}]&,lowerPieces[[i]]]]],
                        {i,Length[lower]}],1]],{_,0}],
                    First->Last,Total]],
                Do[Module[{sub=omega,condition=base},
                    Do[With[{value=piece[lower[[i]],choice[[i]]]},
                      sub=sub/.lower[[i]]->value[[1]];condition=condition && value[[2]]],{i,Length[lower]}];
                    parts=Join[parts,cells[coefficient phi lambda sub,condition,Append[variables,xprime]]]],
                  {choice,Tuples[lowerPieces]}]]],
            {q,pieces}]]]],{p,pieces}]]]]],groups];
  parts
],outerEulerTerms];

(* The integral of f over the variables through the declared ordered limits
   as a sum of Euler integrals, or None. On a cell the terms may diverge
   without a declared regulator where their rational parts cancel in the
   sum (poles of reduction coefficients); with the auxiliary regulator the
   integral over the cell is analytic at delta = 0, so its value is the sum
   of the delta^0 coefficients of the Laurent series of the terms. The
   terms share their polylogarithmic integrals ($mplIntegrals). *)
outerEulerIntegral[f_,variables_List,domains_Association,facts_,functions_Association,identities_Association,limits_List] :=
 Module[{delta=executionSymbol["delta"],terms,values},
  terms=outerEulerTerms[f,variables,domains,facts,functions,identities,delta];
  If[terms===None,Return[None]];
  values=Block[{$mplIntegrals=<||>},
    eulerIntegrate[#,Prepend[limits,<|"Operation"->"Coefficient","Parameter"->delta,"Point"->0|>]]&/@terms];
  If[MemberQ[values,None],None,Total[SeriesCoefficient[#,{delta,0,0}]&/@values]]];
