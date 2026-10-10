(* Outer integration of the scalar integrals of a 05 group, innermost
   variable first. The integrand is integrated by linearity in classes of
   terms with the same Dirac distributions and master function references.
   In a class, a Dirac distribution with an argument linear in one variable
   and a nonzero coefficient is integrated at its root; the variable along
   the orbits of a scaling is integrated next (ScaleIntegration.wl). Master
   functions with an integral or another function in their definition then
   stay references. One variable left with one such reference is integrated
   on the cells of its support by endpoint subtraction under the declared
   ordered limits (EndpointSubtraction.wl), its truncation stated; another
   class in which they depend on every remaining variable stays an
   integral. Otherwise the other master functions are substituted,
   each Piecewise on disjoint chambers as a sum over its pieces, and the
   terms are classed again by their support. The support gives cylindrical
   cells (Support.wl); in each cell a variable is integrated innermost when
   every v-dependent kernel of the integrand, after linear splitting, is
   accepted by a one-dimensional form: the generating integral of a
   transverse measurement or the chamber Mellin integral of a measured
   variable. Each form states the conditions under which its integral
   converges; the value is the meromorphic continuation from there. A cell in
   which no form accepts any remaining variable stays an integral over its
   remaining variables, its support a Boole factor. *)
ClearAll[outerOneDimensional,outerDiracDelta,outerIntegrateCell,outerTermClasses,outerElementaryFunctions,
  outerIntegrateSupport,outerIntegrateLine,outerIntegrateClass,outerIntegrateScalar,
  outerGammaOffset,outerGammaCanonical,outerIntegrateExpression,$outerOneDimensionalForms];
$outerOneDimensionalForms={outerGeneratingIntegral,outerChamberMellin};

outerOneDimensional[f_,v_Symbol,bounds_List,assumptions_] := Module[{terms,kernels,results},
  terms=If[Head[#]===Plus,List@@#,{#}]&[Expand[f]];
  kernels=GroupBy[Map[Function[term,With[{factors=If[Head[term]===Times,List@@term,{term}]},
      {Times@@Select[factors,!FreeQ[#,v]&],Times@@Select[factors,FreeQ[#,v]&]}]],terms],First->Last,Total];
  results=KeyValueMap[Function[{kernel,coefficient},Module[{result=None},
    Do[result=form[kernel,v,bounds,assumptions];If[result=!=None,Break[]],{form,$outerOneDimensionalForms}];
    If[result===None,None,{coefficient result["Value"],result["Conditions"]}]]],kernels];
  If[MemberQ[results,None],None,<|"Value"->Total[results[[All,1]]],"Conditions"->Join@@results[[All,2]]|>]
];

(* Integrate[g[v] DiracDelta[a v+b],{v,l,u}] = g[-b/a]/|a| for l < -b/a < u;
   f is linear in the distribution. *)
outerDiracDelta[f_,v_Symbol,{l_,u_},assumptions_] := Module[{deltas,w,a,root,magnitude,marker,rest},
  deltas=DeleteDuplicates@Cases[f,DiracDelta[x_]/;!FreeQ[x,v],{0,Infinity}];
  If[Length[deltas]=!=1,Return[None]];
  w=deltas[[1,1]];
  If[!PolynomialQ[w,v] || Exponent[w,v]=!=1,Return[None]];
  rest=f/.deltas[[1]]->marker;
  If[(rest/.marker->0)=!=0 || Exponent[rest,marker]=!=1,Return[None]];
  rest=rest/.marker->1;
  a=Coefficient[w,v,1];root=Together[-(w/.v->0)/a];
  magnitude=Refine[Abs[a],assumptions];
  If[!FreeQ[magnitude,Abs] || outerSignOn[magnitude,assumptions]=!=1 ||
      !TrueQ[Simplify[l<root<u,assumptions]],Return[None]];
  <|"Value"->((rest/.v->root)/.indicator:(_HeavisideTheta|_UnitStep|_Boole):>Refine[indicator,assumptions])/magnitude,
    "Point"->(v->root)|>
];

(* {value, conditions} of the integral of f over a cell, any variable order. *)
outerIntegrateCell[{},_,f_,_] := {f,{}};
outerIntegrateCell[variables_List,condition_,f_,facts_] := Module[{cells,parts},
  Do[
    cells=outerSupportCells[condition,Append[DeleteCases[variables,v],v],facts];
    If[cells===None,Continue[]];
    parts=Map[Function[cell,Module[{conjuncts,outer,bounds,result,inner,rest=DeleteCases[variables,v],conditions},
      conjuncts=If[Head[cell["Condition"]]===And,List@@cell["Condition"],{cell["Condition"]}];
      outer=And@@Select[conjuncts,FreeQ[#,v]&];
      bounds=cell["Bounds"][v];
      result=outerOneDimensional[f,v,bounds,facts&&outer&&bounds[[1]]<v<bounds[[2]]];
      If[result===None,None,
        (* The inner value is the continuation from its convergence domain,
           whose conditions hold for the integrations that follow. A
           condition on the outer variables holds on their whole cell. *)
        inner=outerIntegrateCell[rest,outer,result["Value"],facts&&And@@result["Conditions"]];
        conditions=Map[Function[c,Module[{quantified=Select[rest,!FreeQ[c,#]&],q},
          If[quantified==={},Return[c,Module]];
          (* ForAll holds its arguments. *)
          q=With[{statement=ForAll@@{quantified,outer,c}},
            TimeConstrained[Quiet@Resolve[statement,Reals],$outerSupportLimits["Seconds"],$Aborted]];
          q=If[q===$Aborted || !FreeQ[q,ForAll|Exists|Resolve],ForAll@@{quantified,outer,c},Simplify[q,facts]];
          If[TrueQ[q],Nothing,q]]],result["Conditions"]];
        {inner[[1]],Join[conditions,inner[[2]]]}]]],cells];
    If[!MemberQ[parts,None],Return[{Total[parts[[All,1]]],Join@@parts[[All,2]]},Module]],
    {v,Reverse[variables]}];
  {ScalarIntegral[variables,ConstantArray[{-Infinity,Infinity},Length[variables]],f Boole[condition],<||>],{}}
];

(* Terms with the same Dirac distributions and master function references. *)
outerTermClasses[inner_,variables_List,functions_Association] := Values@GroupBy[If[Head[inner]===Plus,List@@inner,{inner}],
  {Sort@DeleteDuplicates@Cases[#,DiracDelta[x_]/;!FreeQ[x,Alternatives@@variables],{0,Infinity}],
    Sort@DeleteDuplicates@Cases[#,g_Symbol[___]/;KeyExistsQ[functions,g],{0,Infinity}]}&,Total];

(* f with the master functions free of integrals and of other functions
   substituted; a Piecewise on disjoint chambers is the sum over its pieces. *)
outerElementaryFunctions[f_,functions_Association] := Module[{elementary},
  elementary=Select[Keys[functions],FreeQ[functions[#][[2]],ScalarIntegral|Inactive|Alternatives@@Keys[functions]]&];
  If[elementary==={},f,
    f/.r:(g_Symbol[___]/;MemberQ[elementary,g]):>With[{value=functions[g]@@r},
      If[Head[value]===Piecewise,
        Total[#[[1]] Boole[#[[2]]]&/@value[[1]]]+If[value[[2]]===0,0,value[[2]] Boole[!Or@@value[[1,All,2]]]],value]]]
];

(* {value, conditions} of an integrand over its support; a support that is
   not of cell form leaves the integral. *)
outerIntegrateSupport[inner_,validity_,variables_List,domains_Association,properties_,facts_] := Module[
  {split,support,cells,results},
  split=outerSupportSplit[ConditionalExpression[inner,validity],variables];
  If[split===None,Return[{ScalarIntegral[variables,Lookup[domains,variables],
    ConditionalExpression[inner,validity],properties],{}}]];
  support=split["Support"]&&And@@(domains[#][[1]]<#<domains[#][[2]]&/@variables);
  cells=outerSupportCells[support,variables,facts];
  If[cells===None,Return[{ScalarIntegral[variables,Lookup[domains,variables],
    ConditionalExpression[inner,validity],properties],{}}]];
  results=Map[Function[cell,Module[{assumptions=facts&&cell["Condition"],f},
    f=If[TrueQ[Simplify[split["Validity"],assumptions]],outerSupportBoundary[split["Integrand"],assumptions],None];
    If[f===None,
      {ScalarIntegral[variables,ConstantArray[{-Infinity,Infinity},Length[variables]],
        ConditionalExpression[split["Integrand"],split["Validity"]] Boole[cell["Condition"]],<||>],{}},
      outerIntegrateCell[variables,cell["Condition"],outerPositivePowers[f,assumptions],facts]]]],cells];
  {Total[results[[All,1]]],Join@@results[[All,2]]}
];

(* {value, conditions, truncation} of a one-dimensional integral of a term
   linear in one reference, summed over the cells of the reference's
   pieces, or None. *)
outerIntegrateLine[f_,x_Symbol,domain_List,validity_,r_,functions_Association,identities_Association,facts_,limits_List] :=
 Catch[Module[{def=functions[Head[r]],pieces,cells,results},
  If[!FreeQ[f/.r->1,(Boole|HeavisideTheta|Piecewise|DiracDelta)[a___]/;!FreeQ[{a},x]],Throw[None,outerIntegrateLine]];
  pieces=If[Head[def[[2]]]===Piecewise,def[[2,1,All,2]],{True}];
  cells=Flatten[Map[Function[c,With[{found=outerSupportCells[(c/.Thread[def[[1]]->List@@r]) && domain[[1]]<x<domain[[2]],{x},facts]},
    If[found===None,Throw[None,outerIntegrateLine],found]]],pieces]];
  results=Map[Function[cell,Module[{bounds=cell["Bounds"][x],line},
      If[!FreeQ[bounds,Infinity] || !TrueQ[Simplify[validity,facts && bounds[[1]]<x<bounds[[2]]]],Throw[None,outerIntegrateLine]];
      line=outerLineIntegral[f,x,bounds,r,functions,identities,facts,limits];
      If[line===None,Throw[None,outerIntegrateLine]];
      {line["Exact"]+line["Remainder"],line["Conditions"],line["Truncation"]}]],cells];
  {Total[results[[All,1]]],Join@@results[[All,2]],DeleteDuplicates[Join@@results[[All,3]]]}],outerIntegrateLine];

outerIntegrateClass[f_,variables0_List,domains_Association,validity0_,properties_,facts_,
    functions_Association,identities_Association,limits_List] := Module[
  {variables=variables0,inner=f,validity=validity0,conditions={},delta,scaled,remaining,references,line,parts},
  While[True,
    delta=None;
    Do[delta=outerDiracDelta[inner,v,domains[v],facts];If[delta=!=None,Break[]],{v,variables}];
    If[delta===None,Break[]];
    inner=delta["Value"];validity=validity/.delta["Point"];
    variables=DeleteCases[variables,delta["Point"][[1]]]];
  scaled=If[variables==={},None,outerScaleIntegral[inner,variables,domains,validity,facts,functions,identities]];
  If[scaled=!=None,inner=scaled["Integrand"];validity=scaled["Validity"];
    variables=scaled["Variables"];conditions=scaled["Conditions"]];
  If[inner===0,Return[{0,{},{}}]];
  If[variables==={},Return[{If[TrueQ[Simplify[validity,facts]],inner,ConditionalExpression[inner,validity]],conditions,{}}]];
  remaining=KeyDrop[functions,Select[Keys[functions],FreeQ[functions[#][[2]],ScalarIntegral|Inactive|Alternatives@@Keys[functions]]&]];
  references=DeleteDuplicates@Cases[inner,g_Symbol[___]/;KeyExistsQ[remaining,g],{0,Infinity}];
  If[Length[variables]===1 && Length[references]===1 && limits=!={},
    line=outerIntegrateLine[inner,First[variables],domains[First[variables]],validity,First[references],
      functions,identities,facts && And@@conditions,limits];
    If[line=!=None,Return[{line[[1]],Join[conditions,line[[2]]],line[[3]]}]]];
  If[AllTrue[variables,!FreeQ[references,#]&],
    Return[{ScalarIntegral[variables,Lookup[domains,variables],ConditionalExpression[inner,validity],properties],conditions,{}}]];
  inner=Expand[outerElementaryFunctions[inner,functions],_Boole];
  parts=KeyValueMap[(Times@@#1) Total[#2/.Thread[#1->1]]&,
    GroupBy[If[Head[inner]===Plus,List@@inner,{inner}],Sort@DeleteDuplicates@Cases[#,_Boole,{0,Infinity}]&]];
  (* the convergence conditions of the scale integral hold for the
     integrations that follow *)
  parts=outerIntegrateSupport[#,validity,variables,domains,properties,facts && And@@conditions]&/@parts;
  {Total[parts[[All,1]]],Join[conditions,Join@@parts[[All,2]]],{}}
];

outerIntegrateScalar[integral:ScalarIntegral[variables_List,domains0_List,body_,properties_],facts_,
    functions_Association,identities_Association,limits_List] := Module[{domains,inner=body,validity=True,results},
  If[!MatchQ[domains0,{{_,_}..}],Return[{integral,{},{}}]];
  domains=AssociationThread[variables,domains0];
  If[Head[inner]===ConditionalExpression,validity=inner[[2]];inner=inner[[1]]];
  results=outerIntegrateClass[#,variables,domains,validity,properties,facts,functions,identities,limits]&/@
    outerTermClasses[inner,variables,functions];
  {Total[results[[All,1]]],Join@@results[[All,2]],DeleteDuplicates[Join@@results[[All,3]]]}
];

(* Gamma functions whose arguments differ by integers are written through the
   member of their class with the smallest numeric offset; terms with the
   same Gamma functions are combined over a common denominator. *)
outerGammaOffset[x_] := With[{terms=If[Head[#]===Plus,List@@#,{#}]&[Expand[x]]},Total[Select[terms,NumericQ]]];
outerGammaCanonical[expression_] := Module[{arguments,classes,rules},
  arguments=DeleteDuplicates@Cases[expression,Gamma[a_]:>Expand[a],{0,Infinity}];
  classes=GatherBy[arguments,#-outerGammaOffset[#]&];
  rules=Flatten@Map[Function[class,With[{representative=First@MinimalBy[class,Abs[outerGammaOffset[#]]&]},
    Map[Function[a,With[{n=Expand[a-representative]},Which[
      n===0,Nothing,
      IntegerQ[n] && n>0,Gamma[a]->Times@@Table[representative+j,{j,0,n-1}] Gamma[representative],
      IntegerQ[n],Gamma[a]->Gamma[representative]/Times@@Table[a+j,{j,0,-n-1}],
      True,Nothing]]],class]]],classes];
  Collect[Expand[expression/.Gamma[a_]:>Gamma[Expand[a]]/.rules],_Gamma,Together]
];

(* Every outermost scalar integral of an expression is integrated, with the
   master functions it refers to, their identities and the declared ordered
   limits. *)
outerIntegrateExpression[expression_,facts_,functions_Association,identities_Association,limits_List] := Module[
  {integrals,results,value},
  integrals=DeleteDuplicates@Cases[expression,_ScalarIntegral,{0,Infinity}];
  integrals=Select[integrals,Function[i,NoneTrue[integrals,!SameQ[#,i] && !FreeQ[#,i]&]]];
  results=outerIntegrateScalar[#,facts,functions,identities,limits]&/@integrals;
  value=expression/.Thread[integrals->results[[All,1]]];
  value=value/.(head:Gamma|PolyGamma)[arguments__]:>head@@(Together/@{arguments});
  If[FreeQ[value,_ScalarIntegral],value=outerGammaCanonical[value]];
  <|"Expression"->value,
    "Conditions"->With[{conditions=And@@Join@@results[[All,2]]},analyticConditionList[
      TimeConstrained[Simplify[conditions,facts],$outerSupportLimits["Seconds"],conditions]]],
    "Truncation"->DeleteDuplicates[Join@@results[[All,3]]],
    "Complete"->FreeQ[value,_ScalarIntegral]|>
];
