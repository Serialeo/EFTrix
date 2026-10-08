(* Outer integration of the scalar integrals of a 05 group, innermost
   variable first. A Dirac distribution with an argument linear in one
   variable and a nonzero coefficient is integrated at its root. The
   remaining support gives cylindrical cells (Support.wl); in each cell a
   variable is integrated innermost when every v-dependent kernel of the
   integrand, after linear splitting, is accepted by a one-dimensional form:
   the generating integral of a transverse measurement or the chamber Mellin
   integral of a measured variable. Each form states the conditions under
   which its integral converges; the value is the meromorphic continuation
   from there. A cell in which no form accepts any remaining variable stays an
   integral over its remaining variables, its support a Boole factor. *)
ClearAll[outerOneDimensional,outerDiracDelta,outerIntegrateCell,outerIntegrateScalar,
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

(* Integrate[g[v] DiracDelta[a v+b],{v,l,u}] = g[-b/a]/|a| for l < -b/a < u. *)
outerDiracDelta[f_,v_Symbol,{l_,u_},assumptions_] := Module[{factors,deltas,w,a,root,magnitude,rest},
  factors=If[Head[f]===Times,List@@f,{f}];
  deltas=Select[factors,MatchQ[#,DiracDelta[x_]/;!FreeQ[x,v]]&];
  If[Length[deltas]=!=1,Return[None]];
  w=deltas[[1,1]];
  If[!PolynomialQ[w,v] || Exponent[w,v]=!=1,Return[None]];
  rest=Times@@Delete[factors,FirstPosition[factors,deltas[[1]],{1}]];
  If[!FreeQ[rest,DiracDelta[x_]/;!FreeQ[x,v]],Return[None]];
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

outerIntegrateScalar[integral:ScalarIntegral[variables0_List,domains0_List,body0_,_],facts_] := Module[
  {variables=variables0,domains,inner=body0,validity=True,delta,split,support,cells,results},
  If[!MatchQ[domains0,{{_,_}..}],Return[{integral,{}}]];
  domains=AssociationThread[variables0,domains0];
  If[Head[inner]===ConditionalExpression,validity=inner[[2]];inner=inner[[1]]];
  While[True,
    delta=None;
    Do[delta=outerDiracDelta[inner,v,domains[v],facts];If[delta=!=None,Break[]],{v,variables}];
    If[delta===None,Break[]];
    inner=delta["Value"];validity=validity/.delta["Point"];
    variables=DeleteCases[variables,delta["Point"][[1]]]];
  If[variables==={},Return[{If[TrueQ[Simplify[validity,facts]],inner,ConditionalExpression[inner,validity]],{}}]];
  split=outerSupportSplit[ConditionalExpression[inner,validity],variables];
  If[split===None,Return[{ScalarIntegral[variables,Lookup[domains,variables],
    ConditionalExpression[inner,validity],integral[[4]]],{}}]];
  support=split["Support"]&&And@@(domains[#][[1]]<#<domains[#][[2]]&/@variables);
  cells=outerSupportCells[support,variables,facts];
  If[cells===None,Return[{ScalarIntegral[variables,Lookup[domains,variables],
    ConditionalExpression[inner,validity],integral[[4]]],{}}]];
  results=Map[Function[cell,Module[{assumptions=facts&&cell["Condition"],f},
    f=If[TrueQ[Simplify[split["Validity"],assumptions]],outerSupportBoundary[split["Integrand"],assumptions],None];
    If[f===None,
      {ScalarIntegral[variables,ConstantArray[{-Infinity,Infinity},Length[variables]],
        ConditionalExpression[split["Integrand"],split["Validity"]] Boole[cell["Condition"]],<||>],{}},
      outerIntegrateCell[variables,cell["Condition"],outerPositivePowers[f,assumptions],facts]]]],cells];
  {Total[results[[All,1]]],Join@@results[[All,2]]}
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

(* Every outermost scalar integral of an expression is integrated. *)
outerIntegrateExpression[expression_,facts_] := Module[{integrals,results,value},
  integrals=DeleteDuplicates@Cases[expression,_ScalarIntegral,{0,Infinity}];
  integrals=Select[integrals,Function[i,NoneTrue[integrals,!SameQ[#,i] && !FreeQ[#,i]&]]];
  results=outerIntegrateScalar[#,facts]&/@integrals;
  value=expression/.Thread[integrals->results[[All,1]]];
  value=value/.(head:Gamma|PolyGamma)[arguments__]:>head@@(Together/@{arguments});
  If[FreeQ[value,_ScalarIntegral],value=outerGammaCanonical[value]];
  <|"Expression"->value,
    "Conditions"->With[{conditions=And@@Join@@results[[All,2]]},analyticConditionList[
      TimeConstrained[Simplify[conditions,facts],$outerSupportLimits["Seconds"],conditions]]],
    "Complete"->FreeQ[value,_ScalarIntegral]|>
];
