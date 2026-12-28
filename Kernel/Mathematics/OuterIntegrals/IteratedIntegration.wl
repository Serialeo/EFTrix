(* Outer integration of the scalar integrals of a 05 group, innermost
   variable first. The integrand is integrated by linearity in classes of
   terms with the same Dirac distributions, each class as a whole.
   In a class, a Dirac distribution with an argument linear in one variable
   and a nonzero coefficient is integrated at its root; a Gauss function of
   the variables becomes Euler's integral over one more variable
   (GaussEulerDensity.wl); the variable along
   the orbits of a scaling is integrated next (ScaleIntegration.wl). Master
   functions with an integral or another function in their definition then
   stay references. Under declared ordered limits the whole class is a sum
   of Euler integrals (MasterEulerForms.wl, EulerIntegrals.wl), each an
   exact decomposition at their point, its form stated; without, a class
   in which they depend on every
   remaining variable but those of Gauss functions stays an integral. Otherwise the other master
   functions are substituted,
   each Piecewise on disjoint chambers as a sum over its pieces, and the
   terms are classed again by their support. The support gives cylindrical
   cells (Support.wl); in each cell a variable is integrated innermost when
   every v-dependent kernel of the integrand, after linear splitting, is
   accepted by a one-dimensional form: the generating integral of a
   transverse measurement, the chamber Mellin integral of a measured
   variable, the positive half-line affine Euler integral, or a finite Euler
   integral evaluated by exact Beta moments. Each form states the conditions under which its integral
   converges; the value is the meromorphic continuation from there. A cell in
   which no form accepts any remaining variable stays an integral over its
   remaining variables, its support a Boole factor; under declared ordered
   limits the class is then a sum of Euler integrals instead. A caller that
   evaluates the cubes of the Euler integrals itself sets $outerEulerPending
   and receives their plans (outerEulerPending) in place of their values. *)
ClearAll[$outerEulerPending,outerEulerPending,outerOneDimensional,outerDiracDelta,outerIntegrateCell,outerTermClasses,outerElementaryFunctions,
  outerIntegrateSupport,outerPlanResult,outerConstantMasters,outerIntegrateClass,outerIntegrateScalar,
  outerGammaOffset,outerGammaCanonical,outerScalarIntegrals,outerScalarClasses,outerSubstituteIntegrals,outerDecisionFacts,
  outerExactContinuation,$outerOneDimensionalForms];
$outerOneDimensionalForms={outerGeneratingIntegral,outerChamberMellin,outerHalfLineEuler,outerFiniteEulerSeries};
$outerEulerPending=False;

(* Only the parts that depend on v are distributed; a coefficient free of v
   keeps its form. *)
outerOneDimensional[f_,v_Symbol,bounds_List,assumptions_] := Module[{terms,kernels,results,whole},
  (* A Gauss Euler density is integrated with its polynomial numerator
     intact; distributing it would duplicate the same moment sum. *)
  If[outerGaussEulerQ[f,v],whole=outerFiniteEulerSeries[f,v,bounds,assumptions];
    If[whole=!=None,Return[whole]]];
  terms=If[Head[#]===Plus,List@@#,{#}]&[Expand[f,v]];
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
  (* Another delta may involve v as well. Eliminate an admissible linear
     one first, substituting its root into every remaining distribution. *)
  Do[
  w=distribution[[1]];
  If[!PolynomialQ[w,v] || Exponent[w,v]=!=1,Continue[]];
  rest=f/.distribution->marker;
  If[(rest/.marker->0)=!=0 || Exponent[rest,marker]=!=1,Continue[]];
  rest=rest/.marker->1;
  a=Coefficient[w,v,1];root=Together[-(w/.v->0)/a];
  magnitude=Refine[Abs[a],assumptions];
  If[!FreeQ[magnitude,Abs] || outerSignOn[magnitude,assumptions]=!=1 ||
      !TrueQ[Simplify[l<root<u,assumptions]],Continue[]];
  Return[<|"Value"->((rest/.v->root)/.indicator:(_HeavisideTheta|_UnitStep|_Boole):>Refine[indicator,assumptions])/magnitude,
    "Point"->(v->root)|>,Module],{distribution,deltas}];
  None
];

(* The facts for the decisions of later integrations: the stated conditions
   of the integrals already done, except the quantified ones. A quantified
   condition states the convergence domain of an evaluated inner integral
   over the cell of its outer coordinates; it constrains only the
   parameters and is reported, not taken into cell and sign decisions. *)
outerDecisionFacts[facts_,conditions_List] := facts && And@@Select[conditions,FreeQ[#,_ForAll|_Exists]&];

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
        conditions=Map[Function[c,
          If[FreeQ[c,Alternatives@@rest],c,
          (* This states the convergence domain of an already evaluated
             inner integral. Keep the exact quantified condition instead
             of eliminating its outer coordinates by a second CAD. The
             cell may couple coordinates absent from c itself. *)
          ForAll@@{rest,Element[Alternatives@@rest,Reals]&&outer,c}]],result["Conditions"]];
        {inner[[1]],Join[conditions,inner[[2]]]}]]],cells];
    If[!MemberQ[parts,None],Return[{Total[parts[[All,1]]],Join@@parts[[All,2]]},Module]],
    (* The present forms contain rational powers and rotational plane-wave
       kernels. Decide that dependence before constructing cells or
       distributing a large coefficient in an inadmissible variable. *)
    {v,Select[Reverse[variables],outerOneDimensionalQ[f,#]&]}];
  {ScalarIntegral[variables,ConstantArray[{-Infinity,Infinity},Length[variables]],f Boole[condition],<||>],{}}
];

(* Terms with the same Dirac distributions: the measure of the integral. *)
outerTermClasses[inner_,variables_List] := Values@GroupBy[If[Head[inner]===Plus,List@@inner,{inner}],
  Sort@DeleteDuplicates@Cases[#,DiracDelta[x_]/;!FreeQ[x,Alternatives@@variables],{0,Infinity}]&,Total];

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
  {split,support,cells,results,cube,ellipsoid,simplex},
  split=outerSupportSplit[ConditionalExpression[inner,validity],variables];
  If[split===None,Return[{ScalarIntegral[variables,Lookup[domains,variables],
    ConditionalExpression[inner,validity],properties],{}}]];
  ellipsoid=outerEllipsoidReduce[Append[split,"Support"->(split["Support"] &&
    And@@(domains[#][[1]]<#<domains[#][[2]]&/@variables))],variables,facts];
  If[ellipsoid=!=None,
    If[ellipsoid["Integrand"]===0,Return[{0,ellipsoid["Conditions"]}]];
    results=outerIntegrateSupport[ellipsoid["Integrand"] Boole[ellipsoid["Support"]],True,
      ellipsoid["Variables"],domains,properties,facts];
    Return[{results[[1]],Join[ellipsoid["Conditions"],results[[2]]]}]];
  (* A Liouville fiber of a linear form leaves its form coordinate
     (SimplexFibers.wl). *)
  simplex=outerSimplexReduce[Append[split,"Support"->(split["Support"] &&
    And@@(domains[#][[1]]<#<domains[#][[2]]&/@variables))],variables,facts];
  If[simplex=!=None,
    results=outerIntegrateSupport[simplex["Integrand"] Boole[simplex["Support"]],True,
      simplex["Variables"],Join[domains,simplex["Domains"]],properties,facts];
    Return[{results[[1]],Join[simplex["Conditions"],results[[2]]]}]];
  (* Cell construction can only help a form which accepts some coordinate.
     Test the boundary-power shape before resolving its phase on a cell. *)
  If[NoneTrue[variables,outerOneDimensionalQ[
      split["Integrand"]/.BoundaryValuePower[b_,p_,_,_]:>b^p,#]&],
    If[!FreeQ[split["Integrand"],Inactive[Sum]],
      cube=outerSupportCubeIntegral[split,variables,domains,properties,facts];
      If[cube=!=None,Return[{cube,{}}]]];
    Return[{ScalarIntegral[variables,Lookup[domains,variables],
      ConditionalExpression[inner,validity],properties],{}}]];
  support=split["Support"]&&And@@(domains[#][[1]]<#<domains[#][[2]]&/@variables);
  cells=outerSupportCells[support,variables,facts];
  If[cells===None,Return[{ScalarIntegral[variables,Lookup[domains,variables],
    ConditionalExpression[inner,validity],properties],{}}]];
  results=Map[Function[cell,Module[{assumptions=facts&&cell["Condition"],f},
    f=If[TrueQ[outerValidityOn[split["Validity"],variables,assumptions]],
      outerSupportBoundary[split["Integrand"],assumptions],None];
    If[f===None,
      {ScalarIntegral[variables,ConstantArray[{-Infinity,Infinity},Length[variables]],
        ConditionalExpression[split["Integrand"],split["Validity"]] Boole[cell["Condition"]],<||>],{}},
      outerIntegrateCell[variables,cell["Condition"],outerPositivePowers[f,assumptions],facts]]]],cells];
  {Total[results[[All,1]]],Join@@results[[All,2]]}
];

(* {value, conditions, truncation} of an Euler plan (MasterEulerForms.wl), or
   None. With $outerEulerPending a plan whose result without it is known
   (fallback) is not evaluated here: it is sown (outerEulerPending) with the
   class results on success and on failure, and a symbol stands for its
   value. *)
outerPlanResult[plan_,conditions_List,fallback_,functions_Association] := Which[
  plan===None,None,
  TrueQ[$outerEulerPending] && fallback=!=None,With[{id=executionSymbol["euler"]},
    Sow[<|"Id"->id,"Plan"->plan,"Success"->{conditions,{eulerTruncation}},"Fallback"->fallback|>,outerEulerPending];{id,{},{}}],
  True,With[{computed=Reap[outerEulerPlanValue[plan,functions],eulerConvergence]},
    If[First[computed]===None,None,{First[computed],Join[conditions,
      If[Last[computed]==={},{},Join@@First[Last[computed]]]],{eulerTruncation}}]]];

(* An expression with the master functions whose values have constant cube
   integrals (outerConstantIntegralQ) substituted, outside scalar
   integrals. *)
outerConstantMasters[f_,facts_,functions_Association] := f/.{s_ScalarIntegral:>s,
  r:(g_Symbol[___]/;KeyExistsQ[functions,g] && !FreeQ[functions[g][[2]],_?outerConstantIntegralQ]):>
    Refine[functions[g]@@r,facts]};

outerIntegrateClass[f_,variables0_List,domains0_Association,validity0_,properties_,facts_,
    functions_Association,identities_Association,limits_List] := Module[
  {variables=variables0,domains=domains0,inner=f,validity=validity0,conditions={},delta,scaled,remaining,references,euler,value,original,parts,
   residuals,continued,combined,kernelGroups,moment=None},
  While[True,
    delta=None;
    Do[delta=outerDiracDelta[inner,v,domains[v],facts];If[delta=!=None,Break[]],{v,variables}];
    If[delta===None,Break[]];
    inner=delta["Value"];validity=validity/.delta["Point"];
    variables=DeleteCases[variables,delta["Point"][[1]]]];
  (* A Gauss function of the variables is its Euler integral over one more
     variable (GaussEulerDensity.wl), recorded with the integral as its
     "EulerVariables"; by linearity its terms and the others are separate
     integrals. *)
  With[{gauss=outerGaussEulerSplit[inner,variables,domains,validity,facts,functions]},
    If[gauss=!=None,
      parts={If[gauss["Without"]===0,{0,{},{}},
          outerIntegrateClass[gauss["Without"],variables,domains,validity,properties,facts,functions,identities,limits]],
        outerIntegrateClass[gauss["With"],Append[variables,gauss["Variable"]],Append[domains,gauss["Variable"]->{0,1}],
          validity,Append[properties,"EulerVariables"->Append[Lookup[properties,"EulerVariables",{}],gauss["Variable"]]],
          facts,functions,identities,limits]};
      Return[{Total[parts[[All,1]]],Join@@parts[[All,2]],DeleteDuplicates[Join@@parts[[All,3]]]}]]];
  (* Distinct generating kernels can require different scaling orbits.
     Linearity separates their sums before imposing one set of weights;
     each group keeps the same measure, domains and ordered limits. *)
  kernelGroups=Values@GroupBy[If[Head[inner]===Plus,List@@inner,{inner}],outerTermKernels[#,variables]&,Total];
  If[Length[kernelGroups]>1,
    parts=outerIntegrateClass[#,variables,domains,validity,properties,facts,functions,identities,limits]&/@kernelGroups;
    Return[{Total[parts[[All,1]]],Join@@parts[[All,2]],DeleteDuplicates[Join@@parts[[All,3]]]}]];
  scaled=If[variables==={},None,outerScaleIntegral[inner,variables,domains,validity,facts,functions,identities]];
  (* The moment of a celestial kernel brings the variables of its Euler form. *)
  If[scaled=!=None && scaled["Domains"]=!=<||>,
    With[{result=outerIntegrateClass[scaled["Integrand"],scaled["Variables"],Join[domains,scaled["Domains"]],scaled["Validity"],
        properties,facts && And@@scaled["Conditions"],functions,identities,limits]},
      Return[{result[[1]],Join[scaled["Conditions"],result[[2]]],result[[3]]}]]];
  If[scaled=!=None,inner=scaled["Integrand"];validity=scaled["Validity"];
    variables=scaled["Variables"];conditions=scaled["Conditions"]];
  If[inner===0,Return[{0,{},{}}]];
  If[variables==={},
    inner=outerConstantMasters[inner,facts,functions];residuals=outerScalarIntegrals[inner];
    continued=outerIntegrateScalar[#,facts,functions,identities,limits]&/@residuals;
    inner=inner/.Thread[residuals->continued[[All,1]]];
    Return[{If[TrueQ[Simplify[validity,facts]],inner,ConditionalExpression[inner,validity]],
      Join[conditions,Join@@continued[[All,2]]],DeleteDuplicates[Join@@continued[[All,3]]]}]];
  If[!FreeQ[inner,Inactive[Sum]] && TrueQ[outerValidityOn[validity,variables,facts &&
      And@@(domains[#][[1]]<#<domains[#][[2]]&/@variables)]],
    moment=outerMomentSeriesReduce[inner,variables,domains,outerDecisionFacts[facts,conditions]];
    If[moment=!=None,
      inner=moment["Integrand"];variables=moment["Variables"];domains=moment["Domains"];
      conditions=Join[conditions,moment["Conditions"]];
      If[inner===0,Return[{0,conditions,{}}]]]];
  remaining=KeyDrop[functions,Select[Keys[functions],FreeQ[functions[#][[2]],ScalarIntegral|Inactive|Alternatives@@Keys[functions]]&]];
  references=DeleteDuplicates@Cases[inner,g_Symbol[___]/;KeyExistsQ[remaining,g],{0,Infinity}];
  (* Euler integrals through the declared ordered limits; validity holds
     on the domain except for proven polynomial zero sets. *)
  euler[g_,fallback_] := If[limits==={} || !TrueQ[outerValidityOn[validity,variables,outerDecisionFacts[facts,conditions] &&
      And@@(domains[#][[1]]<#<domains[#][[2]]&/@variables)]],None,
    outerPlanResult[outerEulerPlan[g,variables,domains,outerDecisionFacts[facts,conditions],functions,identities,limits],
      conditions,fallback,functions]];
  (* The moment sum has become an algebraic Euler density by exact fiber
     integration. Pass its cubes to the ordinary item scheduler directly;
     integrating the new Gauss Euler coordinate first would merely restore
     a different discrete moment representation of the same function. *)
  If[moment=!=None,
    With[{fallback={ScalarIntegral[variables,Lookup[domains,variables],inner,properties],conditions,{}}},
      value=euler[inner,fallback];Return[If[value===None,fallback,value]]]];
  If[references=!={},
    With[{fallback=If[AllTrue[Complement[variables,Lookup[properties,"EulerVariables",{}]],!FreeQ[references,#]&],
        {ScalarIntegral[variables,Lookup[domains,variables],ConditionalExpression[inner,validity],properties],conditions,{}},None]},
      value=euler[inner,fallback];
      If[value=!=None,Return[value]];
      If[fallback=!=None,Return[fallback]]]];
  original=inner;
  inner=Expand[outerElementaryFunctions[inner,functions],_Boole];
  parts=KeyValueMap[(Times@@#1) Total[#2/.Thread[#1->1]]&,
    GroupBy[If[Head[inner]===Plus,List@@inner,{inner}],Sort@DeleteDuplicates@Cases[#,_Boole,{0,Infinity}]&]];
  (* the convergence conditions of the scale integral hold for the
     integrations that follow *)
  parts=outerIntegrateSupport[#,validity,variables,domains,properties,outerDecisionFacts[facts,conditions]]&/@parts;
  value=Total[parts[[All,1]]];
  (* Continue the actual lower-dimensional integrals produced above. Their
     completed inner integrations and convergence conditions are retained;
     Euler plans must not start again from the unreduced integrand. *)
  residuals=outerScalarIntegrals[value];
  If[references==={} && residuals=!={} && AllTrue[residuals,Length[#[[1]]]<Length[variables]&],
    conditions=Join[conditions,Join@@parts[[All,2]]];
    continued=outerIntegrateScalar[#,outerDecisionFacts[facts,conditions],functions,identities,limits]&/@residuals;
    combined=outerSubstituteIntegrals[value,residuals,continued,outerDecisionFacts[facts,conditions]];
    Return[{combined["Expression"],Join[conditions,combined["Conditions"]],combined["Truncation"]}]];
  (* a class with references has had its Euler integrals tried above *)
  If[references==={} && scalarIntegralPendingQ[value],
    With[{e=euler[original,{value,Join[conditions,Join@@parts[[All,2]]],{}}]},If[e=!=None,Return[e]]]];
  {value,Join[conditions,Join@@parts[[All,2]]],{}}
];

outerIntegrateScalar[integral:ScalarIntegral[variables_List,domains0_List,body_,properties_],facts_,
    functions_Association,identities_Association,limits_List] := Module[{domains,inner=body,validity=True,results,continuations},
  If[!MatchQ[domains0,{{_,_}..}],Return[{integral,{},{}}]];
  If[outerConstantIntegralQ[integral] || outerCubeIntegralQ[integral],
    Return[Replace[outerPlanResult[outerConstantEulerPlan[integral,facts,limits],{},{integral,{},{}},functions],None->{integral,{},{}}]]];
  domains=AssociationThread[variables,domains0];
  If[Head[inner]===ConditionalExpression,validity=inner[[2]];inner=inner[[1]]];
  (* Equal graph kernels must share a coefficient before their moment
     introduces separate integration coordinates. A kernel minus its local
     limits is its graph minus each plane wave, each term with one kernel. *)
  inner=inner/.kernel:(_CelestialFourierKernel|_CelestialFourierRemainder):>celestialCanonical[kernel];
  If[!FreeQ[inner,_CelestialFourierRemainder],
    inner=Expand[inner/.r_CelestialFourierRemainder:>celestialRemainderParts[r],_CelestialFourierKernel|_Hypergeometric0F1]];
  {results,continuations}=Reap[outerIntegrateClass[#,variables,domains,validity,properties,facts,functions,identities,limits]&/@
    outerTermClasses[inner,variables],outerExactContinuation];
  {Total[results[[All,1]]],Join@@results[[All,2]],DeleteDuplicates[Join[Join@@results[[All,3]],Flatten[continuations,1]]]}
];

(* Gamma functions whose arguments differ by integers are written through the
   member of their class with the smallest numeric offset; terms with the
   same Gamma functions are collected, their coefficients left as they are.
   Only the Gamma functions are distributed; a value without them is left
   as it is. *)
outerGammaOffset[x_] := With[{terms=If[Head[#]===Plus,List@@#,{#}]&[Expand[x]]},Total[Select[terms,NumericQ]]];
outerGammaCanonical[expression_] /; FreeQ[expression,_Gamma] := expression;
outerGammaCanonical[expression_] := Module[{arguments,classes,rules},
  arguments=DeleteDuplicates@Cases[expression,Gamma[a_]:>Expand[a],{0,Infinity}];
  classes=GatherBy[arguments,#-outerGammaOffset[#]&];
  rules=Flatten@Map[Function[class,With[{representative=First@MinimalBy[class,Abs[outerGammaOffset[#]]&]},
    Map[Function[a,With[{n=Expand[a-representative]},Which[
      n===0,Nothing,
      IntegerQ[n] && n>0,Gamma[a]->Times@@Table[representative+j,{j,0,n-1}] Gamma[representative],
      IntegerQ[n],Gamma[a]->Gamma[representative]/Times@@Table[a+j,{j,0,-n-1}],
      True,Nothing]]],class]]],classes];
  Collect[Expand[expression/.Gamma[a_]:>Gamma[Expand[a]]/.rules,_Gamma],_Gamma]
];

(* The outermost scalar integrals of an expression still to be done are
   independent, and so by linearity are the integrals of their term classes
   (one per measure): each is integrated by outerIntegrateScalar with the
   master functions it refers to, their identities and the declared ordered
   limits, and their {value, conditions, truncation} are substituted into
   the expression. Regular integrals belong to the value. *)
outerScalarIntegrals[expression_] := With[{integrals=DeleteDuplicates@Cases[expression/.RegularFactor[_ScalarIntegral]->1,_ScalarIntegral,{0,Infinity}]},
  Select[integrals,Function[i,NoneTrue[integrals,!SameQ[#,i] && !FreeQ[#,i]&]]]];

(* The integrals of the term classes of an integral over intervals; their
   sum is the integral. *)
outerScalarClasses[integral:ScalarIntegral[variables_List,domains_List,body_,properties_]] :=
  If[!MatchQ[domains,{{_,_}..}],{integral},
    With[{validity=If[Head[body]===ConditionalExpression,body[[2]],True]},
      ScalarIntegral[variables,domains,If[validity===True,#,ConditionalExpression[#,validity]],properties]&/@
        outerTermClasses[If[Head[body]===ConditionalExpression,body[[1]],body],variables]]];

(* Logarithms of positive rationals are written as logarithms of primes. *)
outerSubstituteIntegrals[expression_,integrals_List,results_List,facts_] := Module[{value},
  value=expression/.Thread[integrals->results[[All,1]]];
  value=value/.(head:Gamma|PolyGamma)[arguments__]:>head@@(Together/@{arguments});
  value=value/.Log[r:(_Integer|_Rational)/;r>0]:>Total[#[[2]] Log[#[[1]]]&/@FactorInteger[r]];
  (* With no integral left a support is a condition on the parameters; the
     reality of a variable already integrated is no part of it. *)
  If[!scalarIntegralPendingQ[value],value=outerGammaCanonical[value/.Boole[c_]:>Boole[Simplify[c/.Element[_,Reals]->True,facts]]]];
  <|"Expression"->value,
    "Conditions"->analyticConditionList[And@@Join@@results[[All,2]]],
    "Truncation"->DeleteDuplicates[Join@@results[[All,3]]],
    "Complete"->!scalarIntegralPendingQ[value]|>
];
