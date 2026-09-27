(* Conditions belong to mathematical values, not to execution history.
   Combining partial expressions intersects their actual domains; Piecewise
   keeps the first applicable branch. Binders are not traversed here: their
   integrands are checked at the operation consuming that integral. *)
ClearAll[analyticConditionList,analyticDomainCondition,analyticDomainConsistentQ,
  analyticIntegralKernel];

analyticConditionList[conditions_] := DeleteCases[DeleteDuplicates@FixedPoint[
  Flatten[Replace[#,value_And:>List@@value,{1}],1]&,
  If[ListQ[conditions],conditions,{conditions}]],True];
analyticDomainCondition[conditions_] := Block[{$Assumptions=True},
  Simplify[LogicalExpand[And@@analyticConditionList[conditions]] //. {
    IRScalar[value_]:>value,IRSum[values_List]:>Total[values],
    IRProduct[values_List]:>Times@@values,IRPower[base_,power_]:>base^power,
    IRAbs[value_]:>Abs[value]}]];

analyticDomainConsistentQ[conditions_] := analyticDomainCondition[conditions]=!=False;

(* A condition on a bound variable is NOT an additional integration
   assumption. Establish it throughout the actual interval before removing
   it. For ordinary Lebesgue kernels the open interval suffices; kernels
   containing distributions use the closed support, including endpoints.
   Free parameter restrictions are returned, never silently discarded. *)
analyticIntegralKernel[expression_,variables_List,domains_List,assumptions_] := Module[
  {data=analyticConditionalData[expression],scope,closed,condition,parameters,domain,
   bound=variables,intervals=domains,validity,renamed,collision,offset},
  If[data[[2]]===True,Return[data]];
  If[Length[variables]=!=Length[domains] || !MatchQ[domains,{{_,_}...}],
    Return[Failure["AnalyticIntegralDomainRequired",<||>]]];
  closed=!FreeQ[data[[1]],_DiracDelta|_IRDelta|_IROnShellDelta|_IRPlusDistribution|_Derivative];
  validity=data[[2]];
  collision=!FreeQ[assumptions,Alternatives@@variables] ||
    Or@@MapIndexed[!FreeQ[#1,Alternatives@@Drop[variables,First[#2]-1]]&,domains];
  If[collision,
    (* Indexed indeterminates are quantified locally and never escape. Their
       immutable head avoids putting a new permanent symbol name into the
       native simplifier's cache on every alpha-renaming. No scientific value
       or assumptions are assigned to that head. *)
    offset=Max[Prepend[Cases[{expression,domains,assumptions},
      integralDomainCoordinate[i_Integer]:>i,Infinity],0]];
    bound=Array[integralDomainCoordinate,Length[variables],offset+1];
    renamed=integralRenameDeclared[IRDeclaredIntegral[variables,domains,validity,<||>],bound];
    intervals=renamed[[2]];validity=renamed[[3]]];
  scope=And@@MapThread[
    If[closed,(#2[[1]]<=#1<=#2[[2]])||(#2[[2]]<=#1<=#2[[1]]),
      (#2[[1]]<#1<#2[[2]])||(#2[[2]]<#1<#2[[1]])]&,{bound,intervals}];
  parameters=Complement[analyticExpressionScalarSymbols[{scope,validity}],bound];
  condition=integralDomainValidity[validity,bound,scope,assumptions,parameters];
  If[condition===None || !analyticConditionStructureQ[condition],Return[None]];
  {data[[1]],condition}
];
