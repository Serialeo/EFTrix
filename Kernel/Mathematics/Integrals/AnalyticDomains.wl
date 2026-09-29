(* Conditions belong to mathematical values, not to execution history.
   Combining partial expressions intersects their actual domains; Piecewise
   keeps the first applicable branch. Binders are not traversed here: their
   integrands are checked at the operation consuming that integral. *)
ClearAll[analyticConditionList,analyticDomainCondition,analyticDomainConsistentQ,
  analyticIntegralKernel,analyticDomainScalar,analyticKernelSupport];

analyticConditionList[conditions_] := DeleteCases[DeleteDuplicates@FixedPoint[
  Flatten[Replace[#,value_And:>List@@value,{1}],1]&,
  If[ListQ[conditions],conditions,{conditions}]],True];
analyticDomainCondition[conditions_] := Block[{$Assumptions=True},
  Simplify[analyticDomainScalar[LogicalExpand[And@@analyticConditionList[conditions]]]]];

(* Scalar notation changes must not rewrite the declarations inside an
   invariant: a space's metadata is part of that invariant's identity. *)
analyticDomainScalar[value : (_IRScalarProduct | _IRAlgebraSpace | _IRMomentum |
    _IRExternalVector | _IRScalarParameter | _IRTensor)] := value;
analyticDomainScalar[IRScalar[value_]] := value;
analyticDomainScalar[IRSum[values_List]] := Total[analyticDomainScalar /@ values];
analyticDomainScalar[IRProduct[values_List]] := Times @@ (analyticDomainScalar /@ values);
analyticDomainScalar[IRPower[base_,power_]] := analyticDomainScalar[base]^analyticDomainScalar[power];
analyticDomainScalar[IRAbs[value_]] := Abs[analyticDomainScalar[value]];
analyticDomainScalar[value_?AtomQ] := value;
analyticDomainScalar[value_] := Map[analyticDomainScalar,value];

analyticDomainConsistentQ[conditions_] := analyticDomainCondition[conditions]=!=False;

(* For an ordinary density, nonzero polynomial theta boundaries are null
   sets. Its validity is needed on its support, not where it vanishes.
   Unknown support is True; no support is inferred from validity itself. *)
analyticKernelSupport[expression_Times,variables_,assumptions_] :=
  And @@ (analyticKernelSupport[#,variables,assumptions]& /@ List@@expression);
analyticKernelSupport[expression_Plus,variables_,assumptions_] :=
  Or @@ (analyticKernelSupport[#,variables,assumptions]& /@ List@@expression);
analyticKernelSupport[expression_HeavisideTheta,variables_,assumptions_] := Module[
  {argument,polynomial,coefficients,conditions={}},
  Do[
    If[FreeQ[argument,Alternatives@@variables],Continue[]];
    polynomial=Numerator[Together[argument]];
    If[!PolynomialQ[polynomial,variables],Continue[]];
    coefficients=Last/@CoefficientRules[polynomial,variables];
    If[TrueQ[FullSimplify[Element[argument,Reals] && Or@@(#!=0&/@coefficients),
        Assumptions->assumptions&&Element[variables,Reals]]],AppendTo[conditions,argument>0]],
    {argument,List@@expression}];
  And@@conditions
];
analyticKernelSupport[_,_,_] := True;

(* A condition on a bound variable is NOT an additional integration
   assumption. Establish it throughout the actual interval before removing
   it. For ordinary Lebesgue kernels the open interval suffices; kernels
   containing distributions use the closed support, including endpoints.
   Free parameter restrictions are returned, never silently discarded. *)
analyticIntegralKernel[expression_,variables_List,domains_List,assumptions_] := Module[
  {data=analyticConditionalData[expression],scope,closed,condition,parameters,domain,
   bound=variables,intervals=domains,validity,renamed,collision,offset,support=True,free},
  If[data[[2]]===True,Return[data]];
  If[Length[variables]=!=Length[domains] || !MatchQ[domains,{{_,_}...}],
    Return[Failure["AnalyticIntegralDomainRequired",<||>]]];
  closed=!FreeQ[data[[1]],_DiracDelta|_IRDelta|_IROnShellDelta|_IRPlusDistribution|_Derivative];
  validity=data[[2]];
  free=And@@Select[analyticConditionList[validity],FreeQ[#,Alternatives@@variables]&];
  If[!closed,support=analyticKernelSupport[data[[1]],variables,assumptions&&free]];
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
    intervals=renamed[[2]];validity=renamed[[3]];
    support=integralRenameBound[support,Thread[variables->bound]]];
  scope=And@@MapThread[
    If[closed,(#2[[1]]<=#1<=#2[[2]])||(#2[[2]]<=#1<=#2[[1]]),
      (#2[[1]]<#1<#2[[2]])||(#2[[2]]<#1<#2[[1]])]&,{bound,intervals}];
  scope=scope&&support;
  parameters=Complement[analyticExpressionScalarSymbols[{scope,validity}],bound];
  condition=integralDomainValidity[validity,bound,scope,assumptions&&free,parameters];
  If[condition===None || !analyticConditionStructureQ[condition],Return[None]];
  condition=Block[{$Assumptions=True},Simplify[free&&condition,Assumptions->assumptions]];
  {data[[1]],condition}
];
