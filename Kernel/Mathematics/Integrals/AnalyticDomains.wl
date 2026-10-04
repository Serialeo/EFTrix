(* Conditions belong to mathematical values, not to execution history.
   Combining partial expressions intersects their actual domains; Piecewise
   keeps the first applicable branch. Binders are not traversed here: their
   integrands are checked at the operation consuming that integral. *)
ClearAll[analyticConditionList,analyticDomainCondition,analyticDomainConsistentQ,
  analyticIntegralKernel,analyticDomainScalar,analyticKernelSupport,
  analyticPolynomialExceptionalSet];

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
(* And/Or keep repeated arguments; summands sharing their support give
   one region, not a disjunction of identical copies. *)
analyticKernelSupport[expression_Times,variables_,assumptions_] :=
  And @@ DeleteDuplicates[analyticKernelSupport[#,variables,assumptions]& /@ List@@expression];
analyticKernelSupport[expression_Plus,variables_,assumptions_] :=
  Or @@ DeleteDuplicates[analyticKernelSupport[#,variables,assumptions]& /@ List@@expression];
analyticKernelSupport[expression_Piecewise,variables_,assumptions_] := Module[
  {used=False,regions={},guard,default=If[Length[expression]===2,expression[[2]],0]},
  Do[guard=Not[used]&&piece[[2]];used=used||piece[[2]];
    If[piece[[1]]=!=0,AppendTo[regions,guard&&
      analyticKernelSupport[piece[[1]],variables,assumptions&&guard]]],
    {piece,expression[[1]]}];
  If[default=!=0,AppendTo[regions,Not[used]&&
    analyticKernelSupport[default,variables,assumptions&&Not[used]]]];
  Or@@regions
];
analyticKernelSupport[expression_HeavisideTheta,variables_,assumptions_] := Module[
  {argument,polynomial,denominator,coefficients,denominatorCoefficients,conditions={}},
  Do[
    If[FreeQ[argument,Alternatives@@variables],Continue[]];
    polynomial=Numerator[Together[argument]];
    denominator=Denominator[Together[argument]];
    If[!PolynomialQ[polynomial,variables]||!PolynomialQ[denominator,variables],Continue[]];
    coefficients=Last/@CoefficientRules[polynomial,variables];
    denominatorCoefficients=Last/@CoefficientRules[denominator,variables];
    If[TrueQ[FullSimplify[Element[Join[coefficients,denominatorCoefficients],Reals] &&
        Or@@(#!=0&/@coefficients)&&Or@@(#!=0&/@denominatorCoefficients),
        Assumptions->assumptions&&Element[variables,Reals]]],AppendTo[conditions,argument>0]],
    {argument,List@@expression}];
  And@@conditions
];
analyticKernelSupport[_,_,_] := True;

(* A nonzero polynomial has a Lebesgue-null zero set. The coefficient
   condition is essential: a parameter specialization can make the entire
   polynomial vanish. Rational nonzero conditions require this fact for
   both numerator and denominator. This changes values on a null set only;
   it neither asserts convergence nor chooses a distributional extension. *)
analyticPolynomialExceptionalSet[validity_,variables_List] := Module[
  {clauses,polynomials,guards={},masks={},parts,coefficients},
  clauses=Select[analyticConditionList[validity],
    Head[#]===Unequal&&Length[#]===2&&!FreeQ[#,Alternatives@@variables]&];
  Do[
    parts=Together[Subtract@@clause];
    polynomials=DeleteDuplicates[{Numerator[parts],Denominator[parts]}];
    If[!AllTrue[polynomials,PolynomialQ[#,variables]&],Continue[]];
    Do[
      coefficients=Last/@CoefficientRules[polynomial,variables];
      AppendTo[guards,Or@@(#!=0&/@coefficients)];
      AppendTo[masks,polynomial!=0],
      {polynomial,polynomials}],
    {clause,clauses}];
  {And@@masks,And@@guards}
];

(* A condition on a bound variable is NOT an additional integration
   assumption. Establish it throughout the actual interval before removing
   it. For ordinary Lebesgue kernels the open interval suffices; kernels
   containing distributions use the closed support, including endpoints.
   Free parameter restrictions are returned, never silently discarded. *)
analyticIntegralKernel[expression_,variables_List,domains_List,assumptions_] := Module[
  {data=analyticConditionalData[expression],scope,closed,condition,parameters,domain,
   bound=variables,intervals=domains,validity,renamed,collision,offset,support=True,free,
   exceptional={True,True}},
  If[data[[2]]===True,Return[data]];
  (* A parameter-only condition does not depend on the integration support.
     Retain it directly instead of traversing a large completed density to
     prove the same condition at every coordinate. *)
  If[FreeQ[data[[2]],Alternatives@@variables],
    Return[{data[[1]],Refine[data[[2]],assumptions]}]];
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
  scope=And@@MapThread[integralIntervalScope[#1,#2,closed]&,{bound,intervals}];
  If[!closed,exceptional=analyticPolynomialExceptionalSet[validity,bound]];
  scope=scope&&support&&First[exceptional];
  parameters=Complement[analyticExpressionScalarSymbols[{scope,validity}],bound];
  condition=integralDomainValidity[validity,bound,scope,assumptions&&free,parameters];
  If[condition===None || !analyticConditionStructureQ[condition],Return[None]];
  condition=Block[{$Assumptions=True},Simplify[
    free&&Last[exceptional]&&condition,Assumptions->assumptions]];
  {data[[1]],condition}
];
