(* An ordinary Euler fibre may be integrated while every original causal
   width is still finite, provided both its pole bases and width weights are
   independent of that fibre. Encode whole causal objects as coefficients;
   restoring them does not take a width limit or alter a pole's order.
   Every nonempty interval must close. The result keeps the remaining
   declared measure and the common Euler convergence domain. *)
ClearAll[sourceCausalEulerIntegral,sourceCausalEulerResult];

sourceCausalEulerIntegral[integral_ScalarIntegral,conditions_] :=
 Block[{$Assumptions=True},Module[
  {variables=integral[[1]],properties=integral[[4]],poles,data,markers,tags,aux,
   encoded,native,pair,scope,body,candidates,peeled},
  If[!FreeQ[integral[[3]],_ScalarIntegral|_DiracDelta|_Derivative],Return[None]];
  poles=DeleteDuplicates@Cases[integral[[3]],
    pole:_BoundaryValuePower/;pole[[3]]=!=0:>pole,{0,Infinity}];
  If[poles==={},Return[None]];
  data=sourceCausalConePole/@poles;
  If[AnyTrue[data,FailureQ],Return[SelectFirst[data,FailureQ]]];
  If[!AllTrue[data,AssociationQ],Return[None]];
  markers=Table[executionSymbol["causalEulerCoefficient"],Length[poles]];
  aux=Join[Lookup[data,"Base"],Lookup[data,"BoundaryWeight"]];
  tags=Table[executionSymbol["causalEulerAuxiliary"],Length[aux]];
  encoded=Total[Prepend[
    MapThread[Apply[Times,{#1,#2}]&,{tags,aux}],
    integral[[3]]/.Thread[poles->markers]]];
  native=scalarIntegralData[encoded,variables,conditions,integral[[2]]];
  If[!AssociationQ[native],Return[native]];
  pair=analyticConditionalData[native["Expression"]];
  aux=Coefficient[pair[[1]],#]&/@tags;
  candidates=Select[variables,Function[variable,FreeQ[aux,variable]&&
    sourceEulerFibreCandidateQ[pair[[1]],variable]&&
    FreeQ[properties,variable]]];
  If[candidates==={},Return[None]];
  pair=analyticIntegralKernel[ConditionalExpression[pair[[1]]/.Thread[tags->0],pair[[2]]],
    variables,native["Domains"],native["Conditions"]];
  If[!ListQ[pair],Return[pair]];
  scope=native["Conditions"]&&pair[[2]];
  body=pair[[1]]/.piece:HoldPattern[Piecewise[{{density_,guard_}},0]]:>
    With[{support=sourceEulerGuardSupport[guard,variables,scope]},
      If[ListQ[support]&&TrueQ[Refine[support[[2]],scope]],density support[[1]],piece]];
  peeled=sourceEulerPeel[sourceConeFactorDensity[body],variables,native["Domains"],scope,candidates];
  If[!AssociationQ[peeled],Return[peeled]];
  sourceCausalEulerResult[integral,native,Thread[markers->poles],pair[[2]],peeled]
 ]];

sourceCausalEulerResult[integral_ScalarIntegral,native_Association,
    causalRules_List,validity_,peeled_Association] := Module[
  {properties=integral[[4]],remaining,rules,convergence,continuation,value},
  remaining=peeled["Coordinates"];
  If[Length[remaining]===Length[variables],Return[None]];
  convergence=validity&&peeled["ConvergenceDomain"];
  If[!sourceFourierInitialDomainQ[convergence,native["Conditions"]],Return[None]];
  rules=Join[native["RestoreRules"],causalRules];
  value=integralRenameBound[peeled["Expression"],rules];
  If[FailureQ[value],Return[value]];
  convergence=integralRenameBound[convergence/.Implies[a_,b_]:>(!a||b),rules];
  If[FailureQ[convergence],Return[convergence]];
  continuation={"EulerFibresWithIndependentOriginalCausalObjectsAtFiniteWidths"};
  If[remaining==={},Return[<|"Expression"->ConditionalExpression[value,convergence],
    "AnalyticContinuation"->continuation|>]];
  <|"Expression"->ScalarIntegral[remaining,peeled["Domains"]/.rules,value,
      <|"ConvergenceConditions"->Append[Lookup[properties,"ConvergenceConditions",{}],convergence]|>],
    "AnalyticContinuation"->continuation|>
 ];
