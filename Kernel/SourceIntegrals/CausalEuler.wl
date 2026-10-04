(* An ordinary Euler fibre may be integrated while every original causal
   width is still finite, provided both its pole bases and width weights are
   independent of that fibre. Encode whole causal objects as coefficients;
   restoring them does not take a width limit or alter a pole's order.
   Every nonempty interval must close. The result keeps the remaining
   declared measure and the common Euler convergence domain. *)
ClearAll[sourceCausalEulerIntegral,sourceCausalEulerResult];

sourceCausalEulerIntegral[integral_IRDeclaredIntegral,conditions_] :=
 Block[{$Assumptions=True},Module[
  {variables=integral[[1]],properties=integral[[4]],poles,data,markers,tags,aux,
   encoded,native,pair,scope,body,candidates,peeled},
  If[Lookup[properties,"Measure",None]=!="Lebesgue"||
      !FreeQ[integral[[3]],_IRDeclaredIntegral|_IROnShellDelta|_IRDelta|_DiracDelta|
        _Derivative|_IRPlusDistribution],Return[None]];
  poles=DeleteDuplicates@Cases[integral[[3]],
    pole:(_IRPropagatorDenominator|_IRScalarPropagatorDenominator|_IRTensor)/;
      !FreeQ[pole,IRPolePrescription[sign_]/;sign=!=0]:>pole,{0,Infinity}];
  If[poles==={},Return[None]];
  data=sourceCausalConePole/@poles;
  If[AnyTrue[data,FailureQ],Return[SelectFirst[data,FailureQ]]];
  If[!AllTrue[data,AssociationQ],Return[None]];
  markers=Table[Unique["EFTrix`Private`causalEulerCoefficient$",{Temporary}],Length[poles]];
  aux=Join[Lookup[data,"Base"],IRScalar/@Lookup[data,"BoundaryWeight"]];
  tags=Table[Unique["EFTrix`Private`causalEulerAuxiliary$",{Temporary}],Length[aux]];
  encoded=canonicalizeIRSum[Prepend[
    MapThread[canonicalizeIRProduct[{IRScalar[#1],#2}]&,{tags,aux}],
    integral[[3]]/.Thread[poles->(IRScalar/@markers)]]];
  native=wolframScalarIntegralData[encoded,variables,conditions,integral[[2]]];
  If[!AssociationQ[native],Return[native]];
  pair=analyticConditionalData[native["Expression"]];
  aux=Coefficient[pair[[1]],#]&/@tags;
  candidates=Select[variables,Function[variable,FreeQ[aux,variable]&&
    sourceEulerFibreCandidateQ[pair[[1]],variable]&&
    FreeQ[Last/@Select[Lookup[properties,"CoordinateDefinitions",{}],First[#]=!=variable&],variable]&&
    FreeQ[KeyDrop[properties,{"CoordinateDefinitions","VariableDimensions"}],variable]]];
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

sourceCausalEulerResult[integral_IRDeclaredIntegral,native_Association,
    causalRules_List,validity_,peeled_Association] := Module[
  {variables=integral[[1]],properties=integral[[4]],remaining,positions,rules,
   updated,convergence,continuation,value},
  remaining=peeled["Coordinates"];
  If[Length[remaining]===Length[variables],Return[None]];
  convergence=validity&&peeled["ConvergenceDomain"];
  If[!sourceFourierInitialDomainQ[convergence,native["Conditions"]],Return[None]];
  rules=Join[native["RestoreRules"],causalRules];
  value=ibpSourceAnalyticExpression[peeled["Expression"],rules];
  If[FailureQ[value],Return[value]];
  convergence=ibpSourceAnalyticCondition[convergence/.Implies[a_,b_]:>(!a||b),rules];
  If[FailureQ[convergence],Return[convergence]];
  continuation={"EulerFibresWithIndependentOriginalCausalObjectsAtFiniteWidths"};
  If[remaining==={},Return[<|"Expression"->ConditionalExpression[value,convergence],
    "AnalyticContinuation"->continuation|>]];
  positions=Select[Range[Length[variables]],MemberQ[remaining,variables[[#]]]&];
  updated=properties;
  If[KeyExistsQ[updated,"CoordinateDefinitions"],updated=Append[updated,
    "CoordinateDefinitions"->Select[updated["CoordinateDefinitions"],MemberQ[remaining,First[#]]&]]];
  If[KeyExistsQ[updated,"VariableDimensions"],updated=Append[updated,
    "VariableDimensions"->updated["VariableDimensions"][[positions]]]];
  updated=Join[updated,<|"ConvergenceConditions"->
      Append[Lookup[updated,"ConvergenceConditions",{}],convergence],
    "AnalyticContinuation"->Flatten[{Lookup[updated,"AnalyticContinuation",{}],continuation}]|>];
  <|"Expression"->IRDeclaredIntegral[remaining,peeled["Domains"]/.rules,value,updated],
    "AnalyticContinuation"->continuation|>
 ];
