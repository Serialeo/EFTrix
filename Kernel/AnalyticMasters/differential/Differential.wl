(* Cut integrals of positive order and Riesz cut integrals, evaluated in the
   analytic process when a symbolic parameter chart requests them. *)

(* A cut of order r is (-1)^(r-1) delta^(r-1)/(r-1)!.
   Its pairing is therefore a positive mass-squared derivative of the
   ordinary cut measure. Differentiate the FULL measure, including the
   theta factors, before specializing the virtualities. Mathematica performs
   the derivatives, simplification, and remaining integrations. *)
differentialCutIntegral[evaluate_] := Module[{kernel,conditions,derivativeVariables,value,auxiliary,limitConditions},
  conditions = request["Conditions"];
  derivativeVariables = MapThread[List, {request["Virtualities"], request["CutOrders"]}];
  kernel = executionLogSpan["CutDerivatives",<||>,
    D[request["Expression"], Evaluate[Sequence @@ derivativeVariables]] /
      Times @@ (Factorial /@ request["CutOrders"])];
  (* Canonical polynomial factors and branch refinement are sufficient for
     the structural routes. A global search over equivalent expressions
     needlessly repeats the same angular algebra for every master. *)
  kernel = executionLogSpan["CutKernelSimplification",<||>,Refine[Factor[kernel /.
    Thread[request["Virtualities"] -> request["MassesSquared"]]], conditions]];
  If[! completeQ[kernel], Return[None]];
  value = scalarSupportIntegral[kernel, request["Coordinates"], request["Domains"],
    integralRealConditions[conditions],evaluate];
  If[value===None || FailureQ[value],Return[value]];
  (* The causal boundary is a distributional limit of the completed integral.
     It does not commute with a pending integration, so a remainder leaves
     this master value incomplete before any limit is taken. *)
  If[!completeQ[value],Return[None]];
  auxiliary=Lookup[request,"AuxiliaryLimits",{}];
  Do[limitConditions=And@@Select[If[Head[conditions]===And,List@@conditions,{conditions}],FreeQ[#,First[rule]]&];
    value=Limit[value,rule,Direction->"FromAbove",Assumptions->limitConditions];
    If[value===$Failed || value===$Aborted,Return[Failure["CausalBoundaryLimitFailed",<||>],Module]];
    If[!completeQ[value] || !FreeQ[value,_Limit|First[rule]],Return[None,Module]],{rule,auxiliary}];
  request["CutNormalization"] value
];

(* The input is the original future-cone integral in an open convergence
   domain. Specializing its normalized powers produces cut distributions,
   including their threshold continuation, rather than powers of delta.
   Only auxiliary cone exponents are specialized; physical regulators and D
   stay general. Do not specialize a conditional result unless its initial
   domain was actually established by the supplied integration conditions. *)
differentialRieszCutIntegral[evaluate_] := Module[{value, conditions, auxiliaries},
  conditions = request["Conditions"];
  value = analyticIntegrate[request["Expression"], request["Coordinates"],
    request["Domains"], conditions,evaluate];
  If[value === None || FailureQ[value], Return[value]];
  value = analyticReducePiecewise[value,conditions];
  If[!completeQ[value],Return[None]];
  If[Head[value] === ConditionalExpression,
    If[! TrueQ[FullSimplify[value[[2]], Assumptions -> conditions]], Return[None]];
    value = value[[1]]];
  value = FullSimplify[FunctionExpand[value, conditions], Assumptions -> conditions];
  auxiliaries = First /@ request["Specializations"];
  Do[
    value = Limit[value, specialization,
      Assumptions -> request["ContinuationConditions"]];
    If[!FreeQ[value,_Integrate|_Sum|Inactive[Integrate]|Inactive[Sum]],
      value=With[{pending=value},evaluate[Inactivate[pending,Integrate|Sum],request["ContinuationConditions"]]]];
    If[FailureQ[value],Return[value,Module]];
    If[! completeQ[value] || ! FreeQ[value, _Limit], Return[None, Module]],
    {specialization, request["Specializations"]}];
  If[! FreeQ[value, Alternatives @@ auxiliaries], Return[None]];
  ConditionalExpression[FullSimplify[FunctionExpand[request["Prefactor"] value,
      request["ContinuationConditions"]],
    Assumptions -> request["ContinuationConditions"]], request["ContinuationConditions"]]
];
