(* Outer integration of a grouped outer integral of 05 (stage 06). The
   integral has no vector binder or constraint left; its scalar integrals
   are integrated by Kernel/Mathematics/OuterIntegrals under the facts of its
   declared parameters, its assumptions and the conditions of its analytic
   context. The value is the meromorphic continuation from the convergence
   domain the integrations state; a part no form accepts stays an integral. *)
ClearAll[OuterIntegration,outerIntegrationFacts,outerIntegrationPrepare,outerIntegrationEvaluate];

DefineIntegralReduction["OuterIntegration",<|
  "Input"->OuterIntegration,
  "Prepare"->outerIntegrationPrepare,
  "Evaluate"->outerIntegrationEvaluate|>];

outerIntegrationFacts[integral_Association,context_Association] := integral["Assumptions"] &&
  And@@KeyValueMap[Element[#1,#2["Domain"]] && And@@Lookup[#2,"Assumptions",{}]&,integral["Parameters"]] &&
  And@@Lookup[context,"Conditions",{}];

outerIntegrationPrepare[OuterIntegration[data_Association],_Association] := With[{integral=data["Integral"]},
  If[integral["Integration"]["Variables"]==={} && integral["Constraints"]==={} &&
      !FreeQ[integral["Expression"],ScalarIntegral[_,{{_,_}..},_,_]],data,None]];

outerIntegrationEvaluate[data_Association] := Module[{integral=data["Integral"],result,continuation},
  result=outerIntegrateExpression[integral["Expression"],outerIntegrationFacts[integral,data["AnalyticContext"]]];
  If[result["Expression"]===integral["Expression"],Return[IntegralReductionRemainder[integral]]];
  continuation=<|"BranchConventions"->{<|"Definition"->"MeromorphicContinuationOfTheOuterIntegrals",
    "ConvergenceDomain"->And@@result["Conditions"]|>}|>;
  If[result["Complete"],IntegralReductionValue[result["Expression"],continuation],
    IntegralReductionRemainder[Append[integral,"Expression"->result["Expression"]],continuation]]
];
