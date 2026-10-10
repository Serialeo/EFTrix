(* Outer integration of a grouped outer integral of 05 (stage 06). The
   integral has no vector binder or constraint left; its scalar integrals
   are integrated by Kernel/Mathematics/OuterIntegrals under the facts of its
   declared parameters, its assumptions and the conditions of its analytic
   context, with the master functions it refers to (Functions), their
   identities (FunctionIdentities) and the ordered limits of the request
   (OrderedLimits) for an expansion under the integral. The value is the
   meromorphic continuation from the convergence domain the integrations
   state, with any truncation stated in its branch conventions; a part no
   form accepts stays an integral. The functions stay declared at the
   stage. *)
ClearAll[outerIntegrationFacts,outerVectorComponents,outerIntegrationPrepare,outerIntegrationEvaluate];

DefineIntegralReduction["OuterIntegration",<|
  "Input"->"OuterIntegration",
  "Prepare"->outerIntegrationPrepare,
  "Evaluate"->outerIntegrationEvaluate|>];

(* The facts include the positive time component of every declared future
   direction in the realization whose time direction their sum fixes. *)
outerIntegrationFacts[integral_Association,context_Association] := integral["Assumptions"] &&
  And@@KeyValueMap[Element[#1,#2["Domain"]] && And@@Lookup[#2,"Assumptions",{}]&,integral["Parameters"]] &&
  And@@Lookup[context,"Conditions",{}] &&
  And@@Flatten[{Indexed[#,1]>0,Indexed[#,{1}]>0}&/@Lookup[Lookup[integral,"Geometry",<||>],"FutureDirections",{}]];

(* A component of a linear combination of declared vectors is the
   combination of their components. *)
outerVectorComponents[expression_,vectors_List] := If[vectors==={},expression,
  expression/.Indexed[e_,i_]/;!MemberQ[vectors,e] && !FreeQ[e,Alternatives@@vectors] &&
      PolynomialQ[e,vectors] && Max[Total/@Keys[CoefficientRules[e,vectors]]]===1 &&
      Expand[e/.Thread[vectors->0]]===0:>
    Total[(Coefficient[Expand[e],#] Indexed[#,i])&/@vectors]];

outerIntegrationPrepare[data_?(RecordQ["OuterIntegration"]),_Association] := With[{integral=data["OuterIntegral"]},
  If[integral["Integration"]["Variables"]==={} && integral["Constraints"]==={} &&
      !FreeQ[integral["Expression"],ScalarIntegral[_,{{_,_}..},_,_]],data,None]];

outerIntegrationEvaluate[data_?(RecordQ["OuterIntegration"])] := Module[{integral=data["OuterIntegral"],result,continuation},
  result=outerIntegrateExpression[outerVectorComponents[integral["Expression"],
      Keys[Lookup[Lookup[integral,"Geometry",<||>],"Vectors",<||>]]],outerIntegrationFacts[integral,data["AnalyticContext"]],
    Lookup[integral,"Functions",<||>],Lookup[integral,"FunctionIdentities",<||>],Lookup[integral,"OrderedLimits",{}]];
  integral=KeyDrop[integral,{"Functions","FunctionIdentities","OrderedLimits"}];
  If[result["Expression"]===integral["Expression"],Return[IntegralReductionRemainder[integral]]];
  continuation=<|"BranchConventions"->Join[{<|"Definition"->"MeromorphicContinuationOfTheOuterIntegrals",
    "ConvergenceDomain"->And@@result["Conditions"]|>},result["Truncation"]]|>;
  If[result["Complete"],IntegralReductionValue[result["Expression"],continuation],
    IntegralReductionRemainder[Append[integral,"Expression"->result["Expression"]],continuation]]
];
