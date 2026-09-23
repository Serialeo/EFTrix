(* Explicit public mathematical entry points. Automatic reduction authors do
   not implement these task/representation and final-result adapters. *)
ClearAll[EvaluateZeroVariableIntegral,EvaluateDomainScalingIntegral,domainScalingLinearity];

EvaluateZeroVariableIntegral[task_IntegralTaskIR] := Module[{valid,input,prepared},
  valid=ValidateIntegralTaskIR[task];If[FailureQ[valid],Return[valid]];
  input=integralTaskMathematicalInput[task,bareEvaluationSourceBinding[task]];
  prepared=zeroVariableIntegralAdmission[input];If[FailureQ[prepared],Return[prepared]];
  integralReductionFinish[zeroVariableIntegralEvaluation[prepared],BareIntegralEvaluationIR,<||>,
    integralReductionOrigin[input],"ZeroVariable"]
];
EvaluateZeroVariableIntegral[___] := bareEvaluationFailure["ExplicitIntegralTaskRequired"];
integralPipelineContract[EvaluateZeroVariableIntegral] = {{IntegralTaskIR},BareIntegralEvaluationIR,0};

domainScalingLinearity[input_Association,actions:{__Association}] := Module[{prepared},
  prepared=domainScalingLinearityAdmission[input,actions];If[FailureQ[prepared],Return[prepared]];
  integralReductionFinish[domainScalingEvaluateSource[prepared],BareIntegralEvaluationIR,<||>,
    integralReductionOrigin[input],"DomainScaling"]
];
EvaluateDomainScalingIntegral[task_IntegralTaskIR,actions:(_Association|{__Association})] := Module[{valid},
  valid=ValidateIntegralTaskIR[task];If[FailureQ[valid],Return[valid]];
  domainScalingLinearity[integralTaskMathematicalInput[task,bareEvaluationSourceBinding[task]],
    If[AssociationQ[actions],{actions},actions]]
];
EvaluateDomainScalingIntegral[___] := homogeneousScalingFailure["IntegralTaskAndExplicitScalingActionRequired"];
integralPipelineContract[EvaluateDomainScalingIntegral] = {{IntegralTaskIR,Association},BareIntegralEvaluationIR,1};
integralPipelineApply[EvaluateDomainScalingIntegral,input_Association,{actions:(_Association|{__Association})},_Association] :=
  domainScalingLinearity[input,If[AssociationQ[actions],{actions},actions]];
