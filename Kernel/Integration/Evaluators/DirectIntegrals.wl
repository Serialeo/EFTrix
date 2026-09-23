(* Explicit public mathematical entry points. Automatic reduction authors do
   not implement these task/representation and final-result adapters. *)
ClearAll[EvaluateZeroVariableIntegral];

EvaluateZeroVariableIntegral[task_IntegralTaskIR] := Module[{valid,input,prepared},
  valid=ValidateIntegralTaskIR[task];If[FailureQ[valid],Return[valid]];
  input=integralTaskMathematicalInput[task,bareEvaluationSourceBinding[task]];
  prepared=zeroVariableIntegralAdmission[input];
  If[prepared===None,Return[bareEvaluationFailure["ZeroVariableIntegralRequired"]]];
  integralReductionFinish[zeroVariableIntegralEvaluation[prepared],BareIntegralEvaluationIR,<||>,
    integralReductionOrigin[input],"ZeroVariable"]
];
EvaluateZeroVariableIntegral[___] := bareEvaluationFailure["ExplicitIntegralTaskRequired"];
integralPipelineContract[EvaluateZeroVariableIntegral] = {{IntegralTaskIR},BareIntegralEvaluationIR,0};
