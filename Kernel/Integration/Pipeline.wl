(* Explicit mathematical chains. Contracts are defined by the operation's
   implementation module; this executor knows no individual algorithm or representation. *)
ClearAll[integralPipelineRun,
  integralPipelineApply];
integralPipelineApply[operation_,input_,arguments_List,_Association] := Apply[operation,Prepend[arguments,input]];
integralPipelineRun[input_,steps_List,context_Association] := integralWithEvaluationScope[Module[
  {current=input,result,operation},
  Do[
    operation=steps[[i,1]];
    result=integralPipelineApply[operation,current,steps[[i,2]],context];
    If[FailureQ[result] || result===$Failed || result===$Aborted,
      Return[Failure["IntegralPipelineStageFailed",<|"StepIndex"->i,"Operation"->operation,
        "Cause"->result,"LastValidResult"->current,
        "ExecutedOperations"->Take[steps[[All,1]],i-1]|>],Module]];
    current=result,{i,Length[steps]}];
  current
]];
