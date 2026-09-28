(* Explicit mathematical chains. Contracts are defined by the operation's
   implementation module; this executor knows no individual algorithm or IR. *)
ClearAll[integralPipelineContract,integralPipelineContracts,integralPipelineRun,
  integralPipelineApply,RunIntegralPipeline];
integralPipelineContract[_] := Missing["UnsupportedIntegralOperation"];
integralPipelineContract[operation_,_,_List] := integralPipelineContract[operation];

integralPipelineContracts[inputHead_,steps_List] := Module[
  {expected=inputHead,contracts,contract,operation,arguments},
  If[steps==={},Return[Failure["NonemptyIntegralPipelineStepsRequired",<||>]]];
  contracts=Table[
    If[!MatchQ[steps[[i]],IntegralPipelineStep[_Symbol,_List]],
      Return[Failure["InvalidIntegralPipelineStep",<|"StepIndex"->i|>],Module]];
    {operation,arguments}=List@@steps[[i]];
    contract=integralPipelineContract[operation,expected,arguments];
    If[MissingQ[contract],Return[Failure["UnsupportedIntegralPipelineOperation",
      <|"StepIndex"->i,"Operation"->operation|>],Module]];
    If[!MatchQ[contract,{{__Symbol},_Symbol,_Integer}] || contract[[3]]<0,
      Return[Failure["InvalidIntegralOperationContract",<|"Operation"->operation|>],Module]];
    If[!MemberQ[contract[[1]],expected] || Length[arguments]=!=contract[[3]],
      Return[Failure["IntegralPipelineStageContractMismatch",<|"StepIndex"->i,
        "Operation"->operation,"InputHead"->expected,"Contract"->contract|>],Module]];
    expected=contract[[2]];contract,{i,Length[steps]}];
  contracts
];

integralPipelineApply[operation_,input_,arguments_List,_Association] := Apply[operation,Prepend[arguments,input]];
integralPipelineRun[input_,steps_List,context_Association] := integralWithEvaluationScope[Module[
  {current=input,result,operation},
  Do[
    operation=steps[[i,1]];
    result=integralPipelineApply[operation,current,steps[[i,2]],context];
    If[!FreeQ[result,_Failure|$Failed|$Aborted],
      Return[Failure["IntegralPipelineStageFailed",<|"StepIndex"->i,"Operation"->operation,
        "Cause"->result,"LastValidResult"->current,
        "ExecutedOperations"->Take[steps[[All,1]],i-1]|>],Module]];
    current=result,{i,Length[steps]}];
  current
]];

(* Explicitly supplied steps are user input: their operation contracts are
   checked against the input head before execution. *)
RunIntegralPipeline[input_,steps_List,context_Association:<||>] := Module[{contracts,prepared},
  contracts=integralPipelineContracts[Head[input],steps];
  If[FailureQ[contracts],Return[contracts]];
  prepared=integralPrepareContext[context];If[FailureQ[prepared],Return[prepared]];
  integralPipelineRun[input,steps,prepared]
];
RunIntegralPipeline[___] := Failure["InputAndExplicitPipelineStepsRequired",<||>];
