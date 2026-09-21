(* Explicit mathematical operations shared by single-input and collection
   execution. Contracts check the whole declared chain before evaluation;
   each operation owns its mathematical admission and never triggers fallback. *)
ClearAll[integralPipelineContract,integralPipelineContracts,integralPipelineRun,
  integralPipelineApply,RunIntegralPipeline,evaluateAdmittedSingleCutLaplace,
  evaluateAdmittedNullEikonalLoop,reduceAdmittedTransverseFourier];

integralPipelineContract[operation_] := Switch[operation,
  BuildPhaseSpaceParameterization,{{IntegralTaskIR},PhaseSpaceParameterizationIR,1},
  BuildCoupledTransverseRepresentation,{{IntegralTaskIR},CoupledTransverseRepresentationIR,0},
  ReduceTransverseFourier,{{PhaseSpaceParameterizationIR},TransverseFourierReductionIR,0},
  ReduceRadialBessel,{{TransverseFourierReductionIR},RadialBesselReductionIR,0},
  BuildScalarEndpointParameterization,{{RadialBesselReductionIR},ScalarEndpointParameterizationIR,1},
  BuildIBPFamilyProjection,{{IntegralTaskIR},IBPFamilyProjectionIR,0},
  EvaluateOneLoopNullScaleIntegral|EvaluateNullPlaneScalingIntegral,
    {{IntegralTaskIR},BareIntegralEvaluationIR,0},
  EvaluateZeroVariableIntegral,{{IntegralTaskIR,Association},BareIntegralEvaluationIR,0},
  EvaluateDomainScalingIntegral,{{IntegralTaskIR,Association},BareIntegralEvaluationIR,1},
  BuildLightConeScalarKernel,{{IntegralTaskIR,Association},LightConeScalarKernelIR,1},
  IntegrateNullEikonalLoop,{{LightConeScalarKernelIR},LoopIntegratedCutKernelIR,0},
  EvaluateSingleCutLaplaceIntegral,{{LightConeScalarKernelIR,LoopIntegratedCutKernelIR},BareIntegralEvaluationIR,1},
  prepareTwoCutLaplaceSource,{{LightConeScalarKernelIR},TwoCutLaplaceSourceIR,1},
  evaluateTwoCutLaplaceSources,{{List},BareIntegralEvaluationIR,0},
  EvaluateScalarEndpointIntegrals,{{List},BareIntegralEvaluationIR,1},
  evaluateAdmittedSingleCutLaplace,{{SingleCutLaplaceSourceIR},BareIntegralEvaluationIR,0},
  evaluateAdmittedNullEikonalLoop,{{NullEikonalLoopSourceIR},LoopIntegratedCutKernelIR,0},
  domainScalingEvaluateTerms,{{DomainScalingSourceIR},BareIntegralEvaluationIR,0},
  reduceAdmittedTransverseFourier,{{TransverseFourierSourceIR},TransverseFourierReductionIR,0},
  _,Missing["UnsupportedIntegralOperation"]
];

integralPipelineContracts[inputHead_,steps_List] := Module[
  {expected=inputHead,contracts={},contract,operation,arguments},
  If[steps==={},Return[Failure["NonemptyIntegralPipelineStepsRequired",<||>]]];
  Do[
    If[!MatchQ[steps[[i]],IntegralPipelineStep[_Symbol,_List]],
      Return[Failure["InvalidIntegralPipelineStep",<|"StepIndex"->i|>],Module]];
    {operation,arguments}=List@@steps[[i]];
    contract=integralPipelineContract[operation];
    If[MissingQ[contract],Return[Failure["UnsupportedIntegralPipelineOperation",
      <|"StepIndex"->i,"Operation"->operation|>],Module]];
    If[!MemberQ[contract[[1]],expected] || Length[arguments]=!=contract[[3]],
      Return[Failure["IntegralPipelineStageContractMismatch",<|"StepIndex"->i,
        "Operation"->operation,"InputHead"->expected,"Contract"->contract|>],Module]];
    AppendTo[contracts,contract];expected=contract[[2]],{i,Length[steps]}];
  contracts
];

(* Collection callers already validated their current task and own its content
   binding. The private coordinate constructor consumes those exact inputs. *)
integralPipelineApply[BuildLightConeScalarKernel,input_Association,args_List] :=
  Module[{data=lightConeScalarKernelData[input,First[args]]},
    If[FailureQ[data],data,LightConeScalarKernelIR[input["SourceBinding"]["ID"],data]]];
integralPipelineApply[EvaluateZeroVariableIntegral,input_Association,{}] := zeroVariableIntegralEvaluation[input];
integralPipelineApply[EvaluateDomainScalingIntegral,input_Association,{action_Association}] := domainScalingEvaluation[input,action];
integralPipelineApply[EvaluateDomainScalingIntegral,input_Association,{actions_List}] := domainScalingLinearity[input,actions];
integralPipelineApply[operation_,input_,arguments_List] := Apply[operation,Prepend[arguments,input]];

evaluateAdmittedSingleCutLaplace[SingleCutLaplaceSourceIR[_,data_Association]] :=
  singleCutLaplaceEvaluateAdmitted[data];
evaluateAdmittedNullEikonalLoop[NullEikonalLoopSourceIR[_,data_Association]] :=
  nullEikonalLoopEvaluateAdmitted[data];
reduceAdmittedTransverseFourier[TransverseFourierSourceIR[id_,data_Association]] := Module[{result},
  result=transverseFourierData[data];
  If[FailureQ[result],result,TransverseFourierReductionIR[{id,"TransverseAngularFourier"},result]]
];

integralPipelineRun[input_,steps_List,contracts_List] := Module[
  {current=input,result,executed={},operation},
  Do[
    operation=steps[[i,1]];
    result=integralPipelineApply[operation,current,steps[[i,2]]];
    If[!FreeQ[result,_Failure|$Failed|$Aborted] || Head[result]=!=contracts[[i,2]],
      Return[Failure["IntegralPipelineStageFailed",<|"StepIndex"->i,"Operation"->operation,
        "Cause"->result,"LastValidResult"->current,"ExecutedOperations"->executed|>],Module]];
    current=result;AppendTo[executed,operation],{i,Length[steps]}];
  current
];

RunIntegralPipeline[input:(_IntegralTaskIR|_PhaseSpaceParameterizationIR|
    _TransverseFourierReductionIR|_RadialBesselReductionIR|_LightConeScalarKernelIR|
    _LoopIntegratedCutKernelIR|_List),steps_List] := Module[{contracts},
  contracts=integralPipelineContracts[Head[input],steps];
  If[FailureQ[contracts],contracts,integralPipelineRun[input,steps,contracts]]
];
RunIntegralPipeline[___] := Failure["InputAndExplicitPipelineStepsRequired",<||>];
