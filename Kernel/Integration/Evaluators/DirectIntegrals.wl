(* Explicit public mathematical entry points. Automatic reduction authors do
   not implement these task/representation and final-result adapters. *)
ClearAll[EvaluateSingleCutLaplaceIntegral,EvaluateZeroVariableIntegral,IntegrateNullEikonalLoop,
  ReduceRadialBessel,
  EvaluateDomainScalingIntegral,domainScalingLinearity,scalarEndpointEvaluateSources,
  EvaluateScalarEndpointIntegrals,EvaluateTwoCutUnitEndpointLaplaceIntegral];

EvaluateSingleCutLaplaceIntegral[source_,requirements_Association] := Module[{prepared,context},
  context=cutLaplaceContext[source,requirements];If[FailureQ[context],Return[context]];
  prepared=singleCutLaplaceAdmission[context];If[FailureQ[prepared],Return[prepared]];
  integralReductionFinish[singleCutLaplaceEvaluateAdmitted[prepared],BareIntegralEvaluationIR,<||>,
    integralReductionOrigin[CutLaplaceContextIR[context]],"SingleCutLaplace"]
];
EvaluateSingleCutLaplaceIntegral[___] := laplaceFourierFailure["ScalarCutKernelAndSquaredDistanceRequired"];
integralPipelineContract[EvaluateSingleCutLaplaceIntegral] = {{LightConeScalarKernelIR,LoopIntegratedCutKernelIR},BareIntegralEvaluationIR,1};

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

IntegrateNullEikonalLoop[source_LightConeScalarKernelIR] := Module[{admission,valid},
  valid=ValidateLightConeScalarKernelIR[source];If[FailureQ[valid],Return[valid]];
  admission=nullEikonalLoopAdmission[source[[2]]];
  If[FailureQ[admission],admission,integralReductionFinish[nullEikonalLoopEvaluateAdmitted[admission],
    LoopIntegratedCutKernelIR,<||>,integralReductionOrigin[source],"NullEikonalEuler"]]
];
IntegrateNullEikonalLoop[___] :=
  nullEulerFailure["CurrentLightConeScalarKernelRequired"];

ReduceRadialBessel[source_TransverseFourierReductionIR] := Module[{prepared=radialBesselAdmission[source]},
  If[FailureQ[prepared],prepared,integralReductionFinish[radialBesselEvaluateAdmitted[prepared],
    RadialBesselReductionIR,<||>,integralReductionOrigin[source],"RadialBessel"]]
];

ReduceRadialBessel[source_] := radialBesselFailure[
  "InvalidRadialBesselReductionInput",
  <|"Source" -> HoldForm[source]|>
];

integralPipelineContract[IntegrateNullEikonalLoop] = {{LightConeScalarKernelIR},LoopIntegratedCutKernelIR,0};
integralPipelineContract[ReduceRadialBessel] = {{TransverseFourierReductionIR},RadialBesselReductionIR,0};
scalarEndpointEvaluateSources[sources_List,requirements_Association,context_Association,target_Symbol] := Module[{prepared},
  prepared=scalarEndpointPrepareCollection[sources,requirements];
  If[FailureQ[prepared],prepared,integralEvaluateMethod[prepared,target,context]]
];
EvaluateScalarEndpointIntegrals[sources_List,requirements_Association] :=
  scalarEndpointEvaluateSources[sources,requirements,<||>,BareIntegralEvaluationIR];
EvaluateScalarEndpointIntegrals[_,_] := scalarMomentFailure["InvalidScalarEndpointIntegralInput"];
integralPipelineContract[EvaluateScalarEndpointIntegrals] = {{List},BareIntegralEvaluationIR,1};
integralPipelineApply[EvaluateScalarEndpointIntegrals,sources_List,{requirements_Association},context_Association] :=
  scalarEndpointEvaluateSources[sources,requirements,context,BareIntegralEvaluationIR];
integralPipelineContract[integralEvaluateScalarEndpointCollection,List,{_Association,target_Symbol}] := {{List},target,2};
integralPipelineApply[integralEvaluateScalarEndpointCollection,sources_List,
    {requirements_Association,target_Symbol},context_Association] :=
  scalarEndpointEvaluateSources[sources,requirements,context,target];
scalarEndpointPreparedKey[ScalarEndpointParameterizationIR[_,data_Association]] := data["CalculationTarget"];
scalarEndpointPreparedSources[ScalarEndpointParameterizationIR[_,data_Association]] := {data["SourceBinding"]};

EvaluateTwoCutUnitEndpointLaplaceIntegral[sources_List,requirements_Association] := Module[
  {context,laplace,plans,plan,definition=$integralReductionModules["TwoCutLaplace"]},
  If[sources==={} || !AllTrue[sources,MatchQ[#,_LightConeScalarKernelIR]&],
    Return[twoBodyAngleFailure["NonemptyCurrentScalarCutSourceListRequired"]]];
  context=integralPrepareContext[requirements];If[FailureQ[context],Return[context]];
  plans=Table[
    laplace=cutLaplaceContext[source,KeyTake[context,{"SquaredDistance"}]];
    If[FailureQ[laplace],Return[laplace,Module]];
    laplace=CutLaplaceContextIR[laplace];
    plan=integralModuleAdmission["TwoCutLaplace"][laplace,context,integralReductionOrigin[laplace],BareIntegralEvaluationIR];
    If[FailureQ[plan],Return[plan,Module]];
    If[integralAdmissionNotApplicableQ[plan],Return[Failure["IntegrationMethodUnavailable",
      integralAdmissionNotApplicableData[plan]],Module]];
    plan,{source,sources}];
  integralPipelineApply[integralExecuteReductionGroup,Lookup[plans,"Input"],
    {definition["Evaluate"],BareIntegralEvaluationIR},context]
];
EvaluateTwoCutUnitEndpointLaplaceIntegral[___] := twoBodyAngleFailure["ScalarSourceListAndSquaredDistanceRequired"];
