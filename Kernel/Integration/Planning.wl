(* Mathematical admission precedes execution. Coordinate counts only constrain
   an operation's arity. No evaluator is called to discover a route. Exact
   coordinate constructions and admissions are retained for execution once;
   later integration/convergence failures never select another operation. *)
ClearAll[integralCollectionPreparation,integralSourcePreparation,integralAdmissionGroupKey,
  integralScalingActions,integralLaplacePreparation,integralFourierPreparation,
  integralAutomaticPhaseSpaceCharts];

integralScalingActions[context_Association] := Module[{frame,basis,actions},
  actions={<|"Kind"->"Dilation"|>};
  If[!KeyExistsQ[context,"LightConeFrame"],Return[actions]];
  frame=context["LightConeFrame"];basis=phaseSpaceLightConeBasisData[frame];
  If[FailureQ[basis],Return[basis]];
  Join[actions,{
    <|"Kind"->"NullPlaneBoost","Basis"->frame|>,
    <|"Kind"->"NullAnisotropicScaling","Basis"->frame,"FixedDirection"->basis["ProjectionDirection"]|>,
    <|"Kind"->"NullAnisotropicScaling","Basis"->frame,"FixedDirection"->basis["ConjugateDirection"]|>}]
];

integralLaplacePreparation[input_Association,context_Association] := Module[
  {data,source,requirements,admission,laplace,character,basis},
  If[!KeyExistsQ[context,"LightConeFrame"],
    Return[Failure["DeclaredLightConeFrameRequired",<||>]]];
  basis=phaseSpaceLightConeBasisData[context["LightConeFrame"]];If[FailureQ[basis],Return[basis]];
  data=lightConeScalarKernelData[input,context["LightConeFrame"]];If[FailureQ[data],Return[data]];
  source=LightConeScalarKernelIR[input["SourceBinding"]["ID"],data];
  requirements=KeyTake[context,{"SquaredDistance"}];
  laplace=cutLaplaceContext[source,requirements];If[FailureQ[laplace],Return[laplace]];
  Which[
    data["CutCount"]===1 && data["LoopCount"]===0,
      admission=singleCutLaplaceAdmission[source,requirements];If[FailureQ[admission],Return[admission]];
      <|"Input"->SingleCutLaplaceSourceIR[source[[1]],admission],
        "Steps"->{IntegralPipelineStep[evaluateAdmittedSingleCutLaplace,{}]},"Reduction"->None|>,
    data["CutCount"]===1 && data["LoopCount"]===1,
      character=singleCutLaplaceCharacter[laplace];If[FailureQ[character],Return[character]];
      admission=nullEikonalLoopAdmission[source];If[FailureQ[admission],Return[admission]];
      <|"Input"->NullEikonalLoopSourceIR[source[[1]],admission],
        "Steps"->{IntegralPipelineStep[evaluateAdmittedNullEikonalLoop,{}],
          IntegralPipelineStep[EvaluateSingleCutLaplaceIntegral,{requirements}]},"Reduction"->None|>,
    data["CutCount"]===2 && data["LoopCount"]===0,
      admission=prepareTwoCutLaplaceSource[source,requirements];If[FailureQ[admission],Return[admission]];
      (* This admits the common summation domain, not each separate integral.
         The complete grouped density owns the subsequent endpoint admission. *)
      <|"Input"->admission,"Steps"->{},
        "Reduction"->IntegralPipelineStep[evaluateTwoCutLaplaceSources,{}]|>,
    True,Failure["CutLaplaceCoordinateArityUnsupported",<||>]
  ]
];

(* A chart scale is a coordinate convention, not a new physical scale. Select
   the first declared, independent positive mass scale; any such choice gives
   the same bijection of the positive ray. No scale or branch is invented. *)
integralAutomaticPhaseSpaceCharts[task_IntegralTaskIR] := Module[
  {records,variables,plus,scales,scale,parameters,charts,proof},
  records=task[[2,"Integration","Variables"]];variables=Lookup[records,"Variable"];
  plus=Select[records,#["Role"]==="Plus"&];
  If[plus==={} || !AllTrue[records,MemberQ[{"Plus","Transverse"},#["Role"]]&],
    Return[Failure["PurePositivePhaseSpaceChartRequired",<||>]]];
  parameters=Table[Unique["phaseSpaceParameter$"],{Length[plus]}];
  scales=DeleteDuplicates@Cases[task[[2,"Parameters"]],p_IRScalarParameter:>p,Infinity];
  scale=SelectFirst[scales,Function[p,
    If[FailureQ[ValidateIRScalarParameter[p]],False,
      proof=positiveScalarMobiusChartData[
        <|"Variable"->First[plus]["Variable"],"Parameter"->First[parameters],"Scale"->p|>,
        variables,parameters];!FailureQ[proof]]],None];
  If[scale===None,Return[Failure["DeclaredPositiveCoordinateScaleUnavailable",<||>]]];
  MapThread[<|"Variable"->#1,"Parameter"->#2,"Scale"->scale|>&,
    {Lookup[plus,"Variable"],parameters}]
];

integralFourierPreparation[task_IntegralTaskIR,context_Association,endpoint_Symbol] := Module[
  {charts,source,admission,radial,scalars,positions,distance,radius,conditions,analyticContext},
  If[task[[2,"Cut","ConstraintReduction","ResidualConstraints"]]=!={},
    Return[Failure["ResolvedFourierSourceDomainRequired",<||>]]];
  charts=integralAutomaticPhaseSpaceCharts[task];If[FailureQ[charts],Return[charts]];
  source=BuildPhaseSpaceParameterization[task,charts];If[FailureQ[source],Return[source]];
  admission=transverseFourierAdmission[source];If[FailureQ[admission],Return[admission]];
  radial=Lookup[Select[admission["Variables"],#["Role"]==="Radial"&],"Variable"];
  scalars=Select[admission["Variables"],#["Role"]==="ScalarParameter"&];
  If[Length[radial]=!=1 || Length[scalars]=!=1 ||
      !FreeQ[{admission["SupportFactors"],admission["RegulatorFactors"]},First[radial]],
    Return[Failure["SingleScalarEndpointWithRadialIndependentSupportRequired",<||>]]];
  positions=DeleteDuplicates[#["PhaseData"]["Position"]&/@admission["TermAdmissions"]];
  If[Length[positions]=!=1,Return[Failure["PerPositionRadiusGeometryRequired",<||>]]];
  distance=positiveSquaredDistanceData[KeyTake[context,{"SquaredDistance"}],
    And@@source[[2,"ParameterAssumptions"]]];
  If[FailureQ[distance],Return[distance]];
  radius=IRTransverseRadius[First[positions],First[positions][[2]]];
  conditions={radius>0,radius^2==distance["SquaredDistance"],distance["Assumptions"]};
  analyticContext=bareMergeAnalyticContexts[{admission["AnalyticContext"],
    bareAnalyticContext[{}, {radius^2==distance["SquaredDistance"]},conditions,
      {"The transverse radius is the positive Euclidean norm fixed by the declared squared distance."},
      {distance["DistanceParameter"]}]}];
  If[FailureQ[analyticContext],Return[analyticContext]];
  admission=Join[admission,<|"AnalyticContext"->analyticContext,
    "ParameterAssumptions"->Join[admission["ParameterAssumptions"],conditions],
    "Assumptions"->Join[admission["Assumptions"],conditions]|>];
  <|"Input"->TransverseFourierSourceIR[task[[1]],admission],
    "Steps"->{IntegralPipelineStep[reduceAdmittedTransverseFourier,{}],
      IntegralPipelineStep[ReduceRadialBessel,{}],
      IntegralPipelineStep[BuildScalarEndpointParameterization,{endpoint}]},
    "Reduction"->IntegralPipelineStep[EvaluateScalarEndpointIntegrals,{<|"KinematicAssumptions"->{}|>}]|>
];

integralSourcePreparation[task_IntegralTaskIR,input_Association,context_Association,endpoint_Symbol] := Module[
  {admission,actions,causes=<||>},
  If[input["Integration"]["Variables"]==={},
    admission=zeroVariableIntegralExpression[input];
    If[FailureQ[admission],Return[Failure["IntegrationMethodUnavailable",<|"ZeroVariableAdmission"->admission|>]]];
    Return[<|"Input"->input,"Steps"->{IntegralPipelineStep[EvaluateZeroVariableIntegral,{}]},"Reduction"->None|>]];
  actions=integralScalingActions[context];
  admission=If[FailureQ[actions],actions,domainScalingLinearityAdmission[input,actions]];
  If[!FailureQ[admission],Return[<|"Input"->admission,
    "Steps"->{IntegralPipelineStep[domainScalingEvaluateTerms,{}]},"Reduction"->None|>]];
  AssociateTo[causes,"DomainScaling"->admission];
  admission=integralLaplacePreparation[input,context];
  If[!FailureQ[admission],Return[admission]];
  AssociateTo[causes,"CutLaplace"->admission];
  admission=integralFourierPreparation[task,context,endpoint];
  If[!FailureQ[admission],Return[admission]];
  AssociateTo[causes,"TransverseFourier"->admission];
  Failure["IntegrationMethodUnavailable",<|"Admissions"->causes,
    "UnconnectedOperations"->{BuildCoupledTransverseRepresentation,BuildIBPFamilyProjection},
    "MissingCompletion"->"Coupled-transverse and IBP representations have no automatic reduction/master-to-Bare completion contract."|>]
];

integralCollectionPreparation[tasks_List,inputs_List,context_Association] := Module[
  {prepared={},entry,endpoint=Unique["scalarEndpoint$"]},
  If[Complement[Keys[context],{"LightConeFrame","SquaredDistance"}]=!={},
    Return[Failure["UnsupportedIntegrationContext",<|"Fields"->Keys[context]|>]]];
  If[Length[tasks]=!=Length[inputs] || inputs==={},
    Return[Failure["NonemptyMatchedIntegralInputsRequired",<||>]]];
  Do[
    entry=integralSourcePreparation[tasks[[i]],inputs[[i]],context,endpoint];
    If[FailureQ[entry],Return[Failure["IntegralPlanningFailed",<|"SourceIndex"->i,
      "Cause"->entry,"AdmittedSourceIndices"->Range[i-1],"UnprocessedSourceIndices"->Range[i+1,Length[inputs]]|>],Module]];
    AppendTo[prepared,entry],{i,Length[inputs]}];
  prepared
];

(* Admission must determine the full summation key before preparation can be
   split into independent groups. No topology class or observed prefix is a
   completion proof. The Fourier chain preserves CalculationTarget exactly;
   its endpoint reducer's group key is precisely that target. *)
integralAdmissionGroupKey[entry_Association] := Which[
  entry["Steps"]==={},
    integralPipelineGroupKey[entry["Reduction"][[1]],entry["Input"]],
  entry["Reduction"][[1]]===EvaluateScalarEndpointIntegrals &&
      MatchQ[entry["Input"],_TransverseFourierSourceIR],
    entry["Input"][[2,"CalculationTarget"]],
  True,Failure["IntegralSummationMembershipNotAdmitted",<||>]
];

integralPipelinePreparedBinding[ScalarEndpointParameterizationIR[_,data_Association]] := data["SourceBinding"];
integralPipelineGroupKey[EvaluateScalarEndpointIntegrals,ScalarEndpointParameterizationIR[_,data_Association]] :=
  data["CalculationTarget"];
