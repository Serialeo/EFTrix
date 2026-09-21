(* Internal planning from current mathematics. The public Bare request supplies
   geometry and parameter definitions, never algorithm names or route callbacks.
   Shape recognition chooses candidate operations; their exact admission is
   performed by the operations themselves, with no failure-driven fallback. *)
ClearAll[integralCollectionPlan];
integralCollectionPlan[inputs_List,context_Association] := Module[
  {basis,frame,requirements,actions,classes=<||>,shape,steps,units={},realQ,virtualQ},
  If[Complement[Keys[context],{"LightConeFrame","SquaredDistance"}]=!={},
    Return[Failure["UnsupportedIntegrationContext",<|"Fields"->Keys[context]|>]]];
  realQ=AnyTrue[inputs,#["CutCount"]>0&];
  virtualQ=AnyTrue[inputs,#["CutCount"]===0 && #["Integration"]["Variables"]=!={}&];
  If[realQ || (virtualQ && KeyExistsQ[context,"LightConeFrame"]),
    frame=Lookup[context,"LightConeFrame",None];
    basis=phaseSpaceLightConeBasisData[frame];If[FailureQ[basis],Return[basis]]];
  requirements=KeyTake[context,{"SquaredDistance"}];
  actions={<|"Kind"->"Dilation"|>};
  If[virtualQ && KeyExistsQ[context,"LightConeFrame"],actions=Join[actions,{
    <|"Kind"->"NullAnisotropicScaling","Basis"->frame,"FixedDirection"->basis["ProjectionDirection"]|>,
    <|"Kind"->"NullAnisotropicScaling","Basis"->frame,"FixedDirection"->basis["ConjugateDirection"]|>}]];
  Do[
    shape=If[inputs[[i,"Integration","Variables"]]==={},"ZeroVariable",
      {inputs[[i,"CutCount"]],Count[Lookup[inputs[[i,"Integration","Variables"]],"Role"],"Integration"]}];
    If[MatchQ[shape,{0,_Integer}],shape="FullVirtual"];
    If[!MemberQ[{"ZeroVariable","FullVirtual",{1,0},{1,1},{2,0}},shape],
      Return[Failure["IntegrationMethodUnavailable",<|"SourceIndex"->i,"CoordinateShape"->shape|>],Module]];
    AssociateTo[classes,shape->Append[Lookup[classes,Key[shape],{}],i]],{i,Length[inputs]}];
  KeyValueMap[Function[{kind,members},
    steps=Switch[kind,
      "ZeroVariable",{IntegralPipelineStep[EvaluateZeroVariableIntegral,{}]},
      "FullVirtual",{IntegralPipelineStep[EvaluateDomainScalingIntegral,{actions}]},
      {1,0},{IntegralPipelineStep[BuildLightConeScalarKernel,{frame}],
        IntegralPipelineStep[EvaluateSingleCutLaplaceIntegral,{requirements}]},
      {1,1},{IntegralPipelineStep[BuildLightConeScalarKernel,{frame}],
        IntegralPipelineStep[IntegrateNullEikonalLoop,{}],
        IntegralPipelineStep[EvaluateSingleCutLaplaceIntegral,{requirements}]},
      {2,0},{IntegralPipelineStep[BuildLightConeScalarKernel,{frame}],
        IntegralPipelineStep[prepareTwoCutLaplaceSource,{requirements}]}];
    AppendTo[units,If[kind==={2,0},
      IntegralPipelineGroup[members,steps,IntegralPipelineStep[evaluateTwoCutLaplaceSources,{}]],
      IntegralPipelineMap[members,steps]]]
  ],classes];
  IntegralCollectionPlan[units]
];
