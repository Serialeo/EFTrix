(* Shared source, frame and boundary-value context for the supported cut Laplace evaluators. *)
ClearAll[cutLaplaceSourceData,positiveSquaredDistanceData,cutLaplaceContext,
  integralPrepareSquaredDistance,cutLaplaceContextDisposition,cutLaplaceMethodAdmission];

cutLaplaceSourceData[x_LightConeScalarKernelIR] := Module[{v=ValidateLightConeScalarKernelIR[x]},
  If[FailureQ[v],v,x[[2]]]];
cutLaplaceSourceData[x_LoopIntegratedCutKernelIR] := Module[{v=ValidateLoopIntegratedCutKernelIR[x]},
  If[FailureQ[v],v,x[[2]]]];
cutLaplaceSourceData[_] := laplaceFourierFailure["ScalarOrLoopIntegratedCutKernelRequired"];

integralPrepareSquaredDistance[value_] := Module[{bparameter,b2},
  bparameter=ValidateIRScalarParameter[value];
  If[FailureQ[bparameter],Return[bparameter]];
  b2=coefficientDomainToOrdinary[bparameter[[2,"Expression"]]];
  If[bparameter[[2,"MassDimension"]]=!=-2 || bparameter[[2,"Domain"]]=!=Reals,
    Return[laplaceFourierFailure["RealLengthSquaredDeclarationRequired"]]];
  IntegralSquaredDistance[<|"DistanceParameter"->bparameter,"SquaredDistance"->b2|>]
];
integralRegisterContextField["SquaredDistance",integralPrepareSquaredDistance];

positiveSquaredDistanceData[requirements_Association,sourceAssumptions_] := Module[{prepared},
  If[Keys[requirements]=!={"SquaredDistance"},
    Return[laplaceFourierFailure["ExplicitSquaredDistanceRequirementRequired"]]];
  prepared=requirements["SquaredDistance"];
  If[!MatchQ[prepared,_IntegralSquaredDistance],prepared=integralPrepareSquaredDistance[prepared]];
  If[FailureQ[prepared],prepared,positiveSquaredDistanceData[prepared,sourceAssumptions]]
];
positiveSquaredDistanceData[IntegralSquaredDistance[data_Association],sourceAssumptions_] := Module[
  {bparameter=data["DistanceParameter"],b2=data["SquaredDistance"],assumptions},
  assumptions=And[sourceAssumptions,Element[b2,Reals],
    And@@bparameter[[2,"Assumptions"]]];
  If[TrueQ[FullSimplify[assumptions]===False] ||
      !TrueQ[FullSimplify[b2>0,Assumptions->assumptions]],
    Return[laplaceFourierFailure["ConsistentPositiveRegulatorDomainAndDistanceRequired"]]];
  <|"DistanceParameter"->bparameter,"SquaredDistance"->b2,"Assumptions"->assumptions|>
];

cutLaplaceContext[source_,requirements_Association] := Module[
  {data,bparameter,b2,assumptions,dimension,frame,analyticContext,distance},
  data=cutLaplaceSourceData[source];If[FailureQ[data],Return[data]];
  distance=positiveSquaredDistanceData[requirements,data["Assumptions"]];
  If[FailureQ[distance],Return[distance]];
  {bparameter,b2,assumptions}=Lookup[distance,{"DistanceParameter","SquaredDistance","Assumptions"}];
  dimension=coefficientDomainToOrdinary[data["Dimension"]];
  If[MissingQ[dimension],Return[laplaceFourierFailure["ExplicitGenericDimensionRequired"]]];
  frame=data["Frame"][[1,"Basis"]];
  If[Length[data["Positions"]]=!=1 ||
      data["SupportFactors"]=!={},
    Return[laplaceFourierFailure["OneTransversePositionAndUnboundedPositiveCutDomainRequired"]]];
  analyticContext=bareMergeAnalyticContexts[{data["AnalyticContext"],bareAnalyticContext[{},
      {IRScalarProduct[frame["MomentumSpace"],First[data["Positions"]],First[data["Positions"]]]==-IRScalar[b2]},
      {assumptions,b2>0},
      {"Positive real squared distance; powers use the real logarithm on positive bases. Hypergeometric functions continue from their defining series to the negative real argument axis without crossing the positive-real branch cut. Regulator dependence is meromorphic, with poles retained."},
      {bparameter}]}];
  If[FailureQ[analyticContext],Return[analyticContext]];
  <|"Data"->data,"DistanceParameter"->bparameter,"SquaredDistance"->b2,
    "AnalyticContext"->analyticContext,
    "Assumptions"->assumptions,"Dimension"->data["Dimension"],
    "DimensionSymbol"->dimension,"Frame"->frame|>
];

cutLaplaceContextDisposition[result_] := integralScopeDisposition["CutLaplaceContext",result,{
  "UnsubtractedExplicitCutIntegralRequired",
  "ResolvedCutCoordinateDomainRequired",
  "CompleteUnconstrainedCutChartsRequired",
  "FullPositiveCutDomainsRequired",
  "MostlyMinusEmbeddedTransverseGeometryRequired",
  "UnsupportedScalarizationPair",
  "UnsupportedCutScalarNode",
  "ExplicitPositionSpaceSourceCharacterRequired",
  "SingleExponentialSourceCharacterRequired",
  "UnfactoredPositionDependence",
  "OneTransversePositionAndUnboundedPositiveCutDomainRequired"}];

(* Scalarization and the Laplace character context are shared once by all
   methods for this representation. Arity indexes mathematical coordinates,
   never Born-relative real/virtual labels. *)
integralReductionStructureFields[CutLaplaceContextIR] = {"CutCount","LoopCount"};
integralReductionStructure[CutLaplaceContextIR[data_Association]] :=
  KeyTake[data["Data"],{"CutCount","LoopCount"}];
cutLaplaceMethodAdmission[input_Association,context_Association,target_Symbol] := Module[{data,source,laplace},
  If[!KeyExistsQ[context,"LightConeFrame"],Return[integralAdmissionNotApplicable[
    "CutLaplace","DeclaredLightConeFrameRequired"]]];
  If[integralMethodCandidates[CutLaplaceContextIR,BareIntegralEvaluationIR,
      integralReductionKeys[CutLaplaceContextIR,<|"CutCount"->input["CutCount"],
        "LoopCount"->Count[Lookup[input["Integration"]["Variables"],"Role"],"Integration"]|>]]==={},
    Return[integralAdmissionNotApplicable["CutLaplace","NoMethodForCutCoordinates"]]];
  data=cutLaplaceContextDisposition[lightConeScalarKernelData[input,context["LightConeFrame"]]];
  If[integralAdmissionTerminalQ[data],Return[data]];
  source=LightConeScalarKernelIR[input["SourceBinding"]["ID"],data];
  laplace=cutLaplaceContextDisposition[cutLaplaceContext[source,KeyTake[context,{"SquaredDistance"}]]];
  If[integralAdmissionTerminalQ[laplace],Return[laplace]];
  integralSelectMethod[CutLaplaceContextIR[laplace],target,context]
];
integralReductionOrigin[CutLaplaceContextIR[context_Association]] :=
  Join[integralReductionOrigin[context["Data"]],KeyTake[context,{"AnalyticContext"}]];
integralDefineRepresentation["CutLaplace",<|
  "Input"->Association,"Target"->BareIntegralEvaluationIR,
  "Structure"->{<|"CoordinateKinds"->{"Plus","Transverse"}|>,
    <|"CoordinateKinds"->{"Integration","Plus","Transverse"}|>},
  "Domain"->"Resolved positive massless cut charts with an explicit null frame and a positive squared transverse distance; candidate cut integrals must prove their own character and boundary-value conditions.",
  "Priority"->20,"Plan"->cutLaplaceMethodAdmission|>];
