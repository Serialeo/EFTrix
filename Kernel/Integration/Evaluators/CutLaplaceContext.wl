(* Shared source, frame and boundary-value context for the supported cut Laplace evaluators. *)
ClearAll[cutLaplaceSourceData,positiveSquaredDistanceData,cutLaplaceContext,cutLaplaceBoundaryData];

cutLaplaceSourceData[x_LightConeScalarKernelIR] := Module[{v=ValidateLightConeScalarKernelIR[x]},
  If[FailureQ[v],v,x[[2]]]];
cutLaplaceSourceData[x_LoopIntegratedCutKernelIR] := Module[{v=ValidateLoopIntegratedCutKernelIR[x]},
  If[FailureQ[v],v,x[[2]]]];
cutLaplaceSourceData[_] := laplaceFourierFailure["ScalarOrLoopIntegratedCutKernelRequired"];

positiveSquaredDistanceData[requirements_Association,sourceAssumptions_] := Module[
  {bparameter,b2,assumptions},
  If[Sort[Keys[requirements]]=!=Sort[{"SquaredDistance"}],
    Return[laplaceFourierFailure["ExplicitSquaredDistanceRequirementRequired"]]];
  bparameter=ValidateIRScalarParameter[requirements["SquaredDistance"]];
  If[FailureQ[bparameter],Return[bparameter]];
  b2=coefficientDomainToOrdinary[bparameter[[2,"Expression"]]];
  If[bparameter[[2,"MassDimension"]]=!=-2 || bparameter[[2,"Domain"]]=!=Reals,
    Return[laplaceFourierFailure["RealLengthSquaredDeclarationRequired"]]];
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
  frame=phaseSpaceLightConeBasisData[data["Frame"]];If[FailureQ[frame],Return[frame]];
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

cutLaplaceBoundaryData[expression_,coordinates_List,assumptions_] := Module[
  {poles,records,failed,result},
  poles=DeleteDuplicates@Cases[expression,p_lcDen:>p,{0,Infinity}];
  records=Map[Function[p,
    If[!MemberQ[{-1,1},p[[2]]] || !TrueQ[NumericQ[p[[3]]]&&p[[3]]>0] ||
        !TrueQ[FullSimplify[Element[p[[1]],Reals]&&p[[1]]!=0,Assumptions->assumptions]],
      laplaceFourierFailure["RealCutPoleIsNotOffTheOpenDomain",<|"Pole"->p|>],
      <|"Pole"->p,"OrdinaryBase"->p[[1]],"PointwiseBound"->
        "For every real nonzero x and positive width, Abs[1/(x+i sign width)] <= 1/Abs[x]. Products obey the product bound; boundary removal is used only with the subsequent initial-dimensional convergence certificate."|>]
  ],poles];
  failed=SelectFirst[records,FailureQ,None];If[FailureQ[failed],Return[failed]];
  result=expression/.Thread[poles->(First/@poles)];
  <|"Expression"->result,"BoundaryRecords"->records|>
];
