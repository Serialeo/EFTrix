(* Shared source, frame and boundary-value context for the supported cut Laplace evaluators. *)
ClearAll[cutLaplaceSourceTask,cutLaplaceSourceData,cutLaplaceContext,cutLaplaceBoundaryData];

(* The original task has one owner on a transformation chain. *)
cutLaplaceSourceTask[LightConeScalarKernelIR[_,d_Association]] := d["SourceTask"];
cutLaplaceSourceTask[LoopIntegratedCutKernelIR[_,d_Association]] :=
  cutLaplaceSourceTask[d["SourceScalarKernel"]];
cutLaplaceSourceTask[_] := laplaceFourierFailure["ExplicitCutSourceChainRequired"];

cutLaplaceSourceData[x_LightConeScalarKernelIR] := Module[{v=ValidateLightConeScalarKernelIR[x]},
  If[FailureQ[v],v,x[[2]]]];
cutLaplaceSourceData[x_LoopIntegratedCutKernelIR] := Module[{v=ValidateLoopIntegratedCutKernelIR[x]},
  If[FailureQ[v],v,Join[x[[2]],KeyTake[x[[2,"SourceScalarKernel",2]],{"SourceTask","Frame"}]]]];
cutLaplaceSourceData[_] := laplaceFourierFailure["ScalarOrLoopIntegratedCutKernelRequired"];

cutLaplaceContext[source_,requirements_Association] := Module[
  {data,task,bparameter,b2,assumptions,dimension,frame},
  data=cutLaplaceSourceData[source];If[FailureQ[data],Return[data]];
  If[Sort[Keys[requirements]]=!=Sort[{"SquaredDistance"}],
    Return[laplaceFourierFailure["ExplicitSquaredDistanceRequirementRequired"]]];
  bparameter=ValidateIRScalarParameter[requirements["SquaredDistance"]];
  If[FailureQ[bparameter],Return[bparameter]];
  b2=coefficientDomainToOrdinary[bparameter[[2,"Expression"]]];
  If[bparameter[[2,"MassDimension"]]=!=-2 || bparameter[[2,"Domain"]]=!=Reals,
    Return[laplaceFourierFailure["RealLengthSquaredDeclarationRequired"]]];
  task=data["SourceTask"];
  assumptions=And[loopScalarParameterAssumptions[task],Element[b2,Reals],
    And@@bparameter[[2,"Assumptions"]]];
  If[TrueQ[FullSimplify[assumptions]===False] ||
      !TrueQ[FullSimplify[b2>0,Assumptions->assumptions]],
    Return[laplaceFourierFailure["ConsistentPositiveRegulatorDomainAndDistanceRequired"]]];
  dimension=coefficientDomainToOrdinary[data["Dimension"]];
  If[MissingQ[dimension],Return[laplaceFourierFailure["ExplicitGenericDimensionRequired"]]];
  frame=phaseSpaceLightConeBasisData[data["Frame"]];If[FailureQ[frame],Return[frame]];
  If[Length[data["Positions"]]=!=1 ||
      task[[2,"Integration","SupportFactors"]]=!={},
    Return[laplaceFourierFailure["OneTransversePositionAndUnboundedPositiveCutDomainRequired"]]];
  <|"Source"->source,"Data"->data,"Task"->task,
    "DistanceParameter"->bparameter,"SquaredDistance"->b2,
    "DistanceDefinition"->IRScalarProduct[frame["MomentumSpace"],First[data["Positions"]],First[data["Positions"]]]==-IRScalar[b2],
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
