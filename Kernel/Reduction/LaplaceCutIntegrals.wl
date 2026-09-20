(* Cut-source connection to the positive-ray Fourier/Laplace theorem. The
   complex source displacement supplies the damping, with no extra support.
   This file returns the exact integrated bare contribution at generic regulator
   parameters. Regulator limits, asymptotic expansions and Laurent expansions
   belong to a later calculation stage and are not performed here. *)
ClearAll[laplaceCutSourceTask,laplaceCutSourceData,laplaceCutContext,laplaceCutOneBodyCharacter,
  laplaceCutRealBoundaryData,EvaluateSingleCutLaplaceIntegral,
  ValidateSingleCutLaplaceEvaluation,laplaceCutPlusCoordinate,laplaceCutSquareCoordinate];

(* The original task has one owner on a transformation chain. *)
laplaceCutSourceTask[LightConeScalarKernelIR[_,d_Association]] := d["SourceTask"];
laplaceCutSourceTask[LoopIntegratedCutKernelIR[_,d_Association]] :=
  laplaceCutSourceTask[d["SourceScalarKernel"]];
laplaceCutSourceTask[_] := laplaceFourierFailure["ExplicitCutSourceChainRequired"];

laplaceCutSourceData[x_LightConeScalarKernelIR] := Module[{v=ValidateLightConeScalarKernelIR[x]},
  If[FailureQ[v],v,x[[2]]]];
laplaceCutSourceData[x_LoopIntegratedCutKernelIR] := Module[{v=ValidateLoopIntegratedCutKernelIR[x]},
  If[FailureQ[v],v,Join[x[[2]],KeyTake[x[[2,"SourceScalarKernel",2]],{"SourceTask","Frame"}]]]];
laplaceCutSourceData[_] := laplaceFourierFailure["ScalarOrLoopIntegratedCutKernelRequired"];

laplaceCutContext[source_,requirements_Association] := Module[
  {data,task,bparameter,b2,assumptions,dimension,frame},
  data=laplaceCutSourceData[source];If[FailureQ[data],Return[data]];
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

laplaceCutOneBodyCharacter[context_Association] := Module[
  {q,t,z,arg,fourier,A,B,residual,assumptions=context["Assumptions"]},
  arg=context["Data"]["CharacterArgument"]/.{lcPlus[1]->q,lcGram[1,1]->t,lcFourier[1,1]->z};
  arg=Expand[arg];fourier=Coefficient[arg,z]/I;
  A=-Coefficient[arg,q];B=FullSimplify[-q Coefficient[arg,t]];
  residual=Together[Expand[arg-(I fourier z-A q-B t/q)]];
  If[residual=!=0 || !FreeQ[{A,B,fourier},q|t|z] ||
      !TrueQ[FullSimplify[A>0&&B>0&&Element[fourier,Reals]&&fourier!=0,Assumptions->assumptions]],
    Return[laplaceFourierFailure["PositiveReciprocalRayAndRealFourierCharacterRequired",<|"Argument"->arg,"Residual"->residual|>]]];
  <|"Rates"->{A,B},"FourierCoefficient"->fourier,"ReconstructionResidual"->residual|>
];

laplaceCutRealBoundaryData[expression_,coordinates_List,assumptions_] := Module[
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

EvaluateSingleCutLaplaceIntegral[source_,requirements_Association] := Module[
  {context,data,character,q=laplaceCutPlusCoordinate,t=laplaceCutSquareCoordinate,
   kernel,boundary,monomials,evals,finite,moment,coef,assumptions,b2,dimension,
   dimensionSymbol,initialDomains,initialDomain},
  context=laplaceCutContext[source,requirements];If[FailureQ[context],Return[context]];
  data=context["Data"];
  If[data["CutCount"]=!=1||data["LoopCount"]=!=0,
    Return[laplaceFourierFailure["OneMasslessCutAndNoUnevaluatedVirtualLoopRequired"]]];
  character=laplaceCutOneBodyCharacter[context];If[FailureQ[character],Return[character]];
  kernel=data["Kernel"]/.{lcPlus[1]->q,lcGram[1,1]->t};
  assumptions=And[context["Assumptions"],q>0,t>0];
  dimension=context["Dimension"]-2;
  dimensionSymbol=context["DimensionSymbol"];
  b2=context["SquaredDistance"]character["FourierCoefficient"]^2;
  boundary=laplaceCutRealBoundaryData[kernel,{q,t},assumptions];If[FailureQ[boundary],Return[boundary]];
  kernel=FullSimplify[FunctionExpand[boundary["Expression"]],Assumptions->assumptions];
  monomials=laplaceFourierMonomialData[kernel,{q,t},assumptions];If[FailureQ[monomials],Return[monomials]];
  evals=Map[Function[row,Module[{},
    coef=row["Coefficient"];
    moment=laplaceFourierMoment[Sequence@@row["Powers"],dimension,
      Sequence@@character["Rates"],b2,context["Assumptions"]];
    If[FailureQ[moment],Return[moment,Module]];
    <|"Coefficient"->coef,"Moment"->moment|>
  ]],monomials["Terms"]];
  If[!FreeQ[evals,_Failure],Return[FirstCase[evals,f_Failure:>f]]];
  finite=Total[#["Coefficient"]#["Moment"]["Expression"]&/@evals];
  initialDomains=#["Moment"]["InitialDomain"]&/@evals;
  initialDomain=Reduce[
    FullSimplify[And@@initialDomains,Assumptions->context["Assumptions"]],
    dimensionSymbol,Reals];
  If[initialDomain===False||!FreeQ[initialDomain,_Reduce|$Failed|_Failure],
    Return[laplaceFourierFailure["SingleCutInitialConvergenceDomainUnproven",
      <|"Conditions"->initialDomains|>],Module]];
  AnalyticIntegralEvaluationIR[{source[[1]],"SingleCutLaplaceExact"},<|
    "EvaluationKind"->"SingleCutLaplaceExact","SourceKernel"->source,
    "Requirements"->requirements,"Expression"->IRScalar[finite],
    "BareRegulatorStatus"->"Retained",
    "ContributionIdentity"->context["Task"][[2,"ContributionIdentity"]],
    "CalculationTarget"->context["Task"][[2,"CalculationTarget"]],
    "Derivation"-><|"Context"->KeyDrop[context,{"Data","Task","Source"}],
      "Character"->character,"RealBoundaryData"->boundary,
      "MonomialData"->monomials,"Moments"->evals,
      "InitialDimensionalDomains"->initialDomains,
      "CommonInitialDimensionDomain"->initialDomain,
      "RegulatorTreatment"->"All regulator dependence is retained in the exact integrated expression; no regulator limit, asymptotic expansion or Laurent expansion is performed.",
      "BoundaryConvention"->"On positive q and transverse radius, prescribed cut denominators are nonzero real scalars. Their finite-width products are bounded by the ordinary power density, whose initial dimension strip is recorded by the Gamma moments. The boundary value and the dimensionally continued moment are taken in that order; this does not cancel virtual poles."|>|>]
];
EvaluateSingleCutLaplaceIntegral[___] := laplaceFourierFailure["ScalarCutKernelAndSquaredDistanceRequired"];
ValidateSingleCutLaplaceEvaluation[x:AnalyticIntegralEvaluationIR[_,d_Association]] := Module[{r},
  r=EvaluateSingleCutLaplaceIntegral[d["SourceKernel"],d["Requirements"]];If[SameQ[x,r],x,
    If[FailureQ[r],r,laplaceFourierFailure["SingleCutLaplaceReconstructionMismatch"]]]];
