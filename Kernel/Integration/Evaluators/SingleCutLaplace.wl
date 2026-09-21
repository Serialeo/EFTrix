(* Single massless-cut Laplace/Fourier evaluation at generic regulator parameters. *)
ClearAll[singleCutLaplaceAdmission,singleCutLaplaceEvaluateAdmitted,singleCutLaplaceCharacter,singleCutLaplacePlusCoordinate,singleCutLaplaceSquareCoordinate,EvaluateSingleCutLaplaceIntegral];

singleCutLaplaceCharacter[context_Association] := Module[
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

singleCutLaplaceAdmission[source_,requirements_Association] := Module[
  {context,data,character,q=singleCutLaplacePlusCoordinate,t=singleCutLaplaceSquareCoordinate,
   kernel,boundary,monomials,evals,finite,moment,coef,assumptions,b2,dimension,
   dimensionSymbol,initialDomains,initialDomain},
  context=cutLaplaceContext[source,requirements];If[FailureQ[context],Return[context]];
  data=context["Data"];
  If[data["CutCount"]=!=1||data["LoopCount"]=!=0,
    Return[laplaceFourierFailure["OneMasslessCutAndNoUnevaluatedVirtualLoopRequired"]]];
  character=singleCutLaplaceCharacter[context];If[FailureQ[character],Return[character]];
  kernel=data["Kernel"]/.{lcPlus[1]->q,lcGram[1,1]->t};
  assumptions=And[context["Assumptions"],q>0,t>0];
  dimension=context["Dimension"]-2;
  dimensionSymbol=context["DimensionSymbol"];
  b2=context["SquaredDistance"]character["FourierCoefficient"]^2;
  boundary=cutLaplaceBoundaryData[kernel,{q,t},assumptions];If[FailureQ[boundary],Return[boundary]];
  kernel=FullSimplify[FunctionExpand[boundary["Expression"]],Assumptions->assumptions];
  monomials=laplaceFourierMonomialData[kernel,{q,t},assumptions];If[FailureQ[monomials],Return[monomials]];
  <|"SourceID"->source[[1]],"Context"->context,"Character"->character,
    "Monomials"->monomials,"TransverseDimension"->dimension,"SquaredDistance"->b2|>
];

singleCutLaplaceEvaluateAdmitted[prepared_Association] := Module[
  {context=prepared["Context"],character=prepared["Character"],monomials=prepared["Monomials"],
   dimension=prepared["TransverseDimension"],b2=prepared["SquaredDistance"],
   data,dimensionSymbol,evals,coef,moment,finite,initialDomains,initialDomain},
  data=context["Data"];dimensionSymbol=context["DimensionSymbol"];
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
  BareIntegralEvaluationIR[{prepared["SourceID"],"SingleCutLaplaceExact"},<|
    "EvaluationKind"->"SingleCutLaplaceExact",
    "Sources"->{data["SourceBinding"]},
    "Expression"->IRScalar[finite],
    "AnalyticContext"->context["AnalyticContext"],
    "BareRegulatorStatus"->"Retained",
    "CalculationTarget"->data["CalculationTarget"]
  |>]
];
EvaluateSingleCutLaplaceIntegral[source_,requirements_Association] := Module[{prepared},
  prepared=singleCutLaplaceAdmission[source,requirements];
  If[FailureQ[prepared],prepared,singleCutLaplaceEvaluateAdmitted[prepared]]
];
EvaluateSingleCutLaplaceIntegral[___] :=
  laplaceFourierFailure["ScalarCutKernelAndSquaredDistanceRequired"];
