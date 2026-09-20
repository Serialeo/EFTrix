(* Source-aware use of the null-transfer Euler integral. The result is a
   still-to-be-integrated cut kernel, never a final soft function. *)
ClearAll[ReduceNullEikonalLoop,ValidateLoopIntegratedCutKernelIR];
ReduceNullEikonalLoop[source:LightConeScalarKernelIR[id_,data_Association]] := Module[
  {valid,frame,normalization,coordinates,projections,eval,expr,remaining,canonicalKernel,
   forwardRule,inverseRule,residual},
  valid=ValidateLightConeScalarKernelIR[source];If[FailureQ[valid],Return[valid]];
  If[data["LoopCount"]=!=1 || data["CutCount"]=!=1,
    Return[nullEulerFailure["OneFullLoopAndOneMasslessCutRequired"]]];
  frame=phaseSpaceLightConeBasisData[data["Frame"]];
  normalization=coefficientDomainToOrdinary[frame["Normalization"]];
  (* Keep n fixed and set nbarCanonical=2 nbar/(n.nbar). This changes
     scalar coordinates, not the Lorentz integration variable or its measure.
     A null cut then has kminusCanonical=pperp^2/kplus. *)
  forwardRule=lcLoopMinus[1]->(normalization/2)lcLoopMinus[1];
  inverseRule=lcLoopMinus[1]->(2/normalization)lcLoopMinus[1];
  canonicalKernel=data["Kernel"]/.forwardRule;
  residual=FullSimplify[(canonicalKernel/.inverseRule)-data["Kernel"]];
  If[residual=!=0,Return[nullEulerFailure["NullFrameCoordinateReconstructionFailed",<|"Residual"->residual|>]]];
  coordinates={lcLoopSquare[1],lcLoopCut[1,1],lcLoopPlus[1],lcLoopMinus[1]};
  projections={lcPlus[1],lcGram[1,1]/lcPlus[1]};
  If[!FreeQ[data["Character"],Alternatives@@coordinates] ||
      !FreeQ[data["Expression"],_lcLoopPosition|_lcLoopPair] ||
      data["SourceTask"][[2,"Integration","SupportFactors"]]=!={},
    Return[nullEulerFailure["UnconstrainedVirtualKernelAndIndependentCutCharacterRequired"]]];
  eval=nullEulerEvaluate[canonicalKernel,coordinates,projections,data["Dimension"]];
  If[FailureQ[eval],Return[eval]];
  expr=eval["Expression"];
  If[!FreeQ[expr,Alternatives@@Join[coordinates,{_neQuad,_nePlus,_neMinus}]],
    Return[nullEulerFailure["NullEulerVirtualCoordinatesRemain"]]];
  remaining=DeleteCases[data["Coordinates"],Alternatives@@coordinates];
  LoopIntegratedCutKernelIR[id,<|"SourceScalarKernel"->source,"Expression"->expr data["Character"],
    "Kernel"->expr,"Character"->data["Character"],"CharacterArgument"->data["CharacterArgument"],
    "CutCount"->1,"LoopCount"->0,"Dimension"->data["Dimension"],"Positions"->data["Positions"],
    "Coordinates"->remaining,"VirtualEvaluation"->eval,
    "NullFrameConversion"-><|"SourceNormalization"->normalization,
      "DirectionMap"->"n unchanged; nbarCanonical=2 nbar/SourceNormalization",
      "KernelMap"->forwardRule,"InverseKernelMap"->inverseRule,
      "ReconstructionResidual"->residual,"LorentzMeasureJacobian"->1|>,
    "Normalization"->"The complete source density includes (2 Pi)^(-D) for the virtual loop; the Euler theorem integrates d^D l, so that normalization is neither dropped nor duplicated."|>]
];
ReduceNullEikonalLoop[___] := nullEulerFailure["CurrentLightConeScalarKernelRequired"];
ValidateLoopIntegratedCutKernelIR[x:LoopIntegratedCutKernelIR[_,data_Association]] := Module[{r},
  r=ReduceNullEikonalLoop[data["SourceScalarKernel"]];If[SameQ[r,x],x,
    If[FailureQ[r],r,nullEulerFailure["LoopIntegratedCutKernelReconstructionMismatch"]]]];
