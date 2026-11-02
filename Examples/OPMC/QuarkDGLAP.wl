(* OPMC quark DGLAP detector in the quark current-soft matrix element.
   Only the detected cut particles differ between the quark and gluon Examples.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl --resume stageDirectory [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAP.wl --numerical stageDirectory [workers]

   Default output: Stages/Order<order>/. The analytic goal ends at 06;
   --numerical explicitly starts the independent 07 calculation. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "DGLAP.wl"}]];

ClearAll[OPMCQuarkDGLAPDetector, OPMCQuarkDGLAPRequest, OPMCQuarkDGLAPProblem];

OPMCQuarkDGLAPDetector[lorentzSpinParameter_] := OPMCDGLAPDetector[
  "OPMC.QuarkDGLAP",
  <|"Observable" -> <|"Particle" -> CandidateParticle, "QuantumNumber" -> "FermionNumber"|>,
    "AllowedValues" -> {-1, 1}|>,
  lorentzSpinParameter
];

OPMCQuarkDGLAPRequest[order_] := OPMCDGLAPRequest["OPMC.QuarkDGLAP.Bare", order];

OPMCQuarkDGLAPProblem[request_] := OPMCDGLAPProblem[
  request, OPMCQuarkDGLAPDetector, OPMCDGLAPPresentation["quark", "q"]
];

OPMCRunDGLAPExample[OPMCQuarkDGLAPProblem, OPMCQuarkDGLAPRequest,
  $InputFileName, DirectoryName[$InputFileName]];
