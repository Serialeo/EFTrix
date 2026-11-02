(* OPMC gluon DGLAP detector in the quark current-soft matrix element.
   Only the detected cut particles differ between the quark and gluon Examples.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Examples/OPMC/GluonDGLAP.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/GluonDGLAP.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/GluonDGLAP.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/GluonDGLAP.wl --resume stageDirectory [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/GluonDGLAP.wl --numerical stageDirectory [workers]

   Default output: GluonDGLAP/Stages/Order<order>/. The analytic goal ends at 06;
   --numerical explicitly starts the independent 07 calculation. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "DGLAP.wl"}]];

ClearAll[OPMCGluonDGLAPDetector, OPMCGluonDGLAPRequest, OPMCGluonDGLAPProblem];

OPMCGluonDGLAPDetector[lorentzSpinParameter_] := OPMCDGLAPDetector[
  "OPMC.GluonDGLAP",
  <|"Observable" -> <|"ParticleSpin" -> CandidateParticle|>, "AllowedValues" -> {1}|>,
  lorentzSpinParameter
];

OPMCGluonDGLAPRequest[order_] := OPMCDGLAPRequest["OPMC.GluonDGLAP.Bare", order];

OPMCGluonDGLAPProblem[request_] := OPMCDGLAPProblem[
  request, OPMCGluonDGLAPDetector, OPMCDGLAPPresentation["gluon", "g"]
];

OPMCRunDGLAPExample[OPMCGluonDGLAPProblem, OPMCGluonDGLAPRequest,
  $InputFileName, FileNameJoin[{DirectoryName[$InputFileName], "GluonDGLAP"}]];
