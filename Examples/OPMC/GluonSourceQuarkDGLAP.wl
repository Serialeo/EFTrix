(* OPMC quark DGLAP detector on the gluon current-soft source.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Examples/OPMC/GluonSourceQuarkDGLAP.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/GluonSourceQuarkDGLAP.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/GluonSourceQuarkDGLAP.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/GluonSourceQuarkDGLAP.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Examples/OPMC/GluonSourceQuarkDGLAP.wl --numerical stageDirectory [workers]

   Default output: GluonSourceQuarkDGLAP/Stages/Order<order>/. The analytic goal ends at 06;
   --numerical explicitly starts the independent 07 calculation. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[OPMCGluonSourceQuarkDGLAPRequest, OPMCGluonSourceQuarkDGLAPProblem];

OPMCGluonSourceQuarkDGLAPRequest[order_] := OPMCRequest["OPMC.GluonSource.QuarkDGLAP.Bare", order];

OPMCGluonSourceQuarkDGLAPProblem[request_] := OPMCGluonProblem[
  request, OPMCQuarkDGLAPDetector, OPMCGluonSourcePresentation["quark DGLAP"]
];

RunExample[OPMCGluonSourceQuarkDGLAPProblem, OPMCGluonSourceQuarkDGLAPRequest,
  $InputFileName, FileNameJoin[{DirectoryName[$InputFileName], "GluonSourceQuarkDGLAP"}], OPMCNumericalPoint];
