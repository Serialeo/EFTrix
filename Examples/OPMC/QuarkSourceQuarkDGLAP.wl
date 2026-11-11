(* OPMC quark DGLAP detector on the quark current-soft source.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Examples/OPMC/QuarkSourceQuarkDGLAP.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkSourceQuarkDGLAP.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkSourceQuarkDGLAP.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkSourceQuarkDGLAP.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkSourceQuarkDGLAP.wl --numerical stageDirectory [workers]

   Default output: QuarkSourceQuarkDGLAP/Stages/Order<order>/. The analytic goal ends at 06;
   --numerical explicitly starts the independent 07 calculation. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[OPMCQuarkSourceQuarkDGLAPRequest, OPMCQuarkSourceQuarkDGLAPProblem];

OPMCQuarkSourceQuarkDGLAPRequest[order_] := OPMCRequest["OPMC.QuarkSource.QuarkDGLAP.Bare", order];

OPMCQuarkSourceQuarkDGLAPProblem[request_] := OPMCProblem[
  request, OPMCQuarkDGLAPDetector, OPMCDGLAPPresentation["quark", "q"]
];

RunExample[OPMCQuarkSourceQuarkDGLAPProblem, OPMCQuarkSourceQuarkDGLAPRequest,
  $InputFileName, FileNameJoin[{DirectoryName[$InputFileName], "QuarkSourceQuarkDGLAP"}], OPMCNumericalPoint];
