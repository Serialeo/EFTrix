(* OPMC quark DGLAP detector on the quark current-soft source.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Example/OPMC/QuarkSourceQuarkDGLAP.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/OPMC/QuarkSourceQuarkDGLAP.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Example/OPMC/QuarkSourceQuarkDGLAP.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/OPMC/QuarkSourceQuarkDGLAP.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/OPMC/QuarkSourceQuarkDGLAP.wl --numerical stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/OPMC/QuarkSourceQuarkDGLAP.wl --compare stageDirectory

   Default output: QuarkSourceQuarkDGLAP/Stages/Order<order>/. The analytic goal ends at 06.
   --numerical starts or continues the numerical integration 07, which needs 02
   alone; --compare writes the comparison 08 of 06 with 07. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[OPMCQuarkSourceQuarkDGLAPRequest, OPMCQuarkSourceQuarkDGLAPProblem];

OPMCQuarkSourceQuarkDGLAPRequest[order_] := OPMCRequest["OPMC.QuarkSource.QuarkDGLAP.Bare", order];

OPMCQuarkSourceQuarkDGLAPProblem[request_] := OPMCProblem[
  request, OPMCQuarkDGLAPDetector, OPMCDGLAPPresentation["quark", "q"]
];

RunExample[OPMCQuarkSourceQuarkDGLAPProblem, OPMCQuarkSourceQuarkDGLAPRequest,
  $InputFileName, FileNameJoin[{DirectoryName[$InputFileName], "QuarkSourceQuarkDGLAP"}], OPMCNumericalPoint];
