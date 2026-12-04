(* OPMC quark DGLAP detector on the gluon current-soft source.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Example/OPMC/GluonSourceQuarkDGLAP.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/OPMC/GluonSourceQuarkDGLAP.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Example/OPMC/GluonSourceQuarkDGLAP.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/OPMC/GluonSourceQuarkDGLAP.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/OPMC/GluonSourceQuarkDGLAP.wl --numerical stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/OPMC/GluonSourceQuarkDGLAP.wl --compare stageDirectory

   Default output: GluonSourceQuarkDGLAP/Stages/Order<order>/. The analytic goal ends at 06.
   --numerical starts or continues the numerical integration 07, which needs 02
   alone; --compare writes the comparison 08 of 06 with 07. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[OPMCGluonSourceQuarkDGLAPRequest, OPMCGluonSourceQuarkDGLAPProblem];

OPMCGluonSourceQuarkDGLAPRequest[order_] := OPMCRequest["OPMC.GluonSource.QuarkDGLAP.Bare", order];

OPMCGluonSourceQuarkDGLAPProblem[request_] := OPMCGluonProblem[
  request, OPMCQuarkDGLAPDetector, OPMCGluonSourcePresentation["quark DGLAP"]
];

RunExample[OPMCGluonSourceQuarkDGLAPProblem, OPMCGluonSourceQuarkDGLAPRequest,
  $InputFileName, FileNameJoin[{DirectoryName[$InputFileName], "GluonSourceQuarkDGLAP"}], OPMCNumericalPoint];
