(* OPMC gluon DGLAP detector on the gluon current-soft source.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Example/OPMC/GluonSourceGluonDGLAP.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/OPMC/GluonSourceGluonDGLAP.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Example/OPMC/GluonSourceGluonDGLAP.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/OPMC/GluonSourceGluonDGLAP.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/OPMC/GluonSourceGluonDGLAP.wl --numerical stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/OPMC/GluonSourceGluonDGLAP.wl --compare stageDirectory

   Default output: GluonSourceGluonDGLAP/Stages/Order<order>/. The analytic goal ends at 06.
   --numerical starts or continues the numerical integration 07, which needs 02
   alone; --compare writes the comparison 08 of 06 with 07. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[OPMCGluonSourceGluonDGLAPRequest, OPMCGluonSourceGluonDGLAPProblem];

OPMCGluonSourceGluonDGLAPRequest[order_] := OPMCRequest["OPMC.GluonSource.GluonDGLAP.Bare", order];

OPMCGluonSourceGluonDGLAPProblem[request_] := OPMCGluonProblem[
  request, OPMCGluonDGLAPDetector, OPMCGluonSourcePresentation["gluon DGLAP"]
];

RunExample[OPMCGluonSourceGluonDGLAPProblem, OPMCGluonSourceGluonDGLAPRequest,
  $InputFileName, FileNameJoin[{DirectoryName[$InputFileName], "GluonSourceGluonDGLAP"}], OPMCNumericalPoint];
