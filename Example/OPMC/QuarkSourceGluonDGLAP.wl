(* OPMC gluon DGLAP detector on the quark current-soft source.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Example/OPMC/QuarkSourceGluonDGLAP.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/OPMC/QuarkSourceGluonDGLAP.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Example/OPMC/QuarkSourceGluonDGLAP.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Example/OPMC/QuarkSourceGluonDGLAP.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/OPMC/QuarkSourceGluonDGLAP.wl --numerical stageDirectory [workers]
     Runtime/eftrix-kernel -script Example/OPMC/QuarkSourceGluonDGLAP.wl --compare stageDirectory

   Default output: QuarkSourceGluonDGLAP/Stages/Order<order>/. The analytic goal ends at 06.
   --numerical starts or continues the numerical integration 07, which needs 02
   alone; --compare writes the comparison 08 of 06 with 07. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[OPMCQuarkSourceGluonDGLAPRequest, OPMCQuarkSourceGluonDGLAPProblem];

OPMCQuarkSourceGluonDGLAPRequest[order_] := OPMCRequest["OPMC.QuarkSource.GluonDGLAP.Bare", order];

OPMCQuarkSourceGluonDGLAPProblem[request_] := OPMCProblem[
  request, OPMCGluonDGLAPDetector, OPMCDGLAPPresentation["gluon", "g"]
];

RunExample[OPMCQuarkSourceGluonDGLAPProblem, OPMCQuarkSourceGluonDGLAPRequest,
  $InputFileName, FileNameJoin[{DirectoryName[$InputFileName], "QuarkSourceGluonDGLAP"}], OPMCNumericalPoint];
