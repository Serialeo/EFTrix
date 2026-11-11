(* OPMC gluon DGLAP detector on the quark current-soft source.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Examples/OPMC/QuarkSourceGluonDGLAP.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkSourceGluonDGLAP.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkSourceGluonDGLAP.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkSourceGluonDGLAP.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkSourceGluonDGLAP.wl --numerical stageDirectory [workers]

   Default output: QuarkSourceGluonDGLAP/Stages/Order<order>/. The analytic goal ends at 06;
   --numerical explicitly starts the independent 07 calculation. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[OPMCQuarkSourceGluonDGLAPRequest, OPMCQuarkSourceGluonDGLAPProblem];

OPMCQuarkSourceGluonDGLAPRequest[order_] := OPMCRequest["OPMC.QuarkSource.GluonDGLAP.Bare", order];

OPMCQuarkSourceGluonDGLAPProblem[request_] := OPMCProblem[
  request, OPMCGluonDGLAPDetector, OPMCDGLAPPresentation["gluon", "g"]
];

RunExample[OPMCQuarkSourceGluonDGLAPProblem, OPMCQuarkSourceGluonDGLAPRequest,
  $InputFileName, FileNameJoin[{DirectoryName[$InputFileName], "QuarkSourceGluonDGLAP"}], OPMCNumericalPoint];
