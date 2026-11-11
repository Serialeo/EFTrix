(* Gluon DGLAP detector on the common gluon source. *)
Get[FileNameJoin[{DirectoryName[$InputFileName],"GluonDGLAP.wl"}]];
ClearAll[OPMCGSourceGluonRequest,OPMCGSourceGluonProblem];
OPMCGSourceGluonRequest[order_] := OPMCRequest["OPMC.GluonSource.GluonDGLAP.Bare",order];
OPMCGSourceGluonProblem[request_] := OPMCGluonProblem[request,
  OPMCGluonDGLAPDetector,OPMCGluonSourcePresentation["gluon DGLAP"]];
RunExample[OPMCGSourceGluonProblem,OPMCGSourceGluonRequest,
  $InputFileName,FileNameJoin[{DirectoryName[$InputFileName],"GluonSource","GluonDGLAP"}], OPMCNumericalPoint];
