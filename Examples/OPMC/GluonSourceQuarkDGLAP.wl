(* Quark DGLAP detector on the common gluon source. Usage follows QuarkDGLAP.wl. *)
Get[FileNameJoin[{DirectoryName[$InputFileName],"QuarkDGLAP.wl"}]];
ClearAll[OPMCGSourceQuarkRequest,OPMCGSourceQuarkProblem];
OPMCGSourceQuarkRequest[order_] := OPMCRequest["OPMC.GluonSource.QuarkDGLAP.Bare",order];
OPMCGSourceQuarkProblem[request_] := OPMCGluonProblem[request,
  OPMCQuarkDGLAPDetector,OPMCGluonSourcePresentation["quark DGLAP"]];
RunExample[OPMCGSourceQuarkProblem,OPMCGSourceQuarkRequest,
  $InputFileName,FileNameJoin[{DirectoryName[$InputFileName],"GluonSource","QuarkDGLAP"}], OPMCNumericalPoint];
