(* BFKL2 detector on the common gluon source. *)
Get[FileNameJoin[{DirectoryName[$InputFileName],"BFKL2.wl"}]];
ClearAll[OPMCGSourceBFKLRequest,OPMCGSourceBFKLProblem];
OPMCGSourceBFKLRequest[order_] := OPMCRequest["OPMC.GluonSource.BFKL2.Bare",order];
OPMCGSourceBFKLProblem[request_] := OPMCGluonProblem[request,
  OPMCBFKL2Detector,OPMCGluonSourcePresentation["BFKL2"]];
RunExample[OPMCGSourceBFKLProblem,OPMCGSourceBFKLRequest,
  $InputFileName,FileNameJoin[{DirectoryName[$InputFileName],"GluonSource","BFKL2"}], OPMCNumericalPoint];
