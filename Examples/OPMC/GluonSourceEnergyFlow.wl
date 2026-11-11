(* Energy-flow detector on the common gluon source. *)
Get[FileNameJoin[{DirectoryName[$InputFileName],"EnergyFlow.wl"}]];
ClearAll[OPMCGSourceEnergyRequest,OPMCGSourceEnergyProblem];
OPMCGSourceEnergyRequest[order_] := With[{r=OPMCEnergyFlowRequest[order]},
  If[FailureQ[r],r,Append[r,"RequestID" -> "OPMC.GluonSource.EnergyFlow.Bare"]]];
OPMCGSourceEnergyProblem[request_] := OPMCGluonMeasuredProblem[request,
  OPMCEnergyFlowDetector,OPMCGluonSourcePresentation["energy flow"]];
RunExample[OPMCGSourceEnergyProblem,OPMCGSourceEnergyRequest,
  $InputFileName,FileNameJoin[{DirectoryName[$InputFileName],"GluonSource","EnergyFlow"}], OPMCNumericalPoint];
