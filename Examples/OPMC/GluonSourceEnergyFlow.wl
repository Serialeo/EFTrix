(* OPMC energy-flow detector on the gluon current-soft source.
   The detector has no Lorentz spin and needs no detector renormalization,
   so the poles of the matrix element are those of the source.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Examples/OPMC/GluonSourceEnergyFlow.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/GluonSourceEnergyFlow.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/GluonSourceEnergyFlow.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/GluonSourceEnergyFlow.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Examples/OPMC/GluonSourceEnergyFlow.wl --numerical stageDirectory [workers]

   Default output: GluonSourceEnergyFlow/Stages/Order<order>/. The analytic goal ends at 06;
   --numerical explicitly starts the independent 07 calculation. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[OPMCGluonSourceEnergyFlowRequest, OPMCGluonSourceEnergyFlowProblem];

OPMCGluonSourceEnergyFlowRequest[order_] := OPMCEnergyFlowRequest["OPMC.GluonSource.EnergyFlow.Bare", order];

OPMCGluonSourceEnergyFlowProblem[request_] := OPMCGluonMeasuredProblem[
  request, OPMCEnergyFlowDetector, OPMCGluonSourcePresentation["energy flow"]
];

RunExample[OPMCGluonSourceEnergyFlowProblem, OPMCGluonSourceEnergyFlowRequest,
  $InputFileName, FileNameJoin[{DirectoryName[$InputFileName], "GluonSourceEnergyFlow"}], OPMCNumericalPoint];
