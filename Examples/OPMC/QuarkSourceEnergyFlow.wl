(* OPMC energy-flow detector on the quark current-soft source.
   The detector has no Lorentz spin and needs no detector renormalization,
   so the poles of the matrix element are those of the source.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Examples/OPMC/QuarkSourceEnergyFlow.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkSourceEnergyFlow.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkSourceEnergyFlow.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkSourceEnergyFlow.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkSourceEnergyFlow.wl --numerical stageDirectory [workers]

   Default output: QuarkSourceEnergyFlow/Stages/Order<order>/. The analytic goal ends at 06;
   --numerical explicitly starts the independent 07 calculation. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[OPMCQuarkSourceEnergyFlowRequest, OPMCQuarkSourceEnergyFlowProblem, OPMCQuarkSourceEnergyFlowPresentation];

OPMCQuarkSourceEnergyFlowRequest[order_] := OPMCEnergyFlowRequest["OPMC.QuarkSource.EnergyFlow.Bare", order];

OPMCQuarkSourceEnergyFlowPresentation = <|
  "Name" -> "OPMC energy-flow current-soft matrix element",
  "TeX" -> "G_{\\mathcal E}",
  "Description" -> "Colour-averaged vacuum matrix element of the beam-factorized current-soft operator and its conjugate, weighted by the impact-parameter energy flow of all particles.",
  "Definitions" -> {
    "O=\\bar\\xi_{\\bar n} W_{\\bar n} Y_{\\bar n}^{\\dagger} Y_n",
    "G_{\\mathcal E}=\\frac{1}{N_c}\\operatorname{Tr}_c\\langle 0|\\bar T\\, O^{\\dagger}\\,\\widetilde{\\mathcal E}(b)\\,T\\,O|0\\rangle"
  }
|>;

OPMCQuarkSourceEnergyFlowProblem[request_] := OPMCMeasuredProblem[
  request, OPMCEnergyFlowDetector, OPMCQuarkSourceEnergyFlowPresentation
];

RunExample[OPMCQuarkSourceEnergyFlowProblem, OPMCQuarkSourceEnergyFlowRequest,
  $InputFileName, FileNameJoin[{DirectoryName[$InputFileName], "QuarkSourceEnergyFlow"}], OPMCNumericalPoint];
