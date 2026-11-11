(* OPMC energy-flow detector in the quark current-soft matrix element: the
   energy-weighted sum over every cut particle, sum_i xi_i exp[-i b_E.q_E,i].
   Collinear splittings conserve energy and direction, so this detector is the
   unrenormalized energy flow and the poles of the matrix element are those of
   the source. Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Examples/OPMC/EnergyFlow.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/EnergyFlow.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/EnergyFlow.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/EnergyFlow.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Examples/OPMC/EnergyFlow.wl --numerical stageDirectory [workers]

   Default output: EnergyFlow/Stages/Order<order>/. The analytic goal ends at 06;
   --numerical explicitly starts the independent 07 calculation. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[OPMCEnergyFlowDetector, OPMCEnergyFlowRequest, OPMCEnergyFlowPresentation,
  OPMCEnergyFlowProblem];

OPMCEnergyFlowDetector = OPMCImpactParameterDetector["OPMC.EnergyFlow", AllParticles, 1, <||>];

(* The OPMC ordered limits without the Lorentz-spin steps. *)
OPMCEnergyFlowRequest[order_] := With[{request = OPMCRequest["OPMC.EnergyFlow.Bare", order]},
  If[FailureQ[request], request,
    Append[request, "Specification" -> Join[request["Specification"], <|
      "Parameters" -> DeleteCases[request["Specification"]["Parameters"], OPMCLorentzSpinParameter],
      "OrderedLimits" -> DeleteCases[request["Specification"]["OrderedLimits"],
        KeyValuePattern["Parameter" -> "OPMC.JL"]]|>]]]];

OPMCEnergyFlowPresentation = <|
  "Name" -> "OPMC energy-flow current-soft matrix element",
  "TeX" -> "G_{\\mathcal E}",
  "Description" -> "Colour-averaged vacuum matrix element of the beam-factorized current-soft operator and its conjugate, weighted by the impact-parameter energy flow of all particles.",
  "Definitions" -> {
    "O=\\bar\\xi_{\\bar n} W_{\\bar n} Y_{\\bar n}^{\\dagger} Y_n",
    "G_{\\mathcal E}=\\frac{1}{N_c}\\operatorname{Tr}_c\\langle 0|\\bar T\\, O^{\\dagger}\\,\\widetilde{\\mathcal E}(b)\\,T\\,O|0\\rangle"
  }
|>;

OPMCEnergyFlowProblem[request_] := OPMCMeasuredProblem[
  request, OPMCEnergyFlowDetector, OPMCEnergyFlowPresentation
];

RunExample[OPMCEnergyFlowProblem, OPMCEnergyFlowRequest,
  $InputFileName, FileNameJoin[{DirectoryName[$InputFileName], "EnergyFlow"}], OPMCNumericalPoint];
