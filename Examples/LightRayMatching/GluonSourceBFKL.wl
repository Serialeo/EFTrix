(* BFKL detector at z = n in the state of the local gluon source O = (1/4) F^a F^a,
   arXiv:2506.06431, Eq. (94), Sec. 4.2, expanded about J_L = 2 - D through
   first order in J_L. Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Examples/LightRayMatching/GluonSourceBFKL.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/GluonSourceBFKL.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/GluonSourceBFKL.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/GluonSourceBFKL.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/GluonSourceBFKL.wl --numerical stageDirectory [workers]

   Default output: GluonSourceBFKL/Stages/Order<order>/. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[LRMBFKLRequest, LRMBFKLProblem];

LRMBFKLRequest[order_] := LRMRequest["LRM.GluonSource.BFKL.Bare", order, LRMExpansionAtTwoMinusD[1]];

LRMBFKLProblem[request_] := LRMProblem[request, LRMGluonSourceInsertion,
  LRMBFKLDetector["LRM.BFKL"], <|
    "Name" -> "BFKL detector in the gluon-source state",
    "TeX" -> "\\langle\\mathcal D^{\\rm BFKL}_{J_L}\\rangle_{\\mathcal O}",
    "Description" -> "Bare one-point function of the BFKL light-ray detector at z = n in the state of the local source O = F^2/4 at rest.",
    "Definitions" -> {
      "\\mathcal O=\\tfrac14 F^a_{\\mu\\nu}F^{a\\mu\\nu}",
      "\\mathcal D^{\\rm BFKL}_{J_L}(z)=\\frac{\\Gamma(D-2+J_L)}{\\Gamma(\\frac{D-2+J_L}{2})^2}\\int D^{D-2}z_1D^{D-2}z_2\\Big(\\frac{2z_1\\cdot z_2}{(2z\\cdot z_1)(2z\\cdot z_2)}\\Big)^{-J_L/2}:\\mathcal N^c(z_1)\\mathcal N^c(z_2):"
    }|>];

RunExample[LRMBFKLProblem, LRMBFKLRequest, $InputFileName,
  FileNameJoin[{DirectoryName[$InputFileName], "GluonSourceBFKL"}], LRMNumericalPoint];
