(* BFKL detector at z = n in the state of the quark current
   J^mu = psibar gamma^mu psi, arXiv:2506.06431, Eq. (94), Sec. 6 and
   App. E.2, expanded about J_L = 2 - D through first order in J_L. The current is
   contracted as <D>_J(p) = -<0|J^mu(-p) D J_mu(p)|0>. Get loads
   declarations without starting a calculation.

     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceBFKL.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceBFKL.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceBFKL.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceBFKL.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceBFKL.wl --numerical stageDirectory [workers]

   Default output: QuarkSourceBFKL/Stages/Order<order>/. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[LRMJBFKLRequest, LRMJBFKLProblem];

LRMJBFKLRequest[order_] := LRMRequest["LRM.QuarkSource.BFKL.Bare", order, LRMExpansionAtTwoMinusD[1]];

LRMJBFKLProblem[request_] := LRMProblem[request, LRMQuarkSourceInsertion,
  LRMBFKLDetector["LRM.BFKL"], <|
    "Name" -> "BFKL detector in the quark-current state",
    "TeX" -> "\\langle\\mathcal D^{\\rm BFKL}_{J_L}\\rangle_{J}",
    "Description" -> "Bare one-point function of the BFKL light-ray detector at z = n in the state of the vector current J, contracted with -g, at rest.",
    "Definitions" -> {
      "J^\\mu=\\bar\\psi\\gamma^\\mu\\psi",
      "\\mathcal D^{\\rm BFKL}_{J_L}(z)=\\frac{\\Gamma(D-2+J_L)}{\\Gamma(\\frac{D-2+J_L}{2})^2}\\int D^{D-2}z_1D^{D-2}z_2\\Big(\\frac{2z_1\\cdot z_2}{(2z\\cdot z_1)(2z\\cdot z_2)}\\Big)^{-J_L/2}:\\mathcal N^c(z_1)\\mathcal N^c(z_2):"
    }|>];

RunExample[LRMJBFKLProblem, LRMJBFKLRequest, $InputFileName,
  FileNameJoin[{DirectoryName[$InputFileName], "QuarkSourceBFKL"}], LRMNumericalPoint];
