(* Gluon DGLAP detector in the state of the quark current J^mu = psibar gamma^mu psi,
   arXiv:2506.06431, App. E.1: the Laurent series in epsilon at generic J_L.
   The current is contracted as <D>_J(p) = -<0|J^mu(-p) D J_mu(p)|0>.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceGluonDGLAP.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceGluonDGLAP.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceGluonDGLAP.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceGluonDGLAP.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceGluonDGLAP.wl --numerical stageDirectory [workers]

   Default output: QuarkSourceGluonDGLAP/Stages/Order<order>/. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[LRMJGluonDGLAPRequest, LRMJGluonDGLAPProblem];

LRMJGluonDGLAPRequest[order_] := LRMRequest["LRM.QuarkSource.GluonDGLAP.Bare", order, {LRMLaurentInEpsilon}];

LRMJGluonDGLAPProblem[request_] := LRMProblem[request, LRMQuarkSourceInsertion,
  LRMDGLAPDetector["LRM.GluonDGLAP", LRMGluonCollection], <|
    "Name" -> "Gluon DGLAP detector in the quark-current state",
    "TeX" -> "\\langle\\mathcal D_{J_L,g}\\rangle_{J}",
    "Description" -> "Bare one-point function of the gluon DGLAP light-ray detector in the state of the vector current J at rest, contracted with -g.",
    "Definitions" -> {
      "J^\\mu=\\bar\\psi\\gamma^\\mu\\psi",
      "\\langle\\mathcal D_{J_L,g}(z)\\rangle_{J(p)}=-\\sum_X\\int d\\Phi_X\\,(2\\pi)^D\\delta^D(p-P_X)\\,\\langle 0|J^\\mu|X\\rangle\\langle X|J_\\mu|0\\rangle\\sum_{i\\in X,\\,g}E_i^{2-D-J_L}\\,\\delta^{(D-2)}(\\hat k_i-\\hat z)"
    }|>];

RunExample[LRMJGluonDGLAPProblem, LRMJGluonDGLAPRequest, $InputFileName,
  FileNameJoin[{DirectoryName[$InputFileName], "QuarkSourceGluonDGLAP"}], LRMNumericalPoint];
