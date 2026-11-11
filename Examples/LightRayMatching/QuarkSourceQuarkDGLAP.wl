(* Quark DGLAP detector in the state of the quark current J^mu = psibar gamma^mu psi,
   arXiv:2506.06431, Eq. (32) and App. E.1: the Laurent series in epsilon at
   generic J_L. The current is contracted as <D>_J(p) = -<0|J^mu(-p) D J_mu(p)|0>.
   The detector sums quarks and antiquarks. Get loads declarations without
   starting a calculation.

     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceQuarkDGLAP.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceQuarkDGLAP.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceQuarkDGLAP.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceQuarkDGLAP.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceQuarkDGLAP.wl --numerical stageDirectory [workers]

   Default output: QuarkSourceQuarkDGLAP/Stages/Order<order>/. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[LRMJQuarkDGLAPRequest, LRMJQuarkDGLAPProblem];

LRMJQuarkDGLAPRequest[order_] := LRMRequest["LRM.QuarkSource.QuarkDGLAP.Bare", order, {LRMLaurentInEpsilon}];

LRMJQuarkDGLAPProblem[request_] := LRMProblem[request, LRMQuarkSourceInsertion,
  LRMDGLAPDetector["LRM.QuarkDGLAP", LRMQuarkCollection], <|
    "Name" -> "Quark DGLAP detector in the quark-current state",
    "TeX" -> "\\langle\\mathcal D_{J_L,q}\\rangle_{J}",
    "Description" -> "Bare one-point function of the quark DGLAP light-ray detector, summing quarks and antiquarks, in the state of the vector current J at rest, contracted with -g.",
    "Definitions" -> {
      "J^\\mu=\\bar\\psi\\gamma^\\mu\\psi",
      "\\langle\\mathcal D_{J_L,q}(z)\\rangle_{J(p)}=-\\sum_X\\int d\\Phi_X\\,(2\\pi)^D\\delta^D(p-P_X)\\,\\langle 0|J^\\mu|X\\rangle\\langle X|J_\\mu|0\\rangle\\sum_{i\\in X,\\,q,\\bar q}E_i^{2-D-J_L}\\,\\delta^{(D-2)}(\\hat k_i-\\hat z)"
    }|>];

RunExample[LRMJQuarkDGLAPProblem, LRMJQuarkDGLAPRequest, $InputFileName,
  FileNameJoin[{DirectoryName[$InputFileName], "QuarkSourceQuarkDGLAP"}], LRMNumericalPoint];
