(* Quark DGLAP detector in the state of the local gluon source O = (1/4) F^a F^a,
   arXiv:2506.06431, App. E.1: the Laurent series in epsilon at generic J_L.
   The detector sums quarks and antiquarks. Get loads declarations without
   starting a calculation.

     Runtime/eftrix-kernel -script Examples/LightRayMatching/GluonSourceQuarkDGLAP.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/GluonSourceQuarkDGLAP.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/GluonSourceQuarkDGLAP.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/GluonSourceQuarkDGLAP.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/GluonSourceQuarkDGLAP.wl --numerical stageDirectory [workers]

   Default output: GluonSourceQuarkDGLAP/Stages/Order<order>/. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[LRMQuarkDGLAPRequest, LRMQuarkDGLAPProblem];

LRMQuarkDGLAPRequest[order_] := LRMRequest["LRM.GluonSource.QuarkDGLAP.Bare", order, {LRMLaurentInEpsilon}];

LRMQuarkDGLAPProblem[request_] := LRMProblem[request, LRMGluonSourceInsertion,
  LRMDGLAPDetector["LRM.QuarkDGLAP", LRMQuarkCollection], <|
    "Name" -> "Quark DGLAP detector in the gluon-source state",
    "TeX" -> "\\langle\\mathcal D_{J_L,q}\\rangle_{\\mathcal O}",
    "Description" -> "Bare one-point function of the quark DGLAP light-ray detector, summing quarks and antiquarks, in the state of the local source O = F^2/4 at rest.",
    "Definitions" -> {
      "\\mathcal O=\\tfrac14 F^a_{\\mu\\nu}F^{a\\mu\\nu}",
      "\\langle\\mathcal D_{J_L,q}(z)\\rangle_{\\mathcal O(p)}=\\sum_X\\int d\\Phi_X\\,(2\\pi)^D\\delta^D(p-P_X)\\,|\\langle X|\\mathcal O(0)|0\\rangle|^2\\sum_{i\\in X,\\,q,\\bar q}E_i^{2-D-J_L}\\,\\delta^{(D-2)}(\\hat k_i-\\hat z)"
    }|>];

RunExample[LRMQuarkDGLAPProblem, LRMQuarkDGLAPRequest, $InputFileName,
  FileNameJoin[{DirectoryName[$InputFileName], "GluonSourceQuarkDGLAP"}], LRMNumericalPoint];
