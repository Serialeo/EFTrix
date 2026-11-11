(* Particle-number operator N = D_{J_L,q} + D_{J_L,g} at J_L = 2 - D in the state
   of the local gluon source O = (1/4) F^a F^a, arXiv:2506.06431, Eqs. (1)-(2):
   each particle has weight E^(2-D-J_L) = 1 there. The exact value at generic
   J_L is taken to J_L = 2 - D at fixed D, then expanded in epsilon.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Examples/LightRayMatching/GluonSourceNumber.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/GluonSourceNumber.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/GluonSourceNumber.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/GluonSourceNumber.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/GluonSourceNumber.wl --numerical stageDirectory [workers]

   Default output: GluonSourceNumber/Stages/Order<order>/. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[LRMNumberRequest, LRMNumberProblem];

LRMNumberRequest[order_] := LRMRequest["LRM.GluonSource.Number.Bare", order, {
  <|"Operation" -> "Limit", "Parameter" -> "LRM.JL", "Point" -> (2 - SpacetimeDimension)|>,
  LRMLaurentInEpsilon}];

(* Every cut particle is counted: gluons, quarks and antiquarks, and the
   ghosts that cancel the unphysical gluon polarizations. *)
LRMNumberProblem[request_] := LRMProblem[request, LRMGluonSourceInsertion,
  LRMDGLAPDetector["LRM.Number", AllParticles], <|
    "Name" -> "Particle-number operator in the gluon-source state",
    "TeX" -> "\\langle\\mathcal N\\rangle_{\\mathcal O}",
    "Description" -> "Bare one-point function of the particle-number light-ray operator, the quark plus gluon DGLAP detectors at J_L = 2 - D, in the state of the local source O = F^2/4 at rest.",
    "Definitions" -> {
      "\\mathcal O=\\tfrac14 F^a_{\\mu\\nu}F^{a\\mu\\nu}",
      "\\mathcal N(z)=\\mathcal D_{2-D,q}(z)+\\mathcal D_{2-D,g}(z)",
      "\\langle\\mathcal N(z)\\rangle_{\\mathcal O(p)}=\\sum_X\\int d\\Phi_X\\,(2\\pi)^D\\delta^D(p-P_X)\\,|\\langle X|\\mathcal O(0)|0\\rangle|^2\\sum_{i\\in X}\\delta^{(D-2)}(\\hat k_i-\\hat z)"
    }|>];

RunExample[LRMNumberProblem, LRMNumberRequest, $InputFileName,
  FileNameJoin[{DirectoryName[$InputFileName], "GluonSourceNumber"}], LRMNumericalPoint];
