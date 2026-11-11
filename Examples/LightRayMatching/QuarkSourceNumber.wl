(* Particle-number operator N = D_{J_L,q} + D_{J_L,g} at J_L = 2 - D in the
   state of the quark current J^mu = psibar gamma^mu psi, arXiv:2506.06431,
   Eqs. (1)-(2): each particle has weight E^(2-D-J_L) = 1 there. The current
   is contracted as <D>_J(p) = -<0|J^mu(-p) D J_mu(p)|0>. The exact value at
   generic J_L is taken to J_L = 2 - D at fixed D, then expanded in epsilon.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceNumber.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceNumber.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceNumber.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceNumber.wl --resume stageDirectory [workers]
     Runtime/eftrix-kernel -script Examples/LightRayMatching/QuarkSourceNumber.wl --numerical stageDirectory [workers]

   Default output: QuarkSourceNumber/Stages/Order<order>/. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[LRMJNumberRequest, LRMJNumberProblem];

LRMJNumberRequest[order_] := LRMRequest["LRM.QuarkSource.Number.Bare", order, {
  <|"Operation" -> "Limit", "Parameter" -> "LRM.JL", "Point" -> (2 - SpacetimeDimension)|>,
  LRMLaurentInEpsilon}];

LRMJNumberProblem[request_] := LRMProblem[request, LRMQuarkSourceInsertion,
  LRMDGLAPDetector["LRM.Number", AllParticles], <|
    "Name" -> "Particle-number operator in the quark-current state",
    "TeX" -> "\\langle\\mathcal N\\rangle_{J}",
    "Description" -> "Bare one-point function of the particle-number light-ray operator, the quark plus gluon DGLAP detectors at J_L = 2 - D, in the state of the vector current J at rest, contracted with -g.",
    "Definitions" -> {
      "J^\\mu=\\bar\\psi\\gamma^\\mu\\psi",
      "\\mathcal N(z)=\\mathcal D_{2-D,q}(z)+\\mathcal D_{2-D,g}(z)",
      "\\langle\\mathcal N(z)\\rangle_{J(p)}=-\\sum_X\\int d\\Phi_X\\,(2\\pi)^D\\delta^D(p-P_X)\\,\\langle 0|J^\\mu|X\\rangle\\langle X|J_\\mu|0\\rangle\\sum_{i\\in X}\\delta^{(D-2)}(\\hat k_i-\\hat z)"
    }|>];

RunExample[LRMJNumberProblem, LRMJNumberRequest, $InputFileName,
  FileNameJoin[{DirectoryName[$InputFileName], "QuarkSourceNumber"}], LRMNumericalPoint];
