(* OPMC quartic double-Pomeron (double-singlet) detector, single-target [1n].
   Definitions: OPMC_Research.tex, eq:app-number-bfkl4-pair-kernel through
   eq:app-number-bfkl4-four-point-kernel, eq:app-number-bfkl4-dp-tensor and
   eq:app-number-bfkl4-current-insertion. Get only loads declarations.

     Runtime/eftrix-kernel -script Examples/OPMC/BFKL4DP.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/BFKL4DP.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/BFKL4DP.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/BFKL4DP.wl --resume stageDirectory [workers] [stageDirectory]

   Default output: BFKL4DP/Stages/Order<order>/. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[OPMCBFKL4PairWeights, OPMCBFKL4Kernel, OPMCBFKL4DPDetector,
  OPMCBFKL4DPRequest, OPMCBFKL4DPPresentation, OPMCBFKL4DPProblem];

OPMCBFKL4PairWeights = MapThread[
  <|"ParameterID" -> "OPMC." <> #1, "Declaration" -> <|
    "Expression" -> #2, "Domain" -> Reals, "Assumptions" -> {},
    "MassDimension" -> 0, "Presentation" -> <|"TeX" -> #3,
      "Name" -> "Intermediate scalar celestial weight"|>|>|> &,
  {{"j12", "j34"}, {j12, j34}, {"j_{12}", "j_{34}"}}];

(* Three integrated points: the pair centers u,v and the Fourier point z.
   Edge exponents mean inverse powers of squared celestial distances.
   All three weights are independent; integrals mean meromorphic continuation
   from their convergence domains, with no specialization of the pair weights. *)
OPMCBFKL4Kernel[points_List, lorentzSpin_, pairWeights_List] := Module[
  {d = SpacetimeDimension - 2, j = ScalarParameterExpression[lorentzSpin],
   a = ScalarParameterExpression[pairWeights[[1]]],
   b = ScalarParameterExpression[pairWeights[[2]]], rows, gamma},
  rows = {{"u", points[[1]], -a/2}, {"u", points[[2]], -a/2},
    {points[[1]], points[[2]], a/2},
    {"v", points[[3]], -b/2}, {"v", points[[4]], -b/2},
    {points[[3]], points[[4]], b/2},
    {"u", "z", (a-j-b)/2}, {"v", "z", (b-j-a)/2},
    {"u", "v", d+(a+b+j)/2}};
  gamma[x_, power_] := Inactive[Power][Inactive[Gamma][x], power];
  Inactive[Apply][Times, {
    gamma[d+a, 1], gamma[(d+a)/2, -2],
    gamma[d+b, 1], gamma[(d+b)/2, -2],
    gamma[d+j, 1], gamma[(d+j+a-b)/2, -1], gamma[(d+j-a+b)/2, -1],
    <|"CelestialPoints" -> {"z", "u", "v"},
      "CelestialEdges" -> Map[<|"EdgePoints" -> Most[#], "EdgeExponent" -> Last[#]|> &, rows],
      "CelestialFourierPoint" -> "z", "CelestialFourierScale" -> ScalarParameterExpression[OPMCHardScale],
      "CelestialFourierVector" -> OPMCImpactParameter,
      "CelestialDirections" -> {NVector, NBarVector}, "CelestialScaling" -> 1|>}]
];

(* The ordered sum over four distinct legs absorbs S_4's 1/4!: relabeling
   its dummy particles makes every permutation identical before applying the
   Ward identity. Its one-target component is the sum over four target slots
   and ordered triples of distinct current particles. Move the target charge
   to the right BEFORE Q_n = -Q_c; only its replacement sum may repeat a
   current label. This retains the order on every coincident color line. *)
OPMCBFKL4DPDetector[lorentzSpin_, pairWeights_List] := Module[
  {triple = OPMCDPTriple, totalCharge = OPMCDPTotalCharge, particles,
   indices, terms, slots, points, charges},
  particles = Table[<|"ParticleCollection" -> triple, "ParticlePosition" -> k|>, {k, 3}];
  indices = Table[<|"IndexLabel" -> k, "IndexSpace" -> ColorAdjointSpace,
    "Variance" -> "Up", "Scope" -> <|"LocalScope" -> "OPMC.BFKL4DP"|>|>, {k, 2}][[{1, 1, 2, 2}]];
  terms = Table[
    slots = Delete[Range[4], target];
    points = Insert[<|"ParticleMomentum" -> #|> & /@ particles, NVector, target];
    charges = Append[MapThread[<|"ChargedParticle" -> #1, "ChargeIndex" -> #2|> &,
      {particles, indices[[slots]]}],
      <|"ChargedParticle" -> totalCharge, "ChargeIndex" -> indices[[target]]|>];
    Inactive[Apply][Times, {(-1/(ColorCount^2-1)),
      OPMCBFKL4Kernel[points, lorentzSpin, pairWeights], <|"ColorCharges" -> charges|>}],
    {target, 4}];
  <|"MeasurementID" -> "OPMC.BFKL4DP.1n", "Measurement" -> <|
    "Expression" -> <|"Collection" -> Inactive[Permutations][AllParticles, {3}],
      "BoundParticle" -> triple, "Reduction" -> Total,
      "Integrand" -> <|"Collection" -> AllParticles, "BoundParticle" -> totalCharge,
        "Reduction" -> Total, "Integrand" -> Inactive[Total][terms]|>|>,
    "Parameters" -> <|"HardScale" -> OPMCHardScale, "LorentzSpin" -> lorentzSpin,
      "PairWeight12" -> pairWeights[[1]], "PairWeight34" -> pairWeights[[2]],
      "Position" -> OPMCImpactParameter|>|>|>
];

OPMCBFKL4DPRequest[order_] := With[{request = OPMCRequest["OPMC.BFKL4DP.1n.Bare", order]},
  If[FailureQ[request], request,
    Append[request, "Specification" -> Append[request["Specification"],
      "Parameters" -> Join[request["Specification"]["Parameters"], OPMCBFKL4PairWeights]]]]];

OPMCBFKL4DPPresentation = <|
  "Name" -> "OPMC quartic double-Pomeron current-soft matrix element, single-target component",
  "TeX" -> "G_{4,\\mathrm{DP}}^{[1n]}",
  "Description" -> "Colour-averaged current-soft matrix element with the Bose-symmetric quartic double-singlet detector, after single-target beam factorization.",
  "Definitions" -> {
    "\\widehat C_{\\mathrm{DP},s}^{a_1a_2a_3a_4}=\\delta^{a_1a_2}\\delta^{a_3a_4}/(N_c^2-1)",
    "\\mathcal W_{\\mathrm{DP}}=\\mathcal S_4[K^{(4;s)}_{J_L;j_{12},j_{34}}\\widehat C_{\\mathrm{DP},s}]",
    "\\mathbf Q_n|X\\rangle=-\\mathbf Q_c|X\\rangle"
  }|>;

OPMCBFKL4DPProblem[request_] := OPMCProblem[request,
  Function[spin, OPMCBFKL4DPDetector[spin,
    CalculationParameter[request, #] & /@ {"OPMC.j12", "OPMC.j34"}]],
  OPMCBFKL4DPPresentation];

OPMCRunExample[OPMCBFKL4DPProblem, OPMCBFKL4DPRequest,
  $InputFileName, FileNameJoin[{DirectoryName[$InputFileName], "BFKL4DP"}]];
