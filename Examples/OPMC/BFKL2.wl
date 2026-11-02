(* OPMC bilinear BFKL detector in the quark current-soft matrix element.
   Get loads declarations without starting a calculation.

     Runtime/eftrix-kernel -script Examples/OPMC/BFKL2.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/BFKL2.wl --graphs [order] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/BFKL2.wl --assembly graphs.wxf [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/BFKL2.wl --resume stageDirectory [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/BFKL2.wl --numerical stageDirectory [workers]

   Default output: BFKL2/Stages/Order<order>/. *)

Get[FileNameJoin[{DirectoryName[$InputFileName], "Common.wl"}]];

ClearAll[
  OPMCDetectorDirections,
  OPMCCelestialKernel,
  OPMCCelestialRemainder,
  OPMCBFKLColorProduct,
  OPMCBFKL2Detector,
  OPMCBFKL2Request,
  OPMCBFKL2Presentation,
  OPMCBFKL2Problem
];

(* The measured directions are y = lambda x, the scale of the current-collinear
   directions; the power of every other direction comes from its mode. *)
OPMCDetectorDirections = <|"CelestialDirections" -> {NVector, NBarVector}, "CelestialScaling" -> 1|>;

(* Normalized pair kernel of the detector direction z,
     N_B Integrate[Exp[-I Q b.y] ((y1-y2)^2/((y-y1)^2 (y-y2)^2))^(-JL/2), y],
   with N_B = Gamma[dT+JL]/Gamma[(dT+JL)/2]^2. *)
OPMCCelestialKernel[first_, second_] := With[{
    exponent = -ScalarParameterExpression[OPMCLorentzSpinParameter]/2,
    delta = SpacetimeDimension - 2 + ScalarParameterExpression[OPMCLorentzSpinParameter]},
  Inactive[Apply][Times, {
    Inactive[Gamma][delta], Inactive[Power][Inactive[Gamma][delta/2], (-2)],
    Join[<|"CelestialPoints" -> {"z"}, "CelestialEdges" -> {
        <|"EdgePoints" -> {"z", first}, "EdgeExponent" -> exponent|>,
        <|"EdgePoints" -> {"z", second}, "EdgeExponent" -> exponent|>,
        <|"EdgePoints" -> {first, second}, "EdgeExponent" -> -exponent|>},
      "CelestialFourierPoint" -> "z",
      "CelestialFourierScale" -> ScalarParameterExpression[OPMCHardScale],
      "CelestialFourierVector" -> OPMCImpactParameter|>, OPMCDetectorDirections]}]];

(* The pair kernel minus its local limits, K_B w_first + K_B w_second. *)
OPMCCelestialRemainder[first_, second_] := OPMCCelestialKernel[first, second] /.
  kernel_?(RecordQ["CelestialKernel"]) :> <|"CelestialRemainderOf" -> kernel|>;

(* T_r.T_s on the cut, an ordered product with a repeated label when r = s. *)
OPMCBFKLColorProduct[first_, second_] := With[{
    index = <|"IndexLabel" -> "OPMC.BFKL", "IndexSpace" -> ColorAdjointSpace, "Variance" -> "Up",
      "Scope" -> <|"LocalScope" -> "OPMC.BFKL"|>|>},
  <|"ColorCharges" -> {<|"ChargedParticle" -> first, "ChargeIndex" -> index|>,
    <|"ChargedParticle" -> second, "ChargeIndex" -> index|>}|>];

(* D_B on a final state with the beam legs at y -> infinity: normal ordered
   pairs of cut particles, and the beam color Q_n = -Q_c of a colorless state
   acting on every pair of cut particles, for both orders of the beam leg. A
   pair of distinct particles then carries the kernel minus its local limits;
   the terms with r = s are their color Casimirs. *)
OPMCBFKL2Detector[lorentzSpinParameter_] := With[{
    first = <|"ParticleCollection" -> CandidateParticle, "ParticlePosition" -> 1|>,
    second = <|"ParticleCollection" -> CandidateParticle, "ParticlePosition" -> 2|>},
  <|"MeasurementID" -> "OPMC.BFKL2", "Measurement" -> <|
    "Expression" -> Inactive[Total][{
      <|"Collection" -> Inactive[Permutations][AllParticles, {2}], "BoundParticle" -> CandidateParticle,
        "Reduction" -> Total, "Integrand" -> Inactive[Apply][Times, {
          OPMCCelestialRemainder[<|"ParticleMomentum" -> first|>, <|"ParticleMomentum" -> second|>],
          OPMCBFKLColorProduct[first, second]}]|>,
      <|"Collection" -> Inactive[Tuples][AllParticles, 1], "BoundParticle" -> CandidateParticle,
        "Reduction" -> Total, "Integrand" -> Inactive[Apply][Times, {(-2),
          OPMCCelestialKernel[<|"ParticleMomentum" -> first|>, NVector],
          OPMCBFKLColorProduct[first, first]}]|>}],
    "Parameters" -> <|"HardScale" -> OPMCHardScale,
      "LorentzSpin" -> lorentzSpinParameter, "Position" -> OPMCImpactParameter|>
  |>|>];

OPMCBFKL2Request[order_] := OPMCRequest["OPMC.BFKL2.Bare", order];

OPMCBFKL2Presentation = <|
  "Name" -> "OPMC bilinear BFKL current-soft joint matrix element",
  "TeX" -> "G_B",
  "Description" -> "Colour-averaged vacuum matrix element of the beam-factorized current-soft operator and its conjugate, weighted by the impact-parameter BFKL detector.",
  "Definitions" -> {
    "O=\\bar\\xi_{\\bar n} W_{\\bar n} Y_{\\bar n}^{\\dagger} Y_n",
    "G_B=\\frac{1}{N_c}\\operatorname{Tr}_c\\langle 0|\\bar T\\, O^{\\dagger}\\,\\widetilde D_B\\,T\\,O|0\\rangle"
  }
|>;

(* Transverse momentum of the whole final state vanishes in the DIS frame: the
   detector phases carry every recoil, the source no phase. *)
OPMCBFKL2Problem[request_] := Module[{problem = OPMCProblem[request, OPMCBFKL2Detector, OPMCBFKL2Presentation], contract},
  If[FailureQ[problem], Return[problem]];
  contract = problem["SourceContract"];
  contract[["Insertions", "AntiTInsertion", "Insertion", "Position"]] = 0;
  Join[problem, <|"SourceContract" -> contract,
    "CutStateKinematics" -> <|"Kinematics" -> <|"Constraints" -> {
      <|"ConstraintID" -> "NBarCollinear", "MomentumConstraint" -> <|
        "Projection" -> <|"ProjectionDirection" -> NVector|>,
        "Target" -> ScalarParameterExpression[OPMCHardScale]|>|>,
      <|"ConstraintID" -> All, "MomentumConstraint" -> <|
        "Projection" -> <|"TransverseSpace" -> TransverseSpace|>, "Target" -> 0|>|>
    }|>|>|>]
];

(* The impact parameter enters the measurement alone, so the point names the
   vector declared there; its square uses the parent metric of the geometry. *)
OPMCNumericalPoint[assembly_Association] := Module[{b, geometry = assembly["Declarations"]["Geometry"], metric},
  b = SelectFirst[Lookup[assembly["Presentation"]["Parameters"], "Expression"], KeyExistsQ[geometry["Vectors"], #] &];
  metric = geometry["Vectors"][b]["Metric"];
  metric = Lookup[geometry["Metrics"][metric], "ParentSpace", metric];
  {ScalarParameterExpression[OPMCHardScale] -> 1, StrongCoupling -> 1, ColorCount -> 3,
    FundamentalCasimir -> 4/3, RapidityScale -> 1, Dot[b, metric, b] -> -1}
];

OPMCRunExample[OPMCBFKL2Problem, OPMCBFKL2Request,
  $InputFileName, FileNameJoin[{DirectoryName[$InputFileName], "BFKL2"}]];
