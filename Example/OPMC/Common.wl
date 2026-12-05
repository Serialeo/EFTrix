(* Shared by the OPMC Examples. Each Example pairs one source, the quark or the
   gluon current-soft operator, with one detector: quark DGLAP, gluon DGLAP,
   bilinear BFKL or energy flow. The parameters, the request with its ordered
   limits and the stage calls are common. *)

Needs["EFTrix`"];
Needs["EFTrix`Physics`"];
Needs["EFTrix`StageRunner`"];

ClearAll[
  OPMCHardScale,
  OPMCImpactParameter,
  OPMCLorentzSpinParameter,
  OPMCDimensionRegulator,
  OPMCAnalyticRapidityRegulator,
  OPMCDimensionalEpsilon,
  OPMCImpactParameterDetector,
  OPMCDGLAPDetector,
  OPMCQuarkDGLAPDetector,
  OPMCGluonDGLAPDetector,
  OPMCDetectorDirections,
  OPMCCelestialKernel,
  OPMCCelestialRemainder,
  OPMCBFKLColorProduct,
  OPMCBFKL2Detector,
  OPMCEnergyFlowDetector,
  OPMCSourceEmissionRules,
  OPMCCurrentSoftSource,
  OPMCCurrentSoftSourceContract,
  OPMCGluonBuildingBlock,
  OPMCGluonColorInsertion,
  OPMCGluonSourceEmissionRules,
  OPMCGluonCurrentSoftSource,
  OPMCGluonCurrentSoftSourceContract,
  OPMCRequest,
  OPMCEnergyFlowRequest,
  OPMCProblem,
  OPMCMeasuredProblem,
  OPMCGluonMeasuredProblem,
  OPMCGluonProblem,
  OPMCDGLAPPresentation,
  OPMCGluonSourcePresentation,
  OPMCNumericalPoint
];

(* Parameters and regulators. *)

OPMCHardScale = <|"ParameterID" -> "OPMC.Q", "Declaration" -> <|
    "Expression" -> (Q),
    "Domain" -> Reals,
    "Assumptions" -> {Q > 0},
    "MassDimension" -> 1,
    "Presentation" -> <|"TeX" -> "Q", "Name" -> "Hard scale"|>
  |>|>;

OPMCImpactParameter = ValidateExternalVector@<|"ExternalVector" -> "OPMC.b", "VectorSpace" -> TransverseSpace, "Declaration" -> <|
    "Domain" -> Reals,
    "MassDimension" -> -1,
    "Presentation" -> <|
      "TeX" -> "b_\\perp", "Name" -> "Transverse impact parameter"
    |>
  |>|>;

OPMCLorentzSpinParameter = <|"ParameterID" -> "OPMC.JL", "Declaration" -> <|
    "Expression" -> (JL),
    "Domain" -> Reals,
    "Assumptions" -> {},
    "MassDimension" -> 0,
    "Presentation" -> <|"TeX" -> "J_L", "Name" -> "Lorentz spin"|>
  |>|>;

OPMCDimensionRegulator = <|"ParameterID" -> "D", "Declaration" -> <|
    "Expression" -> (SpacetimeDimension),
    "Domain" -> Reals,
    "Assumptions" -> {},
    "MassDimension" -> 0,
    "Presentation" -> <|"TeX" -> "D", "Name" -> "Spacetime dimension"|>
  |>|>;

OPMCAnalyticRapidityRegulator = <|"ParameterID" -> "eta", "Declaration" -> <|
    "Expression" -> (AnalyticExponent),
    "Domain" -> Reals,
    "Assumptions" -> {},
    "MassDimension" -> 0,
    "Presentation" -> <|
      "TeX" -> "\\eta", "Name" -> "Analytic rapidity-regulator exponent"
    |>
  |>|>;

OPMCDimensionalEpsilon = <|"ParameterID" -> "OPMC.epsilon", "Declaration" -> <|
    "Expression" -> (epsilon),
    "Domain" -> Reals,
    "Assumptions" -> {},
    "MassDimension" -> 0,
    "Presentation" -> <|"TeX" -> "\\epsilon", "Name" -> "Dimensional regulator"|>
  |>|>;

(* Detectors. *)

(* The Q-normalized detector sums xi^weight exp[-i b_E.q_E] over the collection,
   xi=(n.p)/Q and q_E=Q p_E/(n.p). The inherited Lorentz transverse dot
   product is minus the Euclidean one, giving the +i phase below. *)
OPMCImpactParameterDetector[measurementID_String, collection_, weight_, parameters_Association] :=
  <|"MeasurementID" -> measurementID, "Measurement" -> <|
    "Expression" -> <|"Collection" -> collection, "BoundParticle" -> CandidateParticle, "Reduction" -> Total, "Integrand" -> Inactive[Apply][Times, {
        Inactive[Power][Inactive[Apply][Times, {
            <|"Metric" -> LorentzSpace, "LeftVector" -> NVector, "RightVector" -> <|"ParticleMomentum" -> CandidateParticle|>|>,
            Inactive[Power][ScalarParameterExpression[OPMCHardScale], (-1)]}], weight],
        Inactive[Exp][Inactive[Apply][Times, {
          (I), ScalarParameterExpression[OPMCHardScale],
          <|"Metric" -> LorentzSpace, "LeftVector" -> OPMCImpactParameter, "RightVector" -> <|"ParticleMomentum" -> CandidateParticle|>|>,
          Inactive[Power][<|"Metric" -> LorentzSpace, "LeftVector" -> NVector, "RightVector" -> <|"ParticleMomentum" -> CandidateParticle|>|>, (-1)]}]]}]|>,
    "Parameters" -> Join[<|"HardScale" -> OPMCHardScale|>, parameters, <|"Position" -> OPMCImpactParameter|>]
  |>|>;

(* The DGLAP detector counts the selected particles with weight 2-D-JL. *)
OPMCDGLAPDetector[measurementID_String, particleCondition_, lorentzSpinParameter_] :=
  OPMCImpactParameterDetector[measurementID, <|"ParticleCondition" -> particleCondition|>,
    Inactive[Total][{(2 - SpacetimeDimension),
      Inactive[Apply][Times, {(-1), ScalarParameterExpression[lorentzSpinParameter]}]}],
    <|"LorentzSpin" -> lorentzSpinParameter|>];

(* The quark detector counts quarks and antiquarks, the gluon detector gluons. *)
OPMCQuarkDGLAPDetector[lorentzSpinParameter_] := OPMCDGLAPDetector[
  "OPMC.QuarkDGLAP",
  <|"Observable" -> <|"Particle" -> CandidateParticle, "QuantumNumber" -> "FermionNumber"|>,
    "AllowedValues" -> {-1, 1}|>,
  lorentzSpinParameter
];

OPMCGluonDGLAPDetector[lorentzSpinParameter_] := OPMCDGLAPDetector[
  "OPMC.GluonDGLAP",
  <|"Observable" -> <|"ParticleSpin" -> CandidateParticle|>, "AllowedValues" -> {1}|>,
  lorentzSpinParameter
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

(* The energy-weighted sum over every cut particle, sum_i xi_i exp[-i b_E.q_E,i].
   Collinear splittings conserve energy and direction, so this detector is the
   unrenormalized energy flow and the poles of the matrix element are those of
   the source. *)
OPMCEnergyFlowDetector = OPMCImpactParameterDetector["OPMC.EnergyFlow", AllParticles, 1, <||>];

(* Quark source O = bar[xi]_nbar W_nbar Y_nbar^dagger Y_n. *)

(* DIS geometry in the model's W=P exp[-i g0 Integral v.A] convention.
   W_future transports 0 -> +infinity and transforms U(+infinity) W U^dagger(0).
   W_past transports -infinity -> 0 and transforms U(0) W U^dagger(-infinity).
   The outgoing nbar soft segment therefore precedes the incoming n segment:
     Y_nbar^dagger Y_n = W_nbar,future W_n,past.
   Their finite-endpoint gauge transformations cancel. The collinear factor
   multiplying bar[xi] must end at 0, hence Wbar=(W_n,future)^dagger.
   These path declarations determine coupling signs, i0 sides and noncommuting
   generator order together. Template momenta are incoming to the source;
   AntiT is the mathematical adjoint, not a separately copied rule list. *)
OPMCSourceEmissionRules = {
  SemiInfiniteWilsonEmissionRule["OPMC.Wbar.rule", "OPMC.Wbar",
    "NBarCollinearGluon", NVector, "Future", True],
  SemiInfiniteWilsonEmissionRule["OPMC.YbarDagger.rule", "OPMC.YbarDagger",
    "SoftGluon", NBarVector, "Future", False],
  SemiInfiniteWilsonEmissionRule["OPMC.Yn.rule", "OPMC.Yn",
    "SoftGluon", NVector, "Past", False]
};

OPMCCurrentSoftSource = <|"OperatorID" -> "OPMC.O", "Definition" -> <|
  "Expression" -> <|"OrderedOperators" -> {
    <|"SlotID" -> "OPMC.barXiNbar", "LocalField" -> <|
      "Field" -> "NBarCollinearAntiQuark", "Orientation" -> "Incoming"|>|>,
    <|"LineID" -> "OPMC.Wbar", "Definition" -> <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.Wbar.rule"}|>|>,
    <|"LineID" -> "OPMC.YbarDagger", "Definition" -> <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.YbarDagger.rule"}|>|>,
    <|"LineID" -> "OPMC.Yn", "Definition" -> <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.Yn.rule"}|>|>
  }|>,
  "OpenIndices" -> <|
    "Spin" -> <|"Reference" -> <|"SlotID" -> "OPMC.barXiNbar", "IndexName" -> "Dirac"|>, "Variance" -> "Down"|>,
    "Color" -> <|"Reference" -> <|"LineID" -> "OPMC.Yn", "Endpoint" -> "Right", "Channel" -> "FundamentalColor"|>, "Variance" -> "Down"|>
  |>,
  "EFTPower" -> 0
|>|>;

OPMCCurrentSoftSourceContract[presentation_Association] := <|"ContractID" -> "OPMC.CurrentSoft", "Definition" -> <|
  "Presentation" -> presentation,
  "TInsertion" -> <|"InsertionID" -> "OPMC.T", "Insertion" -> <|
    "Branch" -> "T", "Position" -> (0), "Operator" -> OPMCCurrentSoftSource|>|>,
  "AntiTInsertion" -> <|"InsertionID" -> "OPMC.AntiT", "Insertion" -> <|
    "Branch" -> "AntiT", "Position" -> (0),
    "Operator" -> OPMCCurrentSoftSource, "Conjugate" -> True|>|>,
  "SourceEmissionRules" -> OPMCSourceEmissionRules,
  "SourceMomentumMode" -> <|"Mode" -> "PositionSpace", "Convention" -> <|
    "FourierSign" -> -1, "MomentumSpace" -> LorentzSpace|>|>,
  "SourceContraction" -> Inactive[Apply][Times, {
    (1/ColorCount),
    Inactive[Power][(2 Pi), (SpacetimeDimension - 1)],
    <|"Tensor" -> "ColorFundamentalDelta", "Indices" -> {<|"OpenIndex" -> "AntiT", "Slot" -> "Color"|>, <|"OpenIndex" -> "T", "Slot" -> "Color"|>}, "Arguments" -> {}, "Properties" -> <|"AlgebraRole" -> "IdentityTensor", "AlgebraSpace" -> ColorFundamentalSpace,
        "MatrixSlots" -> {1, 2}|>|>,
    (1/2),
    <|"Tensor" -> "DiracSlash", "Indices" -> {<|"OpenIndex" -> "T", "Slot" -> "Spin"|>, <|"OpenIndex" -> "AntiT", "Slot" -> "Spin"|>}, "Arguments" -> {NVector}, "Properties" -> <|"AlgebraRole" -> "Slash", "AlgebraSpace" -> DiracSpace,
        "MatrixSlots" -> {1, 2}, "VectorArgument" -> 1|>|>
  }],
  "StatisticsConvention" -> <|"ConventionID" -> "CurrentSoftVacuum", "Orders" -> <|
    "BranchOrder" -> {"AntiT", "T"}, "ExternalSourceOrder" -> {"T", "AntiT"}|>|>,
  "RapidityRegulatorBinding" -> BecherBellAnalyticBinding
|>|>;

(* Gluon source O_g = B_perp Y_nbar^dagger Y_n in the adjoint representation.
   The transverse building block is declared once for every detector; its
   Wilson reference is the W_nbar direction n of the quark source. *)

OPMCGluonBuildingBlock = TransverseGaugeSourceFactor["OPMC.G.Bperp",
  "OPMC.G.Bperp.rule", "NBarCollinearGluon", NVector, NBarVector, "Future", True];

(* The adjoint component is 2 Tr[t^a U B U^dagger]. Keeping its free a
   makes the trace normalization explicit even with symbolic C_F and N_c. *)
OPMCGluonColorInsertion = Module[{id="OPMC.G.Color",index,a,l,r},
  index[name_,space_,variance_] := <|"IndexLabel"->{id,name},"IndexSpace"->space,
    "Variance"->variance,"Scope"-><|"LocalScope"->{"SourceFactor",id}|>|>;
  a=index["AdjointColor",ColorAdjointSpace,"Up"];
  l=index["LeftColor",ColorFundamentalSpace,"Up"];
  r=index["RightColor",ColorFundamentalSpace,"Down"];
  <|"Factor"-><|"FactorID"->id,"SourceFactor"-><|"EmissionRuleIDs"->{"OPMC.G.Color.rule"},
    "Indices"-><|"AdjointColor"->a,"LeftColor"->l,"RightColor"->r|>,"IndexBindings"->{},
    "LeftEndpoints"->{<|"EndpointChannel"->"FundamentalColor","EndpointIndex"->l|>},
    "RightEndpoints"->{<|"EndpointChannel"->"FundamentalColor","EndpointIndex"->r|>}|>|>,
    "EmissionRules"->{<|"RuleID"->"OPMC.G.Color.rule","Emission"-><|
      "OwnerID"->id,"Multiplicity"->0,"PerturbativeOrderName"->"StrongCoupling",
      "PerturbativeOrderPerEmission"->1,"RaySlots"->{},
      "Kernel"-><|"Tensor"->"ColorGenerator","Indices"->{a,l,r},"Arguments"->{},
        "Properties"-><|"AlgebraRole"->"LieGenerator","AlgebraSpace"->ColorFundamentalSpace,
          "AdjointSpace"->ColorAdjointSpace,"GeneratorSlot"->1,"MatrixSlots"->{2,3}|>|>,
      "IndexBindings"->{},"PerturbativeOrder"-><|"StrongCoupling"->0|>,"EFTPowerShift"->0|>|>}|>
];

OPMCGluonSourceEmissionRules = Join[OPMCGluonColorInsertion["EmissionRules"],
  OPMCGluonBuildingBlock["EmissionRules"], {
  SemiInfiniteWilsonEmissionRule["OPMC.G.YbarDagger.rule", "OPMC.G.YbarDagger",
    "SoftGluon", NBarVector, "Future", False],
  SemiInfiniteWilsonEmissionRule["OPMC.G.Yn.rule", "OPMC.G.Yn",
    "SoftGluon", NVector, "Past", False],
  SemiInfiniteWilsonEmissionRule["OPMC.G.YnDagger.rule", "OPMC.G.YnDagger",
    "SoftGluon", NVector, "Past", True],
  SemiInfiniteWilsonEmissionRule["OPMC.G.Ybar.rule", "OPMC.G.Ybar",
    "SoftGluon", NBarVector, "Future", True]
}];

(* Matrix form of adjoint transport: U^{ba} t^a = U t^b U^dagger.
   The soft chains have ordinary matrix variances. *)
OPMCGluonSourceEmissionRules = OPMCGluonSourceEmissionRules /.
  i : KeyValuePattern[{"IndexLabel" -> {line_String,"OperatorEndpoint","FundamentalColor","Right"},
    "IndexSpace" -> _,"Variance" -> _,"Scope" -> _}] :>
      Append[i,"Variance" -> "Down"];

OPMCGluonCurrentSoftSource = <|"OperatorID" -> "OPMC.G.O", "Definition" -> <|
  "Expression" -> <|"OrderedOperators" -> {
    OPMCGluonColorInsertion["Factor"],
    <|"LineID" -> "OPMC.G.YbarDagger", "Definition" -> <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.G.YbarDagger.rule"}|>|>,
    <|"LineID" -> "OPMC.G.Yn", "Definition" -> <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.G.Yn.rule"}|>|>,
    OPMCGluonBuildingBlock["Factor"],
    <|"LineID" -> "OPMC.G.YnDagger", "Definition" -> <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.G.YnDagger.rule"}|>|>,
    <|"LineID" -> "OPMC.G.Ybar", "Definition" -> <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.G.Ybar.rule"}|>|>
  }|>,
  "OpenIndices" -> <|
    "Lorentz" -> <|"Reference" -> <|"FactorID" -> "OPMC.G.Bperp","IndexName" -> "Lorentz"|>,"Variance" -> "Down"|>,
    "Color" -> <|"Reference" -> <|"FactorID" -> "OPMC.G.Color","IndexName" -> "AdjointColor"|>,"Variance" -> "Down"|>,
    "LeftColor" -> <|"Reference" -> <|"FactorID" -> "OPMC.G.Color","IndexName" -> "LeftColor"|>,"Variance" -> "Down"|>,
    "RightColor" -> <|"Reference" -> <|"LineID" -> "OPMC.G.Ybar","Endpoint" -> "Right","Channel" -> "FundamentalColor"|>,"Variance" -> "Up"|>
  |>, "EFTPower" -> 0|>|>;

OPMCGluonCurrentSoftSourceContract[presentation_Association] := Module[
  {ref, metricContraction},
  ref[branch_,slot_] := <|"OpenIndex" -> branch,"Slot" -> slot|>;
  (* Every B_perp vertex obeys n.B_perp = nbar.B_perp = 0, so
     g_perp^(mu nu) B_perp_mu B_perp_nu = g^(mu nu) B_perp_mu B_perp_nu.
     The transverse polarization average -1/(D-2) is unchanged. *)
  metricContraction =
    <|"Tensor" -> "MetricTensor","Indices" -> {ref["T","Lorentz"],ref["AntiT","Lorentz"]},
      "Arguments" -> {},"Properties" -> <|"AlgebraRole" -> "Metric","TensorSpace" -> LorentzSpace|>|>;
  <|"ContractID" -> "OPMC.G.CurrentSoft","Definition" -> <|
    "Presentation" -> presentation,
    "TInsertion" -> <|"InsertionID" -> "OPMC.G.T","Insertion" -> <|
      "Branch" -> "T","Position" -> 0,"Operator" -> OPMCGluonCurrentSoftSource|>|>,
    "AntiTInsertion" -> <|"InsertionID" -> "OPMC.G.AntiT","Insertion" -> <|
      "Branch" -> "AntiT","Position" -> 0,"Operator" -> OPMCGluonCurrentSoftSource,"Conjugate" -> True|>|>,
    "SourceEmissionRules" -> OPMCGluonSourceEmissionRules,
    "SourceMomentumMode" -> <|"Mode" -> "PositionSpace","Convention" -> <|
      "FourierSign" -> -1,"MomentumSpace" -> LorentzSpace|>|>,
    (* Each source contributes 2 Tr[t^a U B U^dagger]. 2Q converts the
       elementary vector cut normalization to the quark-source Born value. *)
    "SourceContraction" -> Inactive[Apply][Times, {
      -8 ScalarParameterExpression[OPMCHardScale]/((ColorCount^2-1)(SpacetimeDimension-2)),
      Inactive[Power][2 Pi,SpacetimeDimension-1],metricContraction,
      <|"Tensor" -> "ColorAdjointDelta","Indices" -> {ref["AntiT","Color"],ref["T","Color"]},
        "Arguments" -> {},"Properties" -> <|"AlgebraRole" -> "IdentityTensor","AlgebraSpace" -> ColorAdjointSpace,"MatrixSlots" -> {1,2}|>|>,
      <|"Tensor" -> "ColorFundamentalDelta","Indices" -> {ref["T","LeftColor"],ref["T","RightColor"]},
        "Arguments" -> {},"Properties" -> <|"AlgebraRole" -> "IdentityTensor","AlgebraSpace" -> ColorFundamentalSpace,"MatrixSlots" -> {1,2}|>|>,
      <|"Tensor" -> "ColorFundamentalDelta","Indices" -> {ref["AntiT","LeftColor"],ref["AntiT","RightColor"]},
        "Arguments" -> {},"Properties" -> <|"AlgebraRole" -> "IdentityTensor","AlgebraSpace" -> ColorFundamentalSpace,"MatrixSlots" -> {1,2}|>|>}],
    "StatisticsConvention" -> <|"ConventionID" -> "GluonCurrentSoftVacuum","Orders" -> <|
      "BranchOrder" -> {"AntiT","T"},"ExternalSourceOrder" -> {"T","AntiT"}|>|>,
    "RapidityRegulatorBinding" -> BecherBellAnalyticBinding|>|>
];

(* Requests. *)

(* The ordered limits of the OPMC moments: eta -> 0 at fixed D and generic
   J_L; the principal parts of the J_L poles that reach J_L = 2 - D, at
   fixed D; the Laurent series in epsilon with D = 4 - 2 epsilon; and the
   Taylor series in J_L about 2 - D of the remainder of those principal
   parts, through its declared order. *)
OPMCRequest[requestID_String, order_Integer?NonNegative] := <|"RequestID" -> requestID, "Request" -> <|
    "LoopOrder" -> order,
    "Goal" -> "OrderedExpansion",
    "Parameters" -> {OPMCHardScale, OPMCLorentzSpinParameter},
    "Regulators" -> {OPMCDimensionRegulator, OPMCAnalyticRapidityRegulator},
    "OrderedLimits" -> {
      <|"Operation" -> "Laurent", "Parameter" -> "eta", "Point" -> 0, "Order" -> 0|>,
      <|"Operation" -> "PrincipalParts", "Parameter" -> "OPMC.JL",
        "Point" -> (2 - SpacetimeDimension)|>,
      <|"Operation" -> "Laurent", "Parameter" -> "D", "Coordinate" -> OPMCDimensionalEpsilon,
        "Relation" -> (4 - 2 epsilon), "Point" -> 0, "Order" -> 0|>,
      <|"Operation" -> "Laurent", "Parameter" -> "OPMC.JL", "Point" -> (2 - SpacetimeDimension), "Order" -> 1|>
    }
  |>|>;

OPMCRequest[_String, order_] := Failure[
  "NonNegativeOPMCLoopOrderRequired",
  <|"LoopOrder" -> HoldForm[order]|>
];

(* The energy-flow detector has no Lorentz spin: the OPMC ordered limits
   without the J_L steps. *)
OPMCEnergyFlowRequest[requestID_String, order_] := With[{request = OPMCRequest[requestID, order]},
  If[FailureQ[request], request,
    Append[request, "Request" -> Join[request["Request"], <|
      "Parameters" -> DeleteCases[request["Request"]["Parameters"], OPMCLorentzSpinParameter],
      "OrderedLimits" -> DeleteCases[request["Request"]["OrderedLimits"],
        KeyValuePattern["Parameter" -> "OPMC.JL"]]|>]]]];

(* Problems. *)

(* The soft sector and the zero-bin subtractions declared by the model's
   power counting are integrated over the full homogeneous region.
   Energy conservation bounds soft plus momenta only at
   k^+ ~ Q, which is n-bar-collinear scaling; it is not a leading-power
   constraint and is not declared.
   The transverse momentum of the whole current sector X_c vanishes: the
   detector phases w_r(b) carry every recoil and the source has no phase. *)
OPMCProblem[
  request : (KeyValuePattern[{"RequestID" -> _, "Request" -> _Association}]?(RecordQ["CalculationRequest"])),
  detector_, presentation_Association
] := Module[{lorentzSpinParameter},
  lorentzSpinParameter = CalculationParameter[request, "OPMC.JL"];
  If[FailureQ[lorentzSpinParameter], Return[lorentzSpinParameter]];
  OPMCMeasuredProblem[request, detector[lorentzSpinParameter], presentation]
];

OPMCProblem[request_, _, _Association] := Failure[
  "InvalidOPMCRequest",
  <|"Request" -> HoldForm[request]|>
];

(* A detector without Lorentz spin enters the problem directly. *)
OPMCMeasuredProblem[request_, measurement_Association, presentation_Association] :=
  <|
    "Model" -> WithCutPolarizationReference[SCET2Model, NVector],
    "SourceContract" -> OPMCCurrentSoftSourceContract[presentation],
    "Request" -> request,
    "Measurement" -> measurement,
    "CutStateKinematics" -> <|"Kinematics" -> <|"Constraints" -> {
      <|"ConstraintID" -> "NBarCollinear", "MomentumConstraint" -> <|
        "Projection" -> <|"ProjectionDirection" -> NVector|>,
        "Target" -> ScalarParameterExpression[OPMCHardScale]|>|>,
      <|"ConstraintID" -> All, "MomentumConstraint" -> <|
        "Projection" -> <|"TransverseSpace" -> TransverseSpace|>, "Target" -> 0|>|>
    }|>|>,
    "CutScheme" -> PhysicalCutScheme["CurrentSoft",
      {"NBarCollinearQuarkCut", "NBarCollinearAntiQuarkCut",
        "NBarCollinearGluonCut", "SoftQuarkCut", "SoftAntiQuarkCut", "SoftGluonCut"}, True]
  |>;

OPMCGluonMeasuredProblem[request_,measurement_Association,presentation_Association] :=
  Module[{problem,model,definition,parameters,parameter,declaration},
    problem=OPMCMeasuredProblem[request,measurement,presentation];
    model=problem["Model"];definition=model["Definition"];parameters=definition["Parameters"];
    parameter=parameters["FundamentalCasimir"];declaration=parameter["Declaration"];
    (* SU(N_c), already fixed by d_A=N_c^2-1 and T_F=1/2, written explicitly
       because both N_c and C_F occur in the exported mathematical objects. *)
    declaration=Append[declaration,"Assumptions" -> Append[declaration["Assumptions"],
      2 ColorCount FundamentalCasimir == ColorCount^2-1]];
    parameter=Append[parameter,"Declaration"->declaration];
    parameters=Append[parameters,"FundamentalCasimir"->parameter];
    definition=Append[definition,"Parameters"->parameters];
    model=Append[model,"Definition"->definition];
    Join[problem,<|"Model"->model,"SourceContract"->OPMCGluonCurrentSoftSourceContract[presentation]|>]
  ];

OPMCGluonProblem[request_,detector_,presentation_Association] :=
  OPMCGluonMeasuredProblem[request,detector[CalculationParameter[request,"OPMC.JL"]],presentation];

(* The quark-source presentation of the quark and gluon DGLAP detectors. *)
OPMCDGLAPPresentation[particleName_String, particleTeX_String] := <|
  "Name" -> "OPMC " <> particleName <> " current-soft joint matrix element",
  "TeX" -> "G_" <> particleTeX,
  "Description" -> "Colour-averaged vacuum matrix element of the beam-factorized current-soft operator and its conjugate, weighted by the impact-parameter " <> particleName <> " DGLAP detector.",
  "Definitions" -> {
    "O=\\bar\\xi_{\\bar n} W_{\\bar n} Y_{\\bar n}^{\\dagger} Y_n",
    "G_" <> particleTeX <> "=\\frac{1}{N_c}\\operatorname{Tr}_c\\langle 0|\\bar T\\, O^{\\dagger}\\,\\widetilde D_" <> particleTeX <> "(b)\\,T\\,O|0\\rangle"
  }
|>;

OPMCGluonSourcePresentation[label_String] := <|
  "Name" -> "OPMC gluon source with "<>label<>" detector", "TeX" -> "G_g",
  "Description" -> "Adjoint-color and transverse-polarization averaged gluon current-soft matrix element.",
  "Definitions" -> {"O_g^{\\mu,a}=\\mathcal B_{\\bar n\\perp}^{\\mu,b}\\mathcal Y_{\\bar n}^{\\dagger bc}\\mathcal Y_n^{ca}"}|>;

OPMCStagePath[scriptFile_String] :=
  With[{root=FileNameJoin[{DirectoryName[scriptFile],FileBaseName[scriptFile],"Stages"}]},
    Function[order,FileNameJoin[{root,"Order"<>ToString[order]}]]];

(* The numerical point is an explicit problem input. The impact parameter
   enters the measurement alone, so the point names the vector declared there;
   its transverse square uses the parent metric of the compiled geometry. *)
OPMCNumericalPoint[assembly_Association] := Module[{b,geometry,metric},
  geometry=assembly["Declarations"]["Geometry"];
  b=SelectFirst[Lookup[assembly["Presentation"]["Parameters"],"Expression"],KeyExistsQ[geometry["Vectors"],#]&];
  Join[{ScalarParameterExpression[OPMCHardScale]->1,StrongCoupling->1,ColorCount->3,
    FundamentalCasimir->4/3,FlavorCount->5,RapidityScale->1},
    If[MissingQ[b],{},
      metric=geometry["Vectors"][b]["Metric"];
      metric=Lookup[geometry["Metrics"][metric],"ParentSpace",metric];
      {Dot[b,metric,b]->-1}]]
];
