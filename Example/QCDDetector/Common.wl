(* Shared by the full-QCD Detector Examples. Each Example pairs one local QCD
   source, the quark vector current J^mu = bar[psi] gamma^mu psi or the gluon
   field-strength operator O_g = -F^2/4, at fixed timelike total momentum
   q = Q (n + nbar)/2 (q^2 = Q^2), with one impact-parameter-free light-ray
   detector on the celestial sphere: quark DGLAP, gluon DGLAP or bilinear BFKL.
   Everything runs in full massless QCD (QCDModel) without SCET II mode
   splitting, zero-bin subtractions, impact parameter b_perp or rapidity
   regulators. *)

Needs["EFTrix`"];
Needs["EFTrix`Physics`"];
Needs["EFTrix`StageRunner`"];

ClearAll[
  QCDDetectorHardScale,
  QCDDetectorLorentzSpinParameter,
  QCDDetectorDimensionRegulator,
  QCDDetectorDimensionalEpsilon,
  QCDLightRayDetector,
  QCDDGLAPDetector,
  QCDQuarkDGLAPDetector,
  QCDGluonDGLAPDetector,
  QCDBFKL2Detector,
  QCDQuarkVectorCurrentFactor,
  QCDQuarkVectorCurrentSource,
  QCDQuarkVectorCurrentContract,
  QCDGluonFieldStrengthFactor,
  QCDGluonFieldStrengthSource,
  QCDGluonFieldStrengthContract,
  QCDDetectorRequest,
  QCDDetectorMeasuredProblem,
  QCDDetectorProblem,
  QCDQuarkSourceProblem,
  QCDGluonSourceProblem,
  QCDQuarkSourcePresentation,
  QCDGluonSourcePresentation,
  QCDDetectorStagePath,
  QCDDetectorNumericalPoint
];

(* Parameters and regulators (no impact parameter b_perp, no rapidity regulator eta). *)

QCDDetectorHardScale = <|"ParameterID" -> "QCDDetector.Q", "Declaration" -> <|
    "Expression" -> (Q),
    "Domain" -> Reals,
    "Assumptions" -> {Q > 0},
    "MassDimension" -> 1,
    "Presentation" -> <|"TeX" -> "Q", "Name" -> "Hard scale"|>
  |>|>;

QCDDetectorLorentzSpinParameter = <|"ParameterID" -> "QCDDetector.JL", "Declaration" -> <|
    "Expression" -> (JL),
    "Domain" -> Reals,
    "Assumptions" -> {},
    "MassDimension" -> 0,
    "Presentation" -> <|"TeX" -> "J_L", "Name" -> "Lorentz spin"|>
  |>|>;

QCDDetectorDimensionRegulator = <|"ParameterID" -> "D", "Declaration" -> <|
    "Expression" -> (SpacetimeDimension),
    "Domain" -> Reals,
    "Assumptions" -> {},
    "MassDimension" -> 0,
    "Presentation" -> <|"TeX" -> "D", "Name" -> "Spacetime dimension"|>
  |>|>;

QCDDetectorDimensionalEpsilon = <|"ParameterID" -> "QCDDetector.epsilon", "Declaration" -> <|
    "Expression" -> (epsilon),
    "Domain" -> Reals,
    "Assumptions" -> {},
    "MassDimension" -> 0,
    "Presentation" -> <|"TeX" -> "\\epsilon", "Name" -> "Dimensional regulator"|>
  |>|>;

(* Detectors. *)

(* Localized light-ray detector at celestial direction n in the rest frame
   t = (n + nbar)/2 of q = Q t:
     D(n) = Sum_r DirectionDelta(n, nbar, p_r) ((n.p_r + nbar.p_r)/Q)^weight.
   Here (n.p_r + nbar.p_r)/Q = 2 t.p_r / Q = 2 E_r / Q = x_r is the rest-frame
   energy fraction. Because the local QCD source at P = Q t is rotationally
   invariant, RotationAverage integrates DirectionDelta over S^(D-2) to 1/Omega
   and replaces the three light-cone constraints by (1/2) delta^D(P - Q T). *)
QCDLightRayDetector[measurementID_String, collection_, weight_, parameters_Association] :=
  <|"MeasurementID" -> measurementID, "Measurement" -> <|
    "Expression" -> <|"Collection" -> collection, "BoundParticle" -> CandidateParticle, "Reduction" -> Total,
      "Integrand" -> Inactive[Apply][Times, {
        <|"DirectionDelta" -> <|
          "Direction" -> NVector,
          "ConjugateDirection" -> NBarVector,
          "Vector" -> <|"ParticleMomentum" -> CandidateParticle|>|>|>,
        Inactive[Power][Inactive[Apply][Times, {
          Inactive[Total][{
            <|"Metric" -> LorentzSpace, "LeftVector" -> NVector, "RightVector" -> <|"ParticleMomentum" -> CandidateParticle|>|>,
            <|"Metric" -> LorentzSpace, "LeftVector" -> NBarVector, "RightVector" -> <|"ParticleMomentum" -> CandidateParticle|>|>
          }],
          Inactive[Power][ScalarParameterExpression[QCDDetectorHardScale], (-1)]
        }], weight]
      }]|>,
    "Parameters" -> Join[<|"HardScale" -> QCDDetectorHardScale|>, parameters]
  |>|>;

(* The DGLAP detector counts the selected particles with weight 2 - D - J_L. *)
QCDDGLAPDetector[measurementID_String, particleCondition_, lorentzSpinParameter_] :=
  QCDLightRayDetector[measurementID, <|"ParticleCondition" -> particleCondition|>,
    Inactive[Total][{(2 - SpacetimeDimension),
      Inactive[Apply][Times, {(-1), ScalarParameterExpression[lorentzSpinParameter]}]}],
    <|"LorentzSpin" -> lorentzSpinParameter|>];

(* The quark detector counts quarks and antiquarks; the gluon detector counts
   gluons and (in Feynman-gauge cuts) the Faddeev-Popov ghosts that cancel
   their unphysical polarizations, i.e. all particles with FermionNumber = 0. *)
QCDQuarkDGLAPDetector[lorentzSpinParameter_] := QCDDGLAPDetector[
  "QCDDetector.QuarkDGLAP",
  <|"Observable" -> <|"Particle" -> CandidateParticle, "QuantumNumber" -> "FermionNumber"|>,
    "AllowedValues" -> {-1, 1}|>,
  lorentzSpinParameter
];

QCDGluonDGLAPDetector[lorentzSpinParameter_] := QCDDGLAPDetector[
  "QCDDetector.GluonDGLAP",
  <|"Observable" -> <|"Particle" -> CandidateParticle, "QuantumNumber" -> "FermionNumber"|>,
    "AllowedValues" -> {0}|>,
  lorentzSpinParameter
];

(* The bilinear BFKL detector at the celestial direction n,
     D_B(n) = N_B Sum_(r != s) (2 p_r.p_s/((2 n.p_r) (2 n.p_s)))^(-J_L/2) T_r.T_s,
     N_B = Gamma[D-2+J_L]/Gamma[(D-2+J_L)/2]^2,
   over the ordered pairs of cut particles. The source is a color singlet and
   every charged particle is in the cut, so no beam leg enters; a pair r = s
   has p_r.p_r = 0. Ghosts carry adjoint charges like the unphysical gluon
   polarizations they cancel. In units of the energy fractions 2 t.p/Q of the
   DGLAP detectors, D_B is homogeneous of degree zero in every momentum. *)
QCDBFKL2Detector[lorentzSpinParameter_] := Module[{spin, delta, first, second, momentum, dot, index},
  spin = ScalarParameterExpression[lorentzSpinParameter];
  delta = SpacetimeDimension - 2 + spin;
  first = <|"ParticleCollection" -> CandidateParticle, "ParticlePosition" -> 1|>;
  second = <|"ParticleCollection" -> CandidateParticle, "ParticlePosition" -> 2|>;
  momentum[particle_] := <|"ParticleMomentum" -> particle|>;
  dot[left_, right_] := <|"Metric" -> LorentzSpace, "LeftVector" -> left, "RightVector" -> right|>;
  index = <|"IndexLabel" -> "QCDDetector.BFKL", "IndexSpace" -> ColorAdjointSpace, "Variance" -> "Up",
    "Scope" -> <|"LocalScope" -> "QCDDetector.BFKL"|>|>;
  <|"MeasurementID" -> "QCDDetector.BFKL2", "Measurement" -> <|
    "Expression" -> <|"Collection" -> Inactive[Permutations][AllParticles, {2}],
      "BoundParticle" -> CandidateParticle, "Reduction" -> Total,
      "Integrand" -> Inactive[Apply][Times, {
        Inactive[Gamma][delta], Inactive[Power][Inactive[Gamma][delta/2], (-2)],
        Inactive[Power][Inactive[Apply][Times, {(1/2), dot[momentum[first], momentum[second]],
          Inactive[Power][dot[NVector, momentum[first]], (-1)],
          Inactive[Power][dot[NVector, momentum[second]], (-1)]}], -spin/2],
        <|"ColorCharges" -> {<|"ChargedParticle" -> first, "ChargeIndex" -> index|>,
          <|"ChargedParticle" -> second, "ChargeIndex" -> index|>}|>}]|>,
    "Parameters" -> <|"LorentzSpin" -> lorentzSpinParameter|>
  |>|>
];

(* Local QCD sources. *)

(* Conserved quark vector current J^mu = bar[psi] gamma^mu psi.
   All rays are declared in one local bilinear SourceFactor with open Lorentz
   index mu; AntiT is generated automatically by BranchConjugation. *)
QCDQuarkVectorCurrentFactor = Module[{id = "QCDDetector.Q.J", index, mu, cBar, c, dBar, d, antiSlot, quarkSlot, rule},
  index[name_, space_, variance_] := <|"IndexLabel" -> {id, name}, "IndexSpace" -> space,
    "Variance" -> variance, "Scope" -> <|"LocalScope" -> {"SourceFactor", id}|>|>;
  mu = index["Lorentz", LorentzSpace, "Up"];
  cBar = index["AntiQuarkColor", ColorFundamentalSpace, "Down"];
  dBar = index["AntiQuarkDirac", DiracSpace, "Down"];
  c = index["QuarkColor", ColorFundamentalSpace, "Up"];
  d = index["QuarkDirac", DiracSpace, "Up"];
  antiSlot = <|"SlotID" -> {id, "AntiQuark"}, "Field" -> "HardAntiQuark",
    "Slot" -> <|"Orientation" -> "Incoming", "Indices" -> {cBar, dBar}|>|>;
  quarkSlot = <|"SlotID" -> {id, "Quark"}, "Field" -> "HardQuark",
    "Slot" -> <|"Orientation" -> "Outgoing", "Indices" -> {c, d}|>|>;
  rule = <|"RuleID" -> "QCDDetector.Q.J.rule", "Emission" -> <|
    "OwnerID" -> id,
    "Multiplicity" -> 0,
    "PerturbativeOrderName" -> "StrongCoupling",
    "PerturbativeOrderPerEmission" -> 1,
    "RaySlots" -> {antiSlot, quarkSlot},
    "Kernel" -> Inactive[Apply][Times, {
      <|"Tensor" -> "ColorFundamentalDelta", "Indices" -> {cBar, c}, "Arguments" -> {},
        "Properties" -> <|"AlgebraRole" -> "IdentityTensor", "AlgebraSpace" -> ColorFundamentalSpace,
          "MatrixSlots" -> {1, 2}|>|>,
      <|"Tensor" -> "DiracGamma", "Indices" -> {dBar, d, mu}, "Arguments" -> {},
        "Properties" -> <|"AlgebraRole" -> "Gamma", "AlgebraSpace" -> DiracSpace,
          "MatrixSlots" -> {1, 2}, "VectorIndexSlot" -> 3|>|>
    }],
    "IndexBindings" -> {},
    "PerturbativeOrder" -> <|"StrongCoupling" -> 0|>,
    "EFTPowerShift" -> 0
  |>|>;
  <|"Factor" -> <|"FactorID" -> id, "SourceFactor" -> <|
      "EmissionRuleIDs" -> {"QCDDetector.Q.J.rule"},
      "Indices" -> <|"Lorentz" -> mu|>,
      "IndexBindings" -> {},
      "LeftEndpoints" -> {},
      "RightEndpoints" -> {}|>|>,
    "EmissionRules" -> {rule}|>
];

QCDQuarkVectorCurrentSource = <|"OperatorID" -> "QCDDetector.Q.J", "Definition" -> <|
  "Expression" -> QCDQuarkVectorCurrentFactor["Factor"],
  "OpenIndices" -> <|
    "Lorentz" -> <|"Reference" -> <|"FactorID" -> "QCDDetector.Q.J", "IndexName" -> "Lorentz"|>,
      "Variance" -> "Down"|>
  |>,
  "EFTPower" -> 0
|>|>;

(* Contract J^mu with J^{dagger nu} via -g_{mu nu} so the timelike Born
   matrix element is positive. *)
QCDQuarkVectorCurrentContract[presentation_Association] := <|"ContractID" -> "QCDDetector.QuarkVectorCurrent", "Definition" -> <|
  "Presentation" -> presentation,
  "TInsertion" -> <|"InsertionID" -> "QCDDetector.Q.T", "Insertion" -> <|
    "Branch" -> "T", "Position" -> (0), "Operator" -> QCDQuarkVectorCurrentSource|>|>,
  "AntiTInsertion" -> <|"InsertionID" -> "QCDDetector.Q.AntiT", "Insertion" -> <|
    "Branch" -> "AntiT", "Position" -> (0),
    "Operator" -> QCDQuarkVectorCurrentSource, "Conjugate" -> True|>|>,
  "SourceEmissionRules" -> QCDQuarkVectorCurrentFactor["EmissionRules"],
  "SourceMomentumMode" -> <|"Mode" -> "PositionSpace", "Convention" -> <|
    "FourierSign" -> -1, "MomentumSpace" -> LorentzSpace|>|>,
  "SourceContraction" -> Inactive[Apply][Times, {
    (-1),
    <|"Tensor" -> "MetricTensor",
      "Indices" -> {<|"OpenIndex" -> "T", "Slot" -> "Lorentz"|>, <|"OpenIndex" -> "AntiT", "Slot" -> "Lorentz"|>},
      "Arguments" -> {},
      "Properties" -> <|"AlgebraRole" -> "Metric", "TensorSpace" -> LorentzSpace|>|>
  }],
  "StatisticsConvention" -> <|"ConventionID" -> "QCDLocalCurrentVacuum", "Orders" -> <|
    "BranchOrder" -> {"AntiT", "T"}, "ExternalSourceOrder" -> {"T", "AntiT"}|>|>,
  "RapidityRegulatorBinding" -> None
|>|>;

(* Local color-singlet gluon scalar source O_g = -1/4 F^a_{mu nu} F^{a mu nu}. *)
QCDGluonFieldStrengthFactor = FieldStrengthSquaredSourceFactor[
  "QCDDetector.G.F2", "QCDDetector.G.F2.rule", "HardGluon", (-1/4)];

QCDGluonFieldStrengthSource = <|"OperatorID" -> "QCDDetector.G.O", "Definition" -> <|
  "Expression" -> QCDGluonFieldStrengthFactor["Factor"],
  "OpenIndices" -> <||>,
  "EFTPower" -> 0
|>|>;

QCDGluonFieldStrengthContract[presentation_Association] := <|"ContractID" -> "QCDDetector.GluonFieldStrength", "Definition" -> <|
  "Presentation" -> presentation,
  "TInsertion" -> <|"InsertionID" -> "QCDDetector.G.T", "Insertion" -> <|
    "Branch" -> "T", "Position" -> (0), "Operator" -> QCDGluonFieldStrengthSource|>|>,
  "AntiTInsertion" -> <|"InsertionID" -> "QCDDetector.G.AntiT", "Insertion" -> <|
    "Branch" -> "AntiT", "Position" -> (0),
    "Operator" -> QCDGluonFieldStrengthSource, "Conjugate" -> True|>|>,
  "SourceEmissionRules" -> QCDGluonFieldStrengthFactor["EmissionRules"],
  "SourceMomentumMode" -> <|"Mode" -> "PositionSpace", "Convention" -> <|
    "FourierSign" -> -1, "MomentumSpace" -> LorentzSpace|>|>,
  "SourceContraction" -> (1),
  "StatisticsConvention" -> <|"ConventionID" -> "QCDLocalScalarVacuum", "Orders" -> <|
    "BranchOrder" -> {"AntiT", "T"}, "ExternalSourceOrder" -> {"T", "AntiT"}|>|>,
  "RapidityRegulatorBinding" -> None
|>|>;

(* Requests. *)

(* Ordered expansion in full QCD (no rapidity-regulator eta step):
   the principal parts of the J_L poles that reach J_L = 2 - D at fixed D;
   the Laurent series in epsilon with D = 4 - 2 epsilon; and the Taylor series
   in J_L about 2 - D of the remainder of those principal parts. *)
QCDDetectorRequest[requestID_String, order_Integer?NonNegative] := <|"RequestID" -> requestID, "Request" -> <|
    "LoopOrder" -> order,
    "Goal" -> "OrderedExpansion",
    "Parameters" -> {QCDDetectorHardScale, QCDDetectorLorentzSpinParameter},
    "Regulators" -> {QCDDetectorDimensionRegulator},
    "OrderedLimits" -> {
      <|"Operation" -> "PrincipalParts", "Parameter" -> "QCDDetector.JL",
        "Point" -> (2 - SpacetimeDimension)|>,
      <|"Operation" -> "Laurent", "Parameter" -> "D", "Coordinate" -> QCDDetectorDimensionalEpsilon,
        "Relation" -> (4 - 2 epsilon), "Point" -> 0, "Order" -> 0|>,
      <|"Operation" -> "Laurent", "Parameter" -> "QCDDetector.JL", "Point" -> (2 - SpacetimeDimension), "Order" -> 1|>
    }
  |>|>;

QCDDetectorRequest[_String, order_] := Failure[
  "NonNegativeQCDDetectorLoopOrderRequired",
  <|"LoopOrder" -> HoldForm[order]|>
];

(* Problems. *)

(* Full massless QCD with total cut momentum fixed to q = Q (n + nbar)/2.
   Because q is timelike (q^2 = Q^2 > 0), virtual subgraphs attached to one
   source vertex are not scaleless, so vanishingSourceSubgraphs is False.
   The default physical gluon polarization reference in QCDModel is (n+nbar)/2,
   which is rotationally invariant around q. *)
QCDDetectorMeasuredProblem[sourceContract_Association, request_, measurement_Association] :=
  <|
    "Model" -> QCDModel,
    "SourceContract" -> sourceContract,
    "Request" -> request,
    "Measurement" -> measurement,
    "CutStateKinematics" -> <|"Kinematics" -> <|"Constraints" -> {
      <|"ConstraintID" -> All, "MomentumConstraint" -> <|
        "Projection" -> <|"ProjectionDirection" -> NVector|>,
        "Target" -> ScalarParameterExpression[QCDDetectorHardScale]|>|>,
      <|"ConstraintID" -> All, "MomentumConstraint" -> <|
        "Projection" -> <|"ProjectionDirection" -> NBarVector|>,
        "Target" -> ScalarParameterExpression[QCDDetectorHardScale]|>|>,
      <|"ConstraintID" -> All, "MomentumConstraint" -> <|
        "Projection" -> <|"TransverseSpace" -> TransverseSpace|>, "Target" -> 0|>|>
    }|>|>,
    "CutScheme" -> PhysicalCutScheme["FullQCD",
      {"HardQuarkCut", "HardAntiQuarkCut", "HardGluonFeynmanCut",
        "HardGhostCut", "HardAntiGhostCut"}, False]
  |>;

QCDDetectorProblem[
  sourceContract_Association,
  request : (KeyValuePattern[{"RequestID" -> _, "Request" -> _Association}]?(RecordQ["CalculationRequest"])),
  detector_
] := Module[{lorentzSpinParameter},
  lorentzSpinParameter = CalculationParameter[request, "QCDDetector.JL"];
  If[FailureQ[lorentzSpinParameter], Return[lorentzSpinParameter]];
  QCDDetectorMeasuredProblem[sourceContract, request, detector[lorentzSpinParameter]]
];

QCDDetectorProblem[_, request_, _] := Failure[
  "InvalidQCDDetectorRequest",
  <|"Request" -> HoldForm[request]|>
];

QCDQuarkSourceProblem[request_, detector_, presentation_Association] :=
  QCDDetectorProblem[QCDQuarkVectorCurrentContract[presentation], request, detector];

(* SU(N_c), already fixed by d_A = N_c^2 - 1 and T_F = 1/2, written explicitly
   because both N_c and C_F occur in the gluon-source matrix elements. *)
QCDGluonSourceProblem[request_, detector_, presentation_Association] := With[
  {problem = QCDDetectorProblem[QCDGluonFieldStrengthContract[presentation], request, detector]},
  If[FailureQ[problem], problem,
    MapAt[Append[#, 2 ColorCount FundamentalCasimir == ColorCount^2 - 1] &, problem,
      {"Model", "Definition", "Parameters", "FundamentalCasimir", "Declaration", "Assumptions"}]]];

(* Presentations. *)

QCDQuarkSourcePresentation[detectorName_String, detectorTeX_String] := <|
  "Name" -> "Full-QCD quark vector current with " <> detectorName <> " detector",
  "TeX" -> "W_{q," <> detectorTeX <> "}",
  "Description" -> "Full-QCD vacuum matrix element of the conserved quark vector current J^mu = bar[psi] gamma^mu psi at fixed timelike momentum q = Q(n+nbar)/2, weighted by the " <> detectorName <> " light-ray detector.",
  "Definitions" -> {
    "J^\\mu = \\bar\\psi \\gamma^\\mu \\psi",
    "W_{q," <> detectorTeX <> "} = -g_{\\mu\\nu}\\langle 0 | \\bar T\\, J^{\\dagger\\nu} \\, \\mathbb D_" <> detectorTeX <> "(n; J_L) \\, T\\, J^\\mu | 0 \\rangle"
  }
|>;

QCDGluonSourcePresentation[detectorName_String, detectorTeX_String] := <|
  "Name" -> "Full-QCD gluon field-strength source with " <> detectorName <> " detector",
  "TeX" -> "W_{g," <> detectorTeX <> "}",
  "Description" -> "Full-QCD vacuum matrix element of the local gluon operator O_g = -F^a_{mu nu} F^{a mu nu}/4 at fixed timelike momentum q = Q(n+nbar)/2, weighted by the " <> detectorName <> " light-ray detector.",
  "Definitions" -> {
    "O_g = -\\frac{1}{4} F^a_{\\mu\\nu} F^{a\\mu\\nu}",
    "W_{g," <> detectorTeX <> "} = \\langle 0 | \\bar T\\, O_g^{\\dagger} \\, \\mathbb D_" <> detectorTeX <> "(n; J_L) \\, T\\, O_g | 0 \\rangle"
  }
|>;

QCDDetectorStagePath[scriptFile_String] :=
  With[{root = FileNameJoin[{DirectoryName[scriptFile], FileBaseName[scriptFile], "Stages"}]},
    Function[order, FileNameJoin[{root, "Order" <> ToString[order]}]]];

QCDDetectorNumericalPoint[_Association] := {
  ScalarParameterExpression[QCDDetectorHardScale] -> 1,
  StrongCoupling -> 1,
  ColorCount -> 3,
  FundamentalCasimir -> 4/3,
  FlavorCount -> 5
};
