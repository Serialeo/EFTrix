(* Shared by the light-ray matching Examples: QCD with the local gluon source
   O = (1/4) F^a F^a or the quark current J^mu = psibar gamma^mu psi at rest,
   and the DGLAP detectors of C.-H. Chang, H. Chen, D. Simmons-Duffin and
   H. X. Zhu, arXiv:2506.06431. Only the source, the detected particles and
   the ordered limits differ between the Examples. *)

Needs["EFTrix`"];
Needs["EFTrix`Physics`"];
Get[FileNameJoin[{ParentDirectory[DirectoryName[$InputFileName]], "Runner.wl"}]];

ClearAll[LRMSourceMass, LRMLorentzSpin, LRMDimensionRegulator, LRMDimensionalEpsilon,
  LRMGluonSourceFactor, LRMGluonSource, LRMQuarkSource, LRMGluonSourceInsertion,
  LRMQuarkSourceInsertion, LRMSourceContract, LRMDGLAPDetector, LRMBFKLDetector,
  LRMGluonCollection, LRMQuarkCollection, LRMLaurentInEpsilon, LRMExpansionAtTwoMinusD, LRMRequest,
  LRMProblem, LRMNumericalPoint];

(* The source momentum p is at rest: p = Q (n + nbar)/2, so p^2 = Q^2 and the
   energy of a particle is E = p.k/Q = (n.k + nbar.k)/2. *)
LRMSourceMass = <|"ParameterID" -> "LRM.Q", "Declaration" -> <|
    "Expression" -> (Q), "Domain" -> Reals, "Assumptions" -> {Q > 0}, "MassDimension" -> 1,
    "Presentation" -> <|"TeX" -> "Q", "Name" -> "Source invariant mass"|>|>|>;

LRMLorentzSpin = <|"ParameterID" -> "LRM.JL", "Declaration" -> <|
    "Expression" -> (JL), "Domain" -> Reals, "Assumptions" -> {}, "MassDimension" -> 0,
    "Presentation" -> <|"TeX" -> "J_L", "Name" -> "Lorentz spin"|>|>|>;

LRMDimensionRegulator = <|"ParameterID" -> "D", "Declaration" -> <|
    "Expression" -> (SpacetimeDimension), "Domain" -> Reals, "Assumptions" -> {}, "MassDimension" -> 0,
    "Presentation" -> <|"TeX" -> "D", "Name" -> "Spacetime dimension"|>|>|>;

LRMDimensionalEpsilon = <|"ParameterID" -> "LRM.epsilon", "Declaration" -> <|
    "Expression" -> (epsilon), "Domain" -> Reals, "Assumptions" -> {}, "MassDimension" -> 0,
    "Presentation" -> <|"TeX" -> "\\epsilon", "Name" -> "Dimensional regulator"|>|>|>;

(* O = (1/(4 N_c)) Tr_adj F^2 = (1/4) F^a_{mu nu} F^{a mu nu}. *)
LRMGluonSourceFactor = FieldStrengthSquaredSourceFactor["LRM.F2", "LRM.F2.rule", "HardGluon", 1/4];

LRMGluonSource = <|"OperatorID" -> "LRM.O", "Definition" -> <|
  "Expression" -> <|"OrderedOperators" -> {LRMGluonSourceFactor["Factor"]}|>,
  "OpenIndices" -> <||>, "EFTPower" -> 0|>|>;

(* J^mu = psibar gamma^mu psi of one flavor. The color indices of psibar and psi
   are contracted by the operator; their Dirac indices stay open and gamma^mu
   is placed in the source contraction. *)
LRMQuarkSource = <|"OperatorID" -> "LRM.J", "Definition" -> <|
  "Expression" -> <|"OrderedOperators" -> {
    <|"SlotID" -> "LRM.J.psibar", "LocalField" -> <|"Field" -> "HardAntiQuark", "Orientation" -> "Incoming"|>|>,
    <|"SlotID" -> "LRM.J.psi", "LocalField" -> <|"Field" -> "HardQuark", "Orientation" -> "Outgoing"|>|>}|>,
  "OpenIndices" -> <|
    "BarDirac" -> <|"FieldIndex" -> <|"FieldSlot" -> "LRM.J.psibar", "IndexName" -> "Dirac"|>, "Variance" -> "Down"|>,
    "Dirac" -> <|"FieldIndex" -> <|"FieldSlot" -> "LRM.J.psi", "IndexName" -> "Dirac"|>, "Variance" -> "Up"|>|>,
  "EFTPower" -> 0|>|>;

(* Each source with its emission rules, the contraction of the open indices
   of O(p) and O(-p), and its statistics. For the current,
   -g_{mu nu} [gamma^mu]_{psibar psi}(T) [gamma^nu]_{psibar psi}(AntiT): the
   adjoint branch exchanges the roles of the two open Dirac indices. *)
LRMGluonSourceInsertion = <|"Operator" -> LRMGluonSource,
  "EmissionRules" -> LRMGluonSourceFactor["EmissionRules"], "Contraction" -> {},
  "Statistics" -> <|"ConventionID" -> "BosonicSourceVacuum", "Signs" -> <|
    "BranchOrder" -> {"AntiT", "T"}, "ExternalSourceOrder" -> {"T", "AntiT"},
    "PairingCrossingFactor" -> 1|>|>|>;

LRMQuarkSourceInsertion = Module[{ref, rho, gamma},
  ref[branch_, slot_] := <|"OpenIndex" -> branch, "Slot" -> slot|>;
  rho[name_, variance_] := <|"IndexLabel" -> {"LRM.J.Contraction", name}, "IndexSpace" -> LorentzSpace,
    "Variance" -> variance, "Scope" -> <|"LocalScope" -> {"SourceContraction", "LRM.J"}|>|>;
  gamma[lorentz_, left_, right_] := <|"Tensor" -> "DiracGamma", "Indices" -> {left, right, lorentz},
    "Arguments" -> {}, "Properties" -> <|"AlgebraRole" -> "Gamma", "AlgebraSpace" -> DiracSpace,
      "MatrixSlots" -> {1, 2}, "VectorIndexSlot" -> 3|>|>;
  <|"Operator" -> LRMQuarkSource, "EmissionRules" -> {},
    "Contraction" -> {-1,
      gamma[rho["Mu", "Up"], ref["T", "BarDirac"], ref["T", "Dirac"]],
      gamma[rho["Nu", "Up"], ref["AntiT", "Dirac"], ref["AntiT", "BarDirac"]],
      <|"Tensor" -> "MetricTensor", "Indices" -> {rho["Mu", "Down"], rho["Nu", "Down"]}, "Arguments" -> {},
        "Properties" -> <|"AlgebraRole" -> "Metric", "TensorSpace" -> LorentzSpace|>|>},
    "Statistics" -> <|"ConventionID" -> "BosonicSourceVacuum", "Signs" -> <|
      "BranchOrder" -> {"AntiT", "T"}, "ExternalSourceOrder" -> {"T", "AntiT"},
      "PairingCrossingFactor" -> 1|>|>|>];

(* The cut measure is d^Dk/(2Pi)^(D-1) delta+(k^2) and the declared momentum
   constraints are delta(n.P-Q) delta(nbar.P-Q) delta^(D-2)(P_perp)
   = delta^D(P-p)/2. The paper strips (2Pi)^D delta^D(p-P) from
   <0|O(-p) D(z) O(p)|0>. *)
LRMSourceContract[source_Association, presentation_Association] := <|
  "ContractID" -> source["Operator"]["OperatorID"], "Insertions" -> <|
  "Presentation" -> presentation,
  "TInsertion" -> <|"InsertionID" -> "LRM.T", "Insertion" -> <|
    "Branch" -> "T", "Position" -> (0), "Operator" -> source["Operator"]|>|>,
  "AntiTInsertion" -> <|"InsertionID" -> "LRM.AntiT", "Insertion" -> <|
    "Branch" -> "AntiT", "Position" -> (0), "Operator" -> source["Operator"], "Conjugate" -> True|>|>,
  "SourceEmissionRules" -> source["EmissionRules"],
  "SourceMomentumMode" -> <|"RoutingID" -> "PositionSpace", "Convention" -> <|
    "FourierSign" -> -1, "MomentumSpace" -> LorentzSpace|>|>,
  "SourceContraction" -> Inactive[Apply][Times, Join[{
    2, Inactive[Power][2 Pi, SpacetimeDimension]}, source["Contraction"]]],
  "StatisticsConvention" -> source["Statistics"]
|>|>;

(* The DGLAP detector at z = n, Eqs. (2.16)-(2.17): each detected particle,
   summed over spin and color, weighted by E^(2-D-J_L) delta^(D-2)(k^ - n^),
   with the energy E = (n.k + nbar.k)/2 and the unit vectors in the frame
   (n + nbar)/2, the rest frame of the source. *)
LRMDGLAPDetector[measurementID_String, collection_] := <|"MeasurementID" -> measurementID, "Measurement" -> <|
  "Expression" -> <|
    "Collection" -> collection,
    "BoundParticle" -> CandidateParticle, "Reduction" -> Total,
    "Integrand" -> Inactive[Apply][Times, {
      <|"DirectionDelta" -> <|"Direction" -> NVector, "ConjugateDirection" -> NBarVector,
        "Vector" -> <|"ParticleMomentum" -> CandidateParticle|>|>|>,
      Inactive[Power][
      Inactive[Apply][Times, {1/2, Inactive[Total][{
        <|"Metric" -> LorentzSpace, "LeftVector" -> NVector, "RightVector" -> <|"ParticleMomentum" -> CandidateParticle|>|>,
        <|"Metric" -> LorentzSpace, "LeftVector" -> NBarVector, "RightVector" -> <|"ParticleMomentum" -> CandidateParticle|>|>}]}],
      Inactive[Total][{(2 - SpacetimeDimension),
        Inactive[Apply][Times, {(-1), ScalarParameterExpression[LRMLorentzSpin]}]}]]}]|>,
  "Parameters" -> <|"LorentzSpin" -> LRMLorentzSpin|>|>|>;

(* The BFKL detector at z = n, Eq. (94): N_B Integral D z1 D z2
   (2z1.z2/((2z.z1)(2z.z2)))^(-J_L/2) :N^c(z1) N^c(z2):, N_B =
   Gamma[D-2+J_L]/Gamma[(D-2+J_L)/2]^2. The color density N^c(z1) puts T^c on
   each particle in direction z1 = k/E, so on a final state it is the sum over
   ordered pairs of distinct particles of
   T_i.T_j (2k_i.k_j/((2n.k_i)(2n.k_j)))^(-J_L/2), the same at every order.
   Every colored particle is charged, the ghosts too: they cancel the
   unphysical gluon polarizations of the Feynman-gauge cut sum. *)
LRMBFKLDetector[measurementID_String] := With[{
    first = <|"ParticleCollection" -> CandidateParticle, "ParticlePosition" -> 1|>,
    second = <|"ParticleCollection" -> CandidateParticle, "ParticlePosition" -> 2|>,
    delta = SpacetimeDimension - 2 + ScalarParameterExpression[LRMLorentzSpin],
    charge = <|"IndexLabel" -> "LRM.BFKL", "IndexSpace" -> ColorAdjointSpace, "Variance" -> "Up",
      "Scope" -> <|"LocalScope" -> "LRM.BFKL"|>|>,
    dot = <|"Metric" -> LorentzSpace, "LeftVector" -> #1, "RightVector" -> #2|> &},
  <|"MeasurementID" -> measurementID, "Measurement" -> <|
    "Expression" -> <|
      "Collection" -> Inactive[Permutations][AllParticles, {2}],
      "BoundParticle" -> CandidateParticle, "Reduction" -> Total,
      "Integrand" -> Inactive[Apply][Times, {
        Inactive[Gamma][delta], Inactive[Power][Inactive[Gamma][delta/2], -2],
        Inactive[Power][Inactive[Apply][Times, {1/2,
          dot[<|"ParticleMomentum" -> first|>, <|"ParticleMomentum" -> second|>],
          Inactive[Power][dot[NVector, <|"ParticleMomentum" -> first|>], -1],
          Inactive[Power][dot[NVector, <|"ParticleMomentum" -> second|>], -1]}],
          -ScalarParameterExpression[LRMLorentzSpin]/2],
        <|"ColorCharges" -> {<|"ChargedParticle" -> first, "ChargeIndex" -> charge|>,
          <|"ChargedParticle" -> second, "ChargeIndex" -> charge|>}|>}]|>,
    "Parameters" -> <|"LorentzSpin" -> LRMLorentzSpin|>|>|>];


(* The cut gluons are summed with the Feynman-gauge -g, so a cut ghost or
   antighost is weighed as the gluon whose unphysical polarization it cancels:
   the gluon detector counts every particle of zero fermion number. The quark
   detector counts quarks and antiquarks. *)
LRMGluonCollection = <|"ParticleCondition" -> <|
  "Observable" -> <|"Particle" -> CandidateParticle, "QuantumNumber" -> "FermionNumber"|>,
  "AllowedValues" -> {0}|>|>;
LRMQuarkCollection = <|"ParticleCondition" -> <|
  "Observable" -> <|"Particle" -> CandidateParticle, "QuantumNumber" -> "FermionNumber"|>,
  "AllowedValues" -> {-1, 1}|>|>;

LRMLaurentInEpsilon = <|"Operation" -> "Laurent", "Parameter" -> "D", "Coordinate" -> LRMDimensionalEpsilon,
  "Relation" -> (4 - 2 epsilon), "Point" -> 0, "Order" -> 0|>;

(* Near J_L = 2 - D, where the BFKL and DGLAP trajectories meet: the principal
   parts of the J_L poles that reach 2 - D at fixed D, the Laurent series in
   epsilon, and the Taylor series in J_L about 2 - D of the remainder through
   the declared order. *)
LRMExpansionAtTwoMinusD[order_Integer?NonNegative] := {
  <|"Operation" -> "PrincipalParts", "Parameter" -> "LRM.JL", "Point" -> (2 - SpacetimeDimension)|>,
  LRMLaurentInEpsilon,
  <|"Operation" -> "Laurent", "Parameter" -> "LRM.JL", "Point" -> (2 - SpacetimeDimension), "Order" -> order|>};

LRMRequest[requestID_String, order_Integer?NonNegative, limits_List] := <|"RequestID" -> requestID,
  "Specification" -> <|
    "LoopOrder" -> order,
    "Goal" -> "OrderedExpansion",
    "Parameters" -> {LRMSourceMass, LRMLorentzSpin},
    "Regulators" -> {LRMDimensionRegulator},
    "OrderedLimits" -> limits
  |>|>;

LRMProblem[request_, source_Association, detector_Association, presentation_Association] := <|
  "Model" -> QCDModel,
  "SourceContract" -> LRMSourceContract[source, presentation],
  "Request" -> request,
  "Measurement" -> detector,
  "CutStateKinematics" -> <|"Kinematics" -> <|"Constraints" -> {
    <|"ConstraintID" -> All, "MomentumConstraint" -> <|
      "Projection" -> <|"ProjectionDirection" -> NVector|>, "Target" -> ScalarParameterExpression[LRMSourceMass]|>|>,
    <|"ConstraintID" -> All, "MomentumConstraint" -> <|
      "Projection" -> <|"ProjectionDirection" -> NBarVector|>, "Target" -> ScalarParameterExpression[LRMSourceMass]|>|>,
    <|"ConstraintID" -> All, "MomentumConstraint" -> <|
      "Projection" -> <|"TransverseSpace" -> TransverseSpace|>, "Target" -> 0|>|>
  }|>|>,
  "CutScheme" -> PhysicalCutScheme["LRM.QCD", {"HardQuarkCut", "HardAntiQuarkCut",
    "HardGluonFeynmanCut", "HardGhostCut", "HardAntiGhostCut"}, False]
|>;

(* The point of the independent numerical check (--numerical). *)
LRMNumericalPoint[_Association] := {Q -> 1, StrongCoupling -> 1, ColorCount -> 3,
  FundamentalCasimir -> 4/3, JL -> -7/3};
