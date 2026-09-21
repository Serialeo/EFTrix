(* Current-soft joint matrix element, OPMC_Research.tex:
   eq:current-composite-operator-definition and eq:number-regulated-joint-matrix-element.
     O = bar[xi_nbar] W_nbar Y_nbar^dagger Y_n,
     G_i = (1/Nc) Tr_c <0_nbar 0_s| antiT O^dagger(b) D_i(c;b) T O(0) |0_nbar 0_s>.
   There is no n-collinear quark, hard-current gamma matrix, proton state, or
   amputation in this already beam-factorized matrix element.

   The scalar quark-source component uses the appendix's slash[n]/2 projector.
   The longitudinal and transverse label deltas select n.P_nbar=Q, P_nbar,perp=0;
   their Fourier normalization is (2 Pi)^(D-1). With the declared relativistic
   cut measure, this is the Born-normalized scalar matrix element, not an
   adjustable graph-dependent coefficient. No numerator or diagram is stored.

   The manuscript appendix's old eta regulator is not used here: the active
   project prescription remains the cut-authorized Becher--Bell regulator.
*)
Needs["EFTrix`"];
Needs["EFTrix`Physics`SCETII`"];
Get[FileNameJoin[{DirectoryName[$InputFileName], "QuarkDGLAPDetector.wl"}]];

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
  SCETIISemiInfiniteWilsonEmissionRule["OPMC.Wbar.rule", "OPMC.Wbar",
    "NBarCollinearGluon", SCETIINVector, "Future", True],
  SCETIISemiInfiniteWilsonEmissionRule["OPMC.YbarDagger.rule", "OPMC.YbarDagger",
    "SoftGluon", SCETIINBarVector, "Future", False],
  SCETIISemiInfiniteWilsonEmissionRule["OPMC.Yn.rule", "OPMC.Yn",
    "SoftGluon", SCETIINVector, "Past", False]
};

OPMCCurrentSoftSource = EFTSourceOperator["OPMC.O", <|
  "Expression" -> OrderedProduct[{
    LocalField["OPMC.barXiNbar", <|
      "Field" -> "NBarCollinearAntiQuark", "Orientation" -> "Incoming"|>],
    WilsonLine["OPMC.Wbar", <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.Wbar.rule"}|>],
    WilsonLine["OPMC.YbarDagger", <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.YbarDagger.rule"}|>],
    WilsonLine["OPMC.Yn", <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"OPMC.Yn.rule"}|>]
  }],
  "OpenIndices" -> <|
    "Spin" -> OperatorOpenIndex[FieldIndex["OPMC.barXiNbar", "Dirac"], "Down"],
    "Color" -> OperatorOpenIndex[WilsonEndpoint["OPMC.Yn", "Right", "FundamentalColor"], "Down"]
  |>,
  "QuantumNumbers" -> <||>,
  "EFTPower" -> 0
|>];

OPMCQuarkDGLAPSourceContract = SourceContract["OPMC.CurrentSoft", <|
  "TInsertion" -> OperatorInsertion["OPMC.T", <|
    "Branch" -> "T", "Position" -> IRScalar[0], "Operator" -> OPMCCurrentSoftSource|>],
  "AntiTInsertion" -> OperatorInsertion["OPMC.AntiT", <|
    "Branch" -> "AntiT", "Position" -> OPMCImpactParameter,
    "Operator" -> OPMCCurrentSoftSource, "Conjugate" -> True|>],
  "SourceEmissionRules" -> OPMCSourceEmissionRules,
  "SourceMomentumMode" -> SourceMomentumMode["PositionSpace", <|
    "FourierSign" -> -1, "MomentumSpace" -> SCETIILorentzSpace|>],
  "SourceContraction" -> IRProduct[{
    IRScalar[1/SCETIINc],
    IRPower[IRScalar[2 Pi], IRScalar[D - 1]],
    IRTensor["ColorFundamentalDelta",
      {SourceOpenIndex["AntiT", "Color"], SourceOpenIndex["T", "Color"]}, {},
      <|"AlgebraRole" -> "IdentityTensor", "AlgebraSpace" -> SCETIIColorFundamentalSpace,
        "MatrixSlots" -> {1, 2}|>],
    IRScalar[1/2],
    IRTensor["DiracSlash",
      {SourceOpenIndex["T", "Spin"], SourceOpenIndex["AntiT", "Spin"]}, {SCETIINVector},
      <|"AlgebraRole" -> "Slash", "AlgebraSpace" -> SCETIIDiracSpace,
        "MatrixSlots" -> {1, 2}, "VectorArgument" -> 1|>]
  }],
  "Kinematics" -> <|"TransverseRelations" -> {}|>,
  "StatisticsConvention" -> StatisticsConvention["CurrentSoftVacuum", <|
    "BranchOrder" -> {"AntiT", "T"}, "ExternalSourceOrder" -> {"T", "AntiT"},
    "PairingCrossingFactor" -> -1|>],
  "RapidityRegulatorBinding" -> SCETIIBecherBellAnalyticBinding
|>];

ClearAll[
  OPMCQuarkDGLAPPhaseSpaceSupport,
  OPMCQuarkDGLAPProblem
];

OPMCQuarkDGLAPPhaseSpaceSupport = {
  CutStatePhaseSpaceSupport["Soft", <|
    "Selection" -> CutStateAllParticles,
    "Projection" -> CutStateLightConeProjection[SCETIINVector],
    "Aggregation" -> "Sum",
    "UpperBound" -> IRScalarParameterExpression[OPMCHardScale]
  |>]
};

Options[OPMCQuarkDGLAPProblem] = {
  PhaseSpaceSupport -> OPMCQuarkDGLAPPhaseSpaceSupport
};

OPMCQuarkDGLAPProblem[
  request : CalculationRequest[_, _Association],
  OptionsPattern[]
] := Module[{lorentzSpinParameter, measurement, phaseSpaceSupport},
  phaseSpaceSupport = OptionValue[PhaseSpaceSupport];
  If[
    ! ListQ[phaseSpaceSupport] ||
      ! AllTrue[phaseSpaceSupport, MatchQ[#, _CutStatePhaseSpaceSupport] &],
    Return[Failure[
      "InvalidOPMCPhaseSpaceSupport",
      <|"PhaseSpaceSupport" -> phaseSpaceSupport|>
    ]]
  ];
  lorentzSpinParameter = CalculationParameter[request, "OPMC.JL"];
  If[FailureQ[lorentzSpinParameter], Return[lorentzSpinParameter]];
  measurement = OPMCQuarkDGLAPDetector[lorentzSpinParameter];
  If[FailureQ[measurement], Return[measurement]];
  <|
    "Model" -> SCETIIReferenceModel,
    "SourceContract" -> OPMCQuarkDGLAPSourceContract,
    "Request" -> request,
    "Measurement" -> measurement,
    "CutStateKinematics" -> CutStateKinematics[<|"Constraints" -> {
      CutStateMomentumConstraint["NBarCollinear", <|"Selection" -> CutStateAllParticles,
        "Projection" -> CutStateLightConeProjection[SCETIINVector],
        "Target" -> IRScalarParameterExpression[OPMCHardScale]|>],
      CutStateMomentumConstraint["NBarCollinear", <|"Selection" -> CutStateAllParticles,
        "Projection" -> CutStateTransverseProjection[SCETIITransverseSpace], "Target" -> 0|>]
    },
    "PhaseSpaceSupport" -> phaseSpaceSupport|>],
    "CutScheme" -> CutScheme["SCETII.CurrentSoft", <|
      "CutRuleIDs" -> {"NBarCollinearQuarkCut", "NBarCollinearAntiQuarkCut",
        "NBarCollinearGluonCut", "SoftQuarkCut", "SoftAntiQuarkCut", "SoftGluonCut"},
      "MomentumSpace" -> SCETIILorentzSpace, "RequireConnectedBranches" -> True|>]
  |>
];

OPMCQuarkDGLAPProblem[request_, OptionsPattern[]] := Failure[
  "InvalidOPMCQuarkDGLAPRequest",
  <|"Request" -> HoldForm[request]|>
];
