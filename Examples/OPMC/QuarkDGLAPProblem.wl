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
  "Presentation" -> <|"Name" -> "OPMC quark current-soft joint matrix element", "TeX" -> "G_q",
    "Description" -> "Colour-averaged vacuum matrix element of the beam-factorized current-soft operator and its conjugate at transverse separation b, weighted by the quark DGLAP detector.",
    "Definitions" -> {
      "O=\\bar\\xi_{\\bar n} W_{\\bar n} Y_{\\bar n}^{\\dagger} Y_n",
      "G_q=\\frac{1}{N_c}\\operatorname{Tr}_c\\langle 0|\\bar T\\, O^{\\dagger}(b)\\,\\mathcal D_q(b)\\,T\\,O(0)|0\\rangle"
    }|>,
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
    IRPower[IRScalar[2 Pi], IRScalar[SCETIIDimension - 1]],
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
  OPMCLorentzSpinParameter,
  OPMCDimensionRegulator,
  OPMCAnalyticRapidityRegulator,
  OPMCQuarkDGLAPRequest,
  OPMCQuarkDGLAPProblem
];

OPMCLorentzSpinParameter = ValidateIRScalarParameter@IRScalarParameter[
  "OPMC.JL",
  <|
    "Expression" -> IRScalar[JL],
    "Domain" -> Reals,
    "Assumptions" -> {},
    "MassDimension" -> 0,
    "Presentation" -> <|"TeX" -> "J_L", "Name" -> "Lorentz spin"|>
  |>
];

OPMCDimensionRegulator = ValidateIRScalarParameter@IRScalarParameter[
  "SCETII.D",
  <|
    "Expression" -> IRScalar[SCETIIDimension],
    "Domain" -> Reals,
    "Assumptions" -> {},
    "MassDimension" -> 0,
    "Presentation" -> <|"TeX" -> "D", "Name" -> "Spacetime dimension"|>
  |>
];

OPMCAnalyticRapidityRegulator = ValidateIRScalarParameter@IRScalarParameter[
  "SCETII.eta",
  <|
    "Expression" -> IRScalar[SCETIIAnalyticExponent],
    "Domain" -> Reals,
    "Assumptions" -> {},
    "MassDimension" -> 0,
    "Presentation" -> <|
      "TeX" -> "\\eta", "Name" -> "Analytic rapidity-regulator exponent"
    |>
  |>
];

OPMCQuarkDGLAPRequest[order_Integer?NonNegative] := CalculationRequest[
  "OPMC.QuarkDGLAP.Bare",
  <|
    "LoopOrder" -> order,
    "TargetStage" -> "Bare",
    "Parameters" -> {OPMCHardScale, OPMCLorentzSpinParameter},
    "Regulators" -> {OPMCDimensionRegulator, OPMCAnalyticRapidityRegulator},
    (* The analytic rapidity exponent is expanded first at fixed D. *)
    "RegulatorExpansion" -> {
      <|"Regulator" -> OPMCAnalyticRapidityRegulator, "Order" -> 0|>,
      <|"Regulator" -> OPMCDimensionRegulator, "Variable" -> IRScalar[\[Epsilon]],
        "Relation" -> (SCETIIDimension == 4 - 2 \[Epsilon]), "Order" -> 0|>},
    "Renormalization" -> None,
    "AnalyticTarget" -> <|
      "Kind" -> "MatrixElement",
      "Representation" -> "ImpactParameterSpace"
    |>
  |>
];

OPMCQuarkDGLAPRequest[order_] := Failure[
  "NonNegativeOPMCLoopOrderRequired",
  <|"LoopOrder" -> HoldForm[order]|>
];

(* The soft sector and the zero-bin subtractions are integrated over the full
   homogeneous region. Energy conservation bounds soft plus momenta only at
   k^+ ~ Q, which is n-bar-collinear scaling; it is not a leading-power
   constraint and is not declared. *)
OPMCQuarkDGLAPProblem[
  request : CalculationRequest[_, _Association]
] := Module[{lorentzSpinParameter, measurement},
  lorentzSpinParameter = CalculationParameter[request, "OPMC.JL"];
  If[FailureQ[lorentzSpinParameter], Return[lorentzSpinParameter]];
  measurement = OPMCQuarkDGLAPDetector[lorentzSpinParameter];
  If[FailureQ[measurement], Return[measurement]];
  <|
    "Model" -> SCETIIWithCutPolarizationReference[SCETIIReferenceModel, SCETIINVector],
    "SourceContract" -> OPMCQuarkDGLAPSourceContract,
    "Request" -> request,
    "Measurement" -> measurement,
    "CutStateKinematics" -> CutStateKinematics[<|"Constraints" -> {
      CutStateMomentumConstraint["NBarCollinear", <|"Selection" -> CutStateAllParticles,
        "Projection" -> CutStateLightConeProjection[SCETIINVector],
        "Target" -> IRScalarParameterExpression[OPMCHardScale]|>],
      CutStateMomentumConstraint["NBarCollinear", <|"Selection" -> CutStateAllParticles,
        "Projection" -> CutStateTransverseProjection[SCETIITransverseSpace], "Target" -> 0|>]
    }|>],
    "CutScheme" -> SCETIICutScheme["SCETII.CurrentSoft",
      {"NBarCollinearQuarkCut", "NBarCollinearAntiQuarkCut",
        "NBarCollinearGluonCut", "SoftQuarkCut", "SoftAntiQuarkCut", "SoftGluonCut"}]
  |>
];

OPMCQuarkDGLAPProblem[request_] := Failure[
  "InvalidOPMCQuarkDGLAPRequest",
  <|"Request" -> HoldForm[request]|>
];
