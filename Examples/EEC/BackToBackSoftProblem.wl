(* Leading-power outgoing fundamental dipole:
   O = W_n W_nbar^dagger, W_v = P exp[-i g0 Integral_0^Infinity ds v.A(sv)].
   With D=partial+i g0 A, W is the transporter from 0 to infinity:
   W -> U(infinity) W U^dagger(0). Thus W_n W_nbar^dagger cancels
   the gauge transformations at the common finite endpoint; the two open
   color indices are the final-state indices at infinity. The opposite
   product W_n^dagger W_nbar is not this outgoing singlet source.

   The EEC/TMD exponential rapidity regulator is part of the position-space
   operator definition, not a physical longitudinal cutoff.  With
     y_nu(b_perp) = b_perp + i b0/(2 nu) (n+nbar), b0=2 Exp[-EulerGamma],
   the source character Exp[i k.y_nu] supplies both recoil and the damping
     Exp[-Exp[-EulerGamma] (n.k+nbar.k)/nu]
   for every positive-energy momentum crossing the cut.  The definition keeps
   the leading-power terms as nu -> +Infinity.  No cut-local analytic rapidity
   factor, energy veto, collinear matrix element, zero-bin or counterterm is
   part of this bare soft-function request.

   One massless quark flavor is present in the current reference model; no n_f
   multiplicity is inferred. This file contains only physical declarations,
   never stored coefficients. *)
Needs["EFTrix`"];
Needs["EFTrix`Physics`SCETII`"];
ClearAll[EECSoftImpactParameter, EECSoftRapidityTime, EECSoftRapidityTimeParameter,
  EECSoftRapidityDisplacement, EECSoftSource, EECSoftContract,
  EECSoftRequest, EECBackToBackSoftProblem];

EECSoftImpactParameter = ValidateIRExternalVector@IRExternalVector[
  "EEC.b", SCETIITransverseSpace,
  <|"GeometricRole" -> "Position", "Domain" -> Reals, "MassDimension" -> -1,
    "Presentation" -> <|"TeX" -> "b_\\perp", "Name" -> "Transverse impact parameter"|>|>];
(* tau=e^(-EulerGamma)/nu.  In the Bare calculation tau is an explicit
   positive regulator length and remains finite through all integrations.
   Any later small-tau expansion is a user-side operation after the complete Bare result. *)
EECSoftRapidityTimeParameter = ValidateIRScalarParameter@IRScalarParameter[
  "EEC.tau", <|"Expression" -> IRScalar[EECSoftRapidityTime], "Domain" -> Reals,
    "Assumptions" -> {EECSoftRapidityTime > 0}, "MassDimension" -> -1,
    "Presentation" -> <|"TeX" -> "\\tau", "Name" -> "Exponential rapidity-regulator length",
      "Definitions" -> {"\\tau=e^{-\\gamma_E}/\\nu"}|>|>];
EECSoftRapidityDisplacement = IRSum[{
  EECSoftImpactParameter,
  SCETIIExponentialRapidityShift[IRScalar[Exp[-EulerGamma]/EECSoftRapidityTime]]
}];
EECSoftSource = EFTSourceOperator["EEC.OutgoingDipole", <|
  "Expression" -> OrderedProduct[{
    WilsonLine["EEC.Wn", <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"EEC.Wn.rule"}|>],
    WilsonLine["EEC.WnbarDagger", <|"Representation" -> "Fundamental",
      "EmissionRuleIDs" -> {"EEC.WnbarDagger.rule"}|>]}],
  "OpenIndices" -> <|
    "Left" -> OperatorOpenIndex[WilsonEndpoint["EEC.Wn", "Left", "FundamentalColor"], "Down"],
    "Right" -> OperatorOpenIndex[WilsonEndpoint["EEC.WnbarDagger", "Right", "FundamentalColor"], "Down"]|>,
  "QuantumNumbers" -> <||>, "EFTPower" -> 0|>];
EECSoftContract = SourceContract["EEC.Soft", <|
  "Presentation" -> <|"Name" -> "Back-to-back EEC soft function", "TeX" -> "S_{\\mathrm{bare}}",
    "Description" -> "Leading-power vacuum matrix element of two outgoing fundamental Wilson lines in impact-parameter space.",
    "Definitions" -> {
      "O(x)=W_n(x) W_{\\bar n}^{\\dagger}(x)",
      "W_v(x)=\\mathcal P\\exp[-i g_0\\int_0^\\infty ds\\,v\\cdot A_s(x+s v)]"
    }|>,
  "TInsertion" -> OperatorInsertion["EEC.T", <|"Branch" -> "T", "Position" -> IRScalar[0], "Operator" -> EECSoftSource|>],
  "AntiTInsertion" -> OperatorInsertion["EEC.AntiT", <|"Branch" -> "AntiT",
    "Position" -> EECSoftRapidityDisplacement,
    "Operator" -> EECSoftSource, "Conjugate" -> True|>],
  "SourceEmissionRules" -> {
    SCETIISemiInfiniteWilsonEmissionRule["EEC.Wn.rule", "EEC.Wn", "SoftGluon", SCETIINVector, "Future", False],
    SCETIISemiInfiniteWilsonEmissionRule["EEC.WnbarDagger.rule", "EEC.WnbarDagger", "SoftGluon", SCETIINBarVector, "Future", True]},
  "SourceMomentumMode" -> SourceMomentumMode["PositionSpace", <|"FourierSign" -> 1, "MomentumSpace" -> SCETIILorentzSpace|>],
  "SourceContraction" -> IRProduct[{
    IRScalar[1/SCETIINc],
    IRTensor["ColorFundamentalDelta", {SourceOpenIndex["AntiT", "Left"], SourceOpenIndex["T", "Left"]}, {},
      <|"AlgebraRole" -> "IdentityTensor", "AlgebraSpace" -> SCETIIColorFundamentalSpace, "MatrixSlots" -> {1, 2}|>],
    IRTensor["ColorFundamentalDelta", {SourceOpenIndex["T", "Right"], SourceOpenIndex["AntiT", "Right"]}, {},
      <|"AlgebraRole" -> "IdentityTensor", "AlgebraSpace" -> SCETIIColorFundamentalSpace, "MatrixSlots" -> {1, 2}|>]}],
  "Kinematics" -> <|"TransverseRelations" -> {}|>,
  "StatisticsConvention" -> StatisticsConvention["VacuumDipole", <|"BranchOrder" -> {"AntiT", "T"},
    "ExternalSourceOrder" -> {"T", "AntiT"}, "PairingCrossingFactor" -> -1|>],
  "RapidityRegulatorBinding" -> None|>];

EECSoftRequest[order_Integer?NonNegative] := CalculationRequest["EEC.Bare", <|
  "LoopOrder" -> order, "TargetStage" -> "Bare",
  "Parameters" -> {},
  "Regulators" -> {
    EECSoftRapidityTimeParameter,
    IRScalarParameter["SCETII.D", <|"Expression" -> IRScalar[SCETIIDimension],
      "Domain" -> Reals, "Assumptions" -> {}, "MassDimension" -> 0,
      "Presentation" -> <|"TeX" -> "D", "Name" -> "Spacetime dimension"|>|>]},
  "RegulatorExpansion" -> {
    <|"Regulator" -> IRScalarParameter["SCETII.D", <|"Expression" -> IRScalar[SCETIIDimension],
        "Domain" -> Reals, "Assumptions" -> {}, "MassDimension" -> 0,
        "Presentation" -> <|"TeX" -> "D", "Name" -> "Spacetime dimension"|>|>],
      "Variable" -> IRScalar[\[Epsilon]], "Relation" -> (SCETIIDimension == 4 - 2 \[Epsilon]),
      "Order" -> 0|>},
  "Renormalization" -> None, "AnalyticTarget" -> <|"Kind" -> "MatrixElement", "Representation" -> "ImpactParameterSpace"|>|>];
(* The null reference n is fixed for the entire calculation, not chosen per
   diagram. On the positive-plus chart k.n=k^+>0; the collinear endpoint remains
   part of the dimensionally regulated/exponentially damped integration domain.
   The reference is an explicit part of the problem declaration. *)
Options[EECBackToBackSoftProblem] = {"PolarizationReference" -> SCETIINVector};
EECBackToBackSoftProblem[request_CalculationRequest, OptionsPattern[]] := <|
  "Model" -> SCETIIWithCutPolarizationReference[SCETIIWithExponentialRapidity[SCETIIReferenceModel],
    OptionValue["PolarizationReference"]], "SourceContract" -> EECSoftContract, "Request" -> request,
  "Measurement" -> IdentityMeasurement["EEC.Recoil"],
  "CutStateKinematics" -> CutStateKinematics[<|"Constraints" -> {}|>],
  "CutScheme" -> SCETIICutScheme["EEC.SoftCuts", {"SoftQuarkCut", "SoftAntiQuarkCut", "SoftGluonCut"}]|>;
