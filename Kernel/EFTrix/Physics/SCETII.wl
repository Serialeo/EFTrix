BeginPackage["EFTrix`Physics`SCETII`", {"EFTrix`"}];

SCETIIWithExponentialRapidity::usage = "SCETIIWithExponentialRapidity[model] explicitly removes the reference cut-local analytic prescription, preserves unrelated rules and disables its default binding. The source must separately declare its exponential position shift; unknown cut prescriptions are rejected.";
SCETIIReferenceModel::usage = "SCETIIReferenceModel is the current SCET-II EFT model supplied with EFTrix.";
SCETIIWithCutPolarizationReference::usage = "SCETIIWithCutPolarizationReference[model, reference] rebuilds all physical gluon cut-state projectors from a single explicit reference vector, preserving their support and regulator factors and leaving internal propagators unchanged. The reference must be nonsingular on the chosen cut domain.";
SCETIICutScheme::usage = "SCETIICutScheme[id,ruleIDs] declares a SCET-II physical cut scheme over the given cut rules: Lorentz momentum space, connected branches, amputated massless cut legs (unit LSZ residue in dimensional regularization), and vanishing scaleless virtual subgraphs attached to a single source point.";
SCETIIReferenceCutScheme::usage = "SCETIIReferenceCutScheme selects the declared physical cut rules of SCETIIReferenceModel.";
SCETIIReferenceCutRuleIDs::usage = "SCETIIReferenceCutRuleIDs lists the cut-rule identities selected by SCETIIReferenceCutScheme.";
SCETIISemiInfiniteWilsonEmissionRule::usage = "SCETIISemiInfiniteWilsonEmissionRule[id,line,field,direction,path,adjoint] derives the eikonal signs and generator ordering of W=P exp[-i g0 Integral v.A] on Future (0,Infinity) or Past (-Infinity,0). adjoint must be True or False. Fourier convention is exp(-ip.x).";
SCETIILorentzSpace::usage = "SCETIILorentzSpace is the D-dimensional Lorentz space of the SCET-II model.";
SCETIITransverseSpace::usage = "SCETIITransverseSpace is the transverse space of the SCET-II model.";
SCETIIColorFundamentalSpace::usage = "SCETIIColorFundamentalSpace is the fundamental color space of the SCET-II model.";
SCETIIColorAdjointSpace::usage = "SCETIIColorAdjointSpace is the adjoint color space of the SCET-II model.";
SCETIIDiracSpace::usage = "SCETIIDiracSpace is the Dirac space of the SCET-II model.";
SCETIINc::usage = "SCETIINc is the symbolic fundamental color dimension of the SCET-II model.";
SCETIICF::usage = "SCETIICF is the symbolic fundamental quadratic Casimir of the SCET-II model.";
SCETIINVector::usage = "SCETIINVector is the n light-cone direction of the SCET-II model.";
SCETIINBarVector::usage = "SCETIINBarVector is the nbar light-cone direction of the SCET-II model.";
SCETIILambda::usage = "SCETIILambda is the SCET-II EFT power-counting parameter and is independent of loop order.";
SCETIIPowerCounting::usage = "SCETIIPowerCounting declares SCET-II momentum-component, derivative, and field scaling.";
SCETIIRegionSpecifications::usage = "SCETIIRegionSpecifications declares the structured SCET-II mode-region metadata.";
SCETIIOverlapRegions::usage = "SCETIIOverlapRegions declares the structured SCET-II overlap/zero-bin relations.";
SCETIIDimension::usage = "SCETIIDimension is the symbolic spacetime dimension of the SCET-II Lorentz space (presented as D).";
SCETIIStrongCoupling::usage = "SCETIIStrongCoupling is the symbolic SCET-II strong coupling used by interaction-order metadata.";
SCETIIQuarkElectricCharge::usage = "SCETIIQuarkElectricCharge is the symbolic electric charge of the reference quark flavor.";
SCETIIQuarkFlavorCharge::usage = "SCETIIQuarkFlavorCharge is the symbolic additive flavor charge of the reference quark.";
SCETIIRapidityScale::usage = "SCETIIRapidityScale is the rapidity scale used by SCET-II rapidity prescriptions.";
SCETIIExponentialRapidityShift::usage = "SCETIIExponentialRapidityShift[scale] returns the complex longitudinal position shift that implements the SCET-II exponential rapidity regulator in the declared light-cone basis. scale is an IRScalar of positive mass dimension one; the shift has light-cone components i b0/scale with b0=2 Exp[-EulerGamma].";
SCETIIAnalyticExponent::usage = "SCETIIAnalyticExponent is the analytic regulator exponent of the SCET-II rapidity prescription.";
SCETIIBecherBellAnalyticPrescription::usage = "SCETIIBecherBellAnalyticPrescription is the SCET-II Becher-Bell analytic rapidity prescription.";
SCETIIBecherBellAnalyticBinding::usage = "SCETIIBecherBellAnalyticBinding binds the SCET-II analytic rapidity prescription to its scale and exponent.";
SCETIIColorChargePairOperator::usage = "SCETIIColorChargePairOperator[leftIndices, rightIndices] constructs the SCET-II color-charge-pair cut-state operator.";

Begin["`Private`"];

$SCETIIDirectory = FileNameJoin[{
  DirectoryName[DirectoryName[DirectoryName[$InputFileName]]],
  "Physics",
  "SCETII"
}];

Scan[
  Get[FileNameJoin[{$SCETIIDirectory, #}]] &,
  {
    "Fields.wl",
    "PowerCounting.wl",
    "Regions.wl",
    "Tensors.wl",
    "Measurements.wl",
    "RapidityRegulator.wl",
    "Interactions.wl",
    "Operators.wl",
    "Cuts.wl",
    "Model.wl"
  }
];

End[];
EndPackage[];
