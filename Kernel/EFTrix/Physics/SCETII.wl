BeginPackage["EFTrix`Physics`SCETII`", {"EFTrix`"}];

SCETIIReferenceModel::usage = "SCETIIReferenceModel is the current SCET-II EFT model supplied with EFTrix.";
SCETIIReferenceCutScheme::usage = "SCETIIReferenceCutScheme selects the declared physical cut rules of SCETIIReferenceModel.";
SCETIIReferenceCutRuleIDs::usage = "SCETIIReferenceCutRuleIDs lists the cut-rule identities selected by SCETIIReferenceCutScheme.";
SCETIIWilsonEmissionRule::usage = "SCETIIWilsonEmissionRule[ruleID, lineID, gaugeField, direction, poleSign, couplingSign] constructs one SCET-II Wilson-line emission rule family.";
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
SCETIIStrongCoupling::usage = "SCETIIStrongCoupling is the symbolic SCET-II strong coupling used by interaction-order metadata.";
SCETIIQuarkElectricCharge::usage = "SCETIIQuarkElectricCharge is the symbolic electric charge of the reference quark flavor.";
SCETIIQuarkFlavorCharge::usage = "SCETIIQuarkFlavorCharge is the symbolic additive flavor charge of the reference quark.";
SCETIIRapidityScale::usage = "SCETIIRapidityScale is the rapidity scale of the SCET-II analytic regulator.";
SCETIIAnalyticExponent::usage = "SCETIIAnalyticExponent is the analytic regulator exponent of the SCET-II rapidity prescription.";
SCETIIBecherBellAnalyticPrescription::usage = "SCETIIBecherBellAnalyticPrescription is the SCET-II Becher-Bell analytic rapidity prescription.";
SCETIIBecherBellAnalyticBinding::usage = "SCETIIBecherBellAnalyticBinding binds the SCET-II analytic rapidity prescription to its scale and exponent.";
SCETIIApplyRapidityRegulator::usage = "SCETIIApplyRapidityRegulator[integrand, compiledProblem] materializes SCET-II rapidity factors only from cut-authorized phase-space placeholders.";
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
    "RapidityApplication.wl",
    "Interactions.wl",
    "Operators.wl",
    "Cuts.wl",
    "Model.wl"
  }
];

End[];
EndPackage[];
