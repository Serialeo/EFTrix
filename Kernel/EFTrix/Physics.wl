BeginPackage["EFTrix`Physics`", {"EFTrix`"}];

SCET1Model::usage = "SCET1Model declares leading-power SCET I with two collinear sectors and an ultrasoft sector, their power counting and zero bins, and BPS-decoupled bulk rules. Ultrasoft Wilson lines are declared by source operators. No rapidity regulator is attached by default.";
QCDModel::usage = "QCDModel declares massless QCD in Feynman gauge as a single unexpanded mode, with the same field species, bulk rules and cut rules as the SCET models and no rapidity regulator. Every mode has a physical-projector gluon cut (<mode>GluonCut) and a Feynman-gauge gluon cut (<mode>GluonFeynmanCut) whose scheme also cuts ghosts (<mode>GhostCut, <mode>AntiGhostCut).";
SCET2Model::usage = "SCET2Model declares leading-power SCET II with two collinear sectors and a soft sector, their power counting and zero bins, sector-local bulk rules, and the Becher-Bell analytic real-cut rapidity prescription.";
WithCutPolarizationReference::usage = "WithCutPolarizationReference[model, reference] rebuilds all physical gluon cut-state projectors from a single explicit reference vector, preserving their support and regulator factors and leaving internal propagators unchanged. The reference must be nonsingular on the chosen cut domain.";
PhysicalCutScheme::usage = "PhysicalCutScheme[id,ruleIDs,vanishingSourceSubgraphs] declares a physical cut scheme over the given cut rules: Lorentz momentum space, connected branches and amputated massless cut legs (unit LSZ residue in dimensional regularization). vanishingSourceSubgraphs is True when a virtual subgraph attached to a single source point is scaleless (massless fields and light-like Wilson lines at a point) and False when the source momentum gives it a scale.";
SemiInfiniteWilsonEmissionRule::usage = "SemiInfiniteWilsonEmissionRule[id,line,field,direction,path,adjoint] derives the eikonal signs and generator ordering of W=P exp[-i g0 Integral v.A] on Future (0,Infinity) or Past (-Infinity,0). adjoint must be True or False. Fourier convention is exp(-ip.x).";
TransverseGaugeSourceFactor::usage = "TransverseGaugeSourceFactor[factorID,ruleID,field,direction,conjugateDirection,path,adjoint] declares a matrix-valued transverse gauge source, returning Factor and EmissionRules. Its leading vertex is A_perp-p_perp direction.A/(direction.p+i0), with path and adjoint fixing the prescription and all Wilson emissions. The factor exposes Lorentz, LeftColor and RightColor indices.";
FieldStrengthSquaredSourceFactor::usage = "FieldStrengthSquaredSourceFactor[factorID,ruleID,field,c] declares the local color-singlet source c F^a_{mu nu} F^{a mu nu} of the gauge field, returning Factor and EmissionRules: its two-, three- and four-gluon words of order g0^0, g0 and g0^2 in the model convention iD=i Partial-g0 A with incoming ray momenta.";
LorentzSpace::usage = "LorentzSpace declares the D-dimensional symmetric Lorentz bilinear form, signature and null basis products.";
TransverseSpace::usage = "TransverseSpace declares the bilinear form orthogonal to the two null basis directions.";
ColorFundamentalSpace::usage = "ColorFundamentalSpace declares the fundamental color representation and its invariants.";
ColorAdjointSpace::usage = "ColorAdjointSpace declares the adjoint color representation and its invariants.";
DiracSpace::usage = "DiracSpace declares the Clifford algebra over the Lorentz space.";
ColorCount::usage = "ColorCount is the symbolic fundamental color dimension.";
FundamentalCasimir::usage = "FundamentalCasimir is the symbolic fundamental quadratic Casimir.";
FlavorCount::usage = "FlavorCount is the symbolic number of massless quark flavors n_f; every closed loop of a quark field in a forward graph carries it.";
NVector::usage = "NVector is the n null basis direction.";
NBarVector::usage = "NBarVector is the nbar null basis direction.";
LightConeBasis::usage = "LightConeBasis declares the model light-cone geometry and positive-energy projection directions independently of power counting.";
SpacetimeDimension::usage = "SpacetimeDimension is the symbolic spacetime dimension, presented as D.";
StrongCoupling::usage = "StrongCoupling is the symbolic bare strong coupling used by interaction-order metadata.";
QuarkElectricCharge::usage = "QuarkElectricCharge is the symbolic electric charge of the reference quark flavor.";
QuarkFlavorCharge::usage = "QuarkFlavorCharge is the symbolic additive flavor charge of the reference quark.";
RapidityScale::usage = "RapidityScale is the symbolic rapidity-regulator scale.";
AnalyticExponent::usage = "AnalyticExponent is the symbolic analytic rapidity-regulator exponent.";
BecherBellAnalyticPrescription::usage = "BecherBellAnalyticPrescription declares the Becher-Bell analytic rapidity prescription.";
BecherBellAnalyticBinding::usage = "BecherBellAnalyticBinding binds the analytic rapidity prescription to its scale and exponent.";
Begin["`Private`"];

$physicsDirectory = FileNameJoin[{
  DirectoryName[DirectoryName[$InputFileName]],
  "Physics"
}];

Scan[
  Get[FileNameJoin[{$physicsDirectory, #}]] &,
  {
    "Declarations.wl",
    "Tensors.wl",
    "RapidityRegulator.wl",
    "Interactions.wl",
    "Operators.wl",
    "Cuts.wl",
    "Model.wl"
  }
];

End[];
EndPackage[];
