(* Materialized cut phase-space integrand. This is a distinct stage from
   BareIntegrandIR: all cut-local rapidity placeholders have been resolved,
   including the explicit no-binding case. The object retains only data used
   by phase-space reduction and subsequent OnShell construction. *)

ClearAll[
  cutPhaseSpaceIntegrandInheritedKeys,
  cutPhaseSpaceIntegrandOptionalKeys
];

cutPhaseSpaceIntegrandInheritedKeys = {
  "Expression",
  "IntegrationDomainExpression",
  "IntegrationMomenta",
  "Dimension",
  "CutMeasureData",
  "CutParticles",
  "CutMomentumBasis",
  "TLoopMomentumBasis",
  "AntiTLoopMomentumBasis",
  "Parameters",
  "KinematicRules",
  "LightConeBasis",
  "PerturbativeOrder",
  "ContributionMetadata",
  "MeasurementExpression",
  "EdgeMomentumMap",
  "SourceMomentumMap",
  "OpenIndices",
  "OpenDiracProjection",
  "ProblemID",
  "CutGraphID",
  "RealizationKey"
};

cutPhaseSpaceIntegrandOptionalKeys = {"OpenIndexPairs"};
