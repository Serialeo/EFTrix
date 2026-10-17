(* Cut-integrand measures and the materialized phase-space data contract. *)

(* Measure factors *)
(* Measure factors consumed by bare assembly and cut phase-space materialization. *)
ClearAll[bareIntegrandCutMeasure, CutMeasurePhaseSpaceFactors];

bareIntegrandCutMeasure[records_List] := Inactive[Apply][Times, Lookup[records, "Measure", {}]];

CutMeasurePhaseSpaceFactors[records_List] :=
  Cases[Lookup[records, "Measure"], factor_?(RecordQ["CutPhaseSpaceFactor"]) :> factor, Infinity];

(* Materialized phase-space fields *)
(* Materialized cut phase-space integrand. This is a distinct stage from
   the bare integrand: all cut-local rapidity placeholders have been resolved,
   including the explicit no-binding case. The object retains only data used
   by phase-space reduction and subsequent OnShell construction. *)

ClearAll[cutPhaseSpaceIntegrandInheritedKeys];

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
  "LightConeBasis",
  "ContributionMetadata",
  "MeasurementExpression",
  "SourceMomentumMap",
  "CutGraphID",
  "RealizationKey"
};
