(* Shared standalone mathematical implementation. No model or physical IR files. *)
{
  {"Mathematics", "Data", "Records.wl"},
  (* Execution resources shared by mathematical workers. *)
  {"Execution", "GeneratedSymbols.wl"},
  {"Execution", "Progress.wl"},
  {"Execution", "Scheduler.wl"},
  {"Execution", "Resources.wl"},

  (* Mathematical objects, domains, coordinates and scalar-family algebra. *)
  {"Mathematics", "IBP", "FamilyAlgebra.wl"},
  {"Mathematics", "Integrals", "ScalarExpressions.wl"},
  {"Mathematics", "Integrals", "TangentialPrimitives.wl"},
  {"Mathematics", "Integrals", "Domains.wl"},
  {"Mathematics", "Integrals", "PolynomialCoordinates.wl"},
  {"Mathematics", "Integrals", "VectorGeometry.wl"},
  {"Mathematics", "Integrals", "TransversePlaneWave.wl"},
  {"Mathematics", "Integrals", "CelestialKernels.wl"},
  {"Mathematics", "Integrals", "Representation.wl"},
  {"Mathematics", "Algebra", "ScalarPredicates.wl"},
  {"Mathematics", "IBP", "FamilyEquivalence.wl"},
  {"Mathematics", "IBP", "FamilyCoordinates.wl"},
  {"Mathematics", "IBP", "ProjectionAlgebra.wl"},
  {"Mathematics", "IBP", "NativeProjection.wl"},
  {"Mathematics", "IBP", "DifferentialSystems.wl"},
  {"Mathematics", "Asymptotics", "RegionSubtractions.wl"},
  {"Mathematics", "Asymptotics", "LightConeComponents.wl"},
  {"Mathematics", "Asymptotics", "ParametricBoundaries.wl"},
  {"Mathematics", "Integrals", "EulerScaling.wl"},
  {"Mathematics", "IBP", "DifferentialBoundaries.wl"},
  {"Mathematics", "IBP", "FamilyScaling.wl"},

  (* Outer integrals of evaluated masters (stage 06). *)
  {"Mathematics", "OuterIntegrals", "Support.wl"},
  {"Mathematics", "OuterIntegrals", "GeneratingIntegral.wl"},
  {"Mathematics", "OuterIntegrals", "ChamberMellin.wl"},
  {"Mathematics", "OuterIntegrals", "ScaleIntegration.wl"},
  {"Mathematics", "OuterIntegrals", "EulerIntegrals.wl"},
  {"Mathematics", "OuterIntegrals", "MasterEulerForms.wl"},
  {"Mathematics", "OuterIntegrals", "IteratedIntegration.wl"},
  {"Mathematics", "OuterIntegrals", "CelestialRemainders.wl"},
  {"Mathematics", "Expansions", "Polylogarithms.wl"},
  {"Mathematics", "Expansions", "OrderedLimits.wl"},
  {"Mathematics", "Expansions", "NumericalComparison.wl"},

  (* IBP collections and external solver protocols. *)
  {"Integration", "IBP", "FamilyInventory.wl"},
  {"Integration", "IBP", "SourceCoefficients.wl"},
  {"Integration", "IBP", "SourceBackMap.wl"},
  {"Integration", "IBP", "MasterEvaluation.wl"},
  {"Integration", "IBP", "SourceAssembly.wl"},
  {"Integration", "IBP", "SourceMasterEvaluation.wl"},
  {"Execution", "ExternalProcesses.wl"},
  {"Backends", "IBP", "Input.wl"},
  {"Backends", "IBP", "Kira.wl"},
  {"Backends", "PySecDec.wl"},
  {"Backends", "Fermat.wl"},

  (* Admission, module registration, execution and collection scheduling. *)
  {"Integration", "Admission.wl"},
  {"Integration", "ReductionModules.wl"},
  {"Integration", "ReductionExecution.wl"},
  {"Integration", "CollectionExecution.wl"}
}
