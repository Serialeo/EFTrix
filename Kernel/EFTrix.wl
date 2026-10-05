BeginPackage["EFTrix`"];

EFTrixVersion = "0.2.0";


(* Public structural objects and operations.  Implementation helpers are created
   only after entering EFTrix`Private`. *)
Scan[Symbol["EFTrix`" <> #] &, {
  "BareIntegralAssemblyResult",
  "WriteBareIntegralAssemblyResult", "ReadBareIntegralAssemblyResult", "WriteBareIntegralAssemblyReport",
  "BareIntegralReductionResult", "BareIntegralReductionOutcomes", "BareIntegralMasterCatalog",
  "BareIntegralFamilyInventoryResult", "ProjectBareIntegralFamilies",
  "WriteBareIntegralFamilyInventoryResult", "ReadBareIntegralFamilyInventoryResult", "WriteBareIntegralFamilyInventoryReport", "IntegralRuntimeCapability",
  "ReduceBareIntegralCollection", "WriteBareIntegralReductionResult", "ReadBareIntegralReductionResult", "WriteBareIntegralReductionReport",
  "ReadBareCalculationStages",
  "BareMatrixElementResult", "AssembleBareMatrixElementResult", "BareMatrixElementValue",
  "WriteBareMatrixElementResult", "ReadBareMatrixElementResult", "WriteBareMatrixElementReport", "WriteCalculationReport", "BareCalculationFailureSummary",
  "IRAlgebraSpace", "DeclareAlgebraSpace", "FeynCalcHead", "FeynCalcIndexMap", "FeynCalcProductMap", "FeynCalcTensorMap",
  "FeynCalcIndices", "FeynCalcIndexList", "FeynCalcIndexSlot", "FeynCalcArgumentSlot", "IRScalar",
  "IRSum", "IRProduct", "IRNCProduct", "IRPower", "IRTrace",
  "IRScalarProduct", "IRTensor", "IRBoundExpression", "IRIndex", "IRMatrixElement",
  "IRIndexBinding", "IRLocalIndexOwner", "IRFreeIndexOwner", "IRConjugationMap", "IRMomentum",
  "IRDummyMomentum", "IRExternalMomentum", "IRLightConeDirection", "IRMomentumMap", "IRPolePrescription",
  "IRPropagatorDenominator", "IRScalarPropagatorDenominator", "IRPhaseSpacePlus", "IROnShellDelta", "IRPositiveEnergyTheta",
  "IRDelta", "IRTheta", "IRAbs", "IRExp", "IRLog",
  "IRPositionDifference", "IRMomentumComponent", "IRCutMomentum", "IRCutState", "IRCutIndex",
  "IRStateSum", "IRRayMomentum", "IRCutStateConstraintDelta", "IRCutPhaseSpaceFactor", "IRField",
  "IRIntegrationVariable", "IRRadialDenominatorCoefficient", "IRDeclaredIntegral", "IntegralTaskIR",
  "CoefficientDomainIR", "IBPIntegralIR", "IBPReductionProblemIR",
  "IBPReductionResultIR", "IBPFamilyProjectionIR", "IBPFamilyInventoryIR",
  "FamilyIntegralEvaluationIR", "IBPMasterEvaluationRemainderIR",
  "IBPMasterCombinationIR",
  "BareIntegralEvaluationIR", "IBPSourceEvaluationIR", "IRRepresentation",
  "IRTransverseDelta", "IRTransverseRadius", "IRRapidityScale", "IRRapidityExponent", "AllParticles",
  "CandidateParticle", "ParticleAt", "ParticleField", "ParticleIndices", "ParticleMomentum",
  "ParticleOrdinal", "ParticleProperty", "ParticleQuantumNumber", "ParticleQuantumNumbers", "ParticleSector",
  "ParticleSpin", "ParticleSpinRepresentation", "ParticleStateDomain", "ParticleStateVariable", "ParticleSubsets",
  "DistinctTuples", "OrderedPairs", "UnorderedPairs", "TuplesWithReplacement", "MeasurementAnd",
  "MeasurementEqual", "MeasurementGreater", "MeasurementGreaterEqual", "MeasurementLess", "MeasurementLessEqual",
  "MeasurementMember", "MeasurementNot", "MeasurementOr",
  "MeasurementProduct", "MeasurementSum", "MeasurementUnequal", "BulkBranchOverride", "FieldIndex", "OperatorOpenIndex",
  "WilsonEndpoint", "WilsonEmissionLorentzIndex", "WilsonEmissionAdjointIndex", "BuildFundamentalWilsonEmissionKernel", "RapidityRegulatorBinding", "RapidityRegulatorPrescription",
  "WithExecutionSession", "EFTModel", "EFTField", "BulkPropagatorRule", "BulkVertexRule", "BulkVertexFamily",
  "SourceEmissionRule", "CutRule", "RuleDatabase", "BranchConjugationMap", "EFTSourceOperator",
  "OperatorInsertion", "SourceContract", "SourceOpenIndex", "LocalField", "WilsonLine",
  "OrderedProduct", "WilsonEndpointIndex",
  "OperatorEndpoint", "SourceRaySlot", "EmissionParameter", "EmissionIndex", "EmissionList",
  "EmissionProduct", "EmissionSum", "SourceTopologyKey", "SourceKernelTerm",
  "SourceVertexIR", "SourceVertexCatalog", "CompiledMatrixElementProblem", "TopologyVertexKey",
  "CompiledTopologyVertex", "CompiledPropagatorTopology", "QGRAFBackend", "QGRAF4Job",
  "QGRAFVertexRecord", "QGRAFPropagatorRecord", "QGRAFDiagramRecord", "FORMBackend",
  "FORMExactAlgebraJob", "FORMExactAlgebraResult", "BladeBackend", "BladeReductionJob", "KiraBackend", "LibraBackend", "WolframAnalyticBackend", "KampeDeFeriet", "SrivastavaDaoust", "GammaNormalizedMeijerG",
  "KiraReductionJob", "NeatIBPBackend", "NeatIBPReductionJob", "GraphVertexIR", "GraphEdgeIR",
  "GraphGenerationResult", "GenerateMatrixElementGraphs",
  "WriteGraphGenerationResult", "ReadGraphGenerationResult", "WriteGraphGenerationReport",
  "ForwardGraphIR", "IncidenceGraphCanonicalContent", "CutScheme", "CutOrientation", "ResolvedStateKernel",
  "SummedStateKernel", "CutStateVariable", "BranchAssignment", "CutEdgeAssignment", "CanonicalGraphLabel",
  "CutParticleIR", "CutGraphIR", "MarkedCutCanonicalContent", "CutStateKinematics", "CutStateMomentumConstraint",
  "CutStateLightConeProjection", "CutStateTransverseProjection", "CompiledCutStateKinematicsIR",
  "SourceMomentumMode", "MomentumBasisElement", "EdgeMomentumAssignment",
  "SourceMomentumRouting", "MomentumRoutingIR", "MeasurementOperator", "IdentityMeasurement", "CompiledMeasurementIR",
  "ParticlesWhere", "ReduceOver", "StatisticsConvention", "BareIntegrandIR", "CutPhaseSpaceIntegrandIR",
  "OnShellPhaseSpaceIR", "ScalingRegion", "RegionLeadingTerm", "RegionExpansionIR",
  "IRFixedTransverseSupport", "IRBesselJ", "IRBesselK", "IRGamma",
  "IRAngularVariable", "IRUnitSphere", "IRPlusDistribution", "IRRadialCoordinate",
  "IRCutStateOperator", "IRCutStateMatrix", "CutParticleIndex", "CanonicalizeAlgebraIR", "ReduceAlgebraIR",
  "ReduceDiracAlgebraIR", "ReduceColorAlgebraIR", "ReduceLorentzAlgebraIR", "ConjugateAlgebraIR",
  "ClassifyCoefficientDomain", "ClassifyIntegralTaskCoefficientDomain",
  "CompileFORMExactAlgebraJob",
  "RunFORMExactAlgebra", "BuildIBPFamilyProjection",
  "IntegralPipelineStep", "RunIntegralPipeline", "DefineIntegralReduction", "IntegralReductionValue", "IntegralReductionRemainder", "IntegralReductionMasterCombination",
  "EvaluateNullPlaneScalingIntegral",
  "EvaluateIBPMasters",
  "CompileNeatIBPReductionJob", "RunNeatIBPReduction", "CompileBladeReductionJob",
  "RunBladeReduction", "CompileKiraReductionJob", "RunKiraReduction", "RunLibraDifferentialSystem",
  "CompileMatrixElementProblem", "CompileQGRAF4Job", "RunQGRAF4",
  "BuildForwardGraphIRFromQGRAF",
  "EnumeratePhysicalCuts", "CanonicalizeCutGraph", "BuildCutGraphRecords", "RouteCutGraphMomenta",
  "CompileCutStateKinematics", "PositiveEnergyOnShellKernel", "LorentzMomentumMeasure", "CompileMeasurement",
  "ApplyCutStateMeasurement", "SelectContributions",
  "ClassifyCutContributions", "ExpandRegion",
  "PhaseSpaceLinearCoefficient",
  "EFTrixVersion", "CalculationRequest", "ResolvedPowerCounting", "BuildBareIntegralSources", "CalculateBareMatrixElement", "EvaluateBareIntegralCollection", "EvaluateBareIntegralCollectionWithLedger", "BuildBareContributionLedger", "BareMatrixElementIR", "AssembleBareMatrixElement", "MathematicalExpressionView", "ToFeynCalcExpression", "FeynCalcExpressionData", "FromFeynCalcExpression", "PrincipalPart", "ResolvedCalculationSpecification", "CalculationParameter", "IRScalarParameter", "IRScalarParameterExpression", "ValidateIRScalarParameter", "IRExternalVector", "ValidateIRExternalVector", "CutMeasurePhaseSpaceFactors", "RapidityPrescriptionFor", "EvaluateOneLoopEulerIntegral", "EvaluateOneLoopNullScaleIntegral", "AssembleIBPSourceEvaluation", "BuildIBPFamilyInventory"}];

Begin["`Private`"];

$EFTrixKernelDirectory = DirectoryName[$InputFileName];

$EFTrixImplementationFiles = Join[{
  {"Execution", "Progress.wl"},
  {"Execution", "Scheduler.wl"},
  {"Execution", "Resources.wl"},
  {"IR", "Presentation.wl"},
  {"IR", "ExternalData.wl"},
  {"IR", "Integrands.wl"},
  {"IR", "CutPhaseSpaceIntegrands.wl"},
  {"IR", "IBPReduction.wl"},
  {"IR", "IntegralEvaluations.wl"},
  {"AnalyticMasters", "common", "SpecialFunctions.wl"},
  {"Mathematics", "Algebra", "Expressions.wl"},
  {"Mathematics", "Algebra", "Dimensions.wl"},
  {"Mathematics", "Algebra", "Conjugation.wl"},
  {"Mathematics", "Algebra", "Color.wl"},
  {"Mathematics", "Algebra", "Lorentz.wl"},
  {"Mathematics", "Algebra", "Dirac.wl"},
  {"Mathematics", "Algebra", "Equivalence.wl"},
  {"Calculation", "SpecificationResolution.wl"},
  {"Calculation", "Rules", "SourceOperators.wl"},
  {"Calculation", "Rules", "BulkRules.wl"},
  {"Calculation", "MatrixElementCompilation.wl"},
  {"Calculation", "Rules", "WilsonLines.wl"},
  {"IR", "Graphs.wl"},
  {"Mathematics", "Graphs", "Topology.wl"},
  {"Backends", "QGRAF.wl"},
  {"Calculation", "Graphs", "QGRAFProjection.wl"},
  {"Calculation", "Graphs", "ForwardGraphs.wl"},
  {"IR", "GraphGenerationResults.wl"},
  {"Calculation", "Graphs", "Generation.wl"},
  {"IO", "StageResults.wl"},
  {"IO", "GraphGenerationResults.wl"},
  {"Presentation", "MathematicalNotation.wl"},
  {"Presentation", "GraphGenerationReports.wl"},
  {"Mathematics", "Graphs", "Cuts.wl"},
  {"Mathematics", "Kinematics", "OnShell.wl"},
  {"Calculation", "Contributions", "Metadata.wl"},
  {"Calculation", "Graphs", "Cuts.wl"},
  {"Calculation", "Contributions", "BornClassification.wl"},
  {"Mathematics", "Graphs", "MomentumRouting.wl"},
  {"Mathematics", "Kinematics", "CutStateConstraints.wl"},
  {"Mathematics", "Kinematics", "CutStateAlgebra.wl"},
  {"Mathematics", "Graphs", "Statistics.wl"},
  {"Calculation", "Integrands", "Measurements.wl"},
  {"Calculation", "Integrands", "MeasurementPowerCounting.wl"},
  {"Calculation", "Integrands", "BareAssembly.wl"},
  {"Mathematics", "Kinematics", "PhaseSpace.wl"},
  {"Calculation", "Integrands", "CutPhaseSpace.wl"},
  {"Calculation", "Integrands", "CutPhaseSpaceRegulators.wl"},
  {"Calculation", "Integrands", "RegionTerms.wl"},
  {"Integration", "Pipeline.wl"},
  {"Integration", "Admission.wl"},
  {"Integration", "ReductionModules.wl"},
  {"Integration", "ReductionExecution.wl"},
  {"Integration", "ReductionOutcomes.wl"},
  {"Integration", "Tasks", "Construction.wl"},
  {"Integration", "Representations", "RequestGeometry.wl"},
  {"Calculation", "Bare", "Assembly.wl"},
  {"Diagnostics", "BareContributionLedger.wl"},
  {"Calculation", "Bare", "AssemblyResults.wl"},
  {"IO", "BareIntegralAssemblyResults.wl"},
  {"Calculation", "Bare", "Sources.wl"},
  {"Calculation", "Bare", "Evaluation.wl"},
  {"IR", "BareIntegralReductionResults.wl"},
  {"Calculation", "Bare", "ReductionResults.wl"},
  {"IO", "BareIntegralFamilyInventoryResults.wl"},
  {"IO", "BareIntegralReductionResults.wl"},
  {"Calculation", "Bare", "Requests.wl"},
  {"Mathematics", "IBP", "FamilyEquivalence.wl"},
  {"Mathematics", "Algebra", "CoefficientDomains.wl"},
  {"Mathematics", "Algebra", "ZeroTest.wl"},
  {"Mathematics", "Integrals", "Bindings.wl"},
  {"Mathematics", "Integrals", "RealDomains.wl"},
  {"Mathematics", "Integrals", "ScalarDilation.wl"},
  {"Mathematics", "Integrals", "AnalyticDomains.wl"},
  {"Mathematics", "Integrals", "PolynomialCoordinates.wl"},
  {"Mathematics", "Integrals", "LoopScalarization.wl"},
  {"Mathematics", "Integrals", "ScalarProductDistributions.wl"},
  {"Mathematics", "IBP", "FamilyCoordinates.wl"},
  {"Mathematics", "IBP", "DifferentialSystems.wl"},
  {"AnalyticMasters", "common", "FamilyGeometry.wl"},
  {"AnalyticMasters", "symbolic", "FamilyIntegration.wl"},
  {"AnalyticMasters", "differential", "Entry.wl"},
  {"AnalyticMasters", "symbolic", "Symbolic.wl"},
  {"AnalyticMasters", "symbolic", "MasterEvaluation.wl"},
  {"Mathematics", "IBP", "ReductionResults.wl"},
  {"Integration", "IBP", "FamilyProjection.wl"},
  {"Integration", "IBP", "FamilyInventory.wl"},
  {"Backends", "IBP", "Input.wl"},
  {"IR", "BareIntegralEvaluations.wl"},
  {"IR", "BareMatrixElementResults.wl"},
  {"Calculation", "Bare", "MatrixElementResults.wl"},
  {"IO", "BareMatrixElementResults.wl"},
  {"IR", "IBPSourceEvaluations.wl"},
  {"AnalyticMasters", "common", "Assembly.wl"},
  {"Integration", "IBP", "SourceCoefficients.wl"},
  {"AnalyticMasters", "common", "KnownValues.wl"},
  {"AnalyticMasters", "symbolic", "SourceEvaluation.wl"},
  {"SourceIntegrals", "SourceIntegrals.wl"},
  {"IR", "IBPMasterEvaluations.wl"},
  {"Integration", "IBP", "SourceBackMap.wl"},
  {"Integration", "Tasks", "MathematicalInput.wl"},
  {"Integration", "CollectionExecution.wl"},
  {"Presentation", "MathematicalExpressions.wl"},
  {"Presentation", "IntegralAssemblyReports.wl"},
  {"Presentation", "IntegralFamilyReports.wl"},
  {"Presentation", "IntegralReductionReports.wl"},
  {"Presentation", "StageSummaries.wl"},
  {"Presentation", "BareMatrixElementReports.wl"},
  {"Presentation", "CalculationReports.wl"},
  {"Presentation", "CalculationFailures.wl"},
  {"Calculation", "Bare", "Stages.wl"},
  {"IO", "StageItems.wl"},
  {"Backends", "FeynCalc.wl"},
  {"Mathematics", "Asymptotics", "PrincipalPart.wl"},
  {"AnalyticMasters", "common", "Expansion.wl"},
  {"Execution", "ExternalProcesses.wl"},
  {"Backends", "FORM", "Configuration.wl"},
  {"Backends", "FORM", "Input.wl"},
  {"Backends", "FORM", "Execution.wl"},
  {"Backends", "FORM", "ArithmeticParser.wl"},
  {"Backends", "FORM", "ExactAlgebra.wl"},
  {"Backends", "FORM", "Clifford.wl"},
  {"Backends", "IBP", "Blade.wl"},
  {"Backends", "IBP", "Kira.wl"},
  {"Backends", "IBP", "NeatIBP.wl"},
  {"Backends", "IBP", "Dispatch.wl"},
  {"Backends", "WolframAnalytic.wl"},
  {"Mathematics", "Asymptotics", "RegionExpansion.wl"},
  {"Mathematics", "Asymptotics", "RegionSubtractions.wl"},
  {"Mathematics", "Asymptotics", "LightConeComponents.wl"},
  {"Presentation", "Formatting.wl"}
},
  ({"Integration","Evaluators",#}& /@
    {"NullPlaneScaling.wl","OneLoopNullScale.wl","OneLoopEuler.wl"}),
  (* A module is one source file, discovered in the same way on parallel workers. *)
  ({"Integration","Reductions",FileNameTake[#]}& /@
    Sort[FileNames["*.wl",FileNameJoin[{$EFTrixKernelDirectory,"Integration","Reductions"}]]])
];

(* Load every implementation file, then compile the declared reduction
   modules. A file that fails to load leaves the failure in the load status. *)
Module[{file,result,tag},Catch[
  Scan[Function[parts,
    file=FileNameJoin[Prepend[parts,$EFTrixKernelDirectory]];
    result=If[MatchQ[parts,{"Integration","Reductions",_String}],
      integralLoadReductionModule[file],CheckAbort[Check[Get[file],$Failed],$Aborted]];
    If[FailureQ[result] || result===$Failed || result===$Aborted,
      $integralReductionCompilationStatus=If[result===$Failed || result===$Aborted,
        Failure["EFTrixImplementationLoadFailed",<|"File"->file,"Result"->result|>],result];
      Throw[False,tag]]],$EFTrixImplementationFiles];
  integralCompileReductionModules[],tag]];

End[];

(* Publish usage after implementation ClearAll so help text survives loading.
   All public symbols were declared before entering the private context. *)
EFTrixVersion::usage = "EFTrixVersion is the version string of the EFTrix framework.";
EFTModel::usage = "EFTModel[id,data] declares the fields, rules, power counting and prescriptions of an explicit EFT model. Optional LightConeBasis declares geometry independently of power counting and is checked at compilation; omitting it declares no light-cone basis. This inert head does not select a model.";
EFTField::usage = "EFTField[id,data] declares a model field and its explicit representation, conjugation, statistics and scaling data.";
EFTSourceOperator::usage = "EFTSourceOperator[id,data] declares a source operator to be materialized from the model's rules.";
SourceContract::usage = "SourceContract[id,data] declares the source insertions, explicit SourceContraction factor, statistics and momentum-routing convention of the current matrix-element request; compilation requires one T and one AntiT insertion. Use IRScalar[1] for a unit source contraction.";
CompiledMatrixElementProblem::usage = "CompiledMatrixElementProblem[id,data] contains the currently resolved model, source and request data for matrix-element construction.";
CompileMatrixElementProblem::usage = "CompileMatrixElementProblem[model,sourceContract,request] validates and materializes the current matrix-element declarations. Current compilation supports Leading Power and the explicitly supported source/cut conventions; it does not run graph generation or integration.";
DefineIntegralReduction::usage = "DefineIntegralReduction[name,declaration] declares one mathematical module in Kernel/Integration/Reductions. Domain and Prepare/Evaluate (or Rule with optional When) describe its actual mathematical scope and algorithm. Input defaults to the source Association and Target to BareIntegralEvaluationIR. Source tracking, result construction and continuation are automatic. A Collection operation set may add FailedItems->\"Route\", when its Continue, AssemblyData and Assemble accept a failed item's Failure as that item's result, or ItemMembers[context], the member positions each item is needed by, so that members needing no failed item complete. New files are discovered in a fresh kernel.";
IntegralReductionValue::usage = "IntegralReductionValue[value,analyticContextAdditions] returns an analytically evaluated expression for the Bare target, or an association of mathematical fields for a representation target. The framework constructs the result and retains source identity and context. The optional association adds Parameters, Definitions, Conditions or BranchConventions.";
IntegralReductionRemainder::usage = "IntegralReductionRemainder[integral,analyticContextAdditions] returns the actual unevaluated integral after an explicit mathematical transformation. The framework continues admission with the same prepared request context and source bindings.";
IntegralPipelineStep::usage = "IntegralPipelineStep[operation,arguments] declares one supported transformation or evaluation step; arguments omit the input produced by the preceding step.";
RunIntegralPipeline::usage = "RunIntegralPipeline[input,steps,context] checks the declared type/arity chain and executes its supported operations in order, returning the final object or the first failure with the last valid result. Optional request context is prepared once and shared with subsequent mathematical method selection. It does not select a physical route.";
IBPSourceEvaluationIR::usage = "IBPSourceEvaluationIR[id,data] holds SourceIntegratedExpression, AnalyticDomain and the explicitly bound OuterMomenta assembled from exact IBP reductions and already evaluated family integrals; family-coordinate outer invariants have been restored to their covariant scalar products. It is not a complete Bare collection result.";
CalculationRequest::usage = "CalculationRequest[id,data] declares LoopOrder, Parameters, Regulators and ordered RegulatorExpansion. Optional Goal is \"AnalyticValue\" (the default) or \"IBPMasterCombination\". The latter returns complete exact master combinations without requesting master values. Regulators are declared scalar parameters; expansion entries may specify Variable and an affine Relation. Internal PerturbativeOrder comes from the model.";
ResolvedPowerCounting::usage = "ResolvedPowerCounting[modelID, data] is the validated EFT Power-counting definition used by Calculation.";
CalculateBareMatrixElement::usage = "CalculateBareMatrixElement[declaration,qgraf,context] or CalculateBareMatrixElement[graphs,context] executes the declared calculation Goal automatically. AnalyticValue returns the integrated Bare expression; IBPMasterCombination returns a completed BareIntegralReductionResult with source combinations and the actual MasterCatalog. StageDirectory saves and reports every stage and writes each completed item of a round at once; a failed item, or one exceeding ItemTimeSeconds, keeps its input and is reported in failures/ and the result while the other items go on. Item events are written to log/. CalculateBareMatrixElement[stage,execution] continues an assembly, family or reduction stage, such as one returned by ReadBareCalculationStages, with completed results retained.";
GraphGenerationResult::usage = "GraphGenerationResult[data] contains completed forward graphs and physical cuts, optional Born-relative classification, and the compiled physical definitions required for assembly. Its normal display is a readable stage summary; the independent HTML report contains diagrams and physical tables.";
CompileQGRAF4Job::usage = "CompileQGRAF4Job[workID,problem,backend] renders QGRAF input in memory. The backend JobDirectory is an existing parent for execution-owned temporary directories.";
RunQGRAF4::usage = "RunQGRAF4[job] writes, executes and parses QGRAF in an exclusive temporary directory, cleans up, and returns diagram records or Failure.";
ClassifyCutContributions::usage = "ClassifyCutContributions[graphs,bornGraphs] checks the explicit physical declarations and returns Born and Contributions tables for current graph-stage results. Request IDs do not define the physical channel.";
CompileBladeReductionJob::usage = "CompileBladeReductionJob[workID,problem,backend] checks a declared scalar family and renders its Blade job, or returns None when its mathematical form is outside this backend.";
CompileKiraReductionJob::usage = "CompileKiraReductionJob[workID,problem,backend] checks and normalizes the actual family and renders its Kira job, or returns None when its mathematical form is outside this backend.";
CompileNeatIBPReductionJob::usage = "CompileNeatIBPReductionJob[workID,problem,backend] checks the polynomial family and renders a NeatIBP job using an actual nonsingular coefficient sample modulo the configured prime, or returns None when its mathematical form is outside this backend.";
GenerateMatrixElementGraphs::usage = "GenerateMatrixElementGraphs[declaration,qgraf] compiles the declaration and constructs forward graphs and physical cuts, returning a GraphGenerationResult. The option BornReference accepts an explicitly generated Born GraphGenerationResult for whole-cut R/V classification at this stage. No integrand assembly or integration is performed.";
WriteGraphGenerationResult::usage = "WriteGraphGenerationResult[path,result] explicitly writes a completed graph stage as a WXF data file for later assembly. The parent directory must exist; existing files are never overwritten. It does not generate a report or rerun the stage.";
ReadGraphGenerationResult::usage = "ReadGraphGenerationResult[path] explicitly reads a graph stage file and returns the stored GraphGenerationResult unchanged, trusting the upstream stage without re-validation. It does not compile, execute QGRAF or assemble integrands.";
WriteGraphGenerationReport::usage = "WriteGraphGenerationReport[path,result] explicitly writes an English HTML report with diagrams, physical fields and available Born-relative cut classes; declared LaTeX notation is typeset with MathJax. OverviewReport optionally supplies an explicit calculation-overview link. It displays no internal functions, IDs or IR expressions and performs no scientific calculation.";
BuildBareIntegralSources::usage = "BuildBareIntegralSources[graphs,context] assembles a BareIntegralAssemblyResult from the existing physical cuts in a GraphGenerationResult, without compiling, generating graphs or reconstructing cuts. context explicitly carries mathematical geometry/parameter declarations for the next stage (use <||> when none are needed); it does not select algorithms. The result owns the complete task collection and readable diagram/cut correspondence. ParallelWorkers bounds independent cut items; CliffordBackend is explicit. ItemTimeSeconds bounds each cut. StageDirectory saves 01 and 02 with reports and records each completed cut immediately; ReadBareCalculationStages resumes an unfinished assembly from those items. The evaluated ledger consumes the original GraphGenerationResult.";
BareIntegralAssemblyResult::usage = "BareIntegralAssemblyResult[data] is a completed assembly stage with unevaluated integral tasks, explicit integration context and readable contribution descriptions. It is not an integrated matrix element. FamilyProgress, when present, holds the items recorded by an unfinished family stage.";
WriteBareIntegralAssemblyResult::usage = "WriteBareIntegralAssemblyResult[path,result] explicitly saves the current assembly stage without overwriting an existing file or performing computation.";
ReadBareIntegralAssemblyResult::usage = "ReadBareIntegralAssemblyResult[path] explicitly reads an assembly stage file as supplied, without re-validation; no graph generation, cut construction or assembly is performed.";
WriteBareIntegralAssemblyReport::usage = "WriteBareIntegralAssemblyReport[path,result] writes an English HTML report with LaTeX formulas, shared physical notation/geometry and diagram/cut correspondence. InputReport supplies the explicit graph-report link; OverviewReport supplies the calculation-overview link. Both are optional. Unsupported notation fails before writing; program expressions are never a display fallback.";
BareIntegralFamilyInventoryResult::usage = "BareIntegralFamilyInventoryResult[data] is the family stage: every assembled source has been routed once; completed module outcomes are retained, and each shared collection (for example the common IBP families with merged targets and member mappings) has been classified but not executed. Runtime capabilities appear only as IntegralRuntimeCapability references.";
IntegralRuntimeCapability::usage = "IntegralRuntimeCapability[name] marks where a stage file refers to the runtime capability name (IBPBackend or AnalyticBackend) of the invocation that continues it; the capability itself is never saved.";
ProjectBareIntegralFamilies::usage = "ProjectBareIntegralFamilies[assembly] routes every assembled source, completes the modules that act on single sources and classifies each shared collection into common families, stopping before any collection item is executed. Recorded FamilyProgress items are continued, not executed again. If items fail, the other items complete; each failed source keeps its own integral and the partial result is returned inside an IntegralItemsFailed failure. Execution supplies this invocation's IBPBackend and AnalyticBackend overrides. ParallelWorkers bounds independent work.";
WriteBareIntegralFamilyInventoryResult::usage = "WriteBareIntegralFamilyInventoryResult[path,result] explicitly saves the family stage without overwriting an existing file or performing computation.";
ReadBareIntegralFamilyInventoryResult::usage = "ReadBareIntegralFamilyInventoryResult[path] explicitly reads a family stage file as supplied, without re-validation, projection or classification. ReduceBareIntegralCollection continues it.";
WriteBareIntegralFamilyInventoryReport::usage = "WriteBareIntegralFamilyInventoryReport[path,result] writes an English HTML report of the family stage: common integral families with their propagators, cuts and merged targets, the input integrals each family serves, and the outcomes of sources that need no shared family. InputReport links the assembly report; OverviewReport links the calculation overview. It performs no calculation.";
ReduceBareIntegralCollection::usage = "ReduceBareIntegralCollection[familyInventoryOrReduction] executes the classified shared collections of a family stage, or advances unfinished work of a reduction stage. It stops at each module's analytic value, completed master combination or actual remaining integral. Completed results for the declared Goal are carried forward. Execution rebinds IBPBackend and AnalyticBackend; ParallelWorkers bounds independent work. If items fail, the other items complete and the partial result is returned inside an IntegralItemsFailed failure.";
BareIntegralReductionResult::usage = "BareIntegralReductionResult[data] holds source outcomes with Kind Value, MasterCombination or Remainder. The IBPMasterCombination goal returns only completed master combinations, including proved constant and zero combinations, and an actual MasterCatalog. Remainder denotes mathematics not yet reduced to that target.";
IntegralReductionMasterCombination::usage = "IntegralReductionMasterCombination[combination,analyticContextAdditions] returns a completed IBPMasterCombinationIR. The framework emits a MasterCombination outcome for reduction and passes the same mathematics to master evaluation only for an analytic target.";
BareIntegralMasterCatalog::usage = "BareIntegralMasterCatalog[result] reads the completed master catalog without computation. Families contains the actual master Problems and Masters, with member maps; SourceOutcomeIndices and InverseInvariantRules map the representative basis to each source combination. Input reduction families are not masters.";
BareIntegralReductionOutcomes::usage = "BareIntegralReductionOutcomes[result] reads the existing values, completed master combinations and remaining mathematical integrals without computation.";
WriteBareIntegralReductionResult::usage = "WriteBareIntegralReductionResult[path,result] explicitly writes a reduction stage without overwriting files or performing computation.";
ReadBareCalculationStages::usage = "ReadBareCalculationStages[directory] reads the latest stage file of a stage directory together with the completed items of its later, unfinished rounds, and returns the current stage result for continuation: completed source outcomes join it, and collection item results are offered by item identity, so a continuing calculation uses them instead of running the same item again. The items are consumed as recorded, without re-validation.";
ReadBareIntegralReductionResult::usage = "ReadBareIntegralReductionResult[path] explicitly reads a reduction stage file as supplied, without re-validation. ReduceBareIntegralCollection can advance its remaining mathematics; EvaluateBareIntegralCollection continues to the integrated Bare result.";
WriteBareIntegralReductionReport::usage = "WriteBareIntegralReductionReport[path,result] writes an English HTML report of input integrals, shared master families and collected master combinations. Scalar coefficients are named by integral, component and term; master argument scopes identify the source component without defining new masters. A component functional carries its external factor and unperformed parameter and outer integrations. Exact coefficient definitions, argument bindings, factors, measures and domains are written beside the report to <report-base>-coefficients.wxf and linked for download. InputReport optionally supplies an explicit upstream-report link, including integral anchors; OverviewReport supplies the calculation-overview link. Physical notation is read from declarations; graph/cut interpretation and shared physical definitions remain in the upstream reports. It never executes an evaluator.";
EvaluateBareIntegralCollection::usage = "EvaluateBareIntegralCollection[assemblyResult] consumes its saved tasks and explicit context; EvaluateBareIntegralCollection[tasks,context] also accepts a mathematical source collection directly. It computes the supplied Bare source collection and assembles the result only when all contributions are integrated. context supplies mathematical geometry and parameter definitions, not algorithm choices. Integration derives internal operations from current mathematics. Execution supplies this invocation's IBPBackend and AnalyticBackend overrides. \"ParallelWorkers\" bounds independent work; no regulator limit or expansion is performed.";
EvaluateBareIntegralCollectionWithLedger::usage = "EvaluateBareIntegralCollectionWithLedger[tasks,graphs,context] integrates once and returns BareMatrixElement and ContributionLedger. The graph-generation result supplies cuts and its existing Born-relative classification. ParallelWorkers controls bounded work. The ledger displays graph, cut and integrand records without rerunning evaluators or classification.";
BuildBareContributionLedger::usage = "BuildBareContributionLedger[tasks,graphs] builds per-cut Contributions from already-computed current objects. The graph-generation result supplies cuts and existing Born-relative classification. No internal source IDs or evaluation trees enter the ledger.";
BareMatrixElementResult::usage = "BareMatrixElementResult[data] delivers the compact BareMatrixElementIR together with separate report context: requested loop/EFT order, declared notation and input integral count. No source/evaluation tree is retained.";
AssembleBareMatrixElementResult::usage = "AssembleBareMatrixElementResult[reduction] sums a fully evaluated reduction stage and projects its report context in the same invocation. Every outcome must already be a Value. It never evaluates a remaining integral.";
BareMatrixElementValue::usage = "BareMatrixElementValue[result] reads the compact BareMatrixElementIR from a final stage result without recomputing it.";
WriteBareMatrixElementResult::usage = "WriteBareMatrixElementResult[path,result] explicitly saves the final stage and its report context; existing files are not overwritten.";
ReadBareMatrixElementResult::usage = "ReadBareMatrixElementResult[path] explicitly reads a final stage file as supplied, without re-validation, source reconstruction or evaluation.";
BareCalculationFailureSummary::usage = "BareCalculationFailureSummary[failure,graphs] summarizes a failed Bare calculation from its failure chain and the consumed graph stage: physical cut numbers with diagram and cut particles, the failure tags, and the remaining mathematical object. Internal realization and scheduler identities are omitted. It performs no computation.";
WriteBareMatrixElementReport::usage = "WriteBareMatrixElementReport[path,result] writes the exact bare contribution. InputReport links the upstream integral-results report; OverviewReport links the calculation overview. The physical quantity notation comes from SourceContract Presentation.TeX.";
WriteCalculationReport::usage = "WriteCalculationReport[path,stage,StageReports->links] writes a single-request overview from an existing graph, assembly, reduction or Bare stage. Each link is an Association with Title and URL. The final expression is displayed when a Bare stage is supplied. It does not read linked files or combine results from other requests.";
BareMatrixElementIR::usage = "BareMatrixElementIR[\"IntegratedBareMatrixElement\",data] is the compact integrated Bare matrix-element result. Transient inputs are released after constructing the result. data contains the completed Expression, expanded in the declared RegulatorExpansion sequence and truncated at its orders, AnalyticContext with parameter definitions and branches; no regulator limit, subtraction or renormalization has been applied.";
AssembleBareMatrixElement::usage = "AssembleBareMatrixElement[tasks,evaluations] sums the integrated source expressions with their merged analytic context into a compact BareMatrixElementIR. Only compact source bindings are used during assembly; completed results contain no source tree.";
MathematicalExpressionView::usage = "MathematicalExpressionView[object] returns the authoritative mathematical expression payload of a current EFTrix integral/reduction/evaluation object using non-recomputing structural checks appropriate to that object. It does not rerun an evaluator or mathematical transformation, and does not move domain, support or provenance metadata into the expression.";
ToFeynCalcExpression::usage = "ToFeynCalcExpression[objectOrExpression] converts the mathematical payload to a FeynCalc-internal-compatible expression. Lorentz, color and Dirac algebra are reconstructed from declared EFTrix algebra roles, spaces, dimensions and index semantics; unsupported algebra fails instead of becoming an opaque scalar.";
FeynCalcExpressionData::usage = "FeynCalcExpressionData[objectOrExpression] returns a native FeynCalc Expression and its atomic Bindings, algebra Spaces and package version. Parameter dependence remains explicit; no saved source expression is used by the inverse.";
FromFeynCalcExpression::usage = "FromFeynCalcExpression[expression,data] parses native FeynCalc operations using the atomic environment from FeynCalcExpressionData. It reconstructs mathematics from the supplied expression and does not return a saved source copy. Unsupported native nodes fail.";
PrincipalPart::usage = "PrincipalPart[expression,variable] projects an already-computed finite Laurent expression onto the terms with negative integer powers of the scalar symbol variable. A complete integer-power SeriesData about zero is also accepted when its explicit range reaches O(1) or higher; converting it with Normal does not compute a new expansion. Subexpressions free of variable, including standard FeynCalc Lorentz/color/Dirac/vector structures, are preserved as coefficients. It performs no Series expansion, limit, subtraction, counterterm inference or renormalization, and returns Failure when the supplied representation does not contain a complete finite integer-power Laurent principal part.";
ResolvedCalculationSpecification::usage = "ResolvedCalculationSpecification[id, data] contains the validated request contract together with Leading Power EFT data and model-derived internal PerturbativeOrder bookkeeping.";
CalculationParameter::usage = "CalculationParameter[request, id] returns the uniquely declared scalar parameter after validating the parameter list.";
IRScalarParameter::usage = "IRScalarParameter[id, data] declares a scalar parameter with an explicit IRScalar expression, mathematical domain, assumptions, and mass dimension; it carries semantics but performs no calculation.";
IRScalarParameterExpression::usage = "IRScalarParameterExpression[parameter] returns the declared IRScalar expression of an IRScalarParameter, or Failure when the input is not an IRScalarParameter.";
ValidateIRScalarParameter::usage = "ValidateIRScalarParameter[parameter] validates the structural scalar-parameter declaration and returns the parameter or Failure.";
IRExternalVector::usage = "IRExternalVector[id, space, data] declares an external vector in an explicit algebra space with geometric role, mathematical domain, and mass dimension; it is not a momentum.";
ValidateIRExternalVector::usage = "ValidateIRExternalVector[vector] validates the structural external-vector declaration and returns the vector or Failure.";
CutMeasurePhaseSpaceFactors::usage = "CutMeasurePhaseSpaceFactors[records] extracts IRCutPhaseSpaceFactor declarations from the authoritative per-particle cut-measure records, or returns Failure for invalid record data.";
RapidityPrescriptionFor::usage = "RapidityPrescriptionFor[database, id] returns the compiled rapidity prescription identified by id, or Failure when it is unavailable.";
EvaluateOneLoopEulerIntegral::usage = "EvaluateOneLoopEulerIntegral[problem, integral, requirements] evaluates an uncut one-loop positive-index quadratic integral when its Feynman polynomial is a positive-scale endpoint monomial. It returns a FamilyIntegralEvaluationIR with an explicit Normalization and KinematicAssumptions supplied through requirements. This does not select a master basis or match a source task measure.";
IBPMasterEvaluationRemainderIR::usage = "IBPMasterEvaluationRemainderIR[id,data] is the actual unresolved part of one IBP family master-evaluation problem. It retains the matched problem and reduction, completed master values, remaining masters, normalization and kinematic conditions; it is not a completed analytic result.";
IBPMasterCombinationIR::usage = "IBPMasterCombinationIR[id,data] is a completed exact source-level IBP master combination. Projection and Reductions define the actual master basis and coefficients; SourceIntegrationData preserves the outer measure, support and parameter binders. MasterResults contains only known analytic work and is initially empty. A proved constant or zero combination instead carries Expression. It is not an analytic master value.";
EvaluateIBPMasters::usage = "EvaluateIBPMasters[problem,reduction,requirements,execution] evaluates every declared master through parameter/Euler representations and Mellin-Barnes; EvaluateIBPMasters[remainder,execution] continues only RemainingMasters. requirements contains exactly Normalization and KinematicConditions. execution explicitly supplies available IBPBackend and AnalyticBackend objects and is not stored in the remainder. Results are complete FamilyIntegralEvaluationIR values, an actual mathematical remainder, or Failure.";
WolframAnalyticBackend::usage = "WolframAnalyticBackend[version,<|WolframKernel->executable,JobDirectory->directory,Packages-><|FeynCalc->file,HYPERDIRE->file|>|>] supplies an isolated general symbolic engine. Packages, TimeConstraint and LogDirectory are optional. An existing LogDirectory receives live per-process JSON-lines events for master methods, batch members and native operations. Integrate consumes complete scalar problems before package transformations. Only exact completed analytic expressions are returned.";
KampeDeFeriet::usage = "KampeDeFeriet[{{aBoth...},{aX...},{aY...}},{{bBoth...},{bX...},{bY...}},x,y] is the Kamp\[EAcute]-de-F\[EAcute]riet function defined by the double hypergeometric series at x=y=0 and its meromorphic analytic continuation.";
IRAlgebraSpace::usage = "IRAlgebraSpace[name] references the algebra space declared under name; its declaration is read with the declaring model, never copied into expressions.";
DeclareAlgebraSpace::usage = "DeclareAlgebraSpace[name, declaration] registers the declaration of an algebra space once and returns IRAlgebraSpace[name]. A different declaration under an existing name is a Failure.";
SrivastavaDaoust::usage = "SrivastavaDaoust[upper,lower,z,{delta,N}] is the normalized multivariate Srivastava-Daoust function. A parameter row {a,theta} contributes Pochhammer[a,theta.n] to its defining coefficient, with n! in the denominator. The branch continues the origin germ along z_t r^(Sum N_jt) Product[(1+i epsilon delta_j)^(-N_jt)], first r from 0 to 1, then epsilon to 0 from above. Parameters remain meromorphic and nonpositive integer upper parameters terminate by finite Pochhammers.";
GammaNormalizedMeijerG::usage = "GammaNormalizedMeijerG[upper,lower,z,normalizations,side] is the joint meromorphic continuation of MeijerG[upper,lower,z]/Product[Gamma[c],c in normalizations] from nonpinched parameters. The Gamma normalizations belong to this single special function and are never evaluated as separate zeros at parameter poles. At a negative real z, side=1/-1 selects the upper/lower boundary; the lower branch conjugates both the parameters and the value. Empty normalizations reduce to MeijerG with that same boundary.";
RunLibraDifferentialSystem::usage = "RunLibraDifferentialSystem[system, LibraBackend[version, <|PackageFile -> path|>]] transforms an exact IBP master differential system, written through its declared regulator-expansion entry system[\"Expansion\"], using Libra and returns epsilon-form matrices in that expansion variable and the exact basis transformation. It does not determine analytic boundary values or evaluate master integrals.";
EvaluateOneLoopNullScaleIntegral::usage = "EvaluateOneLoopNullScaleIntegral[task] establishes a full-dimensional one-loop source task is zero for either a loop-independent scaleless volume kernel or one unit-power massless quadratic propagator times a rational function of a single null external scalar product. The derivation uses loop dilation, plus Lorentz null-direction rescaling when required, and dimensional meromorphic continuation; it does not manufacture an IBP family.";
AssembleIBPSourceEvaluation::usage = "AssembleIBPSourceEvaluation[projection, reductionResults, evaluations] substitutes FamilyIntegralEvaluationIR results for the actual declared masters, using the reduction result of every IBP subfamily problem in the projection. The source task measure is not reapplied because the exact projection already accounts for it.";
BuildIBPFamilyInventory::usage = "BuildIBPFamilyInventory[projections] classifies completed IBPFamilyProjectionIR inputs into exact reduction-family classes with unioned targets and maps for source reconstruction. Source coefficients remain in their projections. It performs no IBP reduction or master evaluation.";

CutPhaseSpaceIntegrandIR::usage = "CutPhaseSpaceIntegrandIR[id,data] is the materialized cut phase-space stage between BareIntegrandIR and OnShellPhaseSpaceIR. It contains no IRCutPhaseSpaceFactor placeholders and retains only data required by phase-space reduction and subsequent source construction.";

WithExecutionSession::usage = "WithExecutionSession[settings, expression] owns request kernels, reuses them across stages and releases stage contexts. Settings specify ParallelWorkers and optional ControllerThreads/WorkerThreads; Automatic keeps runtime thread settings.";

EndPackage[];
