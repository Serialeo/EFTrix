BeginPackage["EFTrix`"];

(* Public structural objects and operations.  Implementation helpers are created
   only after entering EFTrix`Private`. *)
Scan[Symbol["EFTrix`" <> #] &, {
  "BareIntegralAssemblyResult",
  "WriteBareIntegralAssemblyResult", "ReadBareIntegralAssemblyResult", "WriteBareIntegralAssemblyReport",
  "BareIntegralReductionResult", "BareIntegralReductionOutcomes", "BareIntegralMasterCatalog",
  "BareIntegralFamilyInventoryResult", "WriteBareIntegralFamilyInventoryResult", "ReadBareIntegralFamilyInventoryResult", "WriteBareIntegralFamilyInventoryReport", "IntegralRuntimeCapability",
  "WriteBareIntegralReductionResult", "ReadBareIntegralReductionResult", "WriteBareIntegralReductionReport",
  "ReadBareCalculationStages",
  "BareMatrixElementResult", "AssembleBareMatrixElementResult", "WriteBareMatrixElementResult", "ReadBareMatrixElementResult", "WriteBareMatrixElementReport", "WriteCalculationReport", "BareCalculationFailureSummary",
  "IRAlgebraSpace", "DeclareAlgebraSpace", "FeynCalcHead", "FeynCalcIndexMap", "FeynCalcProductMap", "FeynCalcTensorMap",
  "FeynCalcIndices", "FeynCalcIndexList", "FeynCalcIndexSlot", "FeynCalcArgumentSlot", "IRScalar",
  "IRSum", "IRProduct", "IRNCProduct", "IRPower", "IRTrace",
  "IRScalarProduct", "IRTensor", "IRBoundExpression", "IRIndex", "IRMatrixElement",
  "IRIndexBinding", "IRLocalIndexOwner", "IRFreeIndexOwner", "IRConjugationMap", "IRMomentum",
  "IRDummyMomentum", "IRExternalMomentum", "IRLightConeDirection", "IRMomentumMap", "IRPolePrescription",
  "IRPropagatorDenominator", "IRScalarPropagatorDenominator", "IROnShellDelta", "IRPositiveEnergyTheta",
  "IRDelta", "IRTheta", "IRAbs", "IRExp", "IRLog",
  "IRPositionDifference", "IRMomentumComponent", "IRCutMomentum", "IRCutState", "IRCutIndex",
  "IRStateSum", "IRRayMomentum", "IRCutStateConstraintDelta", "IRCutPhaseSpaceFactor", "IRField",
  "IRIntegrationVariable", "MathematicalIntegral",
  "ScalarIntegral", "BoundaryValuePower", "VectorDelta",
  "FamilyIntegral", "IBPProblem",
  "IBPReductionResult", "IntegralFamilyProjection", "IntegralFamilyInventory",
  "FamilyIntegralEvaluation", "MasterEvaluationRemainder",
  "MasterIntegralCombination",
  "BareIntegralEvaluation", "SourceIntegralEvaluation", "IRRepresentation",
  "IRRapidityScale", "IRRapidityExponent", "AllParticles",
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
  "BladeBackend", "BladeReductionJob", "KiraBackend", "WolframAnalyticBackend", "KampeDeFeriet", "GammaNormalizedMeijerG",
  "KiraReductionJob", "NeatIBPBackend", "NeatIBPReductionJob", "GraphVertexIR", "GraphEdgeIR",
  "GraphGenerationResult", "GenerateMatrixElementGraphs",
  "WriteGraphGenerationResult", "ReadGraphGenerationResult", "WriteGraphGenerationReport",
  "ForwardGraphIR", "IncidenceGraphCanonicalContent", "CutScheme", "CutOrientation", "ResolvedStateKernel",
  "SummedStateKernel", "CutStateVariable", "BranchAssignment", "CanonicalGraphLabel",
  "CutParticleIR", "CutGraphIR", "MarkedCutCanonicalContent", "CutStateKinematics", "CutStateMomentumConstraint",
  "CutStateLightConeProjection", "CutStateTransverseProjection", "CompiledCutStateKinematicsIR",
  "SourceMomentumMode", "MomentumBasisElement", "EdgeMomentumAssignment",
  "SourceMomentumRouting", "MomentumRoutingIR", "MeasurementOperator", "IdentityMeasurement", "CompiledMeasurementIR",
  "ParticlesWhere", "ReduceOver", "StatisticsConvention", "BareIntegrandIR", "CutPhaseSpaceIntegrandIR",
  "OnShellPhaseSpaceIR", "IRBesselJ", "IRBesselK", "IRGamma",
  "IRCutStateOperator", "IRCutStateMatrix", "CutParticleIndex", "CanonicalizeAlgebraIR", "ReduceAlgebraIR",
  "ReduceDiracAlgebraIR", "ReduceColorAlgebraIR", "ReduceLorentzAlgebraIR", "ConjugateAlgebraIR",
  "IntegralPipelineStep", "DefineIntegralReduction", "IntegralReductionValue", "IntegralReductionOutcome", "IntegralReductionRemainder", "IntegralReductionMasterCombination",
  "RunNeatIBPReduction", "RunBladeReduction", "RunKiraReduction", "CompileMatrixElementProblem", "CompileQGRAF4Job", "RunQGRAF4",
  "BuildForwardGraphIRFromQGRAF",
  "EnumeratePhysicalCuts", "CanonicalizeCutGraph", "BuildCutGraphRecords", "RouteCutGraphMomenta",
  "CompileCutStateKinematics", "PositiveEnergyOnShellKernel", "LorentzMomentumMeasure", "CompileMeasurement",
  "ApplyCutStateMeasurement", "ClassifyCutContributions", "CalculationRequest", "ResolvedPowerCounting", "BuildBareIntegralSources", "CalculateBareMatrixElement", "BareMatrixElement", "ResolvedCalculationSpecification", "CalculationParameter", "IRScalarParameter", "IRScalarParameterExpression", "ValidateIRScalarParameter", "IRExternalVector", "ValidateIRExternalVector", "CutMeasurePhaseSpaceFactors", "RapidityPrescriptionFor", "BuildIBPFamilyInventory"}];

Begin["`Private`"];

$EFTrixKernelDirectory = DirectoryName[$InputFileName];

$EFTrixMathematicsFiles=Get[FileNameJoin[{$EFTrixKernelDirectory,"Mathematics","ImplementationFiles.wl"}]];
$EFTrixImplementationFiles = Join[$EFTrixMathematicsFiles,{
  {"IR", "Presentation.wl"},
  {"IR", "ExternalData.wl"},
  {"IR", "Integrands.wl"},
  {"IR", "CutPhaseSpaceIntegrands.wl"},
  {"Mathematics", "Algebra", "Expressions.wl"},
  {"Mathematics", "Algebra", "Conjugation.wl"},
  {"Mathematics", "Algebra", "Color.wl"},
  {"Mathematics", "Algebra", "Lorentz.wl"},
  {"Mathematics", "Algebra", "Dirac.wl"},
  {"Mathematics", "Algebra", "AnalyticSimplification.wl"},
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
  {"Calculation", "Integrands", "BareAssembly.wl"},
  {"Mathematics", "Kinematics", "PhaseSpace.wl"},
  {"Calculation", "Integrands", "CutPhaseSpace.wl"},
  {"Calculation", "Integrands", "CutPhaseSpaceRegulators.wl"},
  {"Calculation", "Integrands", "RegionTerms.wl"},
  {"Calculation", "MathematicalProjection", "Construction.wl"},
  {"Calculation", "Bare", "Assembly.wl"},
  {"Calculation", "Contributions", "GraphGeometry.wl"},
  {"Calculation", "Bare", "AssemblyResults.wl"},
  {"IO", "BareIntegralAssemblyResults.wl"},
  {"Calculation", "Bare", "Sources.wl"},
  {"Calculation", "Bare", "Evaluation.wl"},
  {"Calculation", "Bare", "ReductionResults.wl"},
  {"IO", "BareIntegralFamilyInventoryResults.wl"},
  {"IO", "BareIntegralReductionResults.wl"},
  {"Calculation", "Bare", "Requests.wl"},
  {"Calculation", "MathematicalProjection", "Coefficients.wl"},
  {"Calculation", "MathematicalProjection", "VectorTerms.wl"},
  {"Calculation", "Bare", "MatrixElementResults.wl"},
  {"IO", "BareMatrixElementResults.wl"},
  {"Calculation", "MathematicalProjection", "ScalarProjection.wl"},
  {"Calculation", "MathematicalProjection", "ParameterFacts.wl"},
  {"Presentation", "IntegralAssemblyReports.wl"},
  {"Presentation", "IntegralFamilyReports.wl"},
  {"Presentation", "IntegralReductionReports.wl"},
  {"Presentation", "StageSummaries.wl"},
  {"Presentation", "BareMatrixElementReports.wl"},
  {"Presentation", "CalculationReports.wl"},
  {"Presentation", "CalculationFailures.wl"},
  {"Calculation", "Bare", "Stages.wl"},
  {"IO", "StageItems.wl"},
  {"Backends", "FORM", "Configuration.wl"},
  {"Backends", "FORM", "Execution.wl"},
  {"Backends", "FORM", "ArithmeticParser.wl"},
  {"Backends", "FORM", "Clifford.wl"},
  {"Mathematics", "Asymptotics", "RegionSubtractions.wl"},
  {"Mathematics", "Asymptotics", "LightConeComponents.wl"},
  {"Presentation", "Formatting.wl"}
},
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
EFTModel::usage = "EFTModel[id,data] declares the fields, rules, power counting and prescriptions of an explicit EFT model. Optional LightConeBasis declares geometry independently of power counting and is checked at compilation; omitting it declares no light-cone basis. This inert head does not select a model.";
EFTField::usage = "EFTField[id,data] declares a model field and its explicit representation, conjugation, statistics and scaling data.";
EFTSourceOperator::usage = "EFTSourceOperator[id,data] declares a source operator to be materialized from the model's rules.";
SourceContract::usage = "SourceContract[id,data] declares the source insertions, explicit SourceContraction factor, statistics and momentum-routing convention of the current matrix-element request; compilation requires one T and one AntiT insertion. Use IRScalar[1] for a unit source contraction.";
CompiledMatrixElementProblem::usage = "CompiledMatrixElementProblem[id,data] contains the currently resolved model, source and request data for matrix-element construction.";
CompileMatrixElementProblem::usage = "CompileMatrixElementProblem[model,sourceContract,request] validates and materializes the current matrix-element declarations. Current compilation supports Leading Power and the explicitly supported source/cut conventions; it does not run graph generation or integration.";
DefineIntegralReduction::usage = "DefineIntegralReduction[name,declaration] declares one mathematical module in Kernel/Integration/Reductions. Structure gives the structural facts of the integrals it admits; Prepare returns None for an integral not of its form, and Evaluate (or Rule with optional When) computes one integral. Input defaults to the source Association. A module with a Collection operation set (Prepare, Evaluate, AssemblyData, Assemble, optionally Advance and ItemMembers) computes its sources together instead of with Evaluate; FailedItems->\"Route\" passes a failed item's Failure to AssemblyData and Assemble as that item's result, and ItemMembers[context] gives the member positions each item is needed by, so that members needing no failed item complete. Source tracking, result construction and continuation are automatic. New files are discovered in a fresh kernel.";
IntegralReductionValue::usage = "IntegralReductionValue[value,analyticContextAdditions] returns an analytically evaluated expression for the Bare target, or an association of mathematical fields for a representation target. The framework constructs the result and retains source identity and context. The optional association adds Parameters, Definitions, Conditions or BranchConventions.";
IntegralReductionRemainder::usage = "IntegralReductionRemainder[integral,analyticContextAdditions] returns the actual unevaluated integral after an explicit mathematical transformation. The framework continues admission with the same prepared request context and source bindings.";
IntegralPipelineStep::usage = "IntegralPipelineStep[operation,arguments] declares one supported transformation or evaluation step; arguments omit the input produced by the preceding step.";
SourceIntegralEvaluation::usage = "SourceIntegralEvaluation[id,data] holds SourceIntegratedExpression, AnalyticDomain and the explicitly bound OuterMomenta assembled from exact IBP reductions and already evaluated family integrals; family-coordinate outer invariants have been restored to their covariant scalar products. It is not a complete Bare collection result.";
CalculationRequest::usage = "CalculationRequest[id,data] declares LoopOrder, Parameters and Regulators. Optional Goal is \"AnalyticValue\" (the default) or \"IBPMasterCombination\". The latter returns complete exact master combinations without requesting master values. Regulators are declared scalar parameters and their dependence remains exact. Internal PerturbativeOrder comes from the model.";
ResolvedPowerCounting::usage = "ResolvedPowerCounting[modelID, data] is the validated EFT Power-counting definition used by Calculation.";
CalculateBareMatrixElement::usage = "CalculateBareMatrixElement[declaration,qgraf,context] or CalculateBareMatrixElement[graphs,context] executes the declared calculation Goal automatically. AnalyticValue returns the integrated Bare expression; IBPMasterCombination returns a completed BareIntegralReductionResult with source combinations and the actual MasterCatalog. The required StageDirectory receives every stage with its report and each completed item of a round at once; a failed item, or one exceeding ItemTimeSeconds, keeps its input and is reported in failures/ and the result while the other items go on. Item events are written to log/. CalculateBareMatrixElement[stage,execution] continues an assembly, family or reduction stage, such as one returned by ReadBareCalculationStages, with completed results retained.";
GraphGenerationResult::usage = "GraphGenerationResult[data] contains completed forward graphs and physical cuts, optional Born-relative classification, and the compiled physical definitions required for assembly. Its normal display is a readable stage summary; the independent HTML report contains diagrams and physical tables.";
CompileQGRAF4Job::usage = "CompileQGRAF4Job[workID,problem,backend] renders QGRAF input in memory. The backend JobDirectory is an existing parent for execution-owned temporary directories.";
RunQGRAF4::usage = "RunQGRAF4[job] writes, executes and parses QGRAF in an exclusive temporary directory, cleans up, and returns diagram records or Failure.";
ClassifyCutContributions::usage = "ClassifyCutContributions[graphs,bornGraphs] checks the explicit physical declarations and returns Born and Contributions tables for current graph-stage results. Request IDs do not define the physical channel.";
GenerateMatrixElementGraphs::usage = "GenerateMatrixElementGraphs[declaration,qgraf] compiles the declaration and constructs forward graphs and physical cuts, returning a GraphGenerationResult. The option BornReference accepts an explicitly generated Born GraphGenerationResult for whole-cut R/V classification at this stage. No integrand assembly or integration is performed.";
WriteGraphGenerationResult::usage = "WriteGraphGenerationResult[path,result] explicitly writes a completed graph stage as a WXF data file for later assembly. The parent directory must exist; existing files are never overwritten. It does not generate a report or rerun the stage.";
ReadGraphGenerationResult::usage = "ReadGraphGenerationResult[path] explicitly reads a graph stage file and returns the stored GraphGenerationResult unchanged, trusting the upstream stage without re-validation. It does not compile, execute QGRAF or assemble integrands.";
WriteGraphGenerationReport::usage = "WriteGraphGenerationReport[path,result] explicitly writes an English HTML report with diagrams, physical fields and available Born-relative cut classes; declared LaTeX notation is typeset with MathJax. OverviewReport optionally supplies an explicit calculation-overview link. It displays no internal functions, IDs or IR expressions and performs no scientific calculation.";
BuildBareIntegralSources::usage = "BuildBareIntegralSources[graphs,context] assembles a BareIntegralAssemblyResult from the existing physical cuts in a GraphGenerationResult, without compiling, generating graphs or reconstructing cuts. context explicitly carries mathematical geometry/parameter declarations for the next stage (use <||> when none are needed); it does not select algorithms. The result owns the complete task collection and readable diagram/cut correspondence. ParallelWorkers bounds independent cut items; CliffordBackend is explicit. ItemTimeSeconds bounds each cut. The required StageDirectory receives 01 and 02 with reports and each completed cut immediately; ReadBareCalculationStages resumes an unfinished assembly from those items.";
BareIntegralAssemblyResult::usage = "BareIntegralAssemblyResult[data] is a completed assembly stage with unevaluated integral tasks, explicit integration context and readable contribution descriptions. It is not an integrated matrix element. FamilyProgress, when present, holds the items recorded by an unfinished family stage.";
WriteBareIntegralAssemblyResult::usage = "WriteBareIntegralAssemblyResult[path,result] explicitly saves the current assembly stage without overwriting an existing file or performing computation.";
ReadBareIntegralAssemblyResult::usage = "ReadBareIntegralAssemblyResult[path] explicitly reads an assembly stage file as supplied, without re-validation; no graph generation, cut construction or assembly is performed.";
WriteBareIntegralAssemblyReport::usage = "WriteBareIntegralAssemblyReport[path,result] writes an English HTML report with LaTeX formulas, shared physical notation/geometry and diagram/cut correspondence. InputReport supplies the explicit graph-report link; OverviewReport supplies the calculation-overview link. Both are optional. Unsupported notation fails before writing; program expressions are never a display fallback.";
BareIntegralFamilyInventoryResult::usage = "BareIntegralFamilyInventoryResult[data] is the family stage: every assembled source has been routed once; completed module outcomes are retained, and each shared collection (for example the common IBP families with merged targets and member mappings) has been classified but not executed. Runtime capabilities appear only as IntegralRuntimeCapability references.";
IntegralRuntimeCapability::usage = "IntegralRuntimeCapability[name] marks where a stage file refers to the runtime capability name (IBPBackend or AnalyticBackend) of the invocation that continues it; the capability itself is never saved.";
WriteBareIntegralFamilyInventoryResult::usage = "WriteBareIntegralFamilyInventoryResult[path,result] explicitly saves the family stage without overwriting an existing file or performing computation.";
ReadBareIntegralFamilyInventoryResult::usage = "ReadBareIntegralFamilyInventoryResult[path] explicitly reads a family stage file as supplied, without re-validation, projection or classification. CalculateBareMatrixElement continues it.";
WriteBareIntegralFamilyInventoryReport::usage = "WriteBareIntegralFamilyInventoryReport[path,result] writes an English HTML report of the family stage: common integral families with their propagators, cuts and merged targets, the input integrals each family serves, and the outcomes of sources that need no shared family. InputReport links the assembly report; OverviewReport links the calculation overview. It performs no calculation.";
BareIntegralReductionResult::usage = "BareIntegralReductionResult[data] holds source outcomes with Kind Value, MasterCombination or Remainder. The IBPMasterCombination goal returns only completed master combinations, including proved constant and zero combinations, and an actual MasterCatalog. Remainder denotes mathematics not yet reduced to that target.";
IntegralReductionMasterCombination::usage = "IntegralReductionMasterCombination[combination,analyticContextAdditions] returns a completed MasterIntegralCombination. The framework emits a MasterCombination outcome for reduction and passes the same mathematics to master evaluation only for an analytic target.";
BareIntegralMasterCatalog::usage = "BareIntegralMasterCatalog[result] reads the completed master catalog without computation. Families contains the actual master Problems and Masters, with member maps; SourceOutcomeIndices and InverseInvariantRules map the representative basis to each source combination. Input reduction families are not masters.";
BareIntegralReductionOutcomes::usage = "BareIntegralReductionOutcomes[result] reads the existing values, completed master combinations and remaining mathematical integrals without computation.";
WriteBareIntegralReductionResult::usage = "WriteBareIntegralReductionResult[path,result] explicitly writes a reduction stage without overwriting files or performing computation.";
ReadBareCalculationStages::usage = "ReadBareCalculationStages[directory] reads the latest stage file of a stage directory together with the completed items of its later, unfinished rounds, and returns the current stage result for continuation: completed source outcomes join it, and collection item results are offered by item identity, so a continuing calculation uses them instead of running the same item again. The items are consumed as recorded, without re-validation.";
ReadBareIntegralReductionResult::usage = "ReadBareIntegralReductionResult[path] explicitly reads a reduction stage file as supplied, without re-validation. CalculateBareMatrixElement continues its remaining mathematics.";
WriteBareIntegralReductionReport::usage = "WriteBareIntegralReductionReport[path,result] writes an English HTML report of input integrals, shared master families and collected master combinations. Scalar coefficients are named by integral, component and term; master argument scopes identify the source component without defining new masters. A component functional carries its external factor and unperformed parameter and outer integrations. Exact coefficient definitions, argument bindings, factors, measures and domains are written beside the report to <report-base>-coefficients.wxf and linked for download. InputReport optionally supplies an explicit upstream-report link, including integral anchors; OverviewReport supplies the calculation-overview link. Physical notation is read from declarations; graph/cut interpretation and shared physical definitions remain in the upstream reports. It never executes an evaluator.";
BareMatrixElementResult::usage = "BareMatrixElementResult[data] delivers the compact BareMatrixElement together with separate report context: requested loop/EFT order, declared notation and input integral count. No source/evaluation tree is retained.";
AssembleBareMatrixElementResult::usage = "AssembleBareMatrixElementResult[reduction] sums a fully evaluated reduction stage and projects its report context in the same invocation. Every outcome must already be a Value. It never evaluates a remaining integral.";
WriteBareMatrixElementResult::usage = "WriteBareMatrixElementResult[path,result] explicitly saves the final stage and its report context; existing files are not overwritten.";
ReadBareMatrixElementResult::usage = "ReadBareMatrixElementResult[path] explicitly reads a final stage file as supplied, without re-validation, source reconstruction or evaluation.";
BareCalculationFailureSummary::usage = "BareCalculationFailureSummary[failure,graphs] summarizes a failed Bare calculation from its failure chain and the consumed graph stage: physical cut numbers with diagram and cut particles, the failure tags, and the remaining mathematical object. Internal realization and scheduler identities are omitted. It performs no computation.";
WriteBareMatrixElementReport::usage = "WriteBareMatrixElementReport[path,result] writes the exact bare contribution. InputReport links the upstream integral-results report; OverviewReport links the calculation overview. The physical quantity notation comes from SourceContract Presentation.TeX.";
WriteCalculationReport::usage = "WriteCalculationReport[path,stage,StageReports->links] writes a single-request overview from an existing graph, assembly, reduction or Bare stage. Each link is an Association with Title and URL. The final expression is displayed when a Bare stage is supplied. It does not read linked files or combine results from other requests.";
BareMatrixElement::usage = "BareMatrixElement[\"IntegratedBareMatrixElement\",data] is the compact integrated Bare matrix-element result. Transient inputs are released after constructing the result. data contains the completed exact Expression and AnalyticContext with parameter definitions and branches; regulator dependence is retained without expansion, limits, subtraction or renormalization.";
ResolvedCalculationSpecification::usage = "ResolvedCalculationSpecification[id, data] contains the validated request contract together with Leading Power EFT data and model-derived internal PerturbativeOrder bookkeeping.";
CalculationParameter::usage = "CalculationParameter[request, id] returns the uniquely declared scalar parameter after validating the parameter list.";
IRScalarParameter::usage = "IRScalarParameter[id, data] declares a scalar parameter with an explicit IRScalar expression, mathematical domain, assumptions, and mass dimension; it carries semantics but performs no calculation.";
IRScalarParameterExpression::usage = "IRScalarParameterExpression[parameter] returns the declared IRScalar expression of an IRScalarParameter, or Failure when the input is not an IRScalarParameter.";
ValidateIRScalarParameter::usage = "ValidateIRScalarParameter[parameter] validates the structural scalar-parameter declaration and returns the parameter or Failure.";
IRExternalVector::usage = "IRExternalVector[id, space, data] declares an external vector in an explicit algebra space with geometric role, mathematical domain, and mass dimension; it is not a momentum.";
ValidateIRExternalVector::usage = "ValidateIRExternalVector[vector] validates the structural external-vector declaration and returns the vector or Failure.";
CutMeasurePhaseSpaceFactors::usage = "CutMeasurePhaseSpaceFactors[records] extracts IRCutPhaseSpaceFactor declarations from the authoritative per-particle cut-measure records, or returns Failure for invalid record data.";
RapidityPrescriptionFor::usage = "RapidityPrescriptionFor[database, id] returns the compiled rapidity prescription identified by id, or Failure when it is unavailable.";
MasterEvaluationRemainder::usage = "MasterEvaluationRemainder[id,data] is the actual unresolved part of one IBP family master-evaluation problem. It retains the matched problem and reduction, completed master values, remaining masters, normalization and kinematic conditions; it is not a completed analytic result.";
MasterIntegralCombination::usage = "MasterIntegralCombination[id,data] is a completed exact source-level IBP master combination. Projection and Reductions define the actual master basis and coefficients; SourceIntegrationData preserves the outer measure, support and parameter binders. MasterResults contains only known analytic work and is initially empty. A proved constant or zero combination instead carries Expression. It is not an analytic master value.";
WolframAnalyticBackend::usage = "WolframAnalyticBackend[version,<|WolframKernel->executable,JobDirectory->directory,Packages-><|FeynCalc->file,HYPERDIRE->file|>|>] supplies an isolated general symbolic engine. Packages, TimeConstraint and LogDirectory are optional. An existing LogDirectory receives live per-process JSON-lines events for master methods, batch members and native operations. Integrate consumes complete scalar problems before package transformations. Only exact completed analytic expressions are returned.";
KampeDeFeriet::usage = "KampeDeFeriet[{{aBoth...},{aX...},{aY...}},{{bBoth...},{bX...},{bY...}},x,y] is the Kamp\[EAcute]-de-F\[EAcute]riet function defined by the double hypergeometric series at x=y=0 and its meromorphic analytic continuation.";
IRAlgebraSpace::usage = "IRAlgebraSpace[name] references the algebra space declared under name; its declaration is read with the declaring model, never copied into expressions.";
DeclareAlgebraSpace::usage = "DeclareAlgebraSpace[name, declaration] registers the declaration of an algebra space once and returns IRAlgebraSpace[name]. A different declaration under an existing name is a Failure.";
GammaNormalizedMeijerG::usage = "GammaNormalizedMeijerG[upper,lower,z,normalizations,side] is the joint meromorphic continuation of MeijerG[upper,lower,z]/Product[Gamma[c],c in normalizations] from nonpinched parameters. The Gamma normalizations belong to this single special function and are never evaluated as separate zeros at parameter poles. At a negative real z, side=1/-1 selects the upper/lower boundary; the lower branch conjugates both the parameters and the value. Empty normalizations reduce to MeijerG with that same boundary.";
BuildIBPFamilyInventory::usage = "BuildIBPFamilyInventory[projections] classifies completed IntegralFamilyProjection inputs into exact reduction-family classes with unioned targets and maps for source reconstruction. Source coefficients remain in their projections. It performs no IBP reduction or master evaluation.";

CutPhaseSpaceIntegrandIR::usage = "CutPhaseSpaceIntegrandIR[id,data] is the materialized cut phase-space stage between BareIntegrandIR and OnShellPhaseSpaceIR. It contains no IRCutPhaseSpaceFactor placeholders and retains only data required by phase-space reduction and subsequent source construction.";

WithExecutionSession::usage = "WithExecutionSession[settings, expression] owns request kernels, reuses them across stages and releases stage contexts. Settings specify ParallelWorkers and optional ControllerThreads/WorkerThreads; Automatic keeps runtime thread settings.";

EndPackage[];
