BeginPackage["EFTrix`"];

EFTrixVersion = "0.2.0";


(* Public structural objects and operations.  Implementation helpers are created
   only after entering EFTrix`Private`. *)
Scan[Symbol["EFTrix`" <> #] &, {
  "IRAlgebraSpace", "FeynCalcHead", "FeynCalcIndexMap", "FeynCalcProductMap", "FeynCalcTensorMap",
  "FeynCalcIndices", "FeynCalcIndexList", "FeynCalcIndexSlot", "FeynCalcArgumentSlot", "IRScalar",
  "IRSum", "IRProduct", "IRNCProduct", "IRPower", "IRTrace",
  "IRScalarProduct", "IRTensor", "IRBoundExpression", "IRIndex", "IRMatrixElement",
  "IRIndexBinding", "IRLocalIndexOwner", "IRFreeIndexOwner", "IRConjugationMap", "IRMomentum",
  "IRDummyMomentum", "IRExternalMomentum", "IRLightConeDirection", "IRMomentumMap", "IRPolePrescription",
  "IRPropagatorDenominator", "IRScalarPropagatorDenominator", "IRPhaseSpacePlus", "IROnShellDelta", "IRPositiveEnergyTheta",
  "IRDelta", "IRTheta", "IRAbs", "IRExp", "IRLog",
  "IRPositionDifference", "IRMomentumComponent", "IRCutMomentum", "IRCutState", "IRCutIndex",
  "IRStateSum", "IRRayMomentum", "IRCutStateConstraintDelta", "IRCutPhaseSpaceFactor", "IRField",
  "IRIntegrationVariable", "IRRadialDenominatorCoefficient", "IRDeclaredIntegral", "IntegralTaskIR", "IntegralEquivalenceResult",
  "TransformEvidenceIR", "CoefficientDomainIR", "BackendInputQualificationIR", "IBPIntegralIR", "IBPReductionProblemIR",
  "IBPReductionResultIR", "IBPFamilyProjectionIR", "IBPFamilyEquivalenceResult", "IBPFamilyInventoryBuilder", "IBPFamilyInventoryIR",
  "BareIntegrandAssemblyContext", "PhaseSpaceParameterizationIR", "TransverseFourierReductionIR", "CoupledTransverseRepresentationIR", "RadialBesselReductionIR",
  "ScalarEndpointParameterizationIR", "FamilyIntegralEvaluationIR", "BareIntegralEvaluationIR", "IBPSourceEvaluationIR", "IRRepresentation",
  "IRTransverseDelta", "IRTransverseRadius", "IRRapidityScale", "IRRapidityExponent", "AllParticles",
  "CandidateParticle", "ParticleAt", "ParticleField", "ParticleIndices", "ParticleMomentum",
  "ParticleOrdinal", "ParticleProperty", "ParticleQuantumNumber", "ParticleQuantumNumbers", "ParticleSector",
  "ParticleSpin", "ParticleSpinRepresentation", "ParticleStateDomain", "ParticleStateVariable", "ParticleSubsets",
  "DistinctTuples", "OrderedPairs", "UnorderedPairs", "TuplesWithReplacement", "MeasurementAnd",
  "MeasurementEqual", "MeasurementGreater", "MeasurementGreaterEqual", "MeasurementLess", "MeasurementLessEqual",
  "MeasurementMaximum", "MeasurementMember", "MeasurementMinimum", "MeasurementNot", "MeasurementOr",
  "MeasurementProduct", "MeasurementSum", "MeasurementTensor", "MeasurementUnequal", "UndefinedMeasurement",
  "BulkBranchOverride", "FieldIndex", "InverseDerivative", "LabelMomentumOperator", "OperatorOpenIndex",
  "WilsonEndpoint", "WilsonEmissionLorentzIndex", "WilsonEmissionAdjointIndex", "BuildFundamentalWilsonEmissionKernel", "ColorTensor",
  "DiracTensor", "LorentzTensor", "ScalarCoefficient", "RapidityRegulatorBinding", "RapidityRegulatorPrescription",
  "WithExecutionSession", "EFTModel", "EFTField", "BulkPropagatorRule", "BulkVertexRule", "BulkVertexFamily",
  "SourceEmissionRule", "CutRule", "RuleDatabase", "BranchConjugationMap", "EFTSourceOperator",
  "OperatorInsertion", "SourceContract", "SourceOpenIndex", "LocalField", "WilsonLine",
  "OrderedProduct", "OperatorTensorProduct", "IndexContraction", "CovariantDerivative", "WilsonEndpointIndex",
  "OperatorEndpoint", "SourceRaySlot", "EmissionParameter", "EmissionIndex", "EmissionList",
  "EmissionProduct", "EmissionSum", "EmissionNCProduct", "SourceTopologyKey", "SourceKernelTerm",
  "SourceVertexIR", "SourceVertexCatalog", "CompiledMatrixElementProblem", "TopologyVertexKey", "TopologyKernelMember",
  "CompiledTopologyVertex", "CompiledPropagatorTopology", "QGRAFBackend", "QGRAF36Job", "QGRAFExternalRecord",
  "QGRAFRayRecord", "QGRAFVertexRecord", "QGRAFPropagatorRecord", "QGRAFDiagramRecord", "FORMBackend",
  "FORMExactAlgebraJob", "FORMExactAlgebraResult", "BladeBackend", "BladeReductionJob", "KiraBackend",
  "KiraReductionJob", "NeatIBPBackend", "NeatIBPReductionJob", "GraphVertexIR", "GraphEdgeIR",
  "ForwardGraphIR", "IncidenceGraphCanonicalContent", "CutScheme", "CutOrientation", "ResolvedStateKernel",
  "SummedStateKernel", "CutStateVariable", "BranchAssignment", "CutEdgeAssignment", "CanonicalGraphLabel",
  "CutParticleIR", "CutGraphIR", "MarkedCutCanonicalContent", "CutStateKinematics", "CutStateMomentumConstraint",
  "CutStateAllParticles", "CutStateParticlesWhere", "CutStateLightConeProjection", "CutStateTransverseProjection", "CompiledCutStateKinematicsIR",
  "SourceMomentumMode", "MomentumBasisElement", "EdgeMomentumAssignment", "CycleEdgeTerm", "FundamentalCycle",
  "SourceMomentumRouting", "MomentumRoutingIR", "MeasurementOperator", "IdentityMeasurement", "CompiledMeasurementIR",
  "ParticlesWhere", "ReduceOver", "StatisticsConvention", "StatisticsSignIR", "BareIntegrandIR", "CutPhaseSpaceIntegrandIR",
  "OnShellPhaseSpaceIR", "ScalingRegion", "RegionLeadingTerm", "RegionExpansionIR", "IRDistributionAction",
  "IRIteratedIntegral", "IRFixedTransverseSupport", "IRBesselJ", "IRBesselK", "IRGamma",
  "IRAngularVariable", "IRUnitSphere", "IRPlusDistribution", "IREndpointDelta", "IRRadialCoordinate",
  "IRCutStateOperator", "IRCutStateMatrix", "CutParticleIndex", "CanonicalizeAlgebraIR", "ReduceAlgebraIR",
  "ReduceDiracAlgebraIR", "ReduceColorAlgebraIR", "ReduceLorentzAlgebraIR", "ConjugateAlgebraIR", "ValidateBareIntegrandIR", "ValidateCutPhaseSpaceIntegrandIR",
  "ValidateIRDeclaredIntegral", "ValidateIntegralTaskIR", "BuildIntegralTaskIR", "CompareIntegralTasks", "ValidateTransformEvidenceIR",
  "BuildIntegralTaskTransformEvidence", "TransformClassQualification", "ValidateCoefficientDomainIR", "ClassifyCoefficientDomain", "ClassifyIntegralTaskCoefficientDomain",
  "ValidateBackendInputQualificationIR", "QualifyFiniteFieldInput", "QualifyFORMExactAlgebraInput", "QualifyFORMIntegralTaskInput", "CompileFORMExactAlgebraJob",
  "RunFORMExactAlgebra", "ValidateIBPIntegralIR", "ValidateIBPReductionProblemIR", "ValidateIBPReductionResultIR", "ValidateIBPFamilyProjectionIR",
  "ValidateIBPFamilyEquivalenceResult", "ValidateIBPFamilyInventoryIR", "BuildIBPFamilyProjection", "IBPFamilyProjectionProblems", "IBPFamilyProjectionProblem",
  "IBPFamilyInventoryRepresentatives", "IBPFamilyInventoryFailures", "IntegralPipelineStep", "RunIntegralPipeline", "ValidatePhaseSpaceParameterizationIR",
  "ValidateTransverseFourierReductionIR", "BuildCoupledTransverseRepresentation", "ValidateCoupledTransverseRepresentationIR", "ValidateRadialBesselReductionIR", "ValidateScalarEndpointParameterizationIR",
  "EvaluateNullPlaneScalingIntegral", "ValidateFamilyIntegralEvaluationIR", "ValidateBareIntegralEvaluationIR", "ValidateIBPSourceEvaluationIR", "QualifyNeatIBPIBPInput",
  "CompileNeatIBPReductionJob", "RunNeatIBPReduction", "QualifyBladeIBPInput", "CompileBladeReductionJob",
  "RunBladeReduction", "QualifyKiraIBPInput", "CompileKiraReductionJob", "RunKiraReduction",
  "CompileRuleDatabase", "BulkKernelForBranch", "CompileMatrixElementProblem", "CompileQGRAF36Job", "RunQGRAF36",
  "ParseQGRAF36Output", "BuildForwardGraphIRFromQGRAF", "BuildForwardGraphIR", "CanonicalizeForwardGraph", "ForwardGraphCanonicalContent",
  "EnumeratePhysicalCuts", "CanonicalizeCutGraph", "CutGraphCanonicalContent", "BuildCutGraphRecords", "RouteCutGraphMomenta",
  "CompileCutStateKinematics", "AssembleCutStateKinematics", "PositiveEnergyOnShellKernel", "LorentzMomentumMeasure", "CompileMeasurement",
  "ApplyCutStateMeasurement", "ComputeStatisticsSign", "AssembleBareIntegrand", "AnnotateContributionRegion", "SelectContributions",
  "ClassifyCutContributions", "ReduceCutPhaseSpace", "ExpandRegion", "InstantiateScalingRegion", "ExpandPhaseSpaceRegion",
  "BuildZeroBinContributions", "AssembleRegionSubtractions", "ResolvePhaseSpaceConstraints", "PhaseSpacePlusProjectionRules", "ReducePhaseSpaceScalar",
  "PhaseSpaceLinearCoefficient",
  "EFTrixVersion", "CalculationRequest", "ResolvedPowerCounting", "EvaluateDomainScalingIntegral", "EvaluateZeroVariableIntegral", "ApplyCutPhaseSpaceRegulator", "BuildBareIntegralSources", "CalculateBareMatrixElement", "EvaluateBareIntegralCollection", "EvaluateBareIntegralCollectionWithLedger", "BuildBareContributionLedger", "SumBareContributionResults", "BareMatrixElementIR", "AssembleBareMatrixElement", "ValidateBareMatrixElementIR", "MathematicalExpressionView", "ToFeynCalcExpression", "FeynCalcExpressionData", "FromFeynCalcExpression", "ValidateFeynCalcRoundTrip", "PrincipalPart", "IRKampeDeFeriet", "KampeDeFerietSeriesTerm", "EvaluateTwoCutUnitEndpointLaplaceIntegral", "EvaluateSingleCutLaplaceIntegral", "IntegrateNullEikonalLoop", "ValidateLoopIntegratedCutKernelIR", "LoopIntegratedCutKernelIR", "BuildLightConeScalarKernel", "ValidateLightConeScalarKernelIR", "LightConeScalarKernelIR", "GraphTopologyData", "ResolvedCalculationSpecification", "CalculationParameter", "PhaseSpaceSupport", "CutStatePhaseSpaceSupport", "ResolveCalculation", "DetectorGeometry", "LightRayDetector", "CurrentPairDetector", "IRScalarParameter", "IRScalarParameterExpression", "ValidateIRScalarParameter", "IRExternalVector", "ValidateIRExternalVector", "CutMeasurePhaseSpaceFactors", "RapidityPrescriptionIDs", "RapidityPrescriptionFor", "BuildPhaseSpaceParameterization", "ReduceTransverseFourier", "ReduceRadialBessel", "BuildScalarEndpointParameterization", "IREndpointMeromorphicContinuation", "EvaluateScalarEndpointIntegrals", "EvaluateOneLoopEulerIntegral", "EvaluateOneLoopNullScaleIntegral", "AssembleIBPSourceEvaluation", "CompareIBPReductionFamilies", "MapIBPIntegralThroughFamilyEquivalence", "BuildIBPFamilyInventory", "BeginIBPFamilyInventory", "AppendIBPFamilyInventory", "FinalizeIBPFamilyInventory", "MergeIBPFamilyInventories", "ReconstructIBPFamilySources", "BuildIBPFamilyInventoryReport", "PrepareBareIntegrandAssembly", "BareIntegrandRealizationCount", "AssembleBareIntegrandRealization", "AggregateOnShellPhaseSpaceContributions"
}];

Begin["`Private`"];

$EFTrixKernelDirectory = DirectoryName[$InputFileName];

$EFTrixImplementationFiles = {
  {"Execution", "Scheduler.wl"},
  {"Execution", "Resources.wl"},
  {"IR", "ExternalData.wl"},
  {"IR", "Integrands.wl"},
  {"IR", "CutPhaseSpaceIntegrands.wl"},
  {"IR", "IntegralTasks.wl"},
  {"IR", "TransformEvidence.wl"},
  {"IR", "IBPReduction.wl"},
  {"IR", "IntegralEvaluations.wl"},
  {"IR", "IBPFamilyInventory.wl"},
  {"Mathematics", "Algebra", "Expressions.wl"},
  {"Mathematics", "Algebra", "Dimensions.wl"},
  {"Mathematics", "Algebra", "Conjugation.wl"},
  {"Mathematics", "Algebra", "Color.wl"},
  {"Mathematics", "Algebra", "Lorentz.wl"},
  {"Mathematics", "Algebra", "Dirac.wl"},
  {"Mathematics", "Algebra", "Equivalence.wl"},
  {"Physics", "Measurements", "Geometry.wl"},
  {"Physics", "Measurements", "LightRay.wl"},
  {"Physics", "Measurements", "CurrentPair.wl"},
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
  {"Integration", "Tasks", "Construction.wl"},
  {"Integration", "Representations", "LightConeScalarKernels.wl"},
  {"Mathematics", "Integrals", "NullEikonalEuler.wl"},
  {"Integration", "Evaluators", "NullEikonalLoops.wl"},
  {"Mathematics", "Integrals", "LaplaceFourierMoments.wl"},
  {"Mathematics", "Integrals", "TwoBodyAngles.wl"},
  {"Integration", "Evaluators", "CutLaplaceContext.wl"},
  {"Integration", "Evaluators", "SingleCutLaplace.wl"},
  {"Integration", "Evaluators", "TwoCutUnitEndpointLaplace.wl"},
  {"Calculation", "Bare", "Assembly.wl"},
  {"Integration", "Evaluators", "ZeroVariable.wl"},
  {"Diagnostics", "BareContributionLedger.wl"},
  {"Calculation", "Bare", "Sources.wl"},
  {"Calculation", "Bare", "Evaluation.wl"},
  {"Mathematics", "Integrals", "TaskEquivalence.wl"},
  {"Mathematics", "IBP", "FamilyEquivalence.wl"},
  {"Mathematics", "Algebra", "CoefficientDomains.wl"},
  {"Integration", "Tasks", "TransformEvidence.wl"},
  {"Mathematics", "Integrals", "PolynomialCoordinates.wl"},
  {"Mathematics", "Integrals", "CoordinateCharts.wl"},
  {"Integration", "Representations", "PhaseSpaceParameterizations.wl"},
  {"Mathematics", "Integrals", "TransverseScalarization.wl"},
  {"Mathematics", "Integrals", "TransverseFourier.wl"},
  {"Integration", "Evaluators", "TransverseFourier.wl"},
  {"Mathematics", "Integrals", "CoupledTransverse.wl"},
  {"Integration", "Representations", "CoupledTransverse.wl"},
  {"Mathematics", "Integrals", "RadialRational.wl"},
  {"Mathematics", "Integrals", "RadialBessel.wl"},
  {"Integration", "Evaluators", "RadialBessel.wl"},
  {"Integration", "Representations", "ScalarEndpointParameterizations.wl"},
  {"Mathematics", "Distributions", "EndpointAsymptotics.wl"},
  {"Mathematics", "Integrals", "LoopScalarization.wl"},
  {"Mathematics", "IBP", "FamilyCoordinates.wl"},
  {"Integration", "IBP", "FamilyProjection.wl"},
  {"Integration", "IBP", "FamilyInventory.wl"},
  {"Backends", "IBP", "Qualification.wl"},
  {"Integration", "Evaluators", "OneLoopNullScale.wl"},
  {"Integration", "Evaluators", "NullPlaneScaling.wl"},
  {"Mathematics", "Integrals", "HomogeneousScaling.wl"},
  {"Integration", "Evaluators", "DomainScaling.wl"},
  {"Integration", "Evaluators", "OneLoopEuler.wl"},
  {"Mathematics", "Integrals", "ScalarMoments.wl"},
  {"Mathematics", "Integrals", "ScalarMomentCharts.wl"},
  {"Integration", "Evaluators", "ScalarEndpoints.wl"},
  {"IR", "BareIntegralEvaluations.wl"},
  {"IR", "BareMatrixElements.wl"},
  {"IR", "IBPSourceEvaluations.wl"},
  {"Integration", "IBP", "SourceEvaluation.wl"},
  {"Integration", "IBP", "SourceReconstruction.wl"},
  {"Integration", "IBP", "InventoryConstruction.wl"},
  {"Integration", "Tasks", "MathematicalInput.wl"},
  {"Integration", "Pipeline.wl"},
  {"Integration", "Planning.wl"},
  {"Integration", "CollectionExecution.wl"},
  {"Presentation", "MathematicalExpressions.wl"},
  {"Backends", "FeynCalc.wl"},
  {"Mathematics", "Asymptotics", "PrincipalPart.wl"},
  {"Execution", "ExternalProcesses.wl"},
  {"Backends", "FORM", "Configuration.wl"},
  {"Backends", "FORM", "Qualification.wl"},
  {"Backends", "FORM", "Execution.wl"},
  {"Backends", "FORM", "ArithmeticParser.wl"},
  {"Backends", "FORM", "ExactAlgebra.wl"},
  {"Backends", "FORM", "Clifford.wl"},
  {"Backends", "IBP", "Blade.wl"},
  {"Backends", "IBP", "Kira.wl"},
  {"Backends", "IBP", "NeatIBP.wl"},
  {"Mathematics", "Asymptotics", "RegionExpansion.wl"},
  {"Calculation", "Contributions", "RegionExpansion.wl"},
  {"Calculation", "Contributions", "RegionSubtractions.wl"},
  {"Presentation", "Formatting.wl"}
};

(* In-memory source identity, not a scientific cache. Include the loader and
   every implementation it actually loads, including uncommitted files.

   SHA-256 is the load/initialization-boundary identity. A lightweight
   byte-count + modification-time stamp also detects changes during loading.
   Task dispatch does not scan source files; each invocation owns freshly
   initialized workers holding the same loaded definitions. *)
ClearAll[
  eftSourceFiles,
  eftSourceFilePaths,
  eftCurrentSourceIdentity,
  eftCurrentSourceStamp
];

eftSourceFiles[] :=
  Prepend[$EFTrixImplementationFiles, {"EFTrix.wl"}];

eftSourceFilePaths[files_List] :=
  FileNameJoin[Prepend[#, $EFTrixKernelDirectory]] & /@ files;

eftCurrentSourceIdentity[] := Module[{files, paths, hashes},
  files = eftSourceFiles[];
  paths = eftSourceFilePaths[files];
  hashes = Check[
    FileHash[#, "SHA256"] & /@ paths,
    $Failed
  ];
  If[hashes === $Failed || ! VectorQ[hashes, IntegerQ],
    Failure["EFTrixSourceIdentityUnavailable", <||>],
    AssociationThread[StringRiffle[#, "/"] & /@ files, hashes]
  ]
];

eftCurrentSourceStamp[] := Module[{files, paths, stamps},
  files = eftSourceFiles[];
  paths = eftSourceFilePaths[files];
  stamps = Quiet@Check[
    {
      FileByteCount[#],
      AbsoluteTime[FileDate[#, "Modification"]]
    } & /@ paths,
    $Failed
  ];
  If[
    stamps === $Failed ||
      ! MatchQ[stamps, {{_Integer, _?NumberQ} ...}],
    Failure["EFTrixSourceStampUnavailable", <||>],
    AssociationThread[StringRiffle[#, "/"] & /@ files, stamps]
  ]
];

$EFTrixLoadedSourceIdentity = eftCurrentSourceIdentity[];
$EFTrixLoadedSourceStamp = eftCurrentSourceStamp[];
If[! TrueQ[Check[
    Scan[Get[FileNameJoin[Prepend[#, $EFTrixKernelDirectory]]] &,
      $EFTrixImplementationFiles]; True, False]] ||
    ! AssociationQ[$EFTrixLoadedSourceIdentity] ||
    ! AssociationQ[$EFTrixLoadedSourceStamp] ||
    $EFTrixLoadedSourceIdentity =!= eftCurrentSourceIdentity[] ||
    $EFTrixLoadedSourceStamp =!= eftCurrentSourceStamp[],
  $EFTrixLoadedSourceIdentity =
    Failure["EFTrixSourceLoadNotVerified", <||>];
  $EFTrixLoadedSourceStamp =
    Failure["EFTrixSourceLoadNotVerified", <||>]
];

End[];

(* Publish usage after implementation ClearAll so help text survives loading.
   All public symbols were declared before entering the private context. *)
EFTrixVersion::usage = "EFTrixVersion is the version string of the EFTrix framework.";
EFTModel::usage = "EFTModel[id,data] declares the fields, rules, power counting and prescriptions of an explicit EFT model; this inert head does not select a model.";
EFTField::usage = "EFTField[id,data] declares a model field and its explicit representation, conjugation, statistics and scaling data.";
EFTSourceOperator::usage = "EFTSourceOperator[id,data] declares a source operator to be materialized from the model's rules.";
SourceContract::usage = "SourceContract[id,data] declares the source insertions and momentum-routing convention of the current matrix-element request; current compilation requires one T and one AntiT insertion.";
CompiledMatrixElementProblem::usage = "CompiledMatrixElementProblem[id,data] contains the currently resolved model, source and request data for matrix-element construction.";
CompileMatrixElementProblem::usage = "CompileMatrixElementProblem[model,sourceContract,request] validates and materializes the current matrix-element declarations. Current compilation supports Leading Power and the explicitly supported source/cut conventions; it does not run graph generation or integration.";
IntegralPipelineStep::usage = "IntegralPipelineStep[operation,arguments] declares one supported transformation or evaluation step; arguments omit the input produced by the preceding step.";
RunIntegralPipeline::usage = "RunIntegralPipeline[input,steps] checks the declared type/arity chain and executes its supported operations in order, returning the final object or the first failure with the last valid result. It does not select a physical route.";
IBPSourceEvaluationIR::usage = "IBPSourceEvaluationIR[id,data] holds SourceIntegratedExpression and AnalyticDomain assembled from exact IBP reductions and already evaluated family integrals; it is not a complete Bare collection result.";
CalculationRequest::usage = "CalculationRequest[id, data] specifies a complete analytic calculation request. data contains exactly LoopOrder, TargetStage, Parameters, Regulators, Renormalization, and AnalyticTarget. Regulators are declared scalar parameters only; regulator limits and user-side expression expansions are outside the Bare request contract. Internal PerturbativeOrder is derived from the model, and EFTrix currently computes Leading Power EFT contributions only.";
ResolvedPowerCounting::usage = "ResolvedPowerCounting[modelID, data] is the validated EFT Power-counting definition used by Calculation.";
EvaluateDomainScalingIntegral::usage = "EvaluateDomainScalingIntegral[task, action] proves exact homogeneity of the complete scalar kernel and invariant support under a declared Dilation, NullPlaneBoost (with Basis), or pure-virtual NullAnisotropicScaling (with Basis and FixedDirection). A list of explicit candidate actions evaluates reconstructed additive terms by linearity. It evaluates a nontrivial existing-regulator scaling character by endpoint-local meromorphic continuation, retaining original causal cut-distribution semantics. Unsupported domains, active structures or nonhomogeneous weights fail.";
EvaluateZeroVariableIntegral::usage = "EvaluateZeroVariableIntegral[task] returns a fully explicit scalar bare contribution with no integration variables or unresolved support, retaining all regulator dependence exactly.";
ApplyCutPhaseSpaceRegulator::usage = "ApplyCutPhaseSpaceRegulator[bare,problem] consumes a validated BareIntegrandIR and returns a CutPhaseSpaceIntegrandIR with every cut-local rapidity placeholder explicitly materialized. With no active binding the result explicitly carries empty rapidity factors and None binding/prescription; no model-specific rule is inferred.";
ReduceCutPhaseSpace::usage = "ReduceCutPhaseSpace[materialized] or ReduceCutPhaseSpace[materialized,basis] consumes a CutPhaseSpaceIntegrandIR and constructs OnShellPhaseSpaceIR. It does not accept BareIntegrandIR; rapidity materialization is a separate required stage.";
CalculateBareMatrixElement::usage = "CalculateBareMatrixElement[declaration,qgraf,context] freshly constructs and integrates a complete Bare request in one bounded queue. Completed sources enter admission immediately; independent integrals run as ready, and summation groups close only after complete source admission. Options ParallelWorkers and CliffordBackend configure the shared execution budget and explicit algebra backend.";
BuildBareIntegralSources::usage = "BuildBareIntegralSources[declaration,qgraf] freshly enumerates and assembles the complete Bare request source collection. The ordinary return retains only <|\"IntegralTasks\"->tasks|>; compiled problems, QGRAF records, forward graphs, assembly stage objects and coverage bookkeeping remain transient. Set \"RetainCutGraphs\"->True only for contribution records. \"ParallelWorkers\" is a positive upper bound on independent in-flight cut/realization work; nested stages stay sequential on subkernels. FORM Clifford calls use owned per-call communication subdirectories and may run concurrently with the selected backend. No integration algorithm is chosen.";
EvaluateBareIntegralCollection::usage = "EvaluateBareIntegralCollection[tasks,context] computes the supplied Bare source collection and assembles the result only when all contributions are integrated. context supplies mathematical geometry and parameter definitions, not algorithm choices. Integration derives internal operations and complete summation classes from current mathematics. \"ParallelWorkers\" bounds independent work; no regulator limit or expansion is performed.";
EvaluateBareIntegralCollectionWithLedger::usage = "EvaluateBareIntegralCollectionWithLedger[tasks,cuts,bornCuts,context] integrates once and returns BareMatrixElement and ContributionLedger. The ledger contains Contributions and IntegralGroups lists; each actual integrated group owns its result and analytic context once. ParallelWorkers controls bounded work. Source construction must request RetainCutGraphs -> True. Omitting bornCuts omits Born-relative classification. Reporting never changes integration grouping or reruns an evaluator.";
BuildBareContributionLedger::usage = "BuildBareContributionLedger[tasks,evaluations,cuts,bornCuts] builds Contributions and IntegralGroups from already-computed current objects. Contributions hold readable topology, task integrands and IntegralGroupNumbers; groups hold SourceContributions, IntegralResult and AnalyticContext. The optional bornCuts defines Born-relative classification. No internal source IDs or evaluation trees enter the ledger.";
SumBareContributionResults::usage = "SumBareContributionResults[ledger, contributionNumbers] exactly sums each integrated group once when the selected contributions contain every member of each touched group. An incomplete selection returns ContributionSelectionSplitsIntegratedGroup; it never assigns a group result to one diagram. Omitting the selection sums the complete ledger. No evaluator is rerun.";
BareMatrixElementIR::usage = "BareMatrixElementIR[\"IntegratedBareMatrixElement\",data] is the compact integrated Bare matrix-element result. Source/evaluation proof chains are used transiently while assembling the result and are not retained in the final object. data contains the exact completed Expression, AnalyticContext with parameter definitions and branches, BareRegulatorStatus, and CalculationTarget; no regulator limit, expansion, subtraction or renormalization has been applied.";
AssembleBareMatrixElement::usage = "AssembleBareMatrixElement[tasks,evaluations] validates exact one-to-one source coverage, source-content matching, completed analytic evaluations and retained regulators, then sums the expressions into a compact BareMatrixElementIR. Only compact source bindings are used during assembly; completed results contain no source tree.";
ValidateBareMatrixElementIR::usage = "ValidateBareMatrixElementIR[object] performs structural validation of an already-completed compact BareMatrixElementIR. It checks the retained exact expression, analytic context, Bare target and regulator status; it does not reconstruct sources, rerun evaluators or recompute the calculation.";
MathematicalExpressionView::usage = "MathematicalExpressionView[object] returns the authoritative mathematical expression payload of a current EFTrix integral/reduction/evaluation object using non-recomputing structural checks appropriate to that object. It does not rerun an evaluator or mathematical transformation, and does not move domain, support or provenance metadata into the expression.";
ToFeynCalcExpression::usage = "ToFeynCalcExpression[objectOrExpression] converts the mathematical payload to a FeynCalc-internal-compatible expression. Lorentz, color and Dirac algebra are reconstructed from declared EFTrix algebra roles, spaces, dimensions and index semantics; unsupported algebra fails instead of becoming an opaque scalar.";
FeynCalcExpressionData::usage = "FeynCalcExpressionData[objectOrExpression] returns a native FeynCalc Expression and its atomic Bindings, algebra Spaces and package version. Parameter dependence remains explicit; no saved source expression is used by the inverse.";
FromFeynCalcExpression::usage = "FromFeynCalcExpression[expression,data] parses native FeynCalc operations using the atomic environment from FeynCalcExpressionData. It reconstructs mathematics from the supplied expression and does not return a saved source copy. Unsupported native nodes fail.";
ValidateFeynCalcRoundTrip::usage = "ValidateFeynCalcRoundTrip[objectOrExpression] validates the mathematical payload, converts it to FeynCalc internal form, verifies no unsupported EFTrix algebra remains, and independently parses the native result and compares its canonical mathematical content with the source.";
PrincipalPart::usage = "PrincipalPart[expression,variable] projects an already-computed finite Laurent expression onto the terms with negative integer powers of the scalar symbol variable. A complete integer-power SeriesData about zero is also accepted when its explicit range reaches O(1) or higher; converting it with Normal does not compute a new expansion. Subexpressions free of variable, including standard FeynCalc Lorentz/color/Dirac/vector structures, are preserved as coefficients. It performs no Series expansion, limit, subtraction, counterterm inference or renormalization, and returns Failure when the supplied representation does not contain a complete finite integer-power Laurent principal part.";
IRKampeDeFeriet::usage = "IRKampeDeFeriet[combinedNumerator,firstNumerator,secondNumerator,combinedDenominator,firstDenominator,secondDenominator,x,y] denotes the Kampé de Fériet double hypergeometric function Sum_{m,n>=0} [(combinedNumerator)_(m+n) (firstNumerator)_m (secondNumerator)_n]/[(combinedDenominator)_(m+n) (firstDenominator)_m (secondDenominator)_n] x^m y^n/(m! n!), with the exact meromorphic continuation from its convergent double-series domain.";
KampeDeFerietSeriesTerm::usage = "KampeDeFerietSeriesTerm[function,m,n] returns the exact (m,n) double-series term of an IRKampeDeFeriet function for nonnegative integers m,n.";
EvaluateTwoCutUnitEndpointLaplaceIntegral::usage = "EvaluateTwoCutUnitEndpointLaplaceIntegral[scalarKernels,requirements] returns a BareIntegralEvaluationIR after exactly integrating the currently supported two-massless-cut unit-transverse-endpoint family at generic regulator parameters. The finite-regulator answer uses ordinary generalized hypergeometric functions and Kampé de Fériet functions; no regulator limit or Laurent expansion is performed.";
EvaluateSingleCutLaplaceIntegral::usage = "EvaluateSingleCutLaplaceIntegral[scalarKernel, requirements] exactly integrates a single massless cut with a positive reciprocal-ray exponential and real transverse Fourier character at generic regulator parameters. requirements declares SquaredDistance. No regulator limit, asymptotic expansion or Laurent expansion is performed.";
IntegrateNullEikonalLoop::usage = "IntegrateNullEikonalLoop[scalarKernel] exactly integrates one full virtual loop with a massless null transfer by an Euler/Schwinger Gamma representation and returns a LoopIntegratedCutKernelIR; the real-emission phase-space integrations remain explicit and regulator dependence is retained.";
ValidateLoopIntegratedCutKernelIR::usage = "ValidateLoopIntegratedCutKernelIR[kernel] structurally validates an already-integrated LoopIntegratedCutKernelIR and its retained source/loop-evaluation metadata without rerunning the virtual-loop integration.";
LoopIntegratedCutKernelIR::usage = "LoopIntegratedCutKernelIR[id,data] retains the still-unevaluated real-cut kernel after the declared virtual loop is integrated.";
BuildLightConeScalarKernel::usage = "BuildLightConeScalarKernel[task, frame] reconstructs full massless cut charts in a declared null frame and converts the complete density to scalar coordinates with every boundary prescription retained. It factors only the authoritative source character and does not integrate or remove regulators.";
ValidateLightConeScalarKernelIR::usage = "ValidateLightConeScalarKernelIR[representation] structurally validates an already-built LightConeScalarKernelIR, including the compact source binding, cut/loop counts and current mathematical fields, without rebuilding the scalar representation.";
LightConeScalarKernelIR::usage = "LightConeScalarKernelIR[id,data] stores a full scalar integral representation; its algebra generators are not additional integrations.";
GraphTopologyData::usage = "GraphTopologyData[vertices, endpointPairs] validates an explicit multigraph and returns its connected components and cycle rank E-V+C, including isolated vertices, self loops and parallel edges.";
ResolvedCalculationSpecification::usage = "ResolvedCalculationSpecification[id, data] contains the validated request contract together with Leading Power EFT data and model-derived internal PerturbativeOrder bookkeeping.";
CalculationParameter::usage = "CalculationParameter[request, id] returns the uniquely declared scalar parameter after validating the parameter list.";
PhaseSpaceSupport::usage = "PhaseSpaceSupport is an option for problem declarations that selects explicit cut phase-space support data without changing the rapidity-regulator prescription.";
CutStatePhaseSpaceSupport::usage = "CutStatePhaseSpaceSupport[mode, data] declares an upper support bound on selected cut-state light-cone momenta. data contains Selection, Projection, Aggregation (Sum or Each), and UpperBound.";
ResolveCalculation::usage = "ResolveCalculation[model, request] validates Physics declarations and resolves a CalculationRequest before compilation.";
DetectorGeometry::usage = "DetectorGeometry[data] validates reusable detector geometry without choosing an EFT model, source, sector, normalization, or perturbative order. HardScale must be an IRScalarParameter of mass dimension 1 and Position an IRExternalVector of mass dimension -1; LorentzSpin must be an IRScalarParameter of mass dimension 0; Dimension and LightConeDirection are dimensionless.";
LightRayDetector::usage = "LightRayDetector[id, geometry, selection] declares a reusable single-particle light-ray measurement; selection is an EFTrix measurement predicate using CandidateParticle.";
CurrentPairDetector::usage = "CurrentPairDetector[id, geometry, selection, chargePairOperator] declares a reusable ordered-distinct-pair measurement; chargePairOperator supplies the explicit cut-state representation operator.";
IRScalarParameter::usage = "IRScalarParameter[id, data] declares a scalar parameter with an explicit IRScalar expression, mathematical domain, assumptions, and mass dimension; it carries semantics but performs no calculation.";
IRScalarParameterExpression::usage = "IRScalarParameterExpression[parameter] returns the declared IRScalar expression of a validated IRScalarParameter, or Failure for invalid input.";
ValidateIRScalarParameter::usage = "ValidateIRScalarParameter[parameter] validates the structural scalar-parameter declaration and returns the parameter or Failure.";
IRExternalVector::usage = "IRExternalVector[id, space, data] declares an external vector in an explicit algebra space with geometric role, mathematical domain, and mass dimension; it is not a momentum.";
ValidateIRExternalVector::usage = "ValidateIRExternalVector[vector] validates the structural external-vector declaration and returns the vector or Failure.";
CutMeasurePhaseSpaceFactors::usage = "CutMeasurePhaseSpaceFactors[records] extracts IRCutPhaseSpaceFactor declarations from the authoritative per-particle cut-measure records, or returns Failure for invalid record data.";
RapidityPrescriptionIDs::usage = "RapidityPrescriptionIDs[database] returns the unique rapidity-prescription identifiers in a compiled RuleDatabase, or Failure for an invalid database.";
RapidityPrescriptionFor::usage = "RapidityPrescriptionFor[database, id] returns the compiled rapidity prescription identified by id, or Failure when it is unavailable.";
BuildPhaseSpaceParameterization::usage = "BuildPhaseSpaceParameterization[task, charts] maps all positive Plus coordinates q to S t/(1-t), preserving the full kernel, support, regulator dependence and transverse integration. Each chart declares Variable, fresh Parameter and positive mass-dimension-one Scale. This is not integration or reverse unitarity.";
ReduceTransverseFourier::usage = "ReduceTransverseFourier[parameterization] exactly performs the angular Fourier/Bessel reduction of one full scalar transverse-vector integration when the on-shell parameterization proves light-cone orthogonality, the transverse algebra space declares its Euclidean norm convention, and each additive term has one real linear position-space Fourier phase with otherwise radial transverse dependence. Transverse-dependent longitudinal eikonal and ordinary propagator denominators are scalarized only when their local Lorentz projections become radial, preserving propagator powers and pole prescriptions.";
ReduceRadialBessel::usage = "ReduceRadialBessel[fourierReduction] maps the remaining even prescription-free radial rational dependence to an exact t=r^2 normal form, decomposes multiple affine factors, repeated integer powers and polynomial numerators into reconstructible polynomial/homogeneous/affine pieces, and evaluates the non-contact pieces by the corresponding Hankel/Bessel-K formulas. Polynomial pieces vanish only as zero-Fourier-scale contact distributions on the explicit positive-scale branch. Homogeneous +/-i0 simple poles remain outside ordinary rational algebra and are resolved only by recorded numerator-zero or initial-strip contact proofs. Scalar endpoint distributions and regulator limits are not taken.";
BuildScalarEndpointParameterization::usage = "BuildScalarEndpointParameterization[radialReduction, parameter] proves the residual scalar theta support is one finite open interval and maps that interval affinely to 0<parameter<1. The support theta is consumed by the target domain, while regulator factors and both physical endpoints are retained; no endpoint distribution or regulator limit is evaluated.";
IREndpointMeromorphicContinuation::usage = "IREndpointMeromorphicContinuation[variable, endpoints, expression, continuationData] represents the exact distributional meromorphic continuation of expression at the listed physical endpoints from the endpoint-local initial convergence data. It retains the complete kernel and does not assert ordinary convergence for all external-parameter values.";
EvaluateScalarEndpointIntegrals::usage = "EvaluateScalarEndpointIntegrals[sources, requirements] analytically integrates a complete supplied list of scalar endpoint contributions at generic regulator parameters by proven endpoint convergence domains and exact scalar moments. requirements contains KinematicAssumptions, including an explicit positive transverse-radius branch when the analytic representation excludes the b=0 contact point. Source weights, regulator dependence and applicable analytic conditions are retained; temporary pole proofs are consumed during construction. No regulator limit or Laurent expansion is performed.";
EvaluateOneLoopEulerIntegral::usage = "EvaluateOneLoopEulerIntegral[problem, integral, requirements] evaluates an uncut one-loop positive-index quadratic integral when its Feynman polynomial is a positive-scale endpoint monomial. It returns a FamilyIntegralEvaluationIR with an explicit Normalization and KinematicAssumptions supplied through requirements. This does not select a master basis or match a source task measure.";
EvaluateOneLoopNullScaleIntegral::usage = "EvaluateOneLoopNullScaleIntegral[task] proves a full-dimensional one-loop source task is zero for either a loop-independent scaleless volume kernel or one unit-power massless quadratic propagator times a rational function of a single null external scalar product. The proof uses loop dilation, plus Lorentz null-direction rescaling when required, and dimensional meromorphic continuation; it does not manufacture an IBP family.";
AssembleIBPSourceEvaluation::usage = "AssembleIBPSourceEvaluation[projection, reductionResults, evaluations] substitutes FamilyIntegralEvaluationIR results for the actual declared masters after matching exactly one reduction result to every IBP subfamily problem in the projection, checking complete target reduction and all master identities. The source task measure is not reapplied because the exact projection already accounts for it.";
CompareIBPReductionFamilies::usage = "CompareIBPReductionFamilies[left, right] compares two validated IBPReductionProblemIR families under exact loop-dummy permutation, external-dummy permutation, and propagator reordering. ProvenEquivalent is a reduction-family statement only; failure to match is Undetermined and does not imply physical inequivalence.";
MapIBPIntegralThroughFamilyEquivalence::usage = "MapIBPIntegralThroughFamilyEquivalence[equivalence, integral, direction] maps an IBPIntegralIR through a ProvenEquivalent reduction-family permutation proof without asserting equality of the source contributions.";
BuildIBPFamilyInventory::usage = "BuildIBPFamilyInventory[items, inputOffset] returns an IBPFamilyInventoryIR: it projects current inputs, retains compact source reconstruction coefficients, and classifies exact reduction families with unioned targets. inputOffset defaults to zero; a chunk must supply its zero-based absolute offset in the original request. This local constructor does not schedule workers or perform native reduction.";
BeginIBPFamilyInventory::usage = "BeginIBPFamilyInventory[inputOffset] creates an in-memory inventory builder with a nonnegative absolute input offset (default zero). Appends preserve absolute source indices; only FinalizeIBPFamilyInventory establishes final validity.";
AppendIBPFamilyInventory::usage = "AppendIBPFamilyInventory[builder, items] consumes another in-memory batch of IntegralTaskIR or IBPFamilyProjectionIR inputs, updating compact exact family classes without revalidating all previous members.";
FinalizeIBPFamilyInventory::usage = "FinalizeIBPFamilyInventory[builder] seals a streaming builder into a fully validated IBPFamilyInventoryIR, reconstructing class proofs and representative target unions.";
MergeIBPFamilyInventories::usage = "MergeIBPFamilyInventories[inventories, expectedInputCount] validates and orders chunks by absolute input offset, rejects overlapping, missing or empty chunks, requires complete coverage of 1 through expectedInputCount, proves exact cross-chunk family matches, and rebuilds representative target unions. Worker completion order never renumbers sources; an empty request uses an empty chunk list.";
ReconstructIBPFamilySources::usage = "ReconstructIBPFamilySources[inventory, reductionResults] checks exactly one eligible, target-complete reduction per representative problem and maps its rules and masters back to every source family. Returns source-ordered compact records with the reduced source expression, measure convention and remaining masters; no source projection, mapping history or backend object is retained. Failures or unclassified inputs prevent completion; remaining masters stay explicit. This is not master evaluation or physical completion.";
BuildIBPFamilyInventoryReport::usage = "BuildIBPFamilyInventoryReport[items,budget] constructs and merges chunk inventories, returning an Association containing Inventory (IBPFamilyInventoryIR), Status, input coverage and execution diagnostics. budget specifies Workers, ChunkSize, ChunkTimeSeconds and RunTimeSeconds. The shared scheduler runs locally at effective concurrency one and otherwise uses request-owned kernels; thread settings belong to WithExecutionSession. The controller retains the input list and completed chunk inventories through merging. This construction performs no native IBP reduction or master evaluation and saves no data.";
PrepareBareIntegrandAssembly::usage = "PrepareBareIntegrandAssembly[problem, cutGraph, routing, measurement, compiledKinematics] prepares the in-memory cut-level data and validated local choice groups once, without materializing their Cartesian product. The returned context is a transient work object, not a saved scientific result.";
BareIntegrandRealizationCount::usage = "BareIntegrandRealizationCount[context] returns the exact mixed-radix choice-product size of a prepared bare-integrand assembly context without constructing all realization records. A later indexed realization can still fail if its mathematical consistency checks fail.";

CutPhaseSpaceIntegrandIR::usage = "CutPhaseSpaceIntegrandIR[id,data] is the materialized cut phase-space stage between BareIntegrandIR and OnShellPhaseSpaceIR. It contains no IRCutPhaseSpaceFactor placeholders and retains only data required by phase-space reduction and subsequent source construction.";
ValidateCutPhaseSpaceIntegrandIR::usage = "ValidateCutPhaseSpaceIntegrandIR[object] checks the current materialized cut phase-space contract only; it does not reconstruct or revalidate the ancestor BareIntegrandIR.";
AssembleBareIntegrandRealization::usage = "AssembleBareIntegrandRealization[id, context, index] decodes exactly one mixed-radix choice combination from a prepared cut-level context and assembles that BareIntegrandIR without rebuilding the other realizations.";
AggregateOnShellPhaseSpaceContributions::usage = "AggregateOnShellPhaseSpaceContributions[sources] exactly sums a nonempty list of OnShellPhaseSpaceIR realizations only when all integration-domain, measure, cut, regulator, measurement, parameter and region semantics agree. It preserves the source identities in provenance, recomputes pole data from the summed expression, and does not perform integration, subtraction, or regulator limits.";

WithExecutionSession::usage = "WithExecutionSession[settings, expression] owns request kernels, reuses them across stages and releases stage contexts. Settings specify ParallelWorkers and optional ControllerThreads/WorkerThreads; Automatic keeps runtime thread settings.";

EndPackage[];
