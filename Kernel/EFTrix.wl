BeginPackage["EFTrix`"];

EFTrixVersion::usage = "EFTrixVersion is the version string of the EFTrix framework.";
EFTrixVersion = "0.2.0";

CalculationRequest::usage = "CalculationRequest[id, data] specifies a complete analytic calculation request. data contains exactly LoopOrder, TargetStage, Parameters, ordered RegulatorLimits with expansion orders, Renormalization, and AnalyticTarget; internal PerturbativeOrder is derived from the model, and EFTrix currently computes Leading Power EFT contributions only.";
ResolvedPowerCounting::usage = "ResolvedPowerCounting[modelID, data] is the validated EFT Power-counting definition used by Calculation.";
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
BuildPhaseSpaceParameterization::usage = "BuildPhaseSpaceParameterization[task, charts] maps all positive Plus coordinates q to S t/(1-t), preserving the full kernel, support, regulator order and transverse integration. Each chart declares Variable, fresh Parameter and positive mass-dimension-one Scale. This is not integration or reverse unitarity.";
ReduceTransverseFourier::usage = "ReduceTransverseFourier[parameterization] exactly performs the angular Fourier/Bessel reduction of one full scalar transverse-vector integration when the on-shell parameterization proves light-cone orthogonality, the transverse algebra space declares its Euclidean norm convention, and each additive term has one real linear position-space Fourier phase with otherwise radial transverse dependence. Transverse-dependent longitudinal eikonal and ordinary propagator denominators are scalarized only when their local Lorentz projections become radial, preserving propagator powers and pole prescriptions.";
ReduceRadialBessel::usage = "ReduceRadialBessel[fourierReduction] maps the remaining even prescription-free radial rational dependence to an exact t=r^2 normal form, decomposes multiple affine factors, repeated integer powers and polynomial numerators into reconstructible polynomial/homogeneous/affine pieces, and evaluates the non-contact pieces by the corresponding Hankel/Bessel-K formulas. Polynomial pieces vanish only as zero-Fourier-scale contact distributions on the explicit positive-scale branch. Homogeneous +/-i0 simple poles remain outside ordinary rational algebra and are resolved only by recorded numerator-zero or initial-strip contact proofs. Scalar endpoint distributions and regulator limits are not taken.";
BuildScalarEndpointParameterization::usage = "BuildScalarEndpointParameterization[radialReduction, parameter] proves the residual scalar theta support is one finite open interval and maps that interval affinely to 0<parameter<1. The support theta is consumed by the target domain, while regulator factors and both physical endpoints are retained; no endpoint distribution or regulator limit is evaluated.";
BuildEndpointDistributionExpansion::usage = "BuildEndpointDistributionExpansion[endpointParameterization] performs the first requested zero-order analytic-regulator endpoint expansion at fixed dimension after proving endpoint-local leading powers and gaps at x=0 and x=1. A single Bessel-K small-argument endpoint may be either side; analytic singularities become local endpoint delta/plus distributions, dimensional singularities are retained for the next declared limit, and external-parameter meromorphic endpoint families keep explicit continuation data.";
CompleteEndpointDistributionExpansion::usage = "CompleteEndpointDistributionExpansion[analyticEndpointExpansion] performs the remaining requested zero-order dimensional endpoint expansion only after the analytic stage. It combines endpoint-local delta/plus/log-plus terms with exact meromorphic continuation of any residual external-parameter endpoint family and leaves no unprocessed requested regulator limit.";
IREndpointMeromorphicContinuation::usage = "IREndpointMeromorphicContinuation[variable, endpoints, expression, continuationData] represents the exact distributional meromorphic continuation of expression at the listed physical endpoints from the endpoint-local initial convergence data. It retains the complete kernel and does not assert ordinary convergence for all external-parameter values.";
EvaluateScalarEndpointIntegrals::usage = "EvaluateScalarEndpointIntegrals[sources, requirements] analytically integrates a complete supplied list of scalar endpoint contributions by proven common positive-ray charts and exact scalar moments. requirements contains KinematicAssumptions, including an explicit positive-radius branch when required. Every prescribed scalar denominator must pass an endpoint-local dominated-convergence certificate. Source weights and pole evidence are preserved; requested regulator expansions are retained as RemainingLimits until separately performed.";
CompleteScalarEndpointIntegralRegulators::usage = "CompleteScalarEndpointIntegralRegulators[evaluation] performs the remaining requested scalar-integral Laurent expansions in their declared order and returns an AnalyticIntegralEvaluationIR with RemainingLimits empty. Completed regulator centers can remain as explicit Laurent poles; this is not renormalization or pole cancellation.";
EvaluateOneLoopEulerIntegral::usage = "EvaluateOneLoopEulerIntegral[problem, integral, requirements] evaluates an uncut one-loop positive-index quadratic integral when its Feynman polynomial is a positive-scale endpoint monomial. requirements explicitly declares Normalization and KinematicAssumptions. This does not select a master basis or match a source task measure.";
EvaluateOneLoopNullScaleIntegral::usage = "EvaluateOneLoopNullScaleIntegral[task] proves a full-dimensional one-loop source task is zero for either a loop-independent scaleless volume kernel or one unit-power massless quadratic propagator times a rational function of a single null external scalar product. The proof uses loop dilation, plus Lorentz null-direction rescaling when required, and dimensional meromorphic continuation; it does not manufacture an IBP family.";
BuildIBPMasterEvaluation::usage = "BuildIBPMasterEvaluation[projection, reductionResults, evaluations] substitutes exact analytic evaluations for the actual declared masters after matching exactly one reduction result to every IBP subfamily problem in the projection, checking complete target reduction and all master identities. The source task measure is not reapplied because the exact projection already accounts for it.";
CompareIBPReductionFamilies::usage = "CompareIBPReductionFamilies[left, right] compares two validated IBPReductionProblemIR families under exact loop-dummy permutation, external-dummy permutation, and propagator reordering. ProvenEquivalent is a reduction-family statement only; failure to match is Undetermined and does not imply physical inequivalence.";
MapIBPIntegralThroughFamilyEquivalence::usage = "MapIBPIntegralThroughFamilyEquivalence[equivalence, integral, direction] maps an IBPIntegralIR through a ProvenEquivalent reduction-family permutation proof without asserting equality of the source contributions.";
BuildIBPFamilyInventory::usage = "BuildIBPFamilyInventory[items, inputOffset] projects current inputs, retains complete source projections, and classifies exact reduction families with unioned targets. inputOffset defaults to zero; a chunk must supply its zero-based absolute offset in the original request.";
BeginIBPFamilyInventory::usage = "BeginIBPFamilyInventory[inputOffset] creates an in-memory inventory builder with a nonnegative absolute input offset (default zero). Appends preserve absolute source indices; only FinalizeIBPFamilyInventory establishes final validity.";
AppendIBPFamilyInventory::usage = "AppendIBPFamilyInventory[builder, items] consumes another in-memory batch of IntegralTaskIR or IBPFamilyProjectionIR inputs, updating compact exact family classes without revalidating all previous members.";
FinalizeIBPFamilyInventory::usage = "FinalizeIBPFamilyInventory[builder] seals a streaming builder into a fully validated IBPFamilyInventoryIR, reconstructing class proofs and representative target unions.";
MergeIBPFamilyInventories::usage = "MergeIBPFamilyInventories[inventories, expectedInputCount] validates and orders chunks by absolute input offset, rejects overlapping, missing or empty chunks, requires complete coverage of 1 through expectedInputCount, proves exact cross-chunk family matches, and rebuilds representative target unions. Worker completion order never renumbers sources; an empty request uses an empty chunk list.";
ReconstructIBPFamilySources::usage = "ReconstructIBPFamilySources[inventory, reductionResults] checks exactly one eligible, target-complete reduction per representative problem and maps its rules and masters back to every source family. Returns source-ordered records retaining each source's coefficients, external factor, normalization and full projection evidence. Failures or unclassified inputs prevent completion; remaining masters stay explicit. This is not master evaluation or physical completion.";
RunIBPFamilyInventory::usage = "RunIBPFamilyInventory[items, budget] builds a current-source IBP inventory in bounded waves on explicitly owned local kernels. budget specifies Workers, ChunkSize, CPUThreadBudget, WorkerMemoryBytes, ControllerMemoryBytes, TotalMemoryBytes, MaxPayloadBytes, ChunkTimeSeconds and RunTimeSeconds. Returns an in-memory inventory plus execution accounting, or Failure with confirmed and unconfirmed ranges. Requires an unused parallel pool; does not execute external reductions, stream realization generation, save data or assert physical completion.";
PrepareBareIntegrandAssembly::usage = "PrepareBareIntegrandAssembly[problem, cutGraph, routing, measurement, compiledKinematics] prepares the in-memory cut-level data and validated local choice groups once, without materializing their Cartesian product. The returned context is a transient work object, not a saved scientific result.";
BareIntegrandRealizationCount::usage = "BareIntegrandRealizationCount[context] returns the exact mixed-radix choice-product size of a prepared bare-integrand assembly context without constructing all realization records. A later indexed realization can still fail if its mathematical consistency checks fail.";
AssembleBareIntegrandRealization::usage = "AssembleBareIntegrandRealization[id, context, index] decodes exactly one mixed-radix choice combination from a prepared cut-level context and assembles that BareIntegrandIR without rebuilding the other realizations.";
AggregateOnShellPhaseSpaceContributions::usage = "AggregateOnShellPhaseSpaceContributions[sources] exactly sums a nonempty list of OnShellPhaseSpaceIR realizations only when all integration-domain, measure, cut, regulator, measurement, parameter and region semantics agree. It preserves the source identities in provenance, recomputes pole data from the summed expression, and does not perform integration, subtraction, or regulator limits.";

(* Public structural objects and operations.  Implementation helpers are created
   only after entering EFTrix`Private`. *)
Scan[
  Symbol["EFTrix`" <> #] &,
  {
    "IRAlgebraSpace", "FeynCalcHead", "FeynCalcIndexMap",
    "FeynCalcProductMap", "FeynCalcTensorMap", "FeynCalcIndices",
    "FeynCalcIndexList", "FeynCalcIndexSlot", "FeynCalcArgumentSlot",
    "IRScalar", "IRSum", "IRProduct", "IRNCProduct", "IRPower", "IRTrace",
    "IRScalarProduct", "IRTensor", "IRBoundExpression", "IRIndex", "IRMatrixElement",
    "IRIndexBinding", "IRLocalIndexOwner", "IRFreeIndexOwner",
    "IRConjugationMap", "IRMomentum", "IRDummyMomentum",
    "IRExternalMomentum", "IRLightConeDirection", "IRMomentumMap",
    "IRPolePrescription", "IRPropagatorDenominator",
    "IRScalarPropagatorDenominator", "IRPhaseSpacePlus",
    "IROnShellDelta", "IRPositiveEnergyTheta", "IRDelta", "IRTheta",
    "IRAbs", "IRExp", "IRLog", "IRPositionDifference",
    "IRMomentumComponent", "IRCutMomentum", "IRCutState", "IRCutIndex",
    "IRStateSum", "IRCutAttachmentFactor", "IRRayMomentum",
    "IRCutStateConstraintDelta", "IRCutPhaseSpaceFactor", "IRField", "IRIntegrationVariable",
    "IRRadialDenominatorCoefficient", "IRDeclaredIntegral", "IntegralTaskIR",
    "IntegralEquivalenceResult", "TransformEvidenceIR", "CoefficientDomainIR",
    "BackendInputQualificationIR", "IBPIntegralIR", "IBPReductionProblemIR",
    "IBPReductionResultIR", "IBPFamilyProjectionIR", "IBPFamilyEquivalenceResult",
    "IBPFamilyInventoryBuilder", "IBPFamilyInventoryIR",
    "BareIntegrandAssemblyContext",
    "PhaseSpaceParameterizationIR", "TransverseFourierReductionIR",
    "CoupledTransverseRepresentationIR",
    "RadialBesselReductionIR",
    "ScalarEndpointParameterizationIR",
    "EndpointDistributionExpansionIR",
    "OrderedEndpointDistributionIR",
    "AnalyticIntegralEvaluationIR", "IBPMasterEvaluationIR",
    "IRRepresentation", "IRTransverseDelta", "IRTransverseRadius",
    "IRRapidityScale", "IRRapidityExponent",

    "AllParticles", "CandidateParticle", "ParticleAt", "ParticleField",
    "ParticleIndices", "ParticleMomentum", "ParticleOrdinal", "ParticleProperty",
    "ParticleQuantumNumber", "ParticleQuantumNumbers", "ParticleSector",
    "ParticleSpin", "ParticleSpinRepresentation", "ParticleStateDomain",
    "ParticleStateVariable", "ParticleSubsets", "DistinctTuples",
    "OrderedPairs", "UnorderedPairs", "TuplesWithReplacement",

    "MeasurementAnd", "MeasurementEqual", "MeasurementGreater",
    "MeasurementGreaterEqual", "MeasurementLess", "MeasurementLessEqual",
    "MeasurementMaximum", "MeasurementMember", "MeasurementMinimum",
    "MeasurementNot", "MeasurementOr", "MeasurementProduct", "MeasurementSum",
    "MeasurementTensor", "MeasurementUnequal", "UndefinedMeasurement",

    "BulkBranchOverride", "FieldIndex", "InverseDerivative",
    "LabelMomentumOperator", "OperatorOpenIndex", "WilsonEndpoint",
    "WilsonEmissionLorentzIndex", "WilsonEmissionAdjointIndex",
    "BuildFundamentalWilsonEmissionKernel",
    "ColorTensor", "DiracTensor", "LorentzTensor", "ScalarCoefficient",
    "RapidityRegulatorBinding", "RapidityRegulatorPrescription",

    "SCETModel", "SCETField", "BulkPropagatorRule", "BulkVertexRule", "BulkVertexFamily",
    "SourceEmissionRule", "CutRule", "RuleDatabase", "BranchConjugationMap",
    "CalculationRequest", "ResolvedPowerCounting",
    "ResolvedCalculationSpecification", "SCETOperator", "OperatorInsertion",
    "SCETSourceContract", "SourceOpenIndex",
    "LocalField", "WilsonLine", "OrderedProduct", "OperatorTensorProduct",
    "IndexContraction", "CovariantDerivative", "WilsonEndpointIndex",
    "OperatorEndpoint", "SourceRaySlot", "EmissionParameter", "EmissionIndex",
    "EmissionList", "EmissionProduct", "EmissionSum", "EmissionNCProduct",
    "WilsonEmissionAssignment", "SourceTopologyKey", "SourceKernelTerm",
    "SourceVertexIR", "SourceVertexCatalog", "CompiledSCETProblem",
    "TopologyVertexKey", "TopologyKernelMember", "CompiledTopologyVertex",
    "CompiledPropagatorTopology",

    "QGRAFBackend", "QGRAF36Job", "QGRAFExternalRecord", "QGRAFRayRecord",
    "QGRAFVertexRecord", "QGRAFPropagatorRecord", "QGRAFDiagramRecord",
    "FORMBackend", "FORMExactAlgebraJob", "FORMExactAlgebraResult",
    "BladeBackend", "BladeReductionJob",
    "KiraBackend", "KiraReductionJob",
    "NeatIBPBackend", "NeatIBPReductionJob",
    "GraphVertexIR", "GraphEdgeIR", "ForwardGraphIR",
    "IncidenceGraphCanonicalContent",

    "CutScheme", "CutOrientation", "ResolvedStateKernel", "SummedStateKernel",
    "CutStateVariable", "BranchAssignment", "CutEdgeAssignment",
    "CanonicalGraphLabel", "CutParticleIR", "CutGraphIR",
    "MarkedCutCanonicalContent", "CutStateKinematics",
    "CutStateMomentumConstraint", "CutStatePhaseSpaceSupport", "PhaseSpaceSupport",
    "CutStateAllParticles",
    "CutStateParticlesWhere", "CutStateLightConeProjection",
    "CutStateTransverseProjection", "CompiledCutStateKinematicsIR",

    "SourceMomentumMode", "MomentumBasisElement", "EdgeMomentumAssignment",
    "CycleEdgeTerm", "FundamentalCycle", "SourceMomentumRouting",
    "MomentumRoutingIR", "MeasurementOperator", "IdentityMeasurement",
    "CompiledMeasurementIR", "ParticlesWhere", "ReduceOver",
    "StatisticsConvention", "StatisticsSignIR", "BareIntegrandIR",
    "OnShellPhaseSpaceIR",

    "ScalingRegion", "RegionLeadingTerm", "RegionExpansionIR",
    "IRDistributionAction",
    "IRIteratedIntegral", "IRFixedTransverseSupport", "IRBesselJ", "IRBesselK", "IRGamma",
    "IRAngularVariable", "IRUnitSphere",
    "IRPlusDistribution", "IREndpointDelta",
    "IREndpointMeromorphicContinuation",
    "IRRadialCoordinate", "IRCutStateOperator", "IRCutStateMatrix",
    "CutParticleIndex",

    "CanonicalizeAlgebraIR", "ReduceAlgebraIR", "ReduceDiracAlgebraIR",
    "ReduceColorAlgebraIR", "ReduceLorentzAlgebraIR",
    "ConjugateAlgebraIR",
    "ValidateBareIntegrandIR", "ValidateIRDeclaredIntegral",
    "ValidateIntegralTaskIR", "BuildIntegralTaskIR", "CompareIntegralTasks",
    "ValidateTransformEvidenceIR", "BuildIntegralTaskTransformEvidence",
    "TransformClassQualification", "ValidateCoefficientDomainIR",
    "ClassifyCoefficientDomain", "ClassifyIntegralTaskCoefficientDomain",
    "ValidateBackendInputQualificationIR", "QualifyFiniteFieldInput",
    "QualifyFORMExactAlgebraInput", "QualifyFORMIntegralTaskInput",
    "CompileFORMExactAlgebraJob", "RunFORMExactAlgebra",
    "ValidateIBPIntegralIR", "ValidateIBPReductionProblemIR",
    "ValidateIBPReductionResultIR", "ValidateIBPFamilyProjectionIR",
    "ValidateIBPFamilyEquivalenceResult", "ValidateIBPFamilyInventoryIR",
    "CompareIBPReductionFamilies", "MapIBPIntegralThroughFamilyEquivalence",
    "BuildIBPFamilyProjection", "IBPFamilyProjectionProblems",
    "IBPFamilyProjectionProblem", "BuildIBPFamilyInventory",
    "BeginIBPFamilyInventory", "AppendIBPFamilyInventory",
    "FinalizeIBPFamilyInventory", "MergeIBPFamilyInventories",
    "ReconstructIBPFamilySources",
    "RunIBPFamilyInventory",
    "IBPFamilyInventoryRepresentatives",
    "IBPFamilyInventoryFailures",
    "IntegralReductionStep", "RunIntegralReduction",
    "BuildPhaseSpaceParameterization", "ValidatePhaseSpaceParameterizationIR",
    "ReduceTransverseFourier", "ValidateTransverseFourierReductionIR",
    "BuildCoupledTransverseRepresentation", "ValidateCoupledTransverseRepresentationIR",
    "ReduceRadialBessel", "ValidateRadialBesselReductionIR",
    "BuildScalarEndpointParameterization", "ValidateScalarEndpointParameterizationIR",
    "BuildEndpointDistributionExpansion", "ValidateEndpointDistributionExpansionIR",
    "CompleteEndpointDistributionExpansion", "ValidateOrderedEndpointDistributionIR",
    "EvaluateOneLoopEulerIntegral", "EvaluateOneLoopNullScaleIntegral", "EvaluateNullPlaneScalingIntegral",
    "ValidateAnalyticIntegralEvaluationIR",
    "BuildIBPMasterEvaluation", "ValidateIBPMasterEvaluationIR",
    "QualifyNeatIBPIBPInput", "CompileNeatIBPReductionJob",
    "RunNeatIBPReduction",
    "QualifyBladeIBPInput",
    "QualifyBladeIntegralTaskInput", "CompileBladeReductionJob",
    "RunBladeReduction",
    "QualifyKiraIBPInput", "QualifyKiraIntegralTaskInput",
    "CompileKiraReductionJob", "RunKiraReduction",
    "ResolveCalculation", "CompileRuleDatabase",
    "BulkKernelForBranch",
    "CompileSCETProblem", "CompileQGRAF36Job",
    "RunQGRAF36", "ParseQGRAF36Output", "BuildForwardGraphIRFromQGRAF",
    "BuildForwardGraphIR",
    "CanonicalizeForwardGraph", "ForwardGraphCanonicalContent",
    "EnumeratePhysicalCuts", "CanonicalizeCutGraph", "CutGraphCanonicalContent",
    "BuildCutGraphRecords", "RouteCutGraphMomenta", "CompileCutStateKinematics",
    "AssembleCutStateKinematics", "PositiveEnergyOnShellKernel",
    "LorentzMomentumMeasure", "CompileMeasurement", "ApplyCutStateMeasurement",
    "ComputeStatisticsSign", "PrepareBareIntegrandAssembly", "BareIntegrandRealizationCount",
    "AssembleBareIntegrandRealization", "AssembleBareIntegrand", "AnnotateContributionRegion",
    "SelectContributions", "ClassifyCutContributions", "ReduceCutPhaseSpace", "NormalizeOnShellPhaseSpace",
    "AggregateOnShellPhaseSpaceContributions",
    "ExpandRegion", "InstantiateScalingRegion", "ExpandPhaseSpaceRegion",
    "BuildZeroBinContributions", "AssembleRegionSubtractions",
    "ResolvePhaseSpaceConstraints",
    "PhaseSpacePlusProjectionRules", "ReducePhaseSpaceScalar",
    "PhaseSpaceLinearCoefficient"
  }
];

Begin["`Private`"];

$EFTrixKernelDirectory = DirectoryName[$InputFileName];

$EFTrixImplementationFiles = {
  {"IR", "Core.wl"},
  {"IR", "Integrands.wl"},
  {"IR", "IntegralTasks.wl"},
  {"IR", "TransformEvidence.wl"},
  {"IR", "IBPReduction.wl"},
  {"IR", "IBPFamilyInventory.wl"},
  {"Mathematics", "Algebra.wl"},
  {"Mathematics", "Dimensions.wl"},
  {"Mathematics", "Conjugation.wl"},
  {"Mathematics", "Color.wl"},
  {"Mathematics", "Lorentz.wl"},
  {"Mathematics", "Dirac.wl"},
  {"Mathematics", "Equivalence.wl"},
  {"Physics", "Measurements", "Geometry.wl"},
  {"Physics", "Measurements", "LightRay.wl"},
  {"Physics", "Measurements", "CurrentPair.wl"},
  {"Calculation", "Resolve.wl"},
  {"Calculation", "SourceOperators.wl"},
  {"Calculation", "BulkRules.wl"},
  {"Calculation", "Compile.wl"},
  {"Calculation", "WilsonLines.wl"},
  {"IR", "Graphs.wl"},
  {"Backends", "QGRAF.wl"},
  {"Calculation", "QGRAFProjection.wl"},
  {"Calculation", "ForwardGraphs.wl"},
  {"Mathematics", "CutGraphs.wl"},
  {"Mathematics", "OnShell.wl"},
  {"Calculation", "Contributions.wl"},
  {"Calculation", "Cuts.wl"},
  {"Calculation", "ContributionClassification.wl"},
  {"Mathematics", "Momentum.wl"},
  {"Mathematics", "Kinematics.wl"},
  {"Mathematics", "CutStateAlgebra.wl"},
  {"Mathematics", "Statistics.wl"},
  {"Calculation", "Measurements.wl"},
  {"Calculation", "Assemble.wl"},
  {"Mathematics", "PhaseSpace.wl"},
  {"Calculation", "PhaseSpace.wl"},
  {"Reduction", "IntegralTasks.wl"},
  {"Mathematics", "IntegralEquivalence.wl"},
  {"Mathematics", "IBPFamilyEquivalence.wl"},
  {"Mathematics", "CoefficientDomains.wl"},
  {"Reduction", "TransformEvidence.wl"},
  {"Mathematics", "Integrals", "PolynomialCoordinates.wl"},
  {"Mathematics", "Integrals", "CoordinateCharts.wl"},
  {"Reduction", "PhaseSpaceParameters.wl"},
  {"Mathematics", "Integrals", "TransverseScalarization.wl"},
  {"Mathematics", "Integrals", "TransverseFourier.wl"},
  {"Reduction", "TransverseFourier.wl"},
  {"Mathematics", "Integrals", "CoupledTransverse.wl"},
  {"Reduction", "CoupledTransverse.wl"},
  {"Mathematics", "Integrals", "RadialRational.wl"},
  {"Mathematics", "Integrals", "RadialBessel.wl"},
  {"Reduction", "RadialBessel.wl"},
  {"Reduction", "ScalarEndpoints.wl"},
  {"Mathematics", "Distributions", "EndpointAsymptotics.wl"},
  {"Mathematics", "Distributions", "EndpointKernels.wl"},
  {"Mathematics", "Distributions", "EndpointSubtractions.wl"},
  {"Reduction", "EndpointDistributions.wl"},
  {"Mathematics", "Integrals", "LoopScalarization.wl"},
  {"Mathematics", "Integrals", "FamilyCoordinates.wl"},
  {"Reduction", "IBPProjection.wl"},
  {"Reduction", "IBPFamilyInventory.wl"},
  {"Mathematics", "IBPQualification.wl"},
  {"Mathematics", "Integrals", "OneLoopNullScale.wl"},
  {"Mathematics", "Integrals", "IntegralScaling.wl"},
  {"Mathematics", "Integrals", "OneLoopEuler.wl"},
  {"Mathematics", "Integrals", "ScalarMoments.wl"},
  {"Mathematics", "Integrals", "ScalarMomentCharts.wl"},
  {"Reduction", "ScalarIntegrals.wl"},
  {"Reduction", "AnalyticEvaluations.wl"},
  {"Reduction", "MasterIntegrals.wl"},
  {"Reduction", "IBPFamilySources.wl"},
  {"Reduction", "IBPFamilyExecution.wl"},
  {"Reduction", "Pipeline.wl"},
  {"Backends", "FORM.wl"},
  {"Backends", "FORMClifford.wl"},
  {"Backends", "Blade.wl"},
  {"Backends", "Kira.wl"},
  {"Backends", "NeatIBP.wl"},
  {"Mathematics", "Expansions.wl"},
  {"Calculation", "Regions.wl"},
  {"Calculation", "RegionSubtractions.wl"},
  {"Presentation.wl"}
};

(* In-memory source identity, not a scientific cache. Include the loader and
   every implementation it actually loads, including uncommitted files. *)
ClearAll[eftCurrentSourceIdentity];
eftCurrentSourceIdentity[] := Module[{files, hashes},
  files = Prepend[$EFTrixImplementationFiles, {"EFTrix.wl"}];
  hashes = Check[
    FileHash[FileNameJoin[Prepend[#, $EFTrixKernelDirectory]], "SHA256"] & /@ files,
    $Failed
  ];
  If[hashes === $Failed || ! VectorQ[hashes, IntegerQ],
    Failure["EFTrixSourceIdentityUnavailable", <||>],
    AssociationThread[StringRiffle[#, "/"] & /@ files, hashes]
  ]
];
$EFTrixLoadedSourceIdentity = eftCurrentSourceIdentity[];
If[! TrueQ[Check[
    Scan[Get[FileNameJoin[Prepend[#, $EFTrixKernelDirectory]]] &,
      $EFTrixImplementationFiles]; True, False]] ||
    ! AssociationQ[$EFTrixLoadedSourceIdentity] ||
    $EFTrixLoadedSourceIdentity =!= eftCurrentSourceIdentity[],
  $EFTrixLoadedSourceIdentity = Failure["EFTrixSourceLoadNotVerified", <||>]
];

End[];
EndPackage[];
