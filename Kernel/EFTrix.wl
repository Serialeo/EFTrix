BeginPackage["EFTrix`"];

EFTrixVersion::usage = "EFTrixVersion is the version string of the EFTrix framework.";
EFTrixVersion = "0.2.0";

CalculationRequest::usage = "CalculationRequest[id, data] specifies a complete analytic calculation request. data contains exactly LoopOrder, TargetStage, Parameters, Regulators, Renormalization, and AnalyticTarget. Regulators are declared scalar parameters only; regulator limits and expansion orders belong to later expression operations. Internal PerturbativeOrder is derived from the model, and EFTrix currently computes Leading Power EFT contributions only.";
ResolvedPowerCounting::usage = "ResolvedPowerCounting[modelID, data] is the validated EFT Power-counting definition used by Calculation.";
EvaluateDomainScalingIntegral::usage = "EvaluateDomainScalingIntegral[task, action] proves exact homogeneity of the complete scalar kernel and invariant support under a declared Dilation, NullPlaneBoost (with Basis), or pure-virtual NullAnisotropicScaling (with Basis and FixedDirection). A list of explicit candidate actions evaluates reconstructed additive terms by linearity. It evaluates a nontrivial existing-regulator scaling character by endpoint-local meromorphic continuation, retaining original causal cut-distribution semantics. Unsupported domains, active structures or nonhomogeneous weights fail.";
EvaluateZeroVariableIntegral::usage = "EvaluateZeroVariableIntegral[task] returns a fully explicit scalar bare contribution with no integration variables or unresolved support, retaining all regulator dependence exactly.";
ApplyCutPhaseSpaceRegulator::usage = "ApplyCutPhaseSpaceRegulator[bare,problem] materializes only cut-authorized placeholders from the explicitly compiled prescription and binding; no model-specific rule is inferred.";
BuildBareIntegralTasks::usage = "BuildBareIntegralTasks[declaration,qgraf] freshly enumerates and assembles the complete Bare request into unevaluated integral tasks. The optional CliffordBackend is explicitly selected by the caller. This operation chooses no integration algorithm.";
EvaluateLaplaceIntegralCollection::usage = "EvaluateLaplaceIntegralCollection[tasks,frame,requirements] integrates the currently supported Bare source collection at generic regulator parameters and returns BareMatrixElementIR only when every supplied source is fully integrated. The current Laplace scope includes homogeneous/scaleless virtual terms, one-real-emission terms with at most one supported null-transfer virtual loop, and the exact two-real unit-transverse-endpoint family. Regulator limits and expansions are not performed.";
AnalyticEvaluationSources::usage = "AnalyticEvaluationSources[evaluation] reconstructs its source tasks in their recorded order from the retained evaluation chains. This accessor is not independent validation of the analytic value.";
BareMatrixElementIR::usage = "BareMatrixElementIR[id,data] is the integrated Bare matrix-element boundary: every supplied bare source is covered exactly once, all integrations are complete, regulator dependence and meromorphic poles are retained exactly, and no regulator limit, expansion, subtraction or renormalization has been applied.";
AssembleBareMatrixElement::usage = "AssembleBareMatrixElement[tasks,evaluations] validates exact one-to-one source coverage and fully integrated regulator-retaining contributions, then sums them into BareMatrixElementIR. It does not infer missing diagrams or perform regulator operations.";
ValidateBareMatrixElementIR::usage = "ValidateBareMatrixElementIR[object] reconstructs an integrated Bare matrix element from its retained source-evaluation chains and requires exact equality.";
BareMatrixElementSources::usage = "BareMatrixElementSources[object] returns the source IntegralTaskIR list in its original order after validating the BareMatrixElementIR.";
MathematicalExpressionView::usage = "MathematicalExpressionView[object] returns the authoritative mathematical expression payload of a validated current EFTrix integral/reduction/evaluation object, without moving domain, support or provenance metadata into the expression.";
ToFeynCalcExpression::usage = "ToFeynCalcExpression[objectOrExpression] converts the mathematical payload to a FeynCalc-internal-compatible expression. Lorentz, color and Dirac algebra are reconstructed from declared EFTrix algebra roles, spaces, dimensions and index semantics; unsupported algebra fails instead of becoming an opaque scalar.";
FeynCalcExpressionData::usage = "FeynCalcExpressionData[objectOrExpression] returns a native FeynCalc Expression and its atomic Bindings, algebra Spaces and package version. Parameter dependence remains explicit; no saved source expression is used by the inverse.";
FromFeynCalcExpression::usage = "FromFeynCalcExpression[expression,data] parses native FeynCalc operations using the atomic environment from FeynCalcExpressionData. It reconstructs mathematics from the supplied expression and does not return a saved source copy. Unsupported native nodes fail.";
ValidateFeynCalcRoundTrip::usage = "ValidateFeynCalcRoundTrip[objectOrExpression] validates the mathematical payload, converts it to FeynCalc internal form, verifies no unsupported EFTrix algebra remains, and independently parses the native result and compares its canonical mathematical content with the source.";
PrincipalPart::usage = "PrincipalPart[expression,variable] projects an already-computed finite Laurent expression onto the terms with negative integer powers of the scalar symbol variable. Subexpressions free of variable, including standard FeynCalc Lorentz/color/Dirac/vector structures, are preserved as coefficients. It performs no Series expansion, limit, subtraction, counterterm inference or renormalization, and returns Failure when variable has non-Laurent dependence.";
ExactLaurentCoefficients::usage = "ExactLaurentCoefficients[expression,{variable,center,throughOrder}] returns an exact finite Laurent/Taylor coefficient map for the supported analytic class. The current implementation supports algebraic sums/products, integer powers, branch-safe analytic powers, Exp, natural Log, Euler Gamma, complete Beta and PolyGamma with an explicit nonnegative integer order at finite centers. LowestPower reports the local valuation even when it lies above throughOrder and no coefficient is retained. Assumptions may be supplied with the standard Assumptions option. Unsupported arities/orders, variable-dependent heads or unresolved local pole/branch status return Failure.";
ExpressionExpansionRequest::usage = "ExpressionExpansionRequest[id,pipeline] or ExpressionExpansionRequest[id,<|\"Coordinates\"->coordinates,\"Pipeline\"->pipeline|>] declares one post-Bare analytic expansion request. A pipeline is either an ordered SeriesAt sequence or an optional common SeriesAt prefix followed by one terminal MultiChart stage.";
DerivedExpansionCoordinate::usage = "DerivedExpansionCoordinate[id,expression] declares an affine local analytic coordinate built only from scalar parameters already declared by the complete bare source.";
SeriesAt::usage = "SeriesAt[coordinateID,center,throughOrder,options] declares one Taylor/Laurent stage. The current implementation supports an exact nonzero integer/rational Scale, a fresh display Variable and HoldFixed parameter IDs.";
ExpansionChart::usage = "ExpansionChart[id,pipeline] declares one named nonempty local chart consisting only of ordered SeriesAt stages. It is meaningful only inside a terminal MultiChart stage.";
MultiChart::usage = "MultiChart[charts] declares a terminal branch point with at least two uniquely named ExpansionChart objects. Every chart starts from the same exact common upstream coefficient state; charts are never applied sequentially to one another.";
ExpansionStageIR::usage = "ExpansionStageIR[id,data] stores one resolved expansion stage, its sparse mixed-power coefficient terms, valuation/pole ledger, order budget, remainder, reconstructed expression and FeynCalc consistency record.";
ExpansionChartIR::usage = "ExpansionChartIR[id,data] stores one chart-local stage ledger and final local expression downstream of a shared common expansion prefix.";
ExpressionExpansionIR::usage = "ExpressionExpansionIR[id,data] is a single-chart truncated analytic representation of a complete BareMatrixElementIR after one ordered expansion pipeline. It is not a BareMatrixElementIR and performs no subtraction or renormalization.";
ExpressionExpansionAtlasIR::usage = "ExpressionExpansionAtlasIR[id,data] stores one common expansion prefix and multiple independent local chart expansions of the same complete BareMatrixElementIR. It has no single mathematical expression and carries no subtraction or renormalization semantics.";
ExpansionParameterCatalog::usage = "ExpansionParameterCatalog[bare] reconstructs and deduplicates scalar parameters from complete bare source tasks plus explicit top-level analytic requirements, retaining roles, assumptions, mass dimensions and provenance.";
ExpansionCoordinateGraph::usage = "ExpansionCoordinateGraph[source,request] combines source parameters with request-declared affine derived coordinates and records their dependency Jacobian/rank.";
ValidateExpressionExpansionRequest::usage = "ValidateExpressionExpansionRequest[request] validates the structural linear-or-terminal-multichart declaration only. Source-dependent coordinate and pivot validation occurs when the complete request is compiled.";
ExpandAnalyticExpression::usage = "ExpandAnalyticExpression[bare,request] compiles the complete request before executing any Series. A linear request returns ExpressionExpansionIR; a terminal MultiChart request returns ExpressionExpansionAtlasIR whose charts all branch from one common upstream coefficient state.";
ExpansionHistory::usage = "ExpansionHistory[result] returns stage summaries. For an ExpressionExpansionAtlasIR it returns common and chart-local histories; ExpansionHistory[atlas,chartID] returns the combined common-plus-chart sequence.";
ExpansionPoleLedger::usage = "ExpansionPoleLedger[result] returns retained pole/valuation records without performing subtraction or cancellation. For an atlas it can return all charts or one combined chart path.";
ExpansionStageExpression::usage = "ExpansionStageExpression[result,i] reconstructs stage i of a linear result; ExpansionStageExpression[atlas,chartID,i] addresses one chart path. i=0 returns the completed source expression before expansion.";
ExpansionCoefficient::usage = "ExpansionCoefficient[result,powers] extracts a final mixed-power coefficient from a linear result; ExpansionCoefficient[atlas,chartID,powers] does the same along one common-plus-chart path. A power beyond any computed ThroughOrder returns Failure.";
ExpansionChartIDs::usage = "ExpansionChartIDs[atlas] returns the declared chart IDs in deterministic request order.";
ExpansionChartExpression::usage = "ExpansionChartExpression[atlas,chartID] returns the final truncated local expression for one chart of an ExpressionExpansionAtlasIR.";
ValidateExpansionStageIR::usage = "ValidateExpansionStageIR[stage] validates one stored expansion stage and its FeynCalc-compatible reconstructed expression.";
ValidateExpansionChartIR::usage = "ValidateExpansionChartIR[chart] validates one chart-local stage sequence and final expression.";
ValidateExpressionExpansionIR::usage = "ValidateExpressionExpansionIR[result] recompiles a linear pipeline from its retained source and original request and requires exact reconstruction.";
ValidateExpressionExpansionAtlasIR::usage = "ValidateExpressionExpansionAtlasIR[atlas] recompiles the complete common-prefix and multi-chart request from its retained source and requires exact reconstruction.";
IRKampeDeFeriet::usage = "IRKampeDeFeriet[combinedNumerator,firstNumerator,secondNumerator,combinedDenominator,firstDenominator,secondDenominator,x,y] denotes the Kampé de Fériet double hypergeometric function Sum_{m,n>=0} [(combinedNumerator)_(m+n) (firstNumerator)_m (secondNumerator)_n]/[(combinedDenominator)_(m+n) (firstDenominator)_m (secondDenominator)_n] x^m y^n/(m! n!), with the exact meromorphic continuation from its convergent double-series domain.";
KampeDeFerietSeriesTerm::usage = "KampeDeFerietSeriesTerm[function,m,n] returns the exact (m,n) double-series term of an IRKampeDeFeriet function for nonnegative integers m,n.";
ReduceTwoCutUnitEndpointLaplaceIntegral::usage = "ReduceTwoCutUnitEndpointLaplaceIntegral[scalarKernels,requirements] exactly integrates the currently supported two-massless-cut unit-transverse-endpoint family at generic regulator parameters. The finite-regulator answer uses ordinary generalized hypergeometric functions and Kampé de Fériet functions; no regulator limit or Laurent expansion is performed.";
EvaluateSingleCutLaplaceIntegral::usage = "EvaluateSingleCutLaplaceIntegral[scalarKernel, requirements] exactly integrates a single massless cut with a positive reciprocal-ray exponential and real transverse Fourier character at generic regulator parameters. requirements declares SquaredDistance. No regulator limit, asymptotic expansion or Laurent expansion is performed.";
ReduceNullEikonalLoop::usage = "ReduceNullEikonalLoop[scalarKernel] integrates one full virtual loop with a massless null transfer by an exact Euler/Schwinger Gamma representation; the real-emission phase-space integrations remain explicit and regulator dependence is retained.";
ValidateLoopIntegratedCutKernelIR::usage = "ValidateLoopIntegratedCutKernelIR[kernel] reconstructs the current virtual integration from its source scalar kernel.";
LoopIntegratedCutKernelIR::usage = "LoopIntegratedCutKernelIR[id,data] retains the still-unevaluated real-cut kernel after the declared virtual loop is integrated.";
BuildLightConeScalarKernel::usage = "BuildLightConeScalarKernel[task, frame] reconstructs full massless cut charts in a declared null frame and converts the complete density to scalar coordinates with every boundary prescription retained. It factors only the authoritative source character and does not integrate or remove regulators.";
ValidateLightConeScalarKernelIR::usage = "ValidateLightConeScalarKernelIR[representation] reconstructs its complete scalar representation from the source task and frame.";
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
EvaluateScalarEndpointIntegrals::usage = "EvaluateScalarEndpointIntegrals[sources, requirements] analytically integrates a complete supplied list of scalar endpoint contributions at generic regulator parameters by proven endpoint convergence domains and exact scalar moments. requirements contains KinematicAssumptions, including an explicit positive transverse-radius branch when the analytic representation excludes the b=0 contact point. Source weights, regulator dependence and pole evidence are retained; no regulator limit or Laurent expansion is performed.";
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
    "AnalyticIntegralEvaluationIR", "BareMatrixElementIR", "IBPMasterEvaluationIR",
    "ExpressionExpansionRequest", "DerivedExpansionCoordinate", "SeriesAt",
    "ExpansionChart", "MultiChart",
    "ExpansionStageIR", "ExpansionChartIR", "ExpressionExpansionIR",
    "ExpressionExpansionAtlasIR",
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
    "IRKampeDeFeriet",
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
    "ExpansionParameterCatalog", "ExpansionCoordinateGraph",
    "ValidateExpressionExpansionRequest", "ExpandAnalyticExpression",
    "ExpansionHistory", "ExpansionPoleLedger", "ExpansionStageExpression", "ExpansionCoefficient",
    "ExpansionChartIDs", "ExpansionChartExpression",
    "ValidateExpansionStageIR", "ValidateExpansionChartIR",
    "ValidateExpressionExpansionIR", "ValidateExpressionExpansionAtlasIR",
    "PrincipalPart", "ExactLaurentCoefficients",
    "BuildPhaseSpaceParameterization", "ValidatePhaseSpaceParameterizationIR",
    "ReduceTransverseFourier", "ValidateTransverseFourierReductionIR",
    "BuildCoupledTransverseRepresentation", "ValidateCoupledTransverseRepresentationIR",
    "ReduceRadialBessel", "ValidateRadialBesselReductionIR",
    "BuildScalarEndpointParameterization", "ValidateScalarEndpointParameterizationIR",
    "EvaluateOneLoopEulerIntegral", "EvaluateOneLoopNullScaleIntegral", "EvaluateNullPlaneScalingIntegral",
    "KampeDeFerietSeriesTerm",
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
  {"Mathematics", "GraphTopology.wl"},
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
  {"Calculation", "CutPhaseSpaceRegulators.wl"},
  {"Reduction", "IntegralTasks.wl"},
  {"Reduction", "LightConeScalarKernels.wl"},
  {"Mathematics", "Integrals", "NullEikonalEuler.wl"},
  {"Reduction", "NullEikonalLoops.wl"},
  {"Mathematics", "Integrals", "LaplaceFourier.wl"},
  {"Mathematics", "Integrals", "TwoBodyAngles.wl"},
  {"Reduction", "LaplaceCutIntegrals.wl"},
  {"Reduction", "TwoCutLaplace.wl"},
  {"Reduction", "IntegralEvaluationCollections.wl"},
  {"Calculation", "BareIntegralSources.wl"},
  {"Reduction", "LaplaceIntegralCollections.wl"},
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
  {"Mathematics", "Integrals", "LoopScalarization.wl"},
  {"Mathematics", "Integrals", "FamilyCoordinates.wl"},
  {"Reduction", "IBPProjection.wl"},
  {"Reduction", "IBPFamilyInventory.wl"},
  {"Mathematics", "IBPQualification.wl"},
  {"Mathematics", "Integrals", "OneLoopNullScale.wl"},
  {"Mathematics", "Integrals", "IntegralScaling.wl"},
  {"Mathematics", "Integrals", "HomogeneousScaling.wl"},
  {"Reduction", "DomainScaling.wl"},
  {"Mathematics", "Integrals", "OneLoopEuler.wl"},
  {"Mathematics", "Integrals", "ScalarMoments.wl"},
  {"Mathematics", "Integrals", "ScalarMomentCharts.wl"},
  {"Reduction", "ScalarIntegrals.wl"},
  {"Reduction", "AnalyticEvaluations.wl"},
  {"Reduction", "MasterIntegrals.wl"},
  {"Reduction", "IBPFamilySources.wl"},
  {"Reduction", "IBPFamilyExecution.wl"},
  {"Reduction", "Pipeline.wl"},
  {"Reduction", "ExpressionViews.wl"},
  {"Backends", "FeynCalc.wl"},
  {"Mathematics", "PrincipalPart.wl"},
  {"Mathematics", "ExactLaurent.wl"},
  {"Expansion", "Core.wl"},
  {"Expansion", "Parameters.wl"},
  {"Expansion", "Requests.wl"},
  {"Expansion", "Series.wl"},
  {"Expansion", "Results.wl"},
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
