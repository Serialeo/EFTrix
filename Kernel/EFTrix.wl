BeginPackage["EFTrix`"];

(* Public structural objects and operations.  Implementation helpers are created
   only after entering EFTrix`Private`. *)
Scan[Symbol["EFTrix`" <> #] &, Join[
  Get[FileNameJoin[{DirectoryName[$InputFileName],"Mathematics","PublicSymbols.wl"}]],
  {
    "LaunchEFTrixKernels",
    "GroupBareOuterIntegrals",
    "ExpandBareOrderedItems",
    "WriteBareIntegralAssemblyResult",
    "ReadBareIntegralAssemblyResult",
    "WriteBareIntegralAssemblyReport",
    "WriteBareIntegralFamilyInventoryResult",
    "ReadBareIntegralFamilyInventoryResult",
    "WriteBareIntegralFamilyInventoryReport",
    "WriteBareIntegralReductionResult",
    "ReadBareIntegralReductionResult",
    "WriteBareIntegralReductionReport",
    "ReadBareCalculationStages",
    "SupersedeBareCalculationStages",
    "WriteBareOuterIntegralResult",
    "ReadBareOuterIntegralResult",
    "WriteBareOuterIntegralReport",
    "WriteBareOrderedExpansionResult",
    "ReadBareOrderedExpansionResult",
    "WriteBareOrderedExpansionReport",
    "IntegrateBareNumerically",
    "WriteBareNumericalResult",
    "ReadBareNumericalResult",
    "WriteBareNumericalReport",
    "CompareBareResults",
    "WriteCalculationReport",
    "BareCalculationFailureSummary",
    "DeclareAlgebraSpace",
    "CutMomentum",
    "RegulatorScale",
    "RegulatorExponent",
    "AllParticles",
    "CandidateParticle",
    "WilsonEmissionLorentzIndex",
    "WilsonEmissionAdjointIndex",
    "BuildFundamentalWilsonEmissionKernel",
    "WilsonEndpointIndex",
    "GenerateMatrixElementGraphs",
    "WriteGraphGenerationResult",
    "ReadGraphGenerationResult",
    "WriteGraphGenerationReport",
    "CanonicalizeAlgebraIR",
    "ReduceAlgebraIR",
    "ReduceLorentzAlgebraIR",
    "ConjugateAlgebraIR",
    "CompileMatrixElementProblem",
    "CompileQGRAF4Job",
    "RunQGRAF4",
    "BuildForwardGraphIRFromQGRAF",
    "EnumeratePhysicalCuts",
    "CanonicalizeCutGraph",
    "BuildCutGraphRecords",
    "RouteCutGraphMomenta",
    "CompileCutStateKinematics",
    "PositiveEnergyOnShellKernel",
    "LorentzMomentumMeasure",
    "ApplyCutStateMeasurement",
    "ClassifyCutContributions",
    "BuildBareIntegrals",
    "CalculateBareMatrixElement",
    "CalculationParameter",
    "ScalarParameterExpression",
    "ValidateScalarParameter",
    "ValidateExternalVector",
    "CutMeasurePhaseSpaceFactors",
    "RapidityPrescriptionFor"
  }]];

Begin["`Private`"];

$EFTrixKernelDirectory = DirectoryName[$InputFileName];

$EFTrixMathematicsFiles=Get[FileNameJoin[{$EFTrixKernelDirectory,"Mathematics","ImplementationFiles.wl"}]];
$EFTrixImplementationFiles = Join[$EFTrixMathematicsFiles,{
  {"Execution", "ParallelKernels.wl"},
  (* External physical declarations and algebra. *)
  {"IR", "ExternalData.wl"},
  {"IR", "Integrands.wl"},
  {"Mathematics", "Algebra", "Expressions.wl"},
  {"Mathematics", "Algebra", "Conjugation.wl"},
  {"Mathematics", "Algebra", "Color.wl"},
  {"Mathematics", "Algebra", "Lorentz.wl"},
  {"Mathematics", "Algebra", "Dirac.wl"},

  (* Problem compilation, source rules and graph generation. *)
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
  {"Calculation", "Graphs", "Generation.wl"},
  {"IO", "StageResults.wl"},
  {"Presentation", "MathematicalNotation.wl"},
  {"Presentation", "GraphGenerationReports.wl"},

  (* Cut construction, kinematics and complete physical integrands. *)
  {"Mathematics", "Graphs", "Cuts.wl"},
  {"Mathematics", "Kinematics", "OnShell.wl"},
  {"Calculation", "Contributions.wl"},
  {"Calculation", "Graphs", "Cuts.wl"},
  {"Mathematics", "Graphs", "MomentumRouting.wl"},
  {"Mathematics", "Kinematics", "CutStateConstraints.wl"},
  {"Mathematics", "Kinematics", "CutStateAlgebra.wl"},
  {"Mathematics", "Graphs", "Statistics.wl"},
  {"Calculation", "Integrands", "Measurements.wl"},
  {"Calculation", "Integrands", "BareAssembly.wl"},
  {"Mathematics", "Kinematics", "PhaseSpace.wl"},
  {"Calculation", "Integrands", "CutPhaseSpace.wl"},
  {"Calculation", "Integrands", "RegionTerms.wl"},

  (* Stage 02 crosses into mathematics; Bare owns requests and stage results. *)
  {"Calculation", "MathematicalProjection.wl"},
  {"Calculation", "Bare", "Assembly.wl"},
  {"Calculation", "Bare", "Results.wl"},
  {"Calculation", "Bare", "Requests.wl"},

  (* Reports and stage/item persistence consume already-produced results. *)
  {"Presentation", "IntegralAssemblyReports.wl"},
  {"Presentation", "IntegralFamilyReports.wl"},
  {"Presentation", "IntegralReductionReports.wl"},
  {"Presentation", "OuterIntegralReports.wl"},
  {"Presentation", "NumericalReports.wl"},
  {"Presentation", "CalculationReports.wl"},
  {"Calculation", "Bare", "Stages.wl"},
  {"Calculation", "Bare", "NumericalIntegration.wl"},
  {"Calculation", "Bare", "Comparison.wl"},
  {"IO", "StageItems.wl"},

  (* Exact algebra backend. *)
  {"Backends", "FORM", "Execution.wl"},
  {"Backends", "FORM", "ArithmeticParser.wl"},
  {"Backends", "FORM", "Clifford.wl"}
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
CompileMatrixElementProblem::usage = "CompileMatrixElementProblem[model,sourceContract,request] validates the model, source contract and request, resolves the request into the calculation specification, and builds the rule database, rapidity context and source vertices for every declared EFT power; it does not run graph generation or integration.";
DefineIntegralReduction::usage = "DefineIntegralReduction[name,declaration] declares one mathematical module in Kernel/Integration/Reductions. Structure gives the structural facts of the integrals it admits; Prepare returns None for an integral not of its form, and Evaluate (or Rule with optional When) computes one integral. Input defaults to the integral Association. A module with a Collection operation set (Prepare, Evaluate, AssemblyData, Assemble, optionally Advance and ItemMembers) computes its integrals together instead of with Evaluate; FailedItems->\"Route\" passes a failed item's Failure to AssemblyData and Assemble as that item's result, and ItemMembers[context] gives the member positions each item is needed by, so that members needing no failed item complete. Integral bindings, result construction and continuation are automatic. New files are discovered in a fresh kernel.";
IntegralReductionValue::usage = "IntegralReductionValue[value,analyticContextAdditions,functions] constructs an association containing the analytically evaluated value, optional analytic context additions and the explicitly declared functions it uses. Both optional arguments default to empty associations. Functions maps names to ordinary Function definitions, including shared arithmetic. The framework constructs the Value outcome and retains source identity and analytic context. The additions may contain Parameters, Definitions, Conditions or BranchConventions.";
IntegralReductionRemainder::usage = "IntegralReductionRemainder[integral,analyticContextAdditions] constructs an association containing the actual remaining integral and optional analytic context additions after an explicit mathematical transformation. The framework continues admission with the same prepared request context and source bindings.";
CalculateBareMatrixElement::usage = "CalculateBareMatrixElement[declaration,qgraf,context] or CalculateBareMatrixElement[graphs,context] executes the declared calculation Goal automatically. OuterIntegrals returns the outer-integral stage record of 05-masters; OrderedExpansion returns the ordered-expansion stage record of 06-outer; IBPMasterCombination returns a completed reduction stage record with the master combinations of its integrals and the actual MasterCatalog. The required StageDirectory receives every stage with its report and each completed item of a round at once; a failed item, or one exceeding ItemTimeSeconds, keeps its input and is reported in failures/ and the result while the other items go on. Item events are written to log/. CalculateBareMatrixElement[stage,execution] continues an assembly, family, reduction or outer-integral stage returned by ReadBareCalculationStages in the StageDirectory it was read from, with completed results retained: that stage and the earlier ones are neither written again nor removed, unfinished rounds reuse their item records, and reduction rounds are numbered after those present. A stage written anew makes the later stages of the directory stale; they are removed once it is written. execution can supply IBPBackend as a configuration association with Executable, FermatExecutable, JobDirectory and Parallel. The optional OuterIntegralTransform is a function applied to each outer reduction outcome after master evaluation and immediately before joining its compatible group.";
CompileQGRAF4Job::usage = "CompileQGRAF4Job[workID,problem,backend] projects the compiled vertices and propagators of problem onto a QGRAF 4 model and process, with the loop number of the augmented graph and vsum constraints on the target perturbative order, and returns the QGRAF job holding the rendered model, data and style texts, or a Failure; it writes and executes nothing. backend is an association with Executable and JobDirectory; JobDirectory is an existing directory in which RunQGRAF4 creates the job's workspace.";
RunQGRAF4::usage = "RunQGRAF4[job] writes the files of job into a new workspace in its JobDirectory, runs QGRAF, parses the output into one QGRAF diagram record per diagram (symmetry factor, vertices and propagators with their compiled vertices and propagators; the source-link propagator omitted), removes the workspace, and returns the list of diagram records or a Failure.";
BuildForwardGraphIRFromQGRAF::usage = "BuildForwardGraphIRFromQGRAF[forwardGraphID,problem,diagram] builds the forward graph of one QGRAF diagram record of RunQGRAF4, with vertex and edge properties from the compiled vertices, compiled propagators and fields of problem and the QGRAF symmetry factor times the flavor sums as CombinatorialFactor.";
EnumeratePhysicalCuts::usage = "EnumeratePhysicalCuts[problem,forwardGraph,cutScheme] returns the raw cut graphs of forwardGraph under cutScheme. Every assignment of its vertices to the T and AntiT branches, each source vertex on its branch, whose edges between the branches all match cut rules of the scheme is enumerated, with connected branches when the scheme requires them; AmputatedCutLegs drops an assignment with a propagator on the leg of a cut particle, and VanishingSourceSubgraphs one that cuts no edge of a subgraph attached to the rest only through one source vertex. Each remaining assignment gives one raw cut graph per choice of a compatible cut rule on every cut edge, with CutID {forwardGraphID, branch assignment, cut-rule IDs} and its raw cut particles. A cut scheme without distinct, known cut rule IDs or without RequireConnectedBranches, AmputatedCutLegs and VanishingSourceSubgraphs gives a Failure.";
CanonicalizeCutGraph::usage = "CanonicalizeCutGraph[rawCut] canonically labels the forward graph of a raw cut graph of EnumeratePhysicalCuts, marked by its branch assignment and cut rules. The cut graph keeps its CutID and holds the canonical labels of its T and AntiT vertices, cut edges and virtual edges, its cut particles on canonical edge labels, its CutStructure, the relabeling of the forward-graph vertices and edges (ForwardVertexRelabeling, ForwardEdgeRelabeling), WeightFactors with the CombinatorialFactor of the forward graph, and the CanonicalContent shared exactly by equivalent cuts.";
BuildCutGraphRecords::usage = "BuildCutGraphRecords[problem,forwardGraph,cutScheme] returns the cut graphs of forwardGraph under cutScheme: the raw cut graphs of EnumeratePhysicalCuts, canonicalized by CanonicalizeCutGraph and grouped by CanonicalContent. Each group is kept as its first cut graph, whose WeightFactors gain the group size as CutOrbitMultiplicity. A Failure of EnumeratePhysicalCuts is returned as is.";
ClassifyCutContributions::usage = "ClassifyCutContributions[graphs,bornGraphs] classifies the cuts of the graph stage graphs relative to the graph stage bornGraphs, whose cuts must all be tree-level with one particle content. Both must declare the same Model, SourceContract, Measurement, CutStateKinematics, CutScheme and calculation specification apart from RequestID, LoopOrder and PerturbativeOrder; request IDs do not define the physical channel. It returns Born, with the Born ParticleContent, FinalStateMultiplicity and ForwardGraphCount, and Contributions, with the CutID of each whole cut, its class Born or R^r V^v, its number of real emissions r (RealEmissionNumber), virtual loop number v (VirtualLoopNumber) and loop order LoopOrder = r + v relative to the Born.";
GenerateMatrixElementGraphs::usage = "GenerateMatrixElementGraphs[declaration,qgraf] compiles declaration, an association of exactly Model, SourceContract, Request, Measurement, CutStateKinematics and CutScheme, generates its forward graphs with QGRAF 4 through the backend association qgraf of CompileQGRAF4Job, and builds the cut graphs of each forward graph with BuildCutGraphRecords. It returns the graph stage: the compiled declarations, the algebra space declarations they use (SpaceDeclarations), the forward graphs that have a cut graph (ForwardGraphs), their cut graphs (CutGraphs) and Classification. The option BornReference takes an explicitly generated Born graph stage; Classification is then ClassifyCutContributions of the result and that stage, otherwise None. A failing step returns a GraphGenerationFailed Failure naming the step. No integrand is assembled.";
WriteGraphGenerationResult::usage = "WriteGraphGenerationResult[path,result] explicitly writes a completed graph stage as a WXF data file for later assembly. Records use descriptive association keys and standard inactive mathematics; the stage carries the algebra space declarations it uses as SpaceDeclarations. Symbols of EFTrix contexts are written in the neutral Data` context, which ReadGraphGenerationResult maps back. The parent directory must exist; an existing file is replaced in one step, never removed before its replacement is written. It does not generate a report or rerun the stage.";
ReadGraphGenerationResult::usage = "ReadGraphGenerationResult[path] explicitly reads a graph stage file and returns the stored graph stage, trusting the upstream stage without re-validation. It joins the stored algebra space declarations (SpaceDeclarations) into the declared algebra spaces of the session, a stored declaration replacing one of the same name. It does not compile, execute QGRAF or assemble integrands.";
WriteGraphGenerationReport::usage = "WriteGraphGenerationReport[path,result] writes the graph-generation report of a graph stage as English HTML: the bare contribution and its loop order, every forward graph with its loop number, combinatorial factor, vertices and propagators, and its cut graphs with their cut propagators, final-state particles, branch loop numbers, equivalent cuts and, with a Born reference, their class. Physical symbols come from the declarations and framework symbols from the report layer, typeset with MathJax. OverviewReport optionally supplies an explicit calculation-overview link.";
BuildBareIntegrals::usage = "BuildBareIntegrals[graphs,context] runs stage 02 alone: it assembles the integrals I_k of the cut graphs of the graph stage graphs and returns the assembly stage, without compiling, generating graphs or reconstructing cuts. context is the integration context recorded for the later stages (use <||> when none is needed); it does not select algorithms. The assembly stage numbers every integral by its forward graph and cut, as in the reports. ParallelWorkers bounds independent cut items; CliffordBackend is None for native algebra or a configuration association with Executable, Flavor (FORM or TFORM) and JobDirectory; TFORM also requires Workers. ItemTimeSeconds bounds each cut. The required StageDirectory receives 01 and 02 with reports and each completed cut immediately; ReadBareCalculationStages resumes an unfinished assembly from those items.";
WriteBareIntegralAssemblyResult::usage = "WriteBareIntegralAssemblyResult[path,result] writes the assembly stage as a WXF file. The parent directory must exist; an existing file is replaced in one step, never removed before its replacement is written. It performs no computation.";
ReadBareIntegralAssemblyResult::usage = "ReadBareIntegralAssemblyResult[path] explicitly reads an assembly stage file as supplied, without re-validation; no graph generation, cut construction or assembly is performed.";
WriteBareIntegralAssemblyReport::usage = "WriteBareIntegralAssemblyReport[path,result] writes the integral-assembly report as English HTML: the bare contribution and its loop order, counts, the declared and framework notation, and for every nonzero cut its forward graph, final state, branch loop numbers, combinatorial factor, equivalent cuts, region decisions and integrals I_k with LaTeX formulas. InputReport supplies the explicit graph-report link; OverviewReport supplies the calculation-overview link. Both are optional. Unsupported notation fails before writing; program expressions are never a display fallback.";
WriteBareIntegralFamilyInventoryResult::usage = "WriteBareIntegralFamilyInventoryResult[path,result] writes the family stage to path, replacing an existing file in one step; it performs no computation.";
ReadBareIntegralFamilyInventoryResult::usage = "ReadBareIntegralFamilyInventoryResult[path] explicitly reads a family stage file as supplied, without re-validation, projection or classification. CalculateBareMatrixElement continues it.";
WriteBareIntegralFamilyInventoryReport::usage = "WriteBareIntegralFamilyInventoryReport[path,result] writes an English HTML report of the family stage: common integral families with their propagators, cuts and merged targets, the input integrals each family serves, and the outcomes of sources that need no shared family. InputReport links the assembly report; OverviewReport links the calculation overview. It performs no calculation.";
IntegralReductionMasterCombination::usage = "IntegralReductionMasterCombination[combination,analyticContextAdditions] constructs an association containing a completed master combination and optional analytic context additions. The framework emits a MasterCombination outcome for reduction and passes the same mathematics to master evaluation only for an analytic target.";
WriteBareIntegralReductionResult::usage = "WriteBareIntegralReductionResult[path,result] writes a reduction stage to path, replacing an existing file in one step; it performs no computation.";
ReadBareCalculationStages::usage = "ReadBareCalculationStages[directory] reads the latest stage file of the analytic stages 01-06 of a stage directory together with the completed items of its later, unfinished rounds, and returns the current stage result for continuation: completed integral outcomes join it, and collection item results are offered by item identity, so a continuing calculation uses them instead of running the same item again. ReadBareCalculationStages[directory,\"07-numerical\"] reads stage 07 with the completed items of its unfinished invocation, to be continued with IntegrateBareNumerically. The items are consumed as recorded, without re-validation.";
SupersedeBareCalculationStages::usage = "SupersedeBareCalculationStages[directory,stage] removes from a stage directory the files and item records of the later stages that a newly written stage makes stale: every later stage, except that stage 07 depends on 01 and 02 alone and stage 08 on all earlier ones. The staged calculation does this whenever it writes a stage; call it after writing a stage file directly.";
ReadBareIntegralReductionResult::usage = "ReadBareIntegralReductionResult[path] explicitly reads a reduction stage file as supplied, without re-validation. CalculateBareMatrixElement continues its remaining mathematics.";
WriteBareIntegralReductionReport::usage = "WriteBareIntegralReductionReport[path,result] writes the HTML report of a reduction stage: the outcome of every integral I_k, the integral families and masters of its IBP master combinations, and their coefficients C_{k,c,t}, named by integral, component and term. A component functional carries its external factor and the parameter and outer integrations still to be performed. The exact coefficients, argument bindings and functionals are written beside the report to <report-base>-coefficients.wxf. Options: Title; InputReport, the upstream report whose integral anchors the integrals link to; OverviewReport, the calculation overview. Physical notation is read from the declarations; nothing is evaluated.";
WriteBareOuterIntegralResult::usage = "WriteBareOuterIntegralResult[path,result] explicitly saves stage 05-masters, replacing an existing file in one step.";
ReadBareOuterIntegralResult::usage = "ReadBareOuterIntegralResult[path] explicitly reads a stage 05-masters file as supplied, without re-validation or evaluation; pending integrals are restored as ScalarIntegral.";
BareCalculationFailureSummary::usage = "BareCalculationFailureSummary[failure,graphs] summarizes a failed Bare calculation from its failure chain and the cut records carried by its failed assembly items: each failed cut item with its forward graph and cut numbered as in the reports of the graph stage graphs and its cut particles, the failure tags, and the remaining mathematical object. Internal realization and scheduler identities are omitted. It performs no computation.";
WriteBareOuterIntegralReport::usage = "WriteBareOuterIntegralReport[path,result] writes stage 05-masters: the declared Bare symbol as the sum of its outer integral groups and values. InputReport links the report of the last reduction round; OverviewReport links the calculation overview. The physical quantity notation comes from SourceContract Presentation.TeX.";
WriteBareOrderedExpansionResult::usage = "WriteBareOrderedExpansionResult[path,result] explicitly saves stage 06-outer, replacing an existing file in one step.";
ReadBareOrderedExpansionResult::usage = "ReadBareOrderedExpansionResult[path] explicitly reads a stage 06-outer file as supplied, without re-validation or evaluation.";
WriteBareOrderedExpansionReport::usage = "WriteBareOrderedExpansionReport[path,result] writes stage 06-outer: the declared Bare symbol as the sum of its integrated outer integral groups, the declared ordered limits and the expansion tree, in the notation of the stage reports. InputReport links the 05-masters report; OverviewReport links the calculation overview.";
IntegrateBareNumerically::usage = "IntegrateBareNumerically[assembly,point,backend] integrates the integrals I_k of stage 02 numerically with pySecDec at point, in the declared ordered limits, in groups formed from their parametrization alone; the coefficients of the sum of all groups are the numerical ordered expansion of the bare contribution. It is stage 07, a branch of stage 02: no result of stages 03-06 enters. point is an explicit exact numerical point; backend configures pySecDec, its RelativeError the integration target of each coefficient. StageDirectory optionally writes 07-numerical.wxf and its report, each numerical group persisting as one item; ParallelWorkers bounds simultaneous items; ItemTimeSeconds bounds each item. IntegrateBareNumerically[stage] continues a NumericalStage using its completed items without reevaluation.";
WriteBareNumericalResult::usage = "WriteBareNumericalResult[path,result] explicitly saves stage 07-numerical, replacing an existing file in one step, without evaluating its items.";
ReadBareNumericalResult::usage = "ReadBareNumericalResult[path] explicitly reads a stage 07-numerical file without re-validation. ReadBareCalculationStages[directory,\"07-numerical\"] also incorporates the completed items of an unfinished 07.";
WriteBareNumericalReport::usage = "WriteBareNumericalReport[path,result] displays stage 07: the numerical coefficients, their error estimates, scales and integration targets, and unfinished groups. InputReport and OverviewReport supply links to 02 and the overview. It never runs an evaluator.";
CompareBareResults::usage = "CompareBareResults[expansion,numerical,backend] compares the ordered expansion of stage 06 with the numerical integration of stage 07 coefficient by coefficient at the point of 07, the closing stage 08 of a calculation. backend configures the pySecDec installation whose GiNaC evaluates the multiple polylogarithms. RelativeTolerance, AbsoluteTolerance and ErrorMultiplier define agreement; StageDirectory optionally writes 08-comparison.html, its data 08-comparison.wxf and the overview.";
WriteCalculationReport::usage = "WriteCalculationReport[path,stage,StageReports->links] writes a single-request overview from a stage result of 01-08. Each link is an Association with Title and URL. The composition of the result is displayed when the final stage is supplied. It does not read linked files or combine results from other requests.";
CalculationParameter::usage = "CalculationParameter[request, id] returns the uniquely declared scalar parameter after validating the parameter list.";
ScalarParameterExpression::usage = "ScalarParameterExpression[parameter] returns the ordinary scalar expression in a parameter declaration, or Failure for an invalid declaration.";
ValidateScalarParameter::usage = "ValidateScalarParameter[parameter] validates the structural scalar-parameter declaration and returns the parameter or Failure.";
ValidateExternalVector::usage = "ValidateExternalVector[vector] validates the structural external-vector declaration and returns the vector or Failure.";
CutMeasurePhaseSpaceFactors::usage = "CutMeasurePhaseSpaceFactors[records] extracts cut phase-space factor declarations from the authoritative per-particle cut-measure records.";
RapidityPrescriptionFor::usage = "RapidityPrescriptionFor[database, id] returns the declared rapidity prescription with this id from the compiled rule database, its PhaseSpaceKernel still containing RegulatorScale and RegulatorExponent, or Failure when it is unavailable.";
DeclareAlgebraSpace::usage = "DeclareAlgebraSpace[name, declaration] registers the declaration of an algebra space once and returns the reference <|SpaceName -> name|>. A different declaration under an existing name is a Failure.";
BuildIBPFamilyInventory::usage = "BuildIBPFamilyInventory[projections] classifies completed family-projection records into exact reduction-family classes with unioned targets and the maps that reconstruct each integral. The coefficients of each integral remain in its projection. It performs no IBP reduction or master evaluation.";


WithExecutionSession::usage = "WithExecutionSession[settings, expression] owns request kernels, reuses them across stages and releases stage contexts. Settings specify ParallelWorkers and optional ControllerThreads/WorkerThreads; Automatic keeps runtime thread settings.";

EndPackage[];
