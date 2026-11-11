BeginPackage["EFTrix`"];

(* Public structural objects and operations.  Implementation helpers are created
   only after entering EFTrix`Private`. *)
Scan[Symbol["EFTrix`" <> #] &, Join[
  Get[FileNameJoin[{DirectoryName[$InputFileName],"Mathematics","PublicSymbols.wl"}]],
  {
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
    "CheckBareNumericalResult",
    "WriteBareNumericalCheckResult",
    "ReadBareNumericalCheckResult",
    "WriteBareNumericalCheckReport",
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
    "BuildBareIntegralSources",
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
  {"Presentation", "NumericalCheckReports.wl"},
  {"Presentation", "CalculationReports.wl"},
  {"Calculation", "Bare", "Stages.wl"},
  {"Calculation", "Bare", "NumericalChecks.wl"},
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
CompileMatrixElementProblem::usage = "CompileMatrixElementProblem[model,sourceContract,request] validates and materializes the current matrix-element declarations. Current compilation supports Leading Power and the explicitly supported source/cut conventions; it does not run graph generation or integration.";
DefineIntegralReduction::usage = "DefineIntegralReduction[name,declaration] declares one mathematical module in Kernel/Integration/Reductions. Structure gives the structural facts of the integrals it admits; Prepare returns None for an integral not of its form, and Evaluate (or Rule with optional When) computes one integral. Input defaults to the source Association. A module with a Collection operation set (Prepare, Evaluate, AssemblyData, Assemble, optionally Advance and ItemMembers) computes its sources together instead of with Evaluate; FailedItems->\"Route\" passes a failed item's Failure to AssemblyData and Assemble as that item's result, and ItemMembers[context] gives the member positions each item is needed by, so that members needing no failed item complete. Source tracking, result construction and continuation are automatic. New files are discovered in a fresh kernel.";
IntegralReductionValue::usage = "IntegralReductionValue[value,analyticContextAdditions,functions] constructs an association containing the analytically evaluated value, optional analytic context additions and the explicitly declared functions it uses. Both optional arguments default to empty associations. Functions maps names to ordinary Function definitions, including shared arithmetic. The framework constructs the Value outcome and retains source identity and analytic context. The additions may contain Parameters, Definitions, Conditions or BranchConventions.";
IntegralReductionRemainder::usage = "IntegralReductionRemainder[integral,analyticContextAdditions] constructs an association containing the actual remaining integral and optional analytic context additions after an explicit mathematical transformation. The framework continues admission with the same prepared request context and source bindings.";
CalculateBareMatrixElement::usage = "CalculateBareMatrixElement[declaration,qgraf,context] or CalculateBareMatrixElement[graphs,context] executes the declared calculation Goal automatically. OuterIntegrals returns the outer-integral stage record of 05-masters; OrderedExpansion returns the ordered-expansion stage record of 06-outer; IBPMasterCombination returns a completed reduction stage record with source combinations and the actual MasterCatalog. The required StageDirectory receives every stage with its report and each completed item of a round at once; a failed item, or one exceeding ItemTimeSeconds, keeps its input and is reported in failures/ and the result while the other items go on. Item events are written to log/. CalculateBareMatrixElement[stage,execution] continues an assembly, family, reduction or outer-integral stage returned by ReadBareCalculationStages in the StageDirectory it was read from, with completed results retained: that stage and the earlier ones are neither written again nor removed, unfinished rounds reuse their item records, and reduction rounds are numbered after those present. A stage written anew makes the later stages of the directory stale; they are removed once it is written. execution can supply IBPBackend as a configuration association with Executable, FermatExecutable, JobDirectory and Parallel.";
CompileQGRAF4Job::usage = "CompileQGRAF4Job[workID,problem,backend] renders QGRAF input in memory. backend is an association with Executable and JobDirectory; JobDirectory is an existing parent for execution-owned temporary directories.";
RunQGRAF4::usage = "RunQGRAF4[job] writes, executes and parses QGRAF in an exclusive temporary directory, cleans up, and returns diagram records or Failure.";
ClassifyCutContributions::usage = "ClassifyCutContributions[graphs,bornGraphs] checks the explicit physical declarations and returns Born and Contributions tables for current graph-stage results. Request IDs do not define the physical channel.";
GenerateMatrixElementGraphs::usage = "GenerateMatrixElementGraphs[declaration,qgraf] compiles the declaration and constructs forward graphs and physical cuts, returning ordinary graph-stage data. The option BornReference accepts an explicitly generated Born graph-stage result for whole-cut R/V classification at this stage. No integrand assembly or integration is performed.";
WriteGraphGenerationResult::usage = "WriteGraphGenerationResult[path,result] explicitly writes a completed graph stage as a WXF data file for later assembly. Records use descriptive association keys and standard inactive mathematics. Space definitions are retained explicitly; mathematical symbols use a neutral Data context. The parent directory must exist; an existing file is replaced in one step, never removed before its replacement is written. It does not generate a report or rerun the stage.";
ReadGraphGenerationResult::usage = "ReadGraphGenerationResult[path] explicitly reads a graph stage file and returns the stored graph-stage data unchanged, trusting the upstream stage without re-validation. It does not compile, execute QGRAF or assemble integrands.";
WriteGraphGenerationReport::usage = "WriteGraphGenerationReport[path,result] explicitly writes an English HTML report with diagrams, physical fields and available Born-relative cut classes; declared LaTeX notation is typeset with MathJax. OverviewReport optionally supplies an explicit calculation-overview link. It displays no internal functions, IDs or IR expressions and performs no scientific calculation.";
BuildBareIntegralSources::usage = "BuildBareIntegralSources[graphs,context] assembles the assembly stage record from the existing physical cuts in graph-stage data, without compiling, generating graphs or reconstructing cuts. context explicitly carries mathematical geometry/parameter declarations for the next stage (use <||> when none are needed); it does not select algorithms. The result owns the complete task collection and readable diagram/cut correspondence. ParallelWorkers bounds independent cut items; CliffordBackend is None for native algebra or a configuration association with Executable, Flavor (FORM or TFORM) and JobDirectory; TFORM also requires Workers. ItemTimeSeconds bounds each cut. The required StageDirectory receives 01 and 02 with reports and each completed cut immediately; ReadBareCalculationStages resumes an unfinished assembly from those items.";
WriteBareIntegralAssemblyResult::usage = "WriteBareIntegralAssemblyResult[path,result] explicitly saves the current assembly stage without overwriting an existing file or performing computation.";
ReadBareIntegralAssemblyResult::usage = "ReadBareIntegralAssemblyResult[path] explicitly reads an assembly stage file as supplied, without re-validation; no graph generation, cut construction or assembly is performed.";
WriteBareIntegralAssemblyReport::usage = "WriteBareIntegralAssemblyReport[path,result] writes an English HTML report with LaTeX formulas, shared physical notation/geometry and diagram/cut correspondence. InputReport supplies the explicit graph-report link; OverviewReport supplies the calculation-overview link. Both are optional. Unsupported notation fails before writing; program expressions are never a display fallback.";
WriteBareIntegralFamilyInventoryResult::usage = "WriteBareIntegralFamilyInventoryResult[path,result] explicitly saves the family stage without overwriting an existing file or performing computation.";
ReadBareIntegralFamilyInventoryResult::usage = "ReadBareIntegralFamilyInventoryResult[path] explicitly reads a family stage file as supplied, without re-validation, projection or classification. CalculateBareMatrixElement continues it.";
WriteBareIntegralFamilyInventoryReport::usage = "WriteBareIntegralFamilyInventoryReport[path,result] writes an English HTML report of the family stage: common integral families with their propagators, cuts and merged targets, the input integrals each family serves, and the outcomes of sources that need no shared family. InputReport links the assembly report; OverviewReport links the calculation overview. It performs no calculation.";
IntegralReductionMasterCombination::usage = "IntegralReductionMasterCombination[combination,analyticContextAdditions] constructs an association containing a completed master combination and optional analytic context additions. The framework emits a MasterCombination outcome for reduction and passes the same mathematics to master evaluation only for an analytic target.";
WriteBareIntegralReductionResult::usage = "WriteBareIntegralReductionResult[path,result] explicitly writes a reduction stage without overwriting files or performing computation.";
ReadBareCalculationStages::usage = "ReadBareCalculationStages[directory] reads the latest stage file of a stage directory together with the completed items of its later, unfinished rounds, and returns the current stage result for continuation: completed source outcomes join it, and collection item results are offered by item identity, so a continuing calculation uses them instead of running the same item again. The items are consumed as recorded, without re-validation. A NumericalCheckStage is continued with CheckBareNumericalResult.";
SupersedeBareCalculationStages::usage = "SupersedeBareCalculationStages[directory,stage] removes from a stage directory the files and item records of the stages after stage, which a newly written stage makes stale. The staged calculation does this whenever it writes a stage; call it after writing a stage file directly.";
ReadBareIntegralReductionResult::usage = "ReadBareIntegralReductionResult[path] explicitly reads a reduction stage file as supplied, without re-validation. CalculateBareMatrixElement continues its remaining mathematics.";
WriteBareIntegralReductionReport::usage = "WriteBareIntegralReductionReport[path,result] writes an English HTML report of input integrals, shared master families and collected master combinations. Scalar coefficients are named by integral, component and term; master argument scopes identify the source component without defining new masters. A component functional carries its external factor and unperformed parameter and outer integrations. Exact coefficient definitions, argument bindings, factors, measures and domains are written beside the report to <report-base>-coefficients.wxf and linked for download. InputReport optionally supplies an explicit upstream-report link, including integral anchors; OverviewReport supplies the calculation-overview link. Physical notation is read from declarations; graph/cut interpretation and shared physical definitions remain in the upstream reports. It never executes an evaluator.";
WriteBareOuterIntegralResult::usage = "WriteBareOuterIntegralResult[path,result] explicitly saves stage 05-masters; existing files are not overwritten.";
ReadBareOuterIntegralResult::usage = "ReadBareOuterIntegralResult[path] explicitly reads a stage 05-masters file as supplied, without re-validation or evaluation; pending integrals are restored as ScalarIntegral.";
BareCalculationFailureSummary::usage = "BareCalculationFailureSummary[failure] summarizes a failed Bare calculation from its failure chain and the cut records carried by its failed assembly items: physical cut numbers with diagram and cut particles, the failure tags, and the remaining mathematical object. Internal realization and scheduler identities are omitted. It performs no computation.";
WriteBareOuterIntegralReport::usage = "WriteBareOuterIntegralReport[path,result] writes stage 05-masters: the declared Bare symbol as the sum of its outer integral groups and values. InputReport links the upstream integral-results report; OverviewReport links the calculation overview. The physical quantity notation comes from SourceContract Presentation.TeX.";
WriteBareOrderedExpansionResult::usage = "WriteBareOrderedExpansionResult[path,result] explicitly saves stage 06-outer; existing files are not overwritten.";
ReadBareOrderedExpansionResult::usage = "ReadBareOrderedExpansionResult[path] explicitly reads a stage 06-outer file as supplied, without re-validation or evaluation.";
WriteBareOrderedExpansionReport::usage = "WriteBareOrderedExpansionReport[path,result] writes stage 06-outer: the declared Bare symbol as the sum of its integrated outer integral groups, the declared ordered limits and the expansion tree. InputReport links the 05-masters report; OverviewReport links the calculation overview.";
CheckBareNumericalResult::usage = "CheckBareNumericalResult[assembly,expansion,point,backend] independently integrates the stage-02 sources of each stage-06 outcome with pySecDec and compares its ordered coefficients. point is an explicit exact numerical point; backend configures pySecDec. RelativeTolerance, AbsoluteTolerance and ErrorMultiplier define the agreement threshold, separately from integration accuracy. StageDirectory optionally writes 07-numerical.wxf and its report; numerical integration, reference evaluation and comparison each persist as one item. ParallelWorkers bounds simultaneous items; ItemTimeSeconds bounds each item. CheckBareNumericalResult[stage] continues a NumericalCheckStage using its completed items without reevaluation.";
WriteBareNumericalCheckResult::usage = "WriteBareNumericalCheckResult[path,result] explicitly saves stage 07-numerical without overwriting files or evaluating its items.";
ReadBareNumericalCheckResult::usage = "ReadBareNumericalCheckResult[path] explicitly reads a stage 07-numerical file without re-validation. ReadBareCalculationStages[directory] also incorporates completed items of an unfinished 07.";
WriteBareNumericalCheckReport::usage = "WriteBareNumericalCheckReport[path,result] displays stage 07 numerical comparisons, errors, tolerances, accuracy targets and unfinished items. AssemblyReport, InputReport and OverviewReport supply links to 02, 06 and the overview. It never runs an evaluator.";
WriteCalculationReport::usage = "WriteCalculationReport[path,stage,StageReports->links] writes a single-request overview from an existing graph, assembly, reduction, outer-integral or ordered-expansion stage. Each link is an Association with Title and URL. The composition of the result is displayed when the final stage is supplied. It does not read linked files or combine results from other requests.";
CalculationParameter::usage = "CalculationParameter[request, id] returns the uniquely declared scalar parameter after validating the parameter list.";
ScalarParameterExpression::usage = "ScalarParameterExpression[parameter] returns the ordinary scalar expression in a parameter declaration, or Failure for an invalid declaration.";
ValidateScalarParameter::usage = "ValidateScalarParameter[parameter] validates the structural scalar-parameter declaration and returns the parameter or Failure.";
ValidateExternalVector::usage = "ValidateExternalVector[vector] validates the structural external-vector declaration and returns the vector or Failure.";
CutMeasurePhaseSpaceFactors::usage = "CutMeasurePhaseSpaceFactors[records] extracts cut phase-space factor declarations from the authoritative per-particle cut-measure records.";
RapidityPrescriptionFor::usage = "RapidityPrescriptionFor[database, id] returns the compiled rapidity prescription identified by id, or Failure when it is unavailable.";
DeclareAlgebraSpace::usage = "DeclareAlgebraSpace[name, declaration] registers the declaration of an algebra space once and returns the reference <|SpaceName -> name|>. A different declaration under an existing name is a Failure.";
BuildIBPFamilyInventory::usage = "BuildIBPFamilyInventory[projections] classifies completed family-projection records into exact reduction-family classes with unioned targets and maps for source reconstruction. Source coefficients remain in their projections. It performs no IBP reduction or master evaluation.";


WithExecutionSession::usage = "WithExecutionSession[settings, expression] owns request kernels, reuses them across stages and releases stage contexts. Settings specify ParallelWorkers and optional ControllerThreads/WorkerThreads; Automatic keeps runtime thread settings.";

EndPackage[];
