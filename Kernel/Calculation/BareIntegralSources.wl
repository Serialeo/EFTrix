(* Complete current-source enumeration and assembly, with no integration
   policy. A model supplies the operator, cut rules, prescription and support.
   The returned tasks are unevaluated mathematics, not a completed result. *)
ClearAll[BuildBareIntegralTasks];
Options[BuildBareIntegralTasks] = {"CliffordBackend" -> None};

BuildBareIntegralTasks[declaration_Association, qgraf_QGRAFBackend, OptionsPattern[]] :=
 Catch[Module[
  {required, check, request, problem, job, records, graphs, cuts,
   routing, measurement, kinematics, bare, onShell, sources,
   tasks = {}, coverage = {}},
  required = {"Model", "SourceContract", "Request", "Measurement",
    "CutStateKinematics", "CutScheme"};
  If[Sort[Keys[declaration]] =!= Sort[required],
    Return[Failure["CompletePhysicalDeclarationRequired", <|"RequiredKeys" -> required|>], Module]];
  check[value_, stage_] := If[! FreeQ[value, _Failure | $Failed | $Aborted],
    Throw[Failure["BareSourceConstructionFailed", <|"Stage" -> stage,
      "Cause" -> value, "CompletedCuts" -> coverage|>], bareSourceConstructionTag], value];
  request = declaration["Request"];
  If[! MatchQ[request, CalculationRequest[_, _Association]] ||
      Lookup[request[[2]], "TargetStage", None] =!= "Bare" ||
      Lookup[request[[2]], "Renormalization", None] =!= None,
    Return[Failure["BareRequestWithoutCountertermsRequired", <||>], Module]];

  problem = check[CompileSCETProblem[declaration["Model"],
    declaration["SourceContract"], request], "Compile"];
  job = check[CompileQGRAF36Job[problem[[1]], problem, qgraf], "GraphJob"];
  check[RunQGRAF36[job], "GraphExecution"];
  records = check[ParseQGRAF36Output[job], "GraphParsingAndCommunicationCleanup"];
  graphs = MapIndexed[
    check[BuildForwardGraphIRFromQGRAF[{problem[[1]], First[#2]}, problem, #1],
      "ForwardGraph"] &, records];
  cuts = check[Flatten[BuildCutGraphRecords[problem, #, declaration["CutScheme"]] & /@ graphs, 1],
    "PhysicalCuts"];

  Do[
    routing = check[RouteCutGraphMomenta[cut, declaration["SourceContract"]], "MomentumRouting"];
    measurement = check[CompileMeasurement[declaration["Measurement"], cut, routing], "Measurement"];
    kinematics = check[CompileCutStateKinematics[declaration["CutStateKinematics"], cut, routing],
      "CutKinematics"];
    (* The public assembler verifies the complete mixed-radix realization
       coverage. No integration success is inferred from its list length. *)
    bare = check[AssembleBareIntegrand[cut[[1]], problem, cut, routing, measurement, kinematics,
      "CliffordBackend" -> OptionValue["CliffordBackend"]], "BareAssembly"];
    onShell = check[Map[
      ReduceCutPhaseSpace[check[ApplyCutPhaseSpaceRegulator[#, problem], "CutPrescription"]] &,
      bare], "OnShellPhaseSpace"];
    sources = check[BuildIntegralTaskIR[onShell, problem], "CompleteIntegralTasks"];
    tasks = Join[tasks, sources];
    AppendTo[coverage, <|"CutGraphID" -> cut[[1]], "RealizationCount" -> Length[bare],
      "IntegralTaskIDs" -> (First /@ sources)|>],
    {cut, cuts}];
  If[Lookup[coverage, "CutGraphID", {}] =!= (First /@ cuts) ||
      ! DuplicateFreeQ[First /@ tasks],
    Return[Failure["BareSourceCollectionCoverageMismatch", <||>], Module]];
  <|"CompiledProblem" -> problem, "ForwardGraphs" -> graphs, "CutGraphs" -> cuts,
    "AssemblyCoverage" -> coverage, "IntegralTasks" -> tasks|>
 ], bareSourceConstructionTag];
BuildBareIntegralTasks[___] := Failure["PhysicalDeclarationAndExplicitGraphBackendRequired", <||>];
