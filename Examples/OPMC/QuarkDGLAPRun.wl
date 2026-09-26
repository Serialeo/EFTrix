(* Run entry for the OPMC quark DGLAP Bare calculation:

     Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAPRun.wl [order] [workers]

   Generate the graph stage from the current declaration for this run and
   pass it in memory to the calculation. External tools come from the runtime
   configuration and use job directories owned and removed by this run. *)
Get[FileNameJoin[{DirectoryName[$InputFileName], "QuarkDGLAPCalculation.wl"}]];

Module[
  {arguments, order, workers, executables, qgrafDirectory, formDirectory, kiraDirectory, analyticDirectory,
   graphs, result, summary},
  arguments = Drop[$CommandLine,
    FirstPosition[$CommandLine, "-script", {Length[$CommandLine] - 1}][[1]] + 1];
  order = If[Length[arguments] >= 1, ToExpression[arguments[[1]]], 2];
  workers = If[Length[arguments] >= 2, ToExpression[arguments[[2]]], 4];
  If[! IntegerQ[order] || order < 0 || ! IntegerQ[workers] || workers < 1,
    Print["Usage: QuarkDGLAPRun.wl [order>=0] [workers>=1]"]; Exit[64]];
  executables = EFTrixRuntime`$Configuration["Executables"];
  qgrafDirectory = CreateDirectory[];
  graphs = WithCleanup[
    GenerateMatrixElementGraphs[
      OPMCQuarkDGLAPProblem[OPMCQuarkDGLAPRequest[order]],
      QGRAFBackend["4.0", <|"Executable" -> executables["QGRAF"],
        "JobDirectory" -> qgrafDirectory|>]],
    DeleteDirectory[qgrafDirectory, DeleteContents -> True]];
  If[FailureQ[graphs], Print[graphs]; Exit[1]];
  Print["Forward graphs: ", Length[graphs[[1, "ForwardGraphs"]]],
    "  cuts: ", Length[graphs[[1, "CutGraphs"]]]];

  formDirectory = CreateDirectory[];
  kiraDirectory = CreateDirectory[];
  analyticDirectory = CreateDirectory[];
  result = WithCleanup[
    OPMCQuarkDGLAPCalculation[graphs, <|
      "CliffordBackend" -> FORMBackend["5.0.2", <|
        "Executable" -> executables["FORM"], "Flavor" -> "FORM",
        "JobDirectory" -> formDirectory|>],
      "IBPBackend" -> KiraBackend["3.1", <|
        "Executable" -> executables["Kira"],
        "FermatExecutable" -> executables["Fermat"],
        "JobDirectory" -> kiraDirectory, "Parallel" -> workers,
        "FireFlyRevision" -> "kira-3.1-subproject"|>],
      "AnalyticBackend" -> WolframAnalyticBackend[ToString[$VersionNumber, InputForm], <|
        "Packages" -> KeyTake[EFTrixRuntime`$Configuration["WolframPackages"],
          {"FeynCalc", "HYPERDIRE", "SpecialFunctions"}],
        "WolframKernel" -> executables["WolframKernel"],
        "JobDirectory" -> analyticDirectory|>],
      "ParallelWorkers" -> workers|>],
    DeleteDirectory[formDirectory, DeleteContents -> True];
    DeleteDirectory[kiraDirectory, DeleteContents -> True];
    DeleteDirectory[analyticDirectory, DeleteContents -> True]];

  If[FailureQ[result],
    summary = BareCalculationFailureSummary[result, graphs] /.
      IRAlgebraSpace[name_, _] :> name;
    Print["Failure chain: ", summary["Chain"]];
    Scan[Print["Cut ", #["CutIndex"], " (QGRAF diagram ", #["QGRAFDiagramNumber"], "): ",
      InputForm[#["CutParticles"]]] &, summary["Cuts"]];
    Print["Innermost: ", summary["Innermost"]];
    Print["Innermost data: ", Short[InputForm[summary["InnermostData"]], 30]];
    Exit[1],
    Print[Head[result]];
    Print[Short[result /. IRAlgebraSpace[name_, _] :> name, 60]]
  ]
];
