(* Run entry for the OPMC quark DGLAP Bare calculation:

     Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAPRun.wl [order] [workers] [stageDirectory]
     Runtime/eftrix-kernel -script Examples/OPMC/QuarkDGLAPRun.wl --resume reduction.wxf [workers] [stageDirectory]

   Generate the graph stage from the current declaration for this run and
   pass it in memory to the calculation. Every stage is computed in turn and
   saved as WXF with its HTML report in stageDirectory, by default a new
   Examples/OPMC/Stages/Order<order>/<time> directory of this run. External tools come from the runtime
   configuration and use job directories owned and removed by this run. *)
Get[FileNameJoin[{DirectoryName[$InputFileName], "QuarkDGLAPCalculation.wl"}]];

Module[
  {arguments, order, workers, executables, qgrafDirectory, formDirectory, kiraDirectory, analyticDirectory,
   input, result, summary, stageDirectory,resume,logDirectory},
  arguments = Drop[$CommandLine,
    FirstPosition[$CommandLine, "-script", {Length[$CommandLine] - 1}][[1]] + 1];
  resume=Length[arguments]>=1 && First[arguments]==="--resume";
  If[resume,
    If[Length[arguments]<2,Print["--resume requires a reduction WXF path"];Exit[64]];
    input=ReadBareIntegralReductionResult[ExpandFileName[arguments[[2]]]];
    If[FailureQ[input],Print[input];Exit[1]];
    order=input[[1,"Request","LoopOrder"]];
    arguments=Prepend[Drop[arguments,2],ToString[order]],
    order = If[Length[arguments] >= 1, ToExpression[arguments[[1]]], 2]];
  workers = If[Length[arguments] >= 2, ToExpression[arguments[[2]]], 4];
  stageDirectory = If[Length[arguments] >= 3, ExpandFileName[arguments[[3]]],
    FileNameJoin[{DirectoryName[$InputFileName], "Stages", "Order" <> ToString[order],
      DateString[{"Year", "-", "Month", "-", "Day", "T", "Hour", "Minute", "Second"}]}]];
  If[! IntegerQ[order] || order < 0 || ! IntegerQ[workers] || workers < 1,
    Print["Usage: QuarkDGLAPRun.wl [order>=0] [workers>=1] [stageDirectory]"]; Exit[64]];
  If[! DirectoryQ[stageDirectory] &&
      ! StringQ[CreateDirectory[stageDirectory, CreateIntermediateDirectories -> True]],
    Print["Cannot create stage directory ", stageDirectory]; Exit[73]];
  logDirectory=FileNameJoin[{stageDirectory,"Logs"}];
  If[!DirectoryQ[logDirectory],CreateDirectory[logDirectory]];
  Print["Master logs: ",logDirectory];
  executables = EFTrixRuntime`$Configuration["Executables"];
  If[!resume,
  qgrafDirectory = CreateDirectory[];
  input = WithCleanup[
    GenerateMatrixElementGraphs[
      OPMCQuarkDGLAPProblem[OPMCQuarkDGLAPRequest[order]],
      QGRAFBackend["4.0", <|"Executable" -> executables["QGRAF"],
        "JobDirectory" -> qgrafDirectory|>]],
    DeleteDirectory[qgrafDirectory, DeleteContents -> True]];
  If[FailureQ[input], Print[input]; Exit[1]];
  Print["Forward graphs: ", Length[input[[1, "ForwardGraphs"]]],
    "  cuts: ", Length[input[[1, "CutGraphs"]]]],
  Print["Resume reduction: ",Count[input[[1,"Outcomes"]],o_/;o[[2,"Kind"]]==="Value"],
    " completed, ",Count[input[[1,"Outcomes"]],o_/;o[[2,"Kind"]]==="Remainder"]," remaining"]];

  formDirectory = CreateDirectory[];
  kiraDirectory = CreateDirectory[];
  analyticDirectory = CreateDirectory[];
  result = WithCleanup[
    OPMCQuarkDGLAPCalculation[input, Join[<|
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
          {"FeynCalc", "HYPERDIRE", "SpecialFunctions", "FeynGKZ", "MBConicHulls",
            "HPL", "HypExp", "PolyLogTools"}],
        "WolframKernel" -> executables["WolframKernel"],
        "JobDirectory" -> analyticDirectory,"LogDirectory"->logDirectory|>],
      "ParallelWorkers" -> workers|>,
      <|"StageDirectory" -> stageDirectory|>]],
    DeleteDirectory[formDirectory, DeleteContents -> True];
    DeleteDirectory[kiraDirectory, DeleteContents -> True];
    DeleteDirectory[analyticDirectory, DeleteContents -> True]];

  Print["Stage directory: ", stageDirectory];
  If[FailureQ[result],
    Print["Failure: ", result[[1]]];
    If[resume,Print[InputForm[result]],
    summary = BareCalculationFailureSummary[result, input] /.
      IRAlgebraSpace[name_, _] :> name;
    Print["Failure chain: ", summary["Chain"]];
    Scan[Print["Cut ", #["CutIndex"], " (QGRAF diagram ", #["QGRAFDiagramNumber"], "): ",
      InputForm[#["CutParticles"]]] &, summary["Cuts"]];
    Print["Innermost: ", summary["Innermost"]];
    Print["Innermost data: ", Short[InputForm[summary["InnermostData"]], 30]]];
    Exit[1],
    Print[Head[result]];
    Print[Short[result /. IRAlgebraSpace[name_, _] :> name, 60]]
  ]
];
