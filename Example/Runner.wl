(* Command-line runner shared by the Examples: graph generation, assembly,
   staged calculation, resumption, the numerical integration 07 and the
   comparison 08 of one declared problem. The numerical point is supplied by
   each Example. *)

Needs["EFTrix`"];

(* Stage commands use the same declared problem and the production writers.
   A saved graph result is consumed directly; reporting never regenerates it. *)
ClearAll[ExampleParseCount,ExampleStageDirectory,
  ExampleGenerateGraphs,ExampleWriteStage,ExampleWriteOverview,
  ExampleIntegrateNumerically,ExampleCompare,RunExample];

ExampleParseCount[text_String] :=
  If[StringMatchQ[text,DigitCharacter..],FromDigits[text],Failure["NonNegativeIntegerArgumentRequired",<|"Value"->text|>]];

(* The directory is created when missing and never emptied: each stage the
   run writes replaces its old file and removes only the later stages it
   makes stale. *)
ExampleStageDirectory[exampleDirectory_String,order_Integer,path_:Automatic] := Module[{directory},
  directory=If[path===Automatic,
    FileNameJoin[{exampleDirectory,"Stages","Order"<>ToString[order]}],
    ExpandFileName[path]];
  If[DirectoryQ[directory] || StringQ[Quiet@Check[CreateDirectory[directory,CreateIntermediateDirectories->True],$Failed]],
    directory,Failure["StageDirectoryCreationFailed",<|"Directory"->directory|>]]
];

ExampleGenerateGraphs[problem_,request_,order_Integer,executables_Association] := Module[{qgrafDirectory,result},
  qgrafDirectory=CreateDirectory[];
  result=WithCleanup[
    GenerateMatrixElementGraphs[
      problem[request[order]],
      <|"Executable"->executables["QGRAF"],
        "JobDirectory"->qgrafDirectory|>],
    DeleteDirectory[qgrafDirectory,DeleteContents->True]];
  result
];

ExampleWriteStage[name_String,value_,writer_,reporter_,directory_String,links_Association] := Module[{written},
  written=writer[FileNameJoin[{directory,name<>".wxf"}],value];
  If[FailureQ[written],Return[written]];
  reporter[FileNameJoin[{directory,name<>".html"}],value,Sequence@@Normal[links]]
];

ExampleWriteOverview[value_,directory_String,links_List] :=
  WriteCalculationReport[FileNameJoin[{directory,"index.html"}],value,"StageReports"->links];

(* Stage 07 needs 02 alone; a stage 07 already in the directory is continued
   with its completed items. *)
ExampleIntegrateNumerically[directory_String,numericalPoint_,workers_Integer] := Module[{input},
  If[FileExistsQ[FileNameJoin[{directory,"07-numerical.wxf"}]],
    input=ReadBareCalculationStages[directory,"07-numerical"];
    If[FailureQ[input],Return[input]];
    input[["NumericalIntegration","Backend","Workers"]]=workers;
    Return[IntegrateBareNumerically[input,"StageDirectory"->directory,"ParallelWorkers"->Min[2,workers]]]];
  input=ReadBareIntegralAssemblyResult[FileNameJoin[{directory,"02-assembly.wxf"}]];
  If[FailureQ[input],Return[input]];
  IntegrateBareNumerically[input,numericalPoint[input],
    <|"PythonExecutable"->Environment["EFTRIX_PYSECDEC_PYTHON"],"Workers"->workers,"RelativeError"->10^-4|>,
    "StageDirectory"->directory,"ParallelWorkers"->Min[2,workers]]
];

ExampleCompare[directory_String] := Module[{analytic,numerical},
  analytic=ReadBareOrderedExpansionResult[FileNameJoin[{directory,"06-outer.wxf"}]];
  If[FailureQ[analytic],Return[analytic]];
  numerical=ReadBareNumericalResult[FileNameJoin[{directory,"07-numerical.wxf"}]];
  If[FailureQ[numerical],Return[numerical]];
  CompareBareResults[analytic,numerical,<|"PythonExecutable"->Environment["EFTRIX_PYSECDEC_PYTHON"]|>,
    "StageDirectory"->directory,"RelativeTolerance"->10^-4]
];

(* Execute only when the calling Example is the command-line script. *)
RunExample[problem_,request_,scriptFile_String,exampleDirectory_String,numericalPoint_] :=
With[{scriptPosition = FirstPosition[$CommandLine, "-script"]},
  If[! MissingQ[scriptPosition] &&
      ExpandFileName[ObjectPart[$CommandLine, FirstArgument[scriptPosition] + 1]] === ExpandFileName[scriptFile],
Module[
  {arguments,order,workers,executables,formDirectory,kiraDirectory,
   input,result,summary,execution,stageDirectory,resume,written,
   graphLinks,failure},
  arguments = Drop[$CommandLine, FirstArgument[scriptPosition] + 1];
  executables = EFTrixRuntime`$Configuration["Executables"];
  graphLinks={<|"Title"->"Graph generation","URL"->"01-graphs.html"|>};

  If[arguments=!={} && FirstArgument[arguments]==="--numerical",
    If[Length[arguments]<2 || Length[arguments]>3,
      Print["Usage: ",FileNameTake[scriptFile]," --numerical stageDirectory [workers>=1]"];Exit[64]];
    workers=If[Length[arguments]>=3,ExampleParseCount[arguments[[3]]],4];
    If[FailureQ[workers] || workers<1,Print["A positive integer worker count is required"];Exit[64]];
    stageDirectory=ExpandFileName[arguments[[2]]];
    result=ExampleIntegrateNumerically[stageDirectory,numericalPoint,workers];
    If[FailureQ[result],Print[result];Exit[1]];
    Print["Numerical integration: ",result["Summary"]];
    Exit[0]];

  If[arguments=!={} && FirstArgument[arguments]==="--compare",
    If[Length[arguments]=!=2,Print["Usage: ",FileNameTake[scriptFile]," --compare stageDirectory"];Exit[64]];
    result=ExampleCompare[ExpandFileName[arguments[[2]]]];
    If[FailureQ[result],Print[result];Exit[1]];
    Print["Numerical and analytic comparison: ",KeyDrop[result["Comparison"],"Coefficients"]];
    Exit[If[TrueQ[result["Comparison"]["Passed"]],0,1]]];

  If[arguments=!={} && FirstArgument[arguments]==="--graphs",
    If[Length[arguments]>3,Print["Usage: ",FileNameTake[scriptFile]," --graphs [order>=0] [stageDirectory]"];Exit[64]];
    order=If[Length[arguments]>=2,ExampleParseCount[ObjectPart[arguments, 2]],2];
    If[FailureQ[order],Print["A nonnegative integer loop order is required"];Exit[64]];
    stageDirectory=ExampleStageDirectory[exampleDirectory,order,
      If[Length[arguments]>=3,ObjectPart[arguments, 3],Automatic]];
    If[FailureQ[stageDirectory],Print[stageDirectory];Exit[73]];
    Print["Stage directory: ",stageDirectory];
    input=ExampleGenerateGraphs[problem,request,order,executables];
    If[FailureQ[input],Print[input];Exit[1]];
    written=ExampleWriteStage["01-graphs",input,WriteGraphGenerationResult,
      WriteGraphGenerationReport,stageDirectory,<|"OverviewReport"->"index.html"|>];
    If[FailureQ[written],Print[written];Exit[1]];
    written=SupersedeBareCalculationStages[stageDirectory,"01-graphs"];
    If[FailureQ[written],Print[written];Exit[1]];
    written=ExampleWriteOverview[input,stageDirectory,graphLinks];
    If[FailureQ[written],Print[written];Exit[1]];
    Print["Forward graphs: ",Length[ObjectPart[input, "ForwardGraphs"]],
      "  cuts: ",Length[ObjectPart[input, "CutGraphs"]]];
    Exit[0]];

  If[arguments=!={} && FirstArgument[arguments]==="--assembly",
    If[Length[arguments]<2 || Length[arguments]>4,
      Print["Usage: ",FileNameTake[scriptFile]," --assembly graphs.wxf [workers>=1] [stageDirectory]"];Exit[64]];
    input=ReadGraphGenerationResult[ExpandFileName[ObjectPart[arguments, 2]]];
    If[FailureQ[input],Print[input];Exit[1]];
    order=ObjectPart[input, "CalculationSpecification", 2, "LoopOrder"];
    workers=If[Length[arguments]>=3,ExampleParseCount[ObjectPart[arguments, 3]],4];
    If[FailureQ[workers] || workers<1,Print["A positive integer worker count is required"];Exit[64]];
    stageDirectory=ExampleStageDirectory[exampleDirectory,order,
      If[Length[arguments]>=4,ObjectPart[arguments, 4],Automatic]];
    If[FailureQ[stageDirectory],Print[stageDirectory];Exit[73]];
    Print["Stage directory: ",stageDirectory];
    formDirectory=CreateDirectory[];
    result=WithCleanup[
      BuildBareIntegrals[input,
        <||>,
        "CliffordBackend"-><|
          "Executable"->executables["FORM"],"Flavor"->"FORM",
          "JobDirectory"->formDirectory|>,"ParallelWorkers"->workers,
        "StageDirectory"->stageDirectory],
      DeleteDirectory[formDirectory,DeleteContents->True]];
    If[FailureQ[result],Print["Assembly failed: ",ObjectPart[result, 1]];Exit[1]];
    Print["Integrals: ",Length[result["Integrals"]],
      "  nonzero cuts: ",Length[result["CutContributions"]]];
    Exit[0]];

  (* A calculation continues in its own stage directory. *)
  resume=Length[arguments]>=1 && FirstArgument[arguments]==="--resume";
  If[resume,
    If[Length[arguments]<2 || Length[arguments]>3,
      Print["Usage: ",FileNameTake[scriptFile]," --resume stageDirectory [workers>=1]"];Exit[64]];
    stageDirectory=ExpandFileName[ObjectPart[arguments, 2]];
    input=ReadBareCalculationStages[stageDirectory];
    If[FailureQ[input],Print[input];Exit[1]];
    If[ExpressionForm[input]==="ExpansionStage",Print["The stage directory holds the completed ordered expansion"];Exit[0]];
    order=If[ExpressionForm[input]==="GraphStage",
      ObjectPart[input, "CalculationSpecification", 2, "LoopOrder"],input["Request"]["LoopOrder"]];
    arguments=Prepend[Drop[arguments,2],ToString[order]],
    order = If[Length[arguments] >= 1, ExampleParseCount[ObjectPart[arguments, 1]], 2]];
  workers = If[Length[arguments] >= 2, ExampleParseCount[ObjectPart[arguments, 2]], 4];
  If[Length[arguments]>3 || FailureQ[order] || FailureQ[workers] || workers<1,
    Print["Usage: ",FileNameTake[scriptFile]," [order>=0] [workers>=1] [stageDirectory]"]; Exit[64]];
  If[!resume,
    stageDirectory=ExampleStageDirectory[exampleDirectory,order,
      If[Length[arguments]>=3,ObjectPart[arguments, 3],Automatic]];
    If[FailureQ[stageDirectory],Print[stageDirectory];Exit[73]]];
  If[!resume,
  input = ExampleGenerateGraphs[problem,request,order,executables];
  If[FailureQ[input], Print[input]; Exit[1]];
  Print["Forward graphs: ", Length[ObjectPart[input, "ForwardGraphs"]],
    "  cuts: ", Length[ObjectPart[input, "CutGraphs"]]],
  Print["Resume from ",ExpressionForm[input],Sequence@@If[ExpressionForm[input]==="ReductionStage",
    {": ",Count[input["Outcomes"],o_/;MemberQ[{"Value","MasterCombination"},ObjectPart[o, 2, "Kind"]]]," completed, ",
      Count[input["Outcomes"],o_/;ObjectPart[o, 2, "Kind"]==="Remainder"]," remaining, ",
      Length[Lookup[input,"Collections",{}]]," pending shared operations"},{}]]];

  formDirectory = CreateDirectory[];
  kiraDirectory = CreateDirectory[];
  execution = <|
      "CliffordBackend" -> <|
        "Executable" -> executables["FORM"], "Flavor" -> "FORM",
        "JobDirectory" -> formDirectory|>,
      "IBPBackend" -> <|
        "Executable" -> executables["Kira"],
        "FermatExecutable" -> executables["Fermat"],
        "JobDirectory" -> kiraDirectory, "Parallel" -> 1|>|>;
  (* The staged runner persists its input before the first queue starts workers. *)
  result = WithCleanup[
    CalculateBareMatrixElement[input,
      KeyTake[execution, {"IBPBackend"}],
      "CliffordBackend" -> execution["CliffordBackend"],
      "StageDirectory" -> stageDirectory, "ParallelWorkers" -> workers],
    DeleteDirectory[formDirectory, DeleteContents -> True];
    DeleteDirectory[kiraDirectory, DeleteContents -> True]];

  Print["Stage directory: ", stageDirectory];
  If[FailureQ[result],
    If[ObjectPart[result, 1] === "StageReportsIncomplete",
      Scan[Print["Report failure: ", #["Stage"], "  ", InputForm[#["Cause"]]] &, ObjectPart[result, 2, "ReportFailures"]];
      If[!FailureQ[ObjectPart[result, 2, "Result"]], Exit[1]]];
    failure = If[ObjectPart[result, 1] === "StageReportsIncomplete", ObjectPart[result, 2, "Result"], result];
    Print["Failure: ", ObjectPart[failure, 1]];
    Which[
      ObjectPart[failure, 1] === "BareItemsFailed",
        Scan[Print["  ", #["Stage"], "  ", #["IntegralLabel"], "  ", #["Kind"],
          If[KeyExistsQ[#, "Item"], " " <> ToString[#["Collection"]] <> "." <> ToString[#["Item"]], ""], "  ", #["Method"], ": ",
          #["Failure"], "  (", #["File"], ")"] &, ObjectPart[failure, 2, "Failures"]],
      ExpressionForm[input] === "GraphStage",
        summary = BareCalculationFailureSummary[failure, input] /.
          (KeyValuePattern[{"SpaceName" -> name_}]?(RecordQ["AlgebraSpace"])) :> name;
        Print["Failure chain: ", summary["Chain"]];
        Scan[Print["Cut item ", #["CutIndex"], " (forward graph ", #["ForwardGraphNumber"], ", cut ", #["CutNumber"], "): ",
          InputForm[#["CutParticles"]]] &, summary["Cuts"]];
        Print["Innermost: ", summary["Innermost"]];
        Print["Innermost data: ", Short[InputForm[summary["InnermostData"]], 30]],
      True,
        Print[Short[InputForm[failure], 30]]];
    Exit[1],
    Print[ExpressionForm[result]];
    If[ExpressionForm[result]==="ReductionStage",
      Print["IBP master combinations: ",Length[result["Outcomes"]],
        "  Remaining integrals: ",Count[result["Outcomes"],o_/;ObjectPart[o, 2, "Kind"]==="Remainder"]];
      summary=result["MasterCatalog"];
      Print["Master catalog by loop count: ",
        GroupBy[summary["Families"],Length[ObjectPart[#["Problem"], 2, "LoopMomenta"]]&,
          <|"Families"->Length[#],"NetMasterEntries"->Total[Length/@Lookup[#,"Masters"]]|>&]],
      Print["Integrated outer integral groups: ",Count[result["Outcomes"],o_/;ObjectPart[o, 2, "Kind"]==="Value"],
        "  ordered expansion: ",FileNameJoin[{stageDirectory,"06-outer.wxf"}]]]
  ]
]
  ]
];
