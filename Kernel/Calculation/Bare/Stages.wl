(* Staged Bare calculation into an explicitly supplied directory. Every stage
   is computed once from the previous in-memory stage, then saved with its
   report. An explicitly supplied reduction resumes work for its declared
   target, retaining completed results. No stage is read back automatically. Reduction
   rounds continue while some mathematical module still acts on a remaining
   integral; a remainder that no module admits is returned as it is. *)
ClearAll[bareCalculateStages];

bareCalculateStages[input:(_GraphGenerationResult|_BareIntegralReductionResult),context_Association,directory_String,
    workers_,clifford_] := Module[
  {reports={},failures={},written,assembly,families,reduction,round=1,remainders,completed=0,inputRemainders={},
   final,name,previous,overview="index.html",result,titles,stageWrite,latest=None,writeOverview,failWithOverview,goal},
  If[!DirectoryQ[directory],Return[Failure["ExistingStageDirectoryRequired",<|"Directory"->directory|>]]];
  goal=If[Head[input]===GraphGenerationResult,
    input[[1,"Problem",2,"CalculationSpecification",2,"Goal"]],input[[1,"Request","Goal"]]];
  titles=<|"01-graphs.html"->"Generated diagrams","02-assembly.html"->"Integral assembly",
    "03-families.html"->"Integral families","05-bare.html"->"Bare matrix element"|>;
  writeOverview[value_] := WriteCalculationReport[FileNameJoin[{directory,overview}],value,
    "StageReports"->Map[<|"Title"->Lookup[titles,#,"Integral reduction, round "<>
      StringDelete[FileBaseName[#],"04-reduction-"]],"URL"->#|>&,reports]];
  failWithOverview[cause_] := Module[{index},
    If[latest=!=None,
      index=writeOverview[latest];
      If[FailureQ[index],AppendTo[failures,<|"Stage"->"index","Cause"->index|>]]];
    If[failures==={},cause,Failure["StageReportsIncomplete",<|
      "Result"->cause,"ReportFailures"->failures|>]]];
  (* The data file is the stage; a report that cannot be written is recorded
     and returned with the result, without stopping the calculation. *)
  stageWrite[stage_String,value_,writer_,reporter_,links_Association] := Module[{data,report},
    data=writer[FileNameJoin[{directory,stage<>".wxf"}],value];
    If[FailureQ[data],Return[data,Module]];
    latest=value;
    report=reporter[FileNameJoin[{directory,stage<>".html"}],value,Sequence@@Normal[links]];
    If[FailureQ[report],AppendTo[failures,<|"Stage"->stage,"Cause"->report|>],
      AppendTo[reports,stage<>".html"]];
    data];
  If[Head[input]===GraphGenerationResult,
  written=stageWrite["01-graphs",input,WriteGraphGenerationResult,
    WriteGraphGenerationReport,<|"OverviewReport"->overview|>];
  If[FailureQ[written],Return[failWithOverview[written]]];
  assembly=BuildBareIntegralSources[input,context,"CliffordBackend"->clifford,"ParallelWorkers"->workers];
  If[FailureQ[assembly],Return[failWithOverview[assembly]]];
  written=stageWrite["02-assembly",assembly,WriteBareIntegralAssemblyResult,
    WriteBareIntegralAssemblyReport,<|"InputReport"->"01-graphs.html","OverviewReport"->overview|>];
  If[FailureQ[written],Return[failWithOverview[written]]];
  families=ProjectBareIntegralFamilies[assembly,"ParallelWorkers"->workers];
  If[FailureQ[families],Return[failWithOverview[families]]];
  written=stageWrite["03-families",families,WriteBareIntegralFamilyInventoryResult,
    WriteBareIntegralFamilyInventoryReport,<|"InputReport"->"02-assembly.html","OverviewReport"->overview|>];
  If[FailureQ[written],Return[failWithOverview[written]]];
  reduction=ReduceBareIntegralCollection[families,"ParallelWorkers"->workers];
  previous="03-families.html",
  written=stageWrite["04-reduction-0",input,WriteBareIntegralReductionResult,
    WriteBareIntegralReductionReport,<|"OverviewReport"->overview|>];
  If[FailureQ[written],Return[failWithOverview[written]]];
  previous="04-reduction-0.html";
  reduction=ReduceBareIntegralCollection[input,"ParallelWorkers"->workers,"Execution"->context]];
  While[True,
    If[FailureQ[reduction],Return[failWithOverview[reduction]]];
    remainders=Select[reduction[[1,"Outcomes"]],#[[2,"Kind"]]==="Remainder" ||
      (goal==="AnalyticValue" && #[[2,"Kind"]]==="MasterCombination")&];
    If[goal==="IBPMasterCombination" && remainders==={},
      reduction=bareCompleteMasterReduction[reduction]];
    name="04-reduction-"<>ToString[round];
    written=stageWrite[name,reduction,WriteBareIntegralReductionResult,
      WriteBareIntegralReductionReport,<|"InputReport"->previous,"OverviewReport"->overview|>];
    If[FailureQ[written],Return[failWithOverview[written]]];
    If[remainders==={} || AllTrue[remainders,#[[1]]===None&],Break[]];
    (* The methods are deterministic functions of the remaining mathematics. A
       round that returns exactly its own input remainders and no new value
       has nothing left to act on; its remainders are returned as they are. *)
    If[round>1 && Count[reduction[[1,"Outcomes"]],o_/;o[[2,"Kind"]]==="Value"]===completed &&
        (If[#[[2,"Kind"]]==="MasterCombination",#[[2,"Combination"]],#[[2,"Integral"]]]&/@remainders)===inputRemainders,Break[]];
    completed=Count[reduction[[1,"Outcomes"]],o_/;o[[2,"Kind"]]==="Value"];
    inputRemainders=If[#[[2,"Kind"]]==="MasterCombination",#[[2,"Combination"]],#[[2,"Integral"]]]&/@remainders;
    previous=name<>".html";
    reduction=ReduceBareIntegralCollection[reduction,"ParallelWorkers"->workers,
      "Execution"->KeyTake[context,{"IBPBackend","AnalyticBackend"}]];round++];
  final=If[goal==="IBPMasterCombination",
    If[remainders==={},reduction,None],
    If[AllTrue[reduction[[1,"Outcomes"]],#[[2,"Kind"]]==="Value"&],AssembleBareMatrixElementResult[reduction],None]];
  If[FailureQ[final],Return[failWithOverview[final]]];
  If[Head[final]===BareMatrixElementResult,
    previous=name<>".html";
    written=stageWrite["05-bare",final,WriteBareMatrixElementResult,
      WriteBareMatrixElementReport,<|"InputReport"->previous,"OverviewReport"->overview|>];
    If[FailureQ[written],Return[failWithOverview[written]]]];
  written=writeOverview[If[final===None,reduction,final]];
  If[FailureQ[written],AppendTo[failures,<|"Stage"->"index","Cause"->written|>]];
  result=If[final===None,
    Failure["BareIntegralRemaindersIncomplete",<|"StageDirectory"->directory,
      "ReductionStage"->FileNameJoin[{directory,name<>".wxf"}],
      "RemainingIntegrals"->Length[remainders]|>],
    If[goal==="IBPMasterCombination",final,final[[1,"MatrixElement"]]]];
  If[failures==={},result,Failure["StageReportsIncomplete",<|"Result"->result,"ReportFailures"->failures|>]]
];
