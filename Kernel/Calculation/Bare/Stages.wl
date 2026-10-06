(* Staged Bare calculation into an explicitly supplied directory, which holds
   only the products of this invocation. Every stage is computed once from
   the previous in-memory stage, then saved with its report. A supplied stage
   result continues its unfinished work with completed results retained. An
   analytic value is computed in consecutive stages, each acting only on the
   outcomes waiting for it: 04-reduction-k reduces source integrals,
   05-masters evaluates the masters, 06-outer-k performs the outer
   integrations, 07-bare assembles the values.
   02-assembly, 03-families and every reduction round execute independent items: each
   completed item writes its own new result at once to the round's -items
   directory, which is removed when the stage file containing it is written;
   a family stage continues from an assembly stage carrying those items.
   Recorded collection item results of a supplied stage are offered to every
   round by identity; the stage files of this invocation carry those not yet
   used. A failed item,
   including one that exhausts the
   item time, keeps its input; its failure is written to failures/ and
   returned, and the other items go on. Within this invocation an item is not
   executed again once it has failed or a round has left it unchanged, so a
   stage ends when none of its items is waiting. Item events go to log/. *)
ClearAll[bareCalculateStages,bareStageTitle,bareStageLabels,bareStageLogBackend,bareStagePayload,
  bareStageRemoveDirectory];

bareStageTitle[file_String] := Which[
  StringStartsQ[file,"04-reduction-"],"Integral reduction, round "<>StringDelete[FileBaseName[file],"04-reduction-"],
  StringStartsQ[file,"06-outer-"],"Outer integrals, round "<>StringDelete[FileBaseName[file],"06-outer-"],
  True,Lookup[<|"01-graphs.html"->"Generated diagrams","02-assembly.html"->"Integral assembly",
    "03-families.html"->"Integral families","05-masters.html"->"Master integrals",
    "07-bare.html"->"Bare matrix element"|>,file]];

(* Source integral ID -> I_k, the numbering of the stage reports; an
   assembly stage numbers its integral tasks in the same order. *)
bareStageLabels[result_] := With[{ids=If[KeyExistsQ[result[[1]],"SourceBindings"],
    integralSourceIDs[result[[1,"SourceBindings"]]],First/@result[[1,"IntegralTasks"]]]},
  AssociationThread[ids,Range[Length[ids]]]];

(* The analytic backend logs its process events beside the item events of
   this invocation unless it declares its own log directory. *)
bareStageLogBackend[context_Association,directory_String] := With[{backend=Lookup[context,"AnalyticBackend",None]},
  If[MatchQ[backend,WolframAnalyticBackend[_String,_Association]] && !KeyExistsQ[backend[[2]],"LogDirectory"],
    Append[context,"AnalyticBackend"->WolframAnalyticBackend[backend[[1]],Append[backend[[2]],"LogDirectory"->directory]]],
    context]];

(* Association field order, the two exact Appell representations and the
   names of generated symbols do not constitute a new mathematical remainder.
   The held function key does not reevaluate completed analytic functions
   while detecting stalled rounds. *)
bareStagePayload[outcome_IntegralReductionOutcome] := With[
  {payload=outcome[[2,If[outcome[[2,"Kind"]]==="MasterCombination","Combination","Integral"]]]},
  With[{ordered=If[AssociationQ[payload],KeySort[payload],payload]},
    executionCanonicalForm[analyticFunctionKey[HoldComplete[ordered]]]]];

bareStageRemoveDirectory[directory_String] := (
  If[DirectoryQ[directory],Quiet@Check[DeleteDirectory[directory,DeleteContents->True],Null]];
  If[DirectoryQ[directory],Failure["StageDirectoryCleanupFailed",<|"Directory"->directory|>],Null]);

bareCalculateStages[input:(_GraphGenerationResult|_BareIntegralAssemblyResult|_BareIntegralFamilyInventoryResult|
    _BareIntegralReductionResult),supplied_Association,directory_String,workers_,clifford_,itemSeconds_:Infinity,
    stopAfter_:All] := Module[
  {reports={},failures={},itemFailures={},exclude={},openItems={},labels=<||>,written,assembly,families,reduction,
   round,remainders,inputRemainders={},final,name=None,previous=None,overview="index.html",result,stageWrite,
   reductionStage,latest=None,writeOverview,failWithOverview,goal,context,execution,roundContext,roundRun,
   waiting,pendingCollections,waitingQ,settle,runStage,outerStage,logDirectory,failureDirectory,actionable,offered,
   withOffered,assemblyItems},
  If[!DirectoryQ[directory],Return[Failure["ExistingStageDirectoryRequired",<|"Directory"->directory|>]]];
  If[!IntegerQ[workers] || workers<1,Return[Failure["PositiveParallelWorkerCountRequired",<|"ParallelWorkers"->workers|>]]];
  If[!(itemSeconds===Infinity || (NumberQ[itemSeconds] && itemSeconds>0)),
    Return[Failure["PositiveItemTimeRequired",<|"ItemTimeSeconds"->itemSeconds|>]]];
  logDirectory=FileNameJoin[{directory,"log"}];failureDirectory=FileNameJoin[{directory,"failures"}];
  If[!DirectoryQ[logDirectory] && !StringQ[Quiet@Check[CreateDirectory[logDirectory],$Failed]],
    Return[Failure["StageDirectoryCreationFailed",<|"Directory"->logDirectory|>]]];
  context=bareStageLogBackend[supplied,logDirectory];
  execution=KeyTake[context,{"IBPBackend","AnalyticBackend"}];
  goal=If[Head[input]===GraphGenerationResult,
    input[[1,"Problem",2,"CalculationSpecification",2,"Goal"]],input[[1,"Request","Goal"]]];
  offered=If[Head[input]===GraphGenerationResult,<||>,Lookup[input[[1]],"ItemResults",<||>]];
  withOffered[value_] := If[offered===<||> || !MatchQ[value,(BareIntegralAssemblyResult|
      BareIntegralFamilyInventoryResult|BareIntegralReductionResult)[_Association]],value,
    Head[value][Append[value[[1]],"ItemResults"->offered]]];
  roundContext[value_] := bareExecutionContext[value[[1,"IntegrationContext"]],execution];
  writeOverview[value_] := WriteCalculationReport[FileNameJoin[{directory,overview}],value,
    "StageReports"->Map[<|"Title"->bareStageTitle[#],"URL"->#|>&,reports]];
  failWithOverview[cause_] := Module[{index},
    If[latest=!=None,
      index=writeOverview[latest];
      If[FailureQ[index],AppendTo[failures,<|"Stage"->"index","Cause"->index|>]]];
    If[failures==={},cause,Failure["StageReportsIncomplete",<|
      "Result"->cause,"ReportFailures"->failures|>]]];
  (* The data file is the stage; a report that cannot be written is recorded
     and returned with the result, without stopping the calculation. A
     written stage contains the items of every open round. *)
  stageWrite[stage_String,value_,writer_,reporter_,links_Association] := Module[{data,report,removed},
    data=writer[FileNameJoin[{directory,stage<>".wxf"}],withOffered[value]];
    If[FailureQ[data],Return[data,Module]];
    removed=SelectFirst[bareStageRemoveDirectory/@openItems,FailureQ,Null];
    If[FailureQ[removed],Return[removed,Module]];
    openItems={};latest=value;
    report=reporter[FileNameJoin[{directory,stage<>".html"}],value,Sequence@@Normal[links]];
    If[FailureQ[report],AppendTo[failures,<|"Stage"->stage,"Cause"->report|>],
      AppendTo[reports,stage<>".html"]];
    data];
  (* The JSON summary of a reduction stage, like its report, does not stop
     the calculation. *)
  reductionStage[stage_String,value_] := Module[{data,summary},
    data=stageWrite[stage,value,WriteBareIntegralReductionResult,WriteBareIntegralReductionReport,
      <|"InputReport"->previous,"OverviewReport"->overview,
        "Title"->StringReplace[bareStageTitle[stage<>".html"],", round "~~__->""]|>];
    If[FailureQ[data],Return[data,Module]];
    summary=writeStageSummary[FileNameJoin[{directory,stage<>"-summary.json"}],value,stage,itemFailures];
    If[FailureQ[summary],AppendTo[failures,<|"Stage"->stage<>"-summary","Cause"->summary|>]];
    name=stage;previous=stage<>".html";data];
  (* One round with item records, item events and isolated item failures. *)
  roundRun[roundName_String,value_,stage_] := Module[{items=FileNameJoin[{directory,roundName<>"-items"}],out},
    If[!StringQ[Quiet@Check[CreateDirectory[items],$Failed]],
      Return[Failure["StageDirectoryCreationFailed",<|"Directory"->items|>],Module]];
    AppendTo[openItems,items];
    out=Block[{$integralItemRecorder=bareStageItemRecorder[items,failureDirectory,labels,roundName,
        Replace[stage,All->"Reduction"]],$executionLogContext=Join[$executionLogContext,<|"Round"->roundName|>]},
      bareReduceRound[value,workers,roundContext[value],stage,<|"Exclude"->exclude,"ItemTimeSeconds"->itemSeconds,
        "ItemResults"->offered|>]];
    If[FailureQ[out],Return[out,Module]];
    offered=KeyDrop[offered,out["Used"]];
    itemFailures=Join[itemFailures,MapIndexed[<|"Stage"->roundName,
      "Sources"->bareStageItemLabel[labels,#1["Sources"]],
      "Integrals"->Sort@DeleteDuplicates@Lookup[labels,integralSourceIDs[#1["Sources"]],0],"Kind"->#1["Kind"],
      "Method"->Replace[#1["Method"],Except[_String]->"None"],
      "Failure"->integralExecutionFailureTags[#1["Failure"]],
      "File"->FileNameJoin[{failureDirectory,roundName<>"-"<>ToString[First[#2]]<>".wxf"}]|>&,out["Failures"]]];
    exclude=Union[exclude,integralSourceIDs[Lookup[Select[out["Failures"],#["Kind"]=!="CollectionItem"&],"Sources",{}]]];
    out["Result"]];
  waitingQ[sources_List] := !IntersectingQ[integralSourceIDs[sources],exclude];
  waiting[value_,stage_] := Select[value[[1,"Outcomes"]],bareOutcomeStage[#]===stage && waitingQ[#[[2,"Sources"]]]&];
  pendingCollections[value_,stage_] := Select[Lookup[value[[1]],"Collections",{}],
    (stage===All || #["Stage"]===stage) && !IntersectingQ[bareCollectionSourceIDs[#],exclude]&];
  (* Methods are deterministic functions of the remaining mathematics: an
     outcome a round left unchanged is not executed again in this invocation. *)
  settle[old_,new_,stage_] := Module[{before,after,progress,completed},
    progress=Lookup[old[[1]],"ReductionProgress",<||>];
    completed=If[KeyExistsQ[progress,"Stage"] && (stage===All || progress["Stage"]===stage),
      progress["CompletedSources"],{}];
    before=Association[(Sort[Lookup[#[[2,"Sources"]],"ID"]]->bareStagePayload[#])&/@
      Select[If[stage===All,Select[old[[1,"Outcomes"]],#[[2,"Kind"]]==="Remainder" && waitingQ[#[[2,"Sources"]]]&],
        waiting[old,stage]],!IntersectingQ[integralSourceIDs[#[[2,"Sources"]]],completed]&]];
    after=Association[(Sort[Lookup[#[[2,"Sources"]],"ID"]]->bareStagePayload[#])&/@
      Select[new[[1,"Outcomes"]],#[[2,"Kind"]]=!="Value"&]];
    exclude=Union[exclude,Flatten[Select[Keys[before],KeyExistsQ[after,#] && after[#]===before[#]&],1]]];
  runStage[stage_,roundName_,writeRound_] := Module[{k=0,next},
    While[waiting[reduction,stage]=!={} || pendingCollections[reduction,stage]=!={},
      k++;next=roundRun[roundName[k],reduction,stage];
      If[FailureQ[next],Return[next,Module]];
      settle[reduction,next,stage];reduction=next;
      If[writeRound=!=None,written=writeRound[k];If[FailureQ[written],Return[written,Module]]]];
    k];
  (* The outer integration runs group by group: the rounds of one group
     continue until its complete analytic expression is reached or no round
     changes it; that expression is simplified and written as a stage before
     the next group starts. Groups are ordered by their first integral. *)
  outerStage[] := Module[{groups,k=0,first,others,kept,next,all},
    groups=bareOuterGroups[reduction,workers,roundContext[reduction],exclude];
    If[FailureQ[groups],Return[groups,Module]];
    groups=SortBy[groups,Min[Lookup[labels,#,0]]&];
    all=Flatten[groups,1];
    Do[
      others=Complement[all,group];kept=exclude;exclude=Union[exclude,others];first=k;
      While[waiting[reduction,"Outer"]=!={} || pendingCollections[reduction,"Outer"]=!={},
        k++;next=roundRun["06-outer-"<>ToString[k],reduction,"Outer"];
        If[FailureQ[next],exclude=Union[kept,Complement[exclude,others]];Return[next,Module]];
        settle[reduction,next,"Outer"];reduction=next];
      exclude=Union[kept,Complement[exclude,others]];
      reduction=bareSimplifyValues[reduction,group];
      If[k>first,written=reductionStage["06-outer-"<>ToString[k],reduction];
        If[FailureQ[written],Return[written,Module]]],
      {group,groups}];
    k];
  Block[{$executionLogDirectory=logDirectory},
  families=Switch[Head[input],
    GraphGenerationResult,
      written=stageWrite["01-graphs",GraphGenerationResult[KeyDrop[input[[1]],"AssemblyProgress"]],WriteGraphGenerationResult,
        WriteGraphGenerationReport,<|"OverviewReport"->overview|>];
      If[FailureQ[written],Return[failWithOverview[written]]];
      assemblyItems=FileNameJoin[{directory,"02-assembly-items"}];
      If[!StringQ[Quiet@Check[CreateDirectory[assemblyItems],$Failed]],
        Return[failWithOverview[Failure["StageDirectoryCreationFailed",<|"Directory"->assemblyItems|>]]]];
      AppendTo[openItems,assemblyItems];
      assembly=Block[{$integralItemRecorder=bareStageAssemblyRecorder[assemblyItems,failureDirectory]},
        bareExecuteRequest[input,workers,clifford,context,itemSeconds]];
      If[FailureQ[assembly],Return[failWithOverview[assembly]]];
      written=stageWrite["02-assembly",assembly,WriteBareIntegralAssemblyResult,
        WriteBareIntegralAssemblyReport,<|"InputReport"->"01-graphs.html","OverviewReport"->overview|>];
      If[FailureQ[written],Return[failWithOverview[written]]];assembly,
    BareIntegralAssemblyResult,
      written=stageWrite["02-assembly",input,WriteBareIntegralAssemblyResult,
        WriteBareIntegralAssemblyReport,<|"OverviewReport"->overview|>];
      If[FailureQ[written],Return[failWithOverview[written]]];input,
    _,input];
  If[stopAfter==="Assembly",
    written=writeOverview[families];
    If[FailureQ[written],AppendTo[failures,<|"Stage"->"index","Cause"->written|>]];
    Return[If[failures==={},families,Failure["StageReportsIncomplete",<|
      "Result"->families,"ReportFailures"->failures|>]]]];
  If[Head[families]===BareIntegralAssemblyResult,
    labels=bareStageLabels[families];
    families=roundRun["03-families",families,"Families"];
    If[FailureQ[families],Return[failWithOverview[families]]];
    written=stageWrite["03-families",families,WriteBareIntegralFamilyInventoryResult,
      WriteBareIntegralFamilyInventoryReport,<|"InputReport"->If[latest===None,None,"02-assembly.html"],
        "OverviewReport"->overview|>];
    If[FailureQ[written],Return[failWithOverview[written]]],
    If[Head[families]===BareIntegralFamilyInventoryResult,
      written=stageWrite["03-families",families,WriteBareIntegralFamilyInventoryResult,
        WriteBareIntegralFamilyInventoryReport,<|"OverviewReport"->overview|>];
      If[FailureQ[written],Return[failWithOverview[written]]]]];
  labels=bareStageLabels[families];
  If[Head[families]===BareIntegralFamilyInventoryResult,
    previous="03-families.html";
    reduction=roundRun["04-reduction-1",families,"Reduction"];
    If[FailureQ[reduction],Return[failWithOverview[reduction]]];
    round=1,
    (* A supplied reduction is written as the input of the stage it belongs to. *)
    reduction=input;round=0];
  If[goal==="IBPMasterCombination",
    If[round===0,
      written=reductionStage["04-reduction-0",input];
      If[FailureQ[written],Return[failWithOverview[written]]];
      reduction=roundRun["04-reduction-1",input,All];round=1];
    (* Items that no method accepts, that failed or that a round left
       unchanged are carried; the stage ends when no other item waits. *)
    actionable[value_] := Select[value[[1,"Outcomes"]],#[[2,"Kind"]]==="Remainder" && #[[1]]=!=None &&
      waitingQ[#[[2,"Sources"]]]&]=!={} || pendingCollections[value,All]=!={};
    While[True,
      If[FailureQ[reduction],Return[failWithOverview[reduction]]];
      remainders=Select[reduction[[1,"Outcomes"]],#[[2,"Kind"]]==="Remainder"&];
      If[remainders==={} && !KeyExistsQ[reduction[[1]],"Collections"],reduction=bareCompleteMasterReduction[reduction]];
      written=reductionStage["04-reduction-"<>ToString[round],reduction];
      If[FailureQ[written],Return[failWithOverview[written]]];
      If[!actionable[reduction],Break[]];
      round++;
      With[{next=roundRun["04-reduction-"<>ToString[round],reduction,All]},
        If[!FailureQ[next],settle[reduction,next,All]];reduction=next]];
    final=If[remainders==={} && !KeyExistsQ[reduction[[1]],"Collections"],reduction,None],
    If[Head[input]===BareIntegralReductionResult,
      written=reductionStage[If[MemberQ[Join[bareOutcomeStage/@input[[1,"Outcomes"]],
          Lookup[Lookup[input[[1]],"Collections",{}],"Stage",{}]],"Reduction"|"Masters"],
        "04-reduction-0","06-outer-0"],input],
      written=reductionStage["04-reduction-1",reduction]];
    If[FailureQ[written],Return[failWithOverview[written]]];
    written=runStage["Reduction","04-reduction-"<>ToString[round+#]&,
      reductionStage["04-reduction-"<>ToString[round+#],reduction]&];
    If[FailureQ[written],Return[failWithOverview[written]]];
    If[waiting[reduction,"Masters"]=!={} || pendingCollections[reduction,"Masters"]=!={},
      written=runStage["Masters","05-masters-"<>ToString[#]&,None];
      If[FailureQ[written],Return[failWithOverview[written]]];
      written=reductionStage["05-masters",reduction];
      If[FailureQ[written],Return[failWithOverview[written]]]];
    written=outerStage[];
    If[FailureQ[written],Return[failWithOverview[written]]];
    remainders=Select[reduction[[1,"Outcomes"]],#[[2,"Kind"]]=!="Value"&];
    final=If[remainders==={} && !KeyExistsQ[reduction[[1]],"Collections"],
      AssembleBareMatrixElementResult[reduction],None]];
  If[FailureQ[final],Return[failWithOverview[final]]];
  If[Head[final]===BareMatrixElementResult,
    written=stageWrite["07-bare",final,WriteBareMatrixElementResult,
      WriteBareMatrixElementReport,<|"InputReport"->previous,"OverviewReport"->overview|>];
    If[FailureQ[written],Return[failWithOverview[written]]]];
  written=writeOverview[If[final===None,reduction,final]];
  If[FailureQ[written],AppendTo[failures,<|"Stage"->"index","Cause"->written|>]];
  result=Which[
    itemFailures=!={},
      Failure["BareItemsFailed",<|"StageDirectory"->directory,"Failures"->itemFailures,
        "ReductionStage"->If[name===None,None,FileNameJoin[{directory,name<>".wxf"}]]|>],
    final===None,
      Failure["BareIntegralRemaindersIncomplete",<|"StageDirectory"->directory,
        "ReductionStage"->FileNameJoin[{directory,name<>".wxf"}],
        "RemainingIntegrals"->Length[remainders]|>],
    True,If[goal==="IBPMasterCombination",final,final[[1,"MatrixElement"]]]];
  If[failures==={},result,Failure["StageReportsIncomplete",<|"Result"->result,"ReportFailures"->failures|>]]
  ]
];
