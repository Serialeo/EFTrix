(* Staged Bare calculation into an explicitly supplied directory, which holds
   only the products of this invocation. Every stage is computed once from
   the previous in-memory stage, then saved with its report. A supplied stage
   result continues its unfinished work with completed results retained. The
   outer integrals are reached in consecutive stages, each acting only on the
   outcomes waiting for it: 04-reduction-k reduces source integrals,
   05-masters evaluates the masters and groups the outer integrals by
   linearity in memory, which ends the OuterIntegrals goal with the analytic
   integral representation; for the OrderedExpansion goal 06-outer
   integrates the scalar integrals of the term classes of the groups, one
   item each, and expands the exact sum in the declared ordered limits.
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
ClearAll[bareCalculateStages,bareStageTitle,bareStageLabels,bareStagePayload,
  bareStageRemoveDirectory];

bareStageTitle[file_String] := Which[
  StringStartsQ[file,"04-reduction-"],"Integral reduction, round "<>StringDelete[FileBaseName[file],"04-reduction-"],
  True,Lookup[<|"01-graphs.html"->"Generated diagrams","02-assembly.html"->"Integral assembly",
    "03-families.html"->"Integral families","05-masters.html"->"Master integrals and outer integral groups",
    "06-outer.html"->"Outer integrals and ordered expansion"|>,file]];

(* Source integral ID -> I_k, the numbering of the stage reports; an
   assembly stage numbers its integral tasks in the same order. *)
bareStageLabels[result_] := With[{ids=If[KeyExistsQ[result,"SourceBindings"],
    integralSourceIDs[ObjectPart[result, "SourceBindings"]],FirstArgument/@ObjectPart[result, "IntegralTasks"]]},
  AssociationThread[ids,Range[Length[ids]]]];

(* Association field order and the names of generated symbols do not
   constitute a new mathematical remainder. The held payload does not
   reevaluate completed analytic functions while detecting stalled rounds. *)
bareStagePayload[outcome_?(RecordQ["IntegralReductionOutcome"])] := With[
  {payload=ObjectPart[outcome, 2, If[ObjectPart[outcome, 2, "Kind"]==="MasterCombination","Combination","Integral"]]},
  With[{ordered=If[AssociationQ[payload],KeySort[payload],payload]},
    executionCanonicalForm[HoldComplete[ordered]]]];

bareStageRemoveDirectory[directory_String] := (
  If[DirectoryQ[directory],Quiet@Check[DeleteDirectory[directory,DeleteContents->True],Null]];
  If[DirectoryQ[directory],Failure["StageDirectoryCleanupFailed",<|"Directory"->directory|>],Null]);

bareCalculateStages[input_?(MemberQ[{"GraphStage","AssemblyStage","FamilyStage","ReductionStage","OuterStage","ExpansionStage"},ExpressionForm[#]]&),context_Association,directory_String,workers_,clifford_,itemSeconds_:Infinity,
    stopAfter_:All] := Module[
  {reports={},failures={},itemFailures={},exclude={},openItems={},labels=<||>,written,assembly,families,reduction,
   round,remainders,final,name=None,previous=None,overview="index.html",result,stageWrite,
   reductionStage,latest=None,writeOverview,failWithOverview,goal,execution,roundContext,roundRun,
   waiting,pendingCollections,waitingQ,settle,runStage,logDirectory,failureDirectory,actionable,offered,
   withOffered,assemblyItems,summary,expansion=None},
  If[!DirectoryQ[directory],Return[Failure["ExistingStageDirectoryRequired",<|"Directory"->directory|>]]];
  If[!IntegerQ[workers] || workers<1,Return[Failure["PositiveParallelWorkerCountRequired",<|"ParallelWorkers"->workers|>]]];
  If[!(itemSeconds===Infinity || (NumberQ[itemSeconds] && itemSeconds>0)),
    Return[Failure["PositiveItemTimeRequired",<|"ItemTimeSeconds"->itemSeconds|>]]];
  logDirectory=FileNameJoin[{directory,"log"}];failureDirectory=FileNameJoin[{directory,"failures"}];
  If[!DirectoryQ[logDirectory] && !StringQ[Quiet@Check[CreateDirectory[logDirectory],$Failed]],
    Return[Failure["StageDirectoryCreationFailed",<|"Directory"->logDirectory|>]]];
  execution=KeyTake[context,{"IBPBackend"}];
  goal=If[ExpressionForm[input]==="GraphStage",
    ObjectPart[input, "CalculationSpecification", 2, "Goal"],ObjectPart[input, "Request", "Goal"]];
  offered=If[ExpressionForm[input]==="GraphStage",<||>,Lookup[input,"ItemResults",<||>]];
  withOffered[value_] := If[offered===<||> ||
      !MemberQ[{"AssemblyStage","FamilyStage","ReductionStage","OuterStage","ExpansionStage"},ExpressionForm[value]],value,
    Append[value,"ItemResults"->offered]];
  (* The ordered limits of the request reach the mathematical modules of a round. *)
  roundContext[value_] := bareExecutionContext[Join[ObjectPart[value, "IntegrationContext"],
    KeyTake[ObjectPart[value, "Request"],{"OrderedLimits"}]],execution];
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
  roundRun[roundName_String,value_,stage_] := Module[{items=FileNameJoin[{directory,roundName<>"-items"}],out,recorder,recordItem},
    If[!StringQ[Quiet@Check[CreateDirectory[items],$Failed]],
      Return[Failure["StageDirectoryCreationFailed",<|"Directory"->items|>],Module]];
    AppendTo[openItems,items];
    (* A 06 group refers to the master functions declared once at its stage:
       only its items are recorded. *)
    recorder=bareStageItemRecorder[items,failureDirectory,labels,roundName];
    If[stage==="Outer",
      recordItem=recorder["CollectionItem"];
      recorder=Append[KeyDrop[recorder,"SourceCompleted"],"CollectionItem"->Function[{key,item},
        Module[{recorded=recordItem[key,item]},
          If[!FailureQ[recorded],AssociateTo[offered,key->item]];recorded]]]];
    out=Block[{$integralItemRecorder=recorder,
        $executionLogContext=Join[$executionLogContext,<|"Round"->roundName|>]},
      bareReduceRound[value,workers,roundContext[value],stage,<|"Exclude"->exclude,"ItemTimeSeconds"->itemSeconds,
        "ItemResults"->offered|>]];
    If[FailureQ[out],Return[out,Module]];
    If[stage=!="Outer",offered=KeyDrop[offered,out["Used"]]];
    itemFailures=Join[itemFailures,MapIndexed[Join[<|"Stage"->roundName,
      "Sources"->bareStageItemLabel[labels,#1["Sources"]]|>,KeyTake[#1,{"Collection","Item"}],<|
      "Integrals"->Sort@DeleteDuplicates@Lookup[labels,integralSourceIDs[#1["Sources"]]],"Kind"->#1["Kind"],
      "Method"->Replace[#1["Method"],Except[_String]->"None"],
      "Failure"->integralExecutionFailureTags[#1["Failure"]],
      "File"->FileNameJoin[{failureDirectory,roundName<>"-"<>ToString[FirstArgument[#2]]<>".wxf"}]|>]&,out["Failures"]]];
    exclude=Union[exclude,integralSourceIDs[Lookup[Select[out["Failures"],#["Kind"]=!="CollectionItem"&],"Sources",{}]]];
    withOffered[out["Result"]]];
  waitingQ[sources_List] := !IntersectingQ[integralSourceIDs[sources],exclude];
  waiting[value_,stage_] := Select[ObjectPart[value, "Outcomes"],bareOutcomeStage[#]===stage && waitingQ[ObjectPart[#, 2, "Sources"]]&];
  pendingCollections[value_,stage_] := Select[Lookup[value,"Collections",{}],
    (stage===All || #["Stage"]===stage) && !IntersectingQ[bareCollectionSourceIDs[#],exclude]&];
  (* Methods are deterministic functions of the remaining mathematics: an
     outcome a round left unchanged is not executed again in this invocation. *)
  settle[old_,new_,stage_] := Module[{before,after,progress,completed},
    progress=Lookup[old,"ReductionProgress",<||>];
    completed=If[KeyExistsQ[progress,"Stage"] && (stage===All || progress["Stage"]===stage),
      progress["CompletedSources"],{}];
    before=Association[(Sort[Lookup[ObjectPart[#, 2, "Sources"],"ID"]]->bareStagePayload[#])&/@
      Select[If[stage===All,Select[ObjectPart[old, "Outcomes"],ObjectPart[#, 2, "Kind"]==="Remainder" && waitingQ[ObjectPart[#, 2, "Sources"]]&],
        waiting[old,stage]],!IntersectingQ[integralSourceIDs[ObjectPart[#, 2, "Sources"]],completed]&]];
    after=Association[(Sort[Lookup[ObjectPart[#, 2, "Sources"],"ID"]]->bareStagePayload[#])&/@
      Select[ObjectPart[new, "Outcomes"],ObjectPart[#, 2, "Kind"]=!="Value"&]];
    exclude=Union[exclude,Flatten[Select[Keys[before],KeyExistsQ[after,#] && after[#]===before[#]&],1]]];
  runStage[stage_,roundName_,writeRound_] := Module[{k=0,next},
    While[waiting[reduction,stage]=!={} || pendingCollections[reduction,stage]=!={},
      k++;next=roundRun[roundName[k],reduction,stage];
      If[FailureQ[next],Return[next,Module]];
      settle[reduction,next,stage];reduction=next;
      If[writeRound=!=None,written=writeRound[k];If[FailureQ[written],Return[written,Module]]]];
    k];
  Block[{$executionLogDirectory=logDirectory},
  families=Switch[ExpressionForm[input],
    "GraphStage",
      written=stageWrite["01-graphs",(KeyDrop[input,"AssemblyProgress"]),WriteGraphGenerationResult,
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
    "AssemblyStage",
      written=stageWrite["02-assembly",input,WriteBareIntegralAssemblyResult,
        WriteBareIntegralAssemblyReport,<|"OverviewReport"->overview|>];
      If[FailureQ[written],Return[failWithOverview[written]]];input,
    _,input];
  If[stopAfter==="Assembly",
    written=writeOverview[families];
    If[FailureQ[written],AppendTo[failures,<|"Stage"->"index","Cause"->written|>]];
    Return[If[failures==={},families,Failure["StageReportsIncomplete",<|
      "Result"->families,"ReportFailures"->failures|>]]]];
  If[ExpressionForm[families]==="AssemblyStage",
    labels=bareStageLabels[families];
    families=roundRun["03-families",families,"Families"];
    If[FailureQ[families],Return[failWithOverview[families]]];
    (* A source the reduction methods all rejected is its own unchanged
       reduction remainder: the next reduction round would admit it again with
       the same methods, so it is not admitted again in this invocation. A
       remainder that waits for a later stage (an outer integral) stays. *)
    exclude=Union[exclude,integralSourceIDs[ObjectPart[#, 2, "Sources"]&/@Select[Values[ObjectPart[families, "Outcomes"]],
      ObjectPart[#, 1]===None && bareOutcomeStage[#]==="Reduction"&]]];
    written=stageWrite["03-families",families,WriteBareIntegralFamilyInventoryResult,
      WriteBareIntegralFamilyInventoryReport,<|"InputReport"->If[latest===None,None,"02-assembly.html"],
        "OverviewReport"->overview|>];
    If[FailureQ[written],Return[failWithOverview[written]]],
    If[ExpressionForm[families]==="FamilyStage",
      written=stageWrite["03-families",families,WriteBareIntegralFamilyInventoryResult,
        WriteBareIntegralFamilyInventoryReport,<|"OverviewReport"->overview|>];
      If[FailureQ[written],Return[failWithOverview[written]]]]];
  labels=bareStageLabels[families];
  If[ExpressionForm[families]==="FamilyStage",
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
    actionable[value_] := Select[ObjectPart[value, "Outcomes"],ObjectPart[#, 2, "Kind"]==="Remainder" && ObjectPart[#, 1]=!=None &&
      waitingQ[ObjectPart[#, 2, "Sources"]]&]=!={} || pendingCollections[value,All]=!={};
    While[True,
      If[FailureQ[reduction],Return[failWithOverview[reduction]]];
      remainders=Select[ObjectPart[reduction, "Outcomes"],ObjectPart[#, 2, "Kind"]==="Remainder"&];
      If[remainders==={} && !KeyExistsQ[reduction,"Collections"],reduction=bareCompleteMasterReduction[reduction]];
      written=reductionStage["04-reduction-"<>ToString[round],reduction];
      If[FailureQ[written],Return[failWithOverview[written]]];
      If[!actionable[reduction],Break[]];
      round++;
      With[{next=roundRun["04-reduction-"<>ToString[round],reduction,All]},
        If[!FailureQ[next],settle[reduction,next,All]];reduction=next]];
    final=If[remainders==={} && !KeyExistsQ[reduction,"Collections"],reduction,None],
    If[MemberQ[{"OuterStage","ExpansionStage"},ExpressionForm[input]],final=input,
    If[ExpressionForm[input]==="ReductionStage",
      written=If[MemberQ[Join[bareOutcomeStage/@ObjectPart[input, "Outcomes"],
          Lookup[Lookup[input,"Collections",{}],"Stage",{}]],"Reduction"|"Masters"],
        reductionStage["04-reduction-0",input],Null],
      written=reductionStage["04-reduction-1",reduction]];
    If[FailureQ[written],Return[failWithOverview[written]]];
    written=runStage["Reduction","04-reduction-"<>ToString[round+#]&,
      reductionStage["04-reduction-"<>ToString[round+#],reduction]&];
    If[FailureQ[written],Return[failWithOverview[written]]];
    If[waiting[reduction,"Masters"]=!={} || pendingCollections[reduction,"Masters"]=!={},
      written=runStage["Masters","05-masters-"<>ToString[#]&,None];
      If[FailureQ[written],Return[failWithOverview[written]]]];
    remainders=Select[ObjectPart[reduction, "Outcomes"],!MemberQ[{None,"Outer"},bareOutcomeStage[#]]&];
    final=If[remainders==={} && !KeyExistsQ[reduction,"Collections"] && itemFailures==={},
      bareOuterIntegralResult[reduction],None];
    If[final===None && !MemberQ[Join[bareOutcomeStage/@ObjectPart[reduction, "Outcomes"],
        Lookup[Lookup[reduction,"Collections",{}],"Stage",{}]],"Reduction"],
      written=reductionStage["05-masters",reduction];
      If[FailureQ[written],Return[failWithOverview[written]]]]]];
  If[FailureQ[final],Return[failWithOverview[final]]];
  If[ExpressionForm[final]==="OuterStage",
    written=stageWrite["05-masters",final,WriteBareOuterIntegralResult,
      WriteBareOuterIntegralReport,<|"InputReport"->previous,"OverviewReport"->overview|>];
    If[FailureQ[written],Return[failWithOverview[written]]];
    summary=writeStageSummary[FileNameJoin[{directory,"05-masters-summary.json"}],final,"05-masters",itemFailures];
    If[FailureQ[summary],AppendTo[failures,<|"Stage"->"05-masters-summary","Cause"->summary|>]];
    previous="05-masters.html"];
  (* Stage 06: one round of outer integration items, then the ordered expansion. *)
  If[MemberQ[{"OuterStage","ExpansionStage"},ExpressionForm[final]] && goal==="OrderedExpansion",
    expansion=If[ExpressionForm[final]==="ExpansionStage" &&
        final["OrderedExpansion"]=!=None && !FailureQ[final["OrderedExpansion"]],
      final,roundRun["06-outer",final,"Outer"]];
    If[FailureQ[expansion],Return[failWithOverview[expansion]]];
    written=stageWrite["06-outer",expansion,WriteBareOrderedExpansionResult,
      WriteBareOrderedExpansionReport,<|"InputReport"->previous,"OverviewReport"->overview|>];
    If[FailureQ[written],Return[failWithOverview[written]]];
    summary=writeStageSummary[FileNameJoin[{directory,"06-outer-summary.json"}],expansion,"06-outer",itemFailures];
    If[FailureQ[summary],AppendTo[failures,<|"Stage"->"06-outer-summary","Cause"->summary|>]];
    final=expansion];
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
    ExpressionForm[final]==="ExpansionStage" && final["OrderedExpansion"]===None,
      Failure["BareOuterIntegralsIncomplete",<|"StageDirectory"->directory,
        "OuterStage"->FileNameJoin[{directory,"06-outer.wxf"}],
        "RemainingIntegrals"->Count[ObjectPart[final, "Outcomes"],_?(ObjectPart[#, 2, "Kind"]==="Remainder"&)]|>],
    ExpressionForm[final]==="ExpansionStage" && FailureQ[final["OrderedExpansion"]],
      Failure["OrderedExpansionFailed",<|"StageDirectory"->directory,
        "OuterStage"->FileNameJoin[{directory,"06-outer.wxf"}],"Cause"->final["OrderedExpansion"]|>],
    True,final];
  If[failures==={},result,Failure["StageReportsIncomplete",<|"Result"->result,"ReportFailures"->failures|>]]
  ]
];
