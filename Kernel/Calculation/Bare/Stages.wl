(* Staged Bare calculation into an explicitly supplied directory, which holds
   one calculation. Every stage is computed once from the previous in-memory
   stage, then saved with its report; an existing file is replaced in one step
   and nothing is removed before its replacement exists. A stage written anew
   makes the later stages of the directory stale, and they are removed after
   it. A supplied stage result continues its unfinished work in the directory
   it was read from: its stage file and every earlier one stay as they are,
   its rounds reuse their item directories, and completed results are retained. The
   outer integrals are reached in consecutive stages, each acting only on the
   outcomes waiting for it: 04-reduction-k reduces the integrals I_k,
   05-masters evaluates the masters and groups the outer integrals by
   linearity in memory, which ends the OuterIntegrals goal with the analytic
   integral representation; for the OrderedExpansion goal 06-outer
   integrates the scalar integrals of the term classes of the groups, one
   item each, and expands the exact sum in the declared ordered limits.
   02-assembly, 03-families and every reduction round execute independent items: each
   completed item writes its own new result at once to the round's -items
   directory, which is removed when a completed stage file contains it;
   an incomplete 06 retains the completed scalar items for continuation.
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
  bareStageRemoveDirectory,bareStageSupersede,SupersedeBareCalculationStages];

bareStageTitle[file_String] := Which[
  StringStartsQ[file,"04-reduction-"],"Integral reduction, round "<>StringDelete[FileBaseName[file],"04-reduction-"],
  True,Lookup[<|"01-graphs.html"->"Graph generation","02-assembly.html"->"Integral assembly",
    "03-families.html"->"Integral families","05-masters.html"->"Master integrals and outer integral groups",
    "06-outer.html"->"Outer integrals and ordered expansion","07-numerical.html"->"Numerical integration",
    "08-comparison.html"->"Numerical and analytic comparison"|>,file]];

(* Integral ID -> k of I_k, the numbering of the stage reports; an
   assembly stage numbers its Integrals in the same order. *)
bareStageLabels[result_] := With[{ids=If[KeyExistsQ[result,"IntegralBindings"],
    integralBindingIDs[ObjectPart[result, "IntegralBindings"]],FirstArgument/@ObjectPart[result, "Integrals"]]},
  AssociationThread[ids,Range[Length[ids]]]];

(* Association field order and the names of generated symbols do not
   constitute a new mathematical remainder. The held payload does not
   reevaluate completed analytic functions while detecting stalled rounds. *)
bareStagePayload[outcome_?(RecordQ["IntegralReductionOutcome"])] := With[
  {payload=ObjectPart[outcome, 2, If[ObjectPart[outcome, 2, "Kind"]==="MasterCombination","Combination","Integral"]]},
  With[{ordered=If[AssociationQ[payload],KeySort[payload],payload]},
    executionCanonicalForm[HoldComplete[ordered]]]];

bareStageRemoveDirectory[directory_String] := If[DirectoryQ[directory],
  Quiet@Check[DeleteDirectory[directory,DeleteContents->True];Null,
    Failure["StageDirectoryCleanupFailed",<|"Directory"->directory|>]],Null];

(* The files of the later stages that a stage written anew makes stale, and
   with items the item directories of later rounds. The numerical branch 07
   depends on 01 and 02 alone; 08 depends on every earlier stage. A
   continuation keeps the item directories it was given until its own stage
   files hold them. *)
bareStageSupersede[directory_String,stage_String,items_] := Module[{rank=bareStageRank[stage],later},
  later=Select[FileNames[All,directory],Function[path,With[{r=If[DirectoryQ[path],
      If[TrueQ[items],bareStageItemsRank[FileNameTake[path]],None],
      bareStageRank[StringDelete[FileNameTake[path],
        RegularExpression["(-summary\\.json|-coefficients\\.wxf|\\.wxf|\\.html)$"]]]]},
    r=!=None && Order[rank,r]===1 && !(bareStageNumericalQ[r] && 3<=First[rank]<=6)]]];
  SelectFirst[If[DirectoryQ[#],bareStageRemoveDirectory[#],
    Quiet@Check[DeleteFile[#];Null,Failure["StageOutputCleanupFailed",<|"Path"->#|>]]]&/@later,
    FailureQ,Null]];

SupersedeBareCalculationStages[directory_String,stage_String] /; bareStageRank[stage]=!=None :=
  bareStageSupersede[directory,stage,True];
SupersedeBareCalculationStages[___] := Failure["StageDirectoryAndStageNameRequired",<||>];

bareCalculateStages[input_?(MemberQ[{"GraphStage","AssemblyStage","FamilyStage","ReductionStage","OuterStage"},ExpressionForm[#]]&),context_Association,directory_String,workers_,clifford_,itemSeconds_:Infinity,
    stopAfter_:All,outerIntegralTransform_:Identity] := Module[
  {reports={},failures={},itemFailures={},exclude={},openItems={},labels=<||>,written,assembly,families,reduction,
   round,remainders,final,stageFile=None,previous=None,overview="index.html",result,stageWrite,
   reductionStage,latest=None,writeOverview,failWithOverview,stopWith,goal,execution,roundContext,roundRun,
   waiting,pendingCollections,waitingQ,settle,runStage,logDirectory,failureDirectory,actionable,offered,
   withOffered,assemblyItems,summary,expansion=None,continued,inputStage,reductionStart},
  If[!DirectoryQ[directory],Return[Failure["ExistingStageDirectoryRequired",<|"Directory"->directory|>]]];
  If[!IntegerQ[workers] || workers<1,Return[Failure["PositiveParallelWorkerCountRequired",<|"ParallelWorkers"->workers|>]]];
  If[!(itemSeconds===Infinity || (NumberQ[itemSeconds] && itemSeconds>0)),
    Return[Failure["PositiveItemTimeRequired",<|"ItemTimeSeconds"->itemSeconds|>]]];
  logDirectory=FileNameJoin[{directory,"log"}];failureDirectory=FileNameJoin[{directory,"failures"}];
  If[!DirectoryQ[logDirectory],CreateDirectory[logDirectory]];
  execution=KeyTake[context,{"IBPBackend"}];
  goal=If[ExpressionForm[input]==="GraphStage",
    ObjectPart[input, "CalculationSpecification", 2, "Goal"],ObjectPart[input, "Request", "Goal"]];
  offered=If[ExpressionForm[input]==="GraphStage",<||>,Lookup[input,"ItemResults",<||>]];
  (* A graph stage without assembly progress starts the directory afresh;
     every other input is the latest stage of this directory. *)
  continued=ExpressionForm[input]=!="GraphStage" || KeyExistsQ[input,"AssemblyProgress"];
  inputStage=Which[!continued,None,ExpressionForm[input]==="OuterStage","05-masters",
    True,bareStageLatest[directory]];
  reductionStart=Max[0,Cases[bareStageRank[FileBaseName[#]]&/@FileNames["04-reduction-*.wxf",directory],{4,0,k_}:>k]];
  withOffered[value_] := If[offered===<||> ||
      !MemberQ[{"AssemblyStage","FamilyStage","ReductionStage","OuterStage"},ExpressionForm[value]],value,
    Append[value,"ItemResults"->offered]];
  (* The ordered limits of the request reach the mathematical modules of a round. *)
  roundContext[value_] := bareExecutionContext[Join[ObjectPart[value, "IntegrationContext"],
    KeyTake[ObjectPart[value, "Request"],{"OrderedLimits"}]],execution];
  (* the report of the numerical branch 07 stays valid while 03-06 are written *)
  writeOverview[value_] := WriteCalculationReport[FileNameJoin[{directory,overview}],value,
    "StageReports"->Map[<|"Title"->bareStageTitle[#],"URL"->#|>&,
      Select[Append[reports,"07-numerical.html"],FileType[FileNameJoin[{directory,#}]]===File&]]];
  If[continued,
    latest=input;
    reports=If[inputStage===None,{},SortBy[Select[FileNameTake/@FileNames["*.html",directory],
      With[{r=bareStageRank[FileBaseName[#]]},r=!=None && Order[r,bareStageRank[inputStage]]=!=-1]&],
      bareStageRank[FileBaseName[#]]&]];
    If[inputStage=!=None,previous=inputStage<>".html";stageFile=FileNameJoin[{directory,inputStage<>".wxf"}]]];
  (* stopAfter "Assembly", "Families", "Reduction" or "Masters" ends the
     invocation with that stage, its reports and the overview; failed items
     are returned as at the end of a calculation. *)
  stopWith[value_] := Module[{stopped=If[itemFailures==={},value,
      Failure["BareItemsFailed",<|"StageDirectory"->directory,"Failures"->itemFailures,"Result"->value|>]]},
    written=writeOverview[value];
    If[FailureQ[written],AppendTo[failures,<|"Stage"->"index","Cause"->written|>]];
    If[failures==={},stopped,Failure["StageReportsIncomplete",<|"Result"->stopped,"ReportFailures"->failures|>]]];
  failWithOverview[cause_] := Module[{index},
    If[latest=!=None,
      index=writeOverview[latest];
      If[FailureQ[index],AppendTo[failures,<|"Stage"->"index","Cause"->index|>]]];
    If[failures==={},cause,Failure["StageReportsIncomplete",<|
      "Result"->cause,"ReportFailures"->failures|>]]];
  (* The data file is the stage; a report that cannot be written is recorded
     and returned with the result, without stopping the calculation. A
     written stage contains the items of every open round. *)
  stageWrite[stage_String,value_,writer_,reporter_,links_Association] := Module[
    {data,report,removed,inputReport=Lookup[links,"InputReport",None],reportLinks=links},
    data=writer[FileNameJoin[{directory,stage<>".wxf"}],withOffered[value]];
    If[FailureQ[data],Return[data,Module]];
    stageFile=FileNameJoin[{directory,stage<>".wxf"}];
    removed=bareStageSupersede[directory,stage,!continued];
    If[FailureQ[removed],Return[removed,Module]];
    (* An incomplete 06 keeps its scalar-item records: its remaining group
       expression alone does not contain the completed Euler subitems. *)
    If[!(stage==="06-outer" && (value["OrderedExpansion"]===None ||
        FailureQ[value["OrderedExpansion"]] || itemFailures=!={})),
      (* offered results still referring to the item files are read before the files go *)
      If[openItems=!={},offered=bareStageItemPayload/@offered;
        If[AnyTrue[offered,FailureQ],Return[SelectFirst[offered,FailureQ],Module]]];
      removed=SelectFirst[bareStageRemoveDirectory/@openItems,FailureQ,Null];
      If[FailureQ[removed],Return[removed,Module]];
      openItems={}];
    latest=value;
    If[StringQ[inputReport] && FileType[FileNameJoin[{directory,inputReport}]]=!=File,
      reportLinks=KeyDrop[links,"InputReport"]];
    report=reporter[FileNameJoin[{directory,stage<>".html"}],value,Sequence@@Normal[reportLinks]];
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
    previous=stage<>".html";data];
  (* One round with item records, item events and isolated item failures.
     The round retries the failed items of an earlier invocation, so their
     failure records are removed when it starts. *)
  roundRun[roundName_String,value_,stage_] := Module[{items=FileNameJoin[{directory,roundName<>"-items"}],out},
    If[!DirectoryQ[items],CreateDirectory[items]];
    Scan[DeleteFile,FileNames[roundName<>"-*.wxf",failureDirectory]];
    AppendTo[openItems,items];
    (* A 06 group refers to the master functions declared once at its stage:
       only its items are recorded. *)
    out=Block[{$integralItemRecorder=If[stage==="Outer",KeyDrop[#,{"IntegralCompleted","CollectionPrepared"}],#]&[
          bareStageItemRecorder[items,failureDirectory,labels,roundName]],
        $executionLogContext=Join[$executionLogContext,<|"Round"->roundName|>]},
      bareReduceRound[value,workers,roundContext[value],stage,<|"Exclude"->exclude,"ItemTimeSeconds"->itemSeconds,
        "ItemResults"->offered|>]];
    If[FailureQ[out],Return[out,Module]];
    offered=KeyDrop[offered,out["Used"]];
    itemFailures=Join[itemFailures,MapIndexed[Join[<|"Stage"->roundName,
      "IntegralLabel"->bareStageItemLabel[labels,#1["IntegralBindings"]]|>,KeyTake[#1,{"Collection","Item"}],<|
      "Integrals"->Sort@DeleteDuplicates@Lookup[labels,integralBindingIDs[#1["IntegralBindings"]]],"Kind"->#1["Kind"],
      "Method"->Replace[#1["Method"],Except[_String]->"None"],
      "Failure"->integralExecutionFailureTags[#1["Failure"]],
      "File"->FileNameJoin[{failureDirectory,roundName<>"-"<>ToString[FirstArgument[#2]]<>".wxf"}]|>]&,out["Failures"]]];
    exclude=Union[exclude,integralBindingIDs[Lookup[Select[out["Failures"],#["Kind"]=!="CollectionItem"&],"IntegralBindings",{}]]];
    out["Result"]];
  waitingQ[bindings_List] := !IntersectingQ[integralBindingIDs[bindings],exclude];
  waiting[value_,stage_] := Select[ObjectPart[value, "Outcomes"],bareOutcomeStage[#]===stage && waitingQ[ObjectPart[#, 2, "IntegralBindings"]]&];
  pendingCollections[value_,stage_] := Select[Lookup[value,"Collections",{}],
    (stage===All || #["Stage"]===stage) && !IntersectingQ[bareCollectionIntegralIDs[#],exclude]&];
  (* Methods are deterministic functions of the remaining mathematics: an
     outcome a round left unchanged is not executed again in this invocation. *)
  settle[old_,new_,stage_] := Module[{before,after,progress,completed},
    progress=Lookup[old,"ReductionProgress",<||>];
    completed=If[KeyExistsQ[progress,"Stage"] && (stage===All || progress["Stage"]===stage),
      progress["CompletedIntegrals"],{}];
    before=Association[(Sort[Lookup[ObjectPart[#, 2, "IntegralBindings"],"ID"]]->bareStagePayload[#])&/@
      Select[If[stage===All,Select[ObjectPart[old, "Outcomes"],ObjectPart[#, 2, "Kind"]==="Remainder" && waitingQ[ObjectPart[#, 2, "IntegralBindings"]]&],
        waiting[old,stage]],!IntersectingQ[integralBindingIDs[ObjectPart[#, 2, "IntegralBindings"]],completed]&]];
    after=Association[(Sort[Lookup[ObjectPart[#, 2, "IntegralBindings"],"ID"]]->bareStagePayload[#])&/@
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
      If[!continued,
        written=stageWrite["01-graphs",input,WriteGraphGenerationResult,
          WriteGraphGenerationReport,<|"OverviewReport"->overview|>];
        If[FailureQ[written],Return[failWithOverview[written]]]];
      assemblyItems=FileNameJoin[{directory,"02-assembly-items"}];
      If[!DirectoryQ[assemblyItems],CreateDirectory[assemblyItems]];
      AppendTo[openItems,assemblyItems];
      assembly=Block[{$integralItemRecorder=bareStageAssemblyRecorder[assemblyItems,failureDirectory]},
        bareExecuteRequest[input,workers,clifford,context,itemSeconds]];
      If[FailureQ[assembly],Return[failWithOverview[assembly]]];
      written=stageWrite["02-assembly",assembly,WriteBareIntegralAssemblyResult,
        WriteBareIntegralAssemblyReport,<|"InputReport"->"01-graphs.html","OverviewReport"->overview|>];
      If[FailureQ[written],Return[failWithOverview[written]]];assembly,
    _,input];
  If[stopAfter==="Assembly",Return[stopWith[families]]];
  If[ExpressionForm[families]==="AssemblyStage",
    labels=bareStageLabels[families];
    families=roundRun["03-families",families,"Families"];
    If[FailureQ[families],Return[failWithOverview[families]]];
    (* a stage object is released once the next stage holds its data *)
    assembly=None;
    (* An integral the reduction methods all rejected is its own unchanged
       reduction remainder: the next reduction round would admit it again with
       the same methods, so it is not admitted again in this invocation. A
       remainder that waits for a later stage (an outer integral) stays. *)
    exclude=Union[exclude,integralBindingIDs[ObjectPart[#, 2, "IntegralBindings"]&/@Select[Values[ObjectPart[families, "Outcomes"]],
      ObjectPart[#, 1]===None && bareOutcomeStage[#]==="Reduction"&]]];
    written=stageWrite["03-families",families,WriteBareIntegralFamilyInventoryResult,
      WriteBareIntegralFamilyInventoryReport,<|"InputReport"->If[latest===None,None,"02-assembly.html"],
        "OverviewReport"->overview|>];
    If[FailureQ[written],Return[failWithOverview[written]]]];
  If[stopAfter==="Families",Return[stopWith[families]]];
  labels=bareStageLabels[families];
  If[ExpressionForm[families]==="FamilyStage",
    previous="03-families.html";
    reduction=roundRun["04-reduction-1",families,"Reduction"];
    If[FailureQ[reduction],Return[failWithOverview[reduction]]];
    families=None;round=1,
    (* A supplied reduction continues after the rounds already in the directory. *)
    reduction=input;round=reductionStart];
  If[goal==="IBPMasterCombination",
    If[ExpressionForm[input]==="ReductionStage",
      round=reductionStart+1;
      reduction=roundRun["04-reduction-"<>ToString[round],input,All]];
    (* Items that no method accepts, that failed or that a round left
       unchanged are carried; the stage ends when no other item waits. *)
    actionable[value_] := Select[ObjectPart[value, "Outcomes"],ObjectPart[#, 2, "Kind"]==="Remainder" && ObjectPart[#, 1]=!=None &&
      waitingQ[ObjectPart[#, 2, "IntegralBindings"]]&]=!={} || pendingCollections[value,All]=!={};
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
    If[ExpressionForm[input]==="OuterStage",final=input,
    If[ExpressionForm[input]=!="ReductionStage",
      written=reductionStage["04-reduction-1",reduction];
      If[FailureQ[written],Return[failWithOverview[written]]]];
    written=runStage["Reduction","04-reduction-"<>ToString[round+#]&,
      reductionStage["04-reduction-"<>ToString[round+#],reduction]&];
    If[FailureQ[written],Return[failWithOverview[written]]];
    If[stopAfter==="Reduction",Return[stopWith[reduction]]];
    If[waiting[reduction,"Masters"]=!={} || pendingCollections[reduction,"Masters"]=!={},
      written=runStage["Masters","05-masters-"<>ToString[#]&,None];
      If[FailureQ[written],Return[failWithOverview[written]]]];
    remainders=Select[ObjectPart[reduction, "Outcomes"],!MemberQ[{None,"Outer"},bareOutcomeStage[#]]&];
    final=If[remainders==={} && !KeyExistsQ[reduction,"Collections"] && itemFailures==={},
      bareOuterIntegralResult[reduction,context["IBPBackend"],outerIntegralTransform],None];
    If[final===None && !MemberQ[Join[bareOutcomeStage/@ObjectPart[reduction, "Outcomes"],
        Lookup[Lookup[reduction,"Collections",{}],"Stage",{}]],"Reduction"],
      written=reductionStage["05-masters",reduction];
      If[FailureQ[written],Return[failWithOverview[written]]]]]];
  If[FailureQ[final],Return[failWithOverview[final]]];
  If[ExpressionForm[final]==="OuterStage" && ExpressionForm[input]=!="OuterStage",
    written=stageWrite["05-masters",final,WriteBareOuterIntegralResult,
      WriteBareOuterIntegralReport,<|"InputReport"->previous,"OverviewReport"->overview|>];
    If[FailureQ[written],Return[failWithOverview[written]]];
    summary=writeStageSummary[FileNameJoin[{directory,"05-masters-summary.json"}],final,"05-masters",itemFailures];
    If[FailureQ[summary],AppendTo[failures,<|"Stage"->"05-masters-summary","Cause"->summary|>]];
    previous="05-masters.html"];
  If[stopAfter==="Masters",Return[stopWith[If[final===None,reduction,final]]]];
  (* Stage 06: the outer integration items, repeated while a group advances, then the ordered expansion. *)
  If[ExpressionForm[final]==="OuterStage" && goal==="OrderedExpansion",
    {reduction,remainders}={None,{}};
    expansion=roundRun["06-outer",final,"Outer"];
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
        "StageFile"->stageFile|>],
    final===None,
      Failure["BareIntegralRemaindersIncomplete",<|"StageDirectory"->directory,
        "StageFile"->stageFile,
        "RemainingIntegrals"->Length[remainders]|>],
    ExpressionForm[final]==="ExpansionStage" && final["OrderedExpansion"]===None,
      Failure["BareOuterIntegralsIncomplete",<|"StageDirectory"->directory,
        "StageFile"->stageFile,
        "RemainingIntegrals"->Count[ObjectPart[final, "Outcomes"],_?(ObjectPart[#, 2, "Kind"]==="Remainder"&)]|>],
    ExpressionForm[final]==="ExpansionStage" && FailureQ[final["OrderedExpansion"]],
      Failure["OrderedExpansionFailed",<|"StageDirectory"->directory,
        "StageFile"->stageFile,"Cause"->final["OrderedExpansion"]|>],
    True,final];
  If[failures==={},result,Failure["StageReportsIncomplete",<|"Result"->result,"ReportFailures"->failures|>]]
  ]
];
