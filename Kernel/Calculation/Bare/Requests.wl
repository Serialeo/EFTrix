(* Bare calculation requests, invocation capabilities and the cut assembly queue. *)

(* Invocation capabilities and saved mathematical context *)
(* The mathematical context of a stage and the runtime capabilities of one
   invocation. A saved stage carries only the mathematical context. *)
ClearAll[bareExecutionContext,bareMathematicalContext,$bareRuntimeContextFields];
$bareRuntimeContextFields={"IBPBackend","AnalyticBackend"};
bareMathematicalContext[context_Association] := KeyDrop[context,$bareRuntimeContextFields];

(* Runtime capabilities supplied for this invocation do not enter a saved
   mathematical remainder or replace its mathematical context. *)
bareExecutionContext[context_Association, execution_] :=
  If[! AssociationQ[execution] ||
      Complement[Keys[execution], $bareRuntimeContextFields] =!= {},
    Failure["InvalidBareExecution", <||>], Join[bareMathematicalContext[context], execution]];

(* Request entry points and cut scheduling *)
(* Request entry points. Every calculation runs in the staged runner, which
   writes each completed item and stage to the supplied directory; the cut
   assembly queue below is its 02 stage. Assembly produces the mathematical
   integrals; Integration owns admission, readiness and evaluation. *)
ClearAll[bareExecuteAssemblyQueue,bareExecuteRequest,BuildBareIntegralSources,CalculateBareMatrixElement];

(* Completed cut items, including zero cuts, are recorded immediately. A
   mathematical failure is an item response; unrelated cuts keep running. *)
bareExecuteAssemblyQueue[cuts_List,shared_Association,workers_Integer,completed_Association,seconds_] := Module[
  {tasks=completed,failures={},started=<||>,sourceShared,pending,prepare,accept,worker,run,recorded},
  If[!(seconds===Infinity || (NumberQ[seconds] && seconds>0)),
    Return[Failure["PositiveItemTimeRequired",<|"ItemTimeSeconds"->seconds|>]]];
  sourceShared=Join[KeyTake[shared,{"Problem","SourceContract","Measurement","CutStateKinematics",
    "CliffordBackend","RapidityContext","RequestContract"}],<|"ProblemID"->shared["Problem"][[1]]|>];
  Do[recorded=integralRecordItem["CutCompleted",c,tasks[c]];
    If[FailureQ[recorded],Return[recorded,Module]],{c,Keys[tasks]}];
  pending=Complement[Range[Length[cuts]],Keys[tasks]];
  prepare=Function[{index,c},Module[{event},
    AssociateTo[started,index->AbsoluteTime[]];
    event=executionLogEvent["ItemStarted",<|"Round"->"02-assembly","Kind"->"CutAssembly","Item"->c|>];
    If[FailureQ[event],event,<|"CutIndex"->c,"Cut"->cuts[[c]]|>]]];
  accept=Function[{index,response},Module[{c=response["CutIndex"],value=response["Value"],entry,written,event},
    If[FailureQ[value],
      entry=<|"CutIndex"->c,"Cut"->cuts[[c]],"Failure"->value|>;AppendTo[failures,entry];
      written=integralRecordItem["CutFailed",entry],
      AssociateTo[tasks,c->value];written=integralRecordItem["CutCompleted",c,value]];
    If[FailureQ[written],Return[written,Module]];
    event=executionLogEvent[If[FailureQ[value],"ItemFailed","ItemFinished"],
      Join[<|"Round"->"02-assembly","Kind"->"CutAssembly","Item"->c,
        "ElapsedSeconds"->Round[AbsoluteTime[]-started[index],0.01]|>,
        If[FailureQ[value],<|"Failure"->integralExecutionFailureTags[value]|>,<|"IntegralTasks"->Length[value["Tasks"]]|>]]];
    KeyDropFrom[started,index];event]];
  worker=With[{context=sourceShared,limit=seconds},Function[packet,Module[{value},
    value=CheckAbort[TimeConstrained[
      Catch[bareSourceCutWork[packet["Cut"],context],_,integralExecutionThrown],limit,
      Failure["ItemTimeExhausted",<|"ItemTimeSeconds"->limit|>]],Failure["AssemblyItemAborted",<||>]];
    If[!FailureQ[value] && !FreeQ[value,_Failure|$Failed|$Aborted],
      value=Failure["AssemblyItemFailed",<|"Cause"->value|>]];
    <|"CutIndex"->packet["CutIndex"],"Value"->value|>]]];
  run=executionRunBoundedQueue[pending,worker,workers,prepare,accept,<|"UseWorkers"->(workers>1)|>];
  If[FailureQ[run],
    recorded=integralRecordItem["AssemblyFailed",run];If[FailureQ[recorded],Return[recorded]];
    Failure["BareAssemblySchedulingIncomplete",<|"Cause"->run,"Completed"->tasks,"Failures"->failures|>],
    <|"Completed"->tasks,"Failures"->failures|>]
];


bareExecuteRequest[graphs_GraphGenerationResult,requestedWorkers_,cliffordBackend_,assemblyContext_Association,
    itemSeconds_] := Module[{workers,source,result,progress,partial},
  workers=executionWorkerCount[requestedWorkers];If[FailureQ[workers],Return[workers]];
  source=barePrepareSourceRequest[graphs,cliffordBackend];If[FailureQ[source],Return[source]];
  progress=Lookup[graphs[[1]],"AssemblyProgress",<||>];
  result=Block[{$executionWorkerInitialization=With[
      {file=FileNameJoin[{$EFTrixKernelDirectory,"EFTrix.wl"}],spaces=$algebraSpaceDeclarations},
      HoldComplete[Get[file];EFTrix`Private`$algebraSpaceDeclarations=spaces]]},
    bareExecuteAssemblyQueue[source["Cuts"],source["SourceContext"],workers,
      Lookup[progress,"Completed",<||>],itemSeconds]];
  If[FailureQ[result],
    If[KeyExistsQ[result[[2]],"Completed"],
      partial=GraphGenerationResult[Append[graphs[[1]],"AssemblyProgress"-><|"Completed"->result[[2,"Completed"]]|>]];
      Return[Failure["BareAssemblyIncomplete",<|"Input"->partial,"Cause"->result|>]]];
    Return[result]];
  If[result["Failures"]=!={},
    partial=GraphGenerationResult[Append[graphs[[1]],"AssemblyProgress"-><|"Completed"->result["Completed"]|>]];
    Return[Failure["BareAssemblyItemsFailed",<|"Input"->partial,"Failures"->result["Failures"]|>]]];
  bareIntegralAssemblyResult[graphs,source["Cuts"],result["Completed"],assemblyContext]
];

Options[BuildBareIntegralSources]={"CliffordBackend"->None,"ParallelWorkers"->1,"ItemTimeSeconds"->Infinity,
  "StageDirectory"->None};

(* Stage 02 only: the graph stage and the assembly stage are written. *)
BuildBareIntegralSources[graphs_GraphGenerationResult,context_Association,OptionsPattern[]] := Module[
  {unknown=Complement[Keys[context],Keys[$integralContextFields]],directory=OptionValue["StageDirectory"]},
  If[unknown=!={},
    Return[Failure["UnsupportedIntegrationContext",<|"Fields"->unknown|>]]];
  If[!StringQ[directory],Return[Failure["ExistingStageDirectoryRequired",<|"Directory"->directory|>]]];
  bareCalculateStages[graphs,context,directory,OptionValue["ParallelWorkers"],OptionValue["CliffordBackend"],
    OptionValue["ItemTimeSeconds"],"Assembly"]];
BuildBareIntegralSources[___] := Failure["GraphResultAndExplicitIntegrationContextRequired", <||>];

Options[CalculateBareMatrixElement]={"ParallelWorkers"->1,"CliffordBackend"->None,"StageDirectory"->None,
  "ItemTimeSeconds"->Infinity};
CalculateBareMatrixElement[declaration_Association,qgraf_QGRAFBackend,context_Association,opts:OptionsPattern[]] :=
  Module[{graphs},
    graphs=GenerateMatrixElementGraphs[declaration,qgraf];If[FailureQ[graphs],Return[graphs]];
    CalculateBareMatrixElement[graphs,context,opts]];
(* The graph stage is trusted as supplied; the request contract it carries is
   read by source preparation. *)
CalculateBareMatrixElement[graphs_GraphGenerationResult,context_Association,OptionsPattern[]] :=
  Module[{prepared=integralPrepareContext[context],directory=OptionValue["StageDirectory"]},
    If[FailureQ[prepared],Return[prepared]];
    If[!StringQ[directory],Return[Failure["ExistingStageDirectoryRequired",<|"Directory"->directory|>]]];
    bareCalculateStages[graphs,context,directory,OptionValue["ParallelWorkers"],OptionValue["CliffordBackend"],
      OptionValue["ItemTimeSeconds"]]];
(* A supplied stage carries its mathematical context. Only this invocation's
   runtime capabilities are rebound. *)
CalculateBareMatrixElement[stage:(_BareIntegralAssemblyResult|_BareIntegralFamilyInventoryResult|
    _BareIntegralReductionResult|_BareOuterIntegralResult),execution_Association,OptionsPattern[]] :=
  Module[{context,directory=OptionValue["StageDirectory"]},
    context=bareExecutionContext[stage[[1,"IntegrationContext"]],execution];
    If[FailureQ[context],Return[context]];
    If[!StringQ[directory],Return[Failure["ExistingStageDirectoryRequired",<|"Directory"->directory|>]]];
    bareCalculateStages[stage,execution,directory,OptionValue["ParallelWorkers"],None,OptionValue["ItemTimeSeconds"]]];
CalculateBareMatrixElement[___] := Failure["BareCalculationInputAndExecutionRequired",<||>];
