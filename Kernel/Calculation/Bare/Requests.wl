(* Request orchestration owns source/mathematics hand-off, the shared queue
   and requested final return. Sources produces physics-derived tasks;
   Integration owns admission, mathematical readiness and evaluation. *)
ClearAll[bareRequestWork,bareExecuteRequestQueue,bareExecuteAssemblyQueue,bareExecuteRequest,
  bareCalculateMasterCombinations,bareFinishMasterCombinations,
  BuildBareIntegralSources,CalculateBareMatrixElement];

bareRequestWork[packet_Association,integration_] := Module[{value},
  value=If[MemberQ[{"Admission","Integral"},packet["Stage"]],
    bareReleaseCutContexts[];
    With[{result=integralCollectionWork[packet,integration]},If[FailureQ[result],result,result["Value"]]],
    bareSourceWork[packet]];
  If[!FreeQ[value,_Failure|$Failed|$Aborted],
    Failure["BareRequestWorkFailed",Join[KeyTake[packet,{"Stage","CutIndex","CutIndices","RealizationIndex"}],<|"Cause"->value|>]],
    Join[KeyTake[packet,{"Stage","CutIndex","RealizationIndex"}],<|"Value"->value|>]]
];

bareExecuteRequestQueue[cuts_List,shared_Association,workers_Integer,integration_] := Module[
  {units,expected=<||>,active=<||>,counts=<||>,finished=<||>,groups=<||>,groupIndices=<||>,groupBindings=<||>,nextRealization=<||>,
   known=<||>,installed=<||>,sourceCuts=<||>,workerKeys=<||>,nextID=Length[cuts],nextItems={},cutTasks=<||>,
   enqueue,prepare,bind,accept,worker,run,add,workBindings,sourceShared,
   streaming=AssociationQ[integration],stream=bareStreamState[],addIntegral},
  (* One request-wide payload per worker, installed on first source work. *)
  sourceShared=Join[KeyTake[shared,{"Problem","SourceContract","Measurement","CutStateKinematics",
      "CliffordBackend","RapidityContext","RequestContract"}],<|"ProblemID"->shared["Problem"][[1]]|>];
  units=AssociationThread[Range[Length[cuts]],MapIndexed[
    <|"Stage"->"Prepare","CutIndex"->First[#2],"Cut"->#1|>&,cuts]];
  workBindings=Map[KeyTake[#,{"Stage","CutIndex","RealizationIndex"}]&,units];
  add[records_List] := Module[{ids=Range[nextID+1,nextID+Length[records]]},
    AssociateTo[workBindings,AssociationThread[ids,
      KeyTake[#,{"Stage","CutIndex","RealizationIndex","SourceIndices","Kind","CollectionID","ItemIndex"}]&/@records]];
    AssociateTo[units,AssociationThread[ids,records]];nextID+=Length[records];nextItems=Join[nextItems,ids]];
  (* Integral work after admission may combine sources; it records their cuts. *)
  addIntegral[packets_List] := add[Join[#,<|"Stage"->"Integral","CutIndex"->0,
    "CutIndices"->Union[Lookup[sourceCuts,Lookup[#,"SourceIndices",{}],Nothing]]|>]&/@packets];
  prepare=Function[{index,id},Module[{packet=units[id]},
    KeyDropFrom[units,id];AssociateTo[expected,index->KeyTake[packet,
      {"Stage","CutIndex","RealizationIndex","SourceIndices","Kind","CollectionID","ItemIndex"}]];
    KeyDrop[packet,{"SourceIndices"}]]];
  bind=Function[{index,packet,kernel},Module[{key=ToString[kernel,InputForm],sent,release,p=packet,c=packet["CutIndex"],stage=packet["Stage"]},
    sent=Lookup[known,key,{}];
    If[MemberQ[{"Admission","Integral"},stage],
      sent={};
      Do[groupBindings[[Key[openCut]]]=KeyDrop[groupBindings[openCut],key],{openCut,Keys[groupBindings]}],
      If[!KeyExistsQ[installed,key],
        AssociateTo[p,"Shared"->sourceShared];AssociateTo[installed,key->True]]];
    release=Complement[sent,Keys[active]];
    sent=Complement[sent,release];
    If[stage==="Realization" && !MemberQ[sent,c],
      AssociateTo[p,"Cut"->cuts[[c]]];AppendTo[sent,c]];
    AssociateTo[known,key->sent];AssociateTo[workerKeys,index->key];
    Join[p,<|"ReleaseContexts"->release|>]]];
  accept=Function[{index,response},Module[{binding=expected[index],stage,c,value,n,i,key,aggregationKey,member,localIndex,bindings,g,fixed,ready},
    stage=binding["Stage"];c=binding["CutIndex"];value=response["Value"];
    Switch[stage,
      "Prepare",
        n=value["RealizationCount"];
        AssociateTo[active,c->True];AssociateTo[counts,c->n];AssociateTo[finished,c->0];
        AssociateTo[groups,c-><||>];AssociateTo[groupIndices,c-><||>];AssociateTo[groupBindings,c-><||>];
        AssociateTo[nextRealization,c->(Min[workers,n]+1)];
        key=workerKeys[index];AssociateTo[known,key->Union[Lookup[known,key,{}],{c}]];
        add[Table[<|"Stage"->"Realization","CutIndex"->c,"RealizationIndex"->i|>,{i,Min[workers,n]}]],
      "Realization",
        i=binding["RealizationIndex"];
        key=workerKeys[index];
        (* One realization yields one member per outer structure. *)
        Do[
          member=packet["Member"];localIndex=packet["ContextIndex"];
          bindings=Lookup[groupBindings[c],key,<||>];
          If[KeyExistsQ[packet,"Fixed"],
            fixed=packet["Fixed"];
            aggregationKey=bareAggregationDomain[fixed];
            g=Lookup[groupIndices[c],aggregationKey,None];
            If[g===None,
              g=Length[groups[c]]+1;
              With[{cut=c},integralExecutionAssociate[groups[[Key[cut]]],
                g-><|"Fixed"->fixed,"Members"-><||>|>]];
              With[{cut=c},integralExecutionAssociate[groupIndices[[Key[cut]]],aggregationKey->g]]];
            AssociateTo[bindings,localIndex->g];
            groupBindings[[Key[c]]]=Append[groupBindings[c],key->bindings],
            g=bindings[localIndex]];
          groups[[Key[c],Key[g]]]=calculationPhaseSpaceAccumulateMember[groups[c][g],i,member],
          {packet,value}];
        finished[[Key[c]]]++;
        If[nextRealization[c]<=counts[c],
          add[{<|"Stage"->"Realization","CutIndex"->c,
            "RealizationIndex"->nextRealization[c]|>}];nextRealization[[Key[c]]]++];
        If[finished[c]===counts[c],
          add[{<|"Stage"->"Aggregate","CutIndex"->c,
            "Groups"->SortBy[Values[groups[c]],Min[Keys[#["Members"]]]&]|>}];
          KeyDropFrom[groups,c];KeyDropFrom[groupIndices,c];KeyDropFrom[groupBindings,c];KeyDropFrom[active,c]],
      "Aggregate",
        If[streaming,
          ready=bareStreamRegister[stream,value,c];If[FailureQ[ready],Return[ready,Module]];
          AssociateTo[sourceCuts,Thread[Flatten[Lookup[ready,"SourceIndices"]]->c]];
          add[ready];AssociateTo[cutTasks,c->(First/@value)];
          If[Length[cutTasks]===Length[cuts],
            ready=integralExecutionSealSources[stream[["Execution"]]];
            If[FailureQ[ready],Return[ready,Module]];addIntegral[ready]],
          AssociateTo[cutTasks,c->value]],
      "Admission"|"Integral",
        ready=integralExecutionAccept[stream[["Execution"]],
          integralExecutionBinding[binding],value];
        If[FailureQ[ready],Return[ready,Module]];addIntegral[ready]
    ];
    KeyDropFrom[expected,index];KeyDropFrom[workerKeys,index];KeyDropFrom[workBindings,index];Null]];
  enqueue=Function[{index,value},With[{ready=nextItems},nextItems={};ready]];
  worker=With[{sharedContext=If[streaming,integration,None]},
    Function[packet,bareRequestWork[packet,sharedContext]]];
  run=Block[{$bareSourceContexts=<||>,$bareSourceAggregationContexts=<||>,$bareSourceShared=<||>},executionRunBoundedQueue[Range[Length[cuts]],worker,workers,
    prepare,accept,<|"UseWorkers"->(workers>1),"BindPacket"->bind,"Enqueue"->enqueue,"EnqueuePosition"->"Front",
      "WorkerCleanup"->Function[Null,bareReleaseSourceContexts[]]|>]];
  If[FailureQ[run],Return[Failure["BareRequestSchedulingIncomplete",<|
    "Cause"->run,"WorkBindings"->workBindings,"CutIDs"->(First/@cuts),
    "EnumeratedRealizationCounts"->counts,"ScheduledRealizationCounts"->Map[#-1&,nextRealization],"CompletedRealizationCounts"->finished,
    "CompletedCutIndices"->Keys[cutTasks],
    "PendingIntegralAdmissions"->If[streaming,Length[stream["Execution"]["PendingAdmissions"]],0],
    "CompletedIntegralSourceIndices"->If[streaming,Keys[stream["Execution"]["CompletedIndices"]],{}],
    "UnpreparedCutIndices"->Complement[Range[Length[cuts]],Keys[counts]]|>]]];
  If[streaming,Return[bareStreamFinish[stream]]];
  Flatten[Lookup[cutTasks,Range[Length[cuts]]],1]
];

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
        If[FailureQ[value],<|"Failure"->integralExecutionFailureTags[value]|>,<|"IntegralTasks"->Length[value]|>]]];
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

bareExecuteRequest[graphs_GraphGenerationResult,requestedWorkers_,cliffordBackend_,integration_,assemblyContext_Association,
    itemSeconds_:Infinity] := Module[{workers,source,result,progress,partial},
  workers=executionWorkerCount[requestedWorkers];If[FailureQ[workers],Return[workers]];
  source=barePrepareSourceRequest[graphs,cliffordBackend];If[FailureQ[source],Return[source]];
  If[AssociationQ[integration],Return[bareExecuteRequestQueue[source["Cuts"],source["SourceContext"],workers,integration]]];
  progress=Lookup[graphs[[1]],"AssemblyProgress",<||>];
  result=bareExecuteAssemblyQueue[source["Cuts"],source["SourceContext"],workers,
    Lookup[progress,"Completed",<||>],itemSeconds];
  If[FailureQ[result],
    If[KeyExistsQ[result[[2]],"Completed"],
      partial=GraphGenerationResult[Append[graphs[[1]],"AssemblyProgress"-><|"Completed"->result[[2,"Completed"]]|>]];
      Return[Failure["BareAssemblyIncomplete",<|"Input"->partial,"Cause"->result|>]]];
    Return[result]];
  If[result["Failures"]=!={},
    partial=GraphGenerationResult[Append[graphs[[1]],"AssemblyProgress"-><|"Completed"->result["Completed"]|>]];
    Return[Failure["BareAssemblyItemsFailed",<|"Input"->partial,"Failures"->result["Failures"]|>]]];
  bareIntegralAssemblyResult[graphs,source["Cuts"],Flatten[Values[KeySort[result["Completed"]]],1],assemblyContext]
];

Options[BuildBareIntegralSources]={"CliffordBackend"->None,"ParallelWorkers"->1,"ItemTimeSeconds"->Infinity,
  "StageDirectory"->None};

BuildBareIntegralSources[graphs_GraphGenerationResult,context_Association,OptionsPattern[]] := Module[
  {unknown=Complement[Keys[context],Keys[$integralContextFields]],directory=OptionValue["StageDirectory"]},
  If[unknown=!={},
    Return[Failure["UnsupportedIntegrationContext",<|"Fields"->unknown|>]]];
  If[directory=!=None,Return[If[StringQ[directory],
    bareCalculateStages[graphs,context,directory,OptionValue["ParallelWorkers"],OptionValue["CliffordBackend"],
      OptionValue["ItemTimeSeconds"],"Assembly"],
    Failure["ExistingStageDirectoryRequired",<|"Directory"->directory|>]]]];
  bareExecuteRequest[graphs,OptionValue["ParallelWorkers"],OptionValue["CliffordBackend"],None,context,OptionValue["ItemTimeSeconds"]]];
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
    If[directory=!=None,Return[If[StringQ[directory],
      bareCalculateStages[graphs,context,directory,OptionValue["ParallelWorkers"],OptionValue["CliffordBackend"],
        OptionValue["ItemTimeSeconds"]],
      Failure["ExistingStageDirectoryRequired",<|"Directory"->directory|>]]]];
    If[graphs[[1,"Problem",2,"CalculationSpecification",2,"Goal"]]==="IBPMasterCombination",
      bareCalculateMasterCombinations[graphs,context,OptionValue["ParallelWorkers"],OptionValue["CliffordBackend"]],
      bareExecuteRequest[graphs,OptionValue["ParallelWorkers"],OptionValue["CliffordBackend"],prepared,context]]];
(* Explicitly supplied stages carry their mathematical context. Only this
   invocation's runtime capabilities are rebound. An assembly or family stage
   continues only as a staged calculation. *)
CalculateBareMatrixElement[stage:(_BareIntegralAssemblyResult|_BareIntegralFamilyInventoryResult),
    execution_Association,OptionsPattern[]] := Module[{context,directory=OptionValue["StageDirectory"]},
  context=bareExecutionContext[stage[[1,"IntegrationContext"]],execution];
  If[FailureQ[context],Return[context]];
  If[StringQ[directory],
    bareCalculateStages[stage,execution,directory,OptionValue["ParallelWorkers"],None,OptionValue["ItemTimeSeconds"]],
    Failure["ExistingStageDirectoryRequired",<|"Directory"->directory|>]]];
CalculateBareMatrixElement[reduction_BareIntegralReductionResult,execution_Association,OptionsPattern[]] :=
  Module[{context,directory=OptionValue["StageDirectory"]},
    context=bareExecutionContext[reduction[[1,"IntegrationContext"]],execution];
    If[FailureQ[context],Return[context]];
    If[directory=!=None,Return[If[StringQ[directory],
      bareCalculateStages[reduction,execution,directory,OptionValue["ParallelWorkers"],None,OptionValue["ItemTimeSeconds"]],
      Failure["ExistingStageDirectoryRequired",<|"Directory"->directory|>]]]];
    If[reduction[[1,"Request","Goal"]]==="IBPMasterCombination",
      bareFinishMasterCombinations[reduction,execution,OptionValue["ParallelWorkers"]],
      EvaluateBareIntegralCollection[reduction,"ParallelWorkers"->OptionValue["ParallelWorkers"],
        "Execution"->execution]]];
CalculateBareMatrixElement[___] := Failure["BareCalculationInputAndExecutionRequired",<||>];

(* The declared master target is executed by the same source, classification
   and reduction operations. Completed combinations are terminal mathematics. *)
bareCalculateMasterCombinations[graphs_GraphGenerationResult,context_Association,workers_,clifford_] :=
 Module[{assembly,families},
  assembly=BuildBareIntegralSources[graphs,context,"ParallelWorkers"->workers,"CliffordBackend"->clifford];
  If[FailureQ[assembly],Return[assembly]];
  families=ProjectBareIntegralFamilies[assembly,"ParallelWorkers"->workers];
  If[FailureQ[families],Return[families]];
  bareFinishMasterCombinations[families,KeyTake[context,{"IBPBackend","AnalyticBackend"}],workers]
];

bareFinishMasterCombinations[input_,execution_Association,workers_] := Module[
 {result,previous=None,pending},
 result=ReduceBareIntegralCollection[input,"ParallelWorkers"->workers,"Execution"->execution];
 While[True,
  If[FailureQ[result],Return[result]];
  pending=Select[result[[1,"Outcomes"]],#[[2,"Kind"]]==="Remainder"&];
  If[pending==={},Return[bareCompleteMasterReduction[result]]];
  If[AllTrue[pending,#[[1]]===None&] || (#[[2,"Integral"]]&/@pending)===previous,
    Return[Failure["BareIntegralRemaindersIncomplete",<|"Reduction"->result,
      "RemainingIntegrals"->Length[pending]|>]]];
  previous=#[[2,"Integral"]]&/@pending;
  result=ReduceBareIntegralCollection[result,"ParallelWorkers"->workers,"Execution"->execution]]
];
