(* Request orchestration owns source/mathematics hand-off, the shared queue
   and requested final return. Sources produces physics-derived tasks;
   Integration owns admission, mathematical readiness and evaluation. *)
ClearAll[bareRequestWork,bareExecuteRequestQueue,bareExecuteRequest,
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
  accept=Function[{index,response},Module[{binding=expected[index],stage,c,value,n,i,key,aggregationKey,member,localIndex,bindings,g,fixed,ready,packet},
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
                g-><|"Fixed"->fixed,"ConstraintSystems"->packet["ConstraintSystems"],"Members"-><||>|>]];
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

bareExecuteRequest[graphs_GraphGenerationResult,requestedWorkers_,cliffordBackend_,retainCutGraphs_,integration_,assemblyContext_Association] :=
 Module[{workers,source,result},
  If[!BooleanQ[retainCutGraphs],Return[Failure["BooleanRetainCutGraphsRequired",<|"RetainCutGraphs"->retainCutGraphs|>]]];
  workers=executionWorkerCount[requestedWorkers];If[FailureQ[workers],Return[workers]];
  source=barePrepareSourceRequest[graphs,cliffordBackend];If[FailureQ[source],Return[source]];
  result=bareExecuteRequestQueue[source["Cuts"],source["SourceContext"],workers,integration];
  If[FailureQ[result] || AssociationQ[integration],Return[result]];
  bareIntegralAssemblyResult[graphs,source["Cuts"],result,assemblyContext,retainCutGraphs]
];

Options[BuildBareIntegralSources]={"CliffordBackend"->None,"RetainCutGraphs"->False,"ParallelWorkers"->1};

BuildBareIntegralSources[graphs_GraphGenerationResult,context_Association,OptionsPattern[]] := Module[{check},
  If[Complement[Keys[context],Keys[$integralContextFields]]=!={},
    Return[Failure["UnsupportedIntegrationContext",<|"Fields"->Complement[Keys[context],Keys[$integralContextFields]]|>]]];
  check=stageDataDefinitionCheck[With[{value=context},HoldComplete[value]]];
  If[FailureQ[check],Return[check]];
  bareExecuteRequest[graphs,OptionValue["ParallelWorkers"],OptionValue["CliffordBackend"],
    OptionValue["RetainCutGraphs"],None,context]];
BuildBareIntegralSources[___] := Failure["GraphResultAndExplicitIntegrationContextRequired", <||>];

Options[CalculateBareMatrixElement]={"ParallelWorkers"->1,"CliffordBackend"->None,"StageDirectory"->None};
CalculateBareMatrixElement[declaration_Association,qgraf_QGRAFBackend,context_Association,opts:OptionsPattern[]] :=
  Module[{graphs,request=Lookup[declaration,"Request",None]},
    If[!MatchQ[request,CalculationRequest[_,_Association]] ||
        Lookup[request[[2]],"TargetStage",None]=!="Bare" ||
        Lookup[request[[2]],"Renormalization",None]=!=None,
      Return[Failure["BareRequestWithoutCountertermsRequired",<||>]]];
    graphs=GenerateMatrixElementGraphs[declaration,qgraf];If[FailureQ[graphs],Return[graphs]];
    CalculateBareMatrixElement[graphs,context,opts]];
(* The graph stage is trusted as supplied; the request contract it carries is
   read by source preparation. *)
CalculateBareMatrixElement[graphs_GraphGenerationResult,context_Association,OptionsPattern[]] :=
  Module[{prepared=integralPrepareContext[context],directory=OptionValue["StageDirectory"]},
    If[FailureQ[prepared],Return[prepared]];
    If[directory=!=None,Return[If[StringQ[directory],
      bareCalculateStages[graphs,context,directory,OptionValue["ParallelWorkers"],OptionValue["CliffordBackend"]],
      Failure["ExistingStageDirectoryRequired",<|"Directory"->directory|>]]]];
    bareExecuteRequest[graphs,OptionValue["ParallelWorkers"],OptionValue["CliffordBackend"],False,prepared,context]];
(* Explicitly supplied reduction stages carry their mathematical context.
   Only this invocation's runtime capabilities are rebound. *)
CalculateBareMatrixElement[reduction_BareIntegralReductionResult,execution_Association,OptionsPattern[]] :=
  Module[{context,directory=OptionValue["StageDirectory"]},
    context=bareExecutionContext[reduction[[1,"IntegrationContext"]],execution];
    If[FailureQ[context],Return[context]];
    If[directory=!=None,Return[If[StringQ[directory],
      bareCalculateStages[reduction,execution,directory,OptionValue["ParallelWorkers"],None],
      Failure["ExistingStageDirectoryRequired",<|"Directory"->directory|>]]]];
    EvaluateBareIntegralCollection[reduction,"ParallelWorkers"->OptionValue["ParallelWorkers"],
      "Execution"->execution]];
CalculateBareMatrixElement[___] := Failure["BareCalculationInputAndExecutionRequired",<||>];
