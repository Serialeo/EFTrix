(* Request orchestration owns source/mathematics hand-off, the shared queue
   and requested final return. Sources produces physics-derived tasks;
   Integration owns admission, mathematical readiness and evaluation. *)
ClearAll[bareRequestWork,bareExecuteRequestQueue,bareExecuteRequest,
  BuildBareIntegralSources,CalculateBareMatrixElement];

bareRequestWork[packet_Association,integration_] := Module[{value},
  value=If[MemberQ[{"Admission","Integral"},packet["Stage"]],
    bareReleaseSourceContexts[];
    With[{result=integralCollectionWork[packet,integration]},If[FailureQ[result],result,result["Value"]]],
    bareSourceWork[packet]];
  If[!FreeQ[value,_Failure|$Failed|$Aborted],
    Failure["BareRequestWorkFailed",Join[KeyTake[packet,{"Stage","CutIndex"}],<|"Cause"->value|>]],
    Join[KeyTake[packet,{"Stage","CutIndex","RealizationIndex"}],<|"Value"->value|>]]
];

bareExecuteRequestQueue[cuts_List,shared_Association,workers_Integer,integration_] := Module[
  {units,expected=<||>,contexts=<||>,counts=<||>,finished=<||>,groups=<||>,groupIndices=<||>,received=<||>,groupBindings=<||>,nextRealization=<||>,
   known=<||>,sharedStages=<||>,workerKeys=<||>,nextID=Length[cuts],nextItems={},cutTasks=<||>,
   enqueue,prepare,bind,accept,worker,run,add,allTasks,workBindings,
   streaming=AssociationQ[integration],stream=bareStreamState[],addIntegral},
  units=AssociationThread[Range[Length[cuts]],MapIndexed[
    <|"Stage"->"Prepare","CutIndex"->First[#2],"Cut"->#1|>&,cuts]];
  workBindings=Map[KeyTake[#,{"Stage","CutIndex","RealizationIndex"}]&,units];
  add[records_List] := Module[{ids=Range[nextID+1,nextID+Length[records]]},
    AssociateTo[workBindings,AssociationThread[ids,
      KeyTake[#,{"Stage","CutIndex","RealizationIndex","SourceIndices","Kind","Group"}]&/@records]];
    AssociateTo[units,AssociationThread[ids,records]];nextID+=Length[records];nextItems=Join[nextItems,ids]];
  addIntegral[packets_List] := add[Join[#,<|"Stage"->"Integral","CutIndex"->0|>]&/@packets];
  prepare=Function[{index,id},Module[{packet=units[id]},
    KeyDropFrom[units,id];AssociateTo[expected,index->KeyTake[packet,
      {"Stage","CutIndex","RealizationIndex","SourceIndices","Kind","Group"}]];
    KeyDrop[packet,{"SourceIndices","Group"}]]];
  bind=Function[{index,packet,kernel},Module[{key=ToString[kernel,InputForm],sent,release,p=packet,c=packet["CutIndex"],stage=packet["Stage"],payload},
    sent=Lookup[known,key,{}];
    If[MemberQ[{"Admission","Integral"},stage],
      sent={};KeyDropFrom[sharedStages,key];
      Do[groupBindings[[Key[openCut]]]=KeyDrop[groupBindings[openCut],key],{openCut,Keys[groupBindings]}],
      If[Lookup[sharedStages,key,None]=!=stage,
        payload=Switch[stage,
          "Prepare",KeyTake[shared,{"Problem","SourceContract","Measurement","CutStateKinematics","CliffordBackend"}],
          "Realization",KeyTake[shared,{"Problem","RapidityContext"}],
          "Aggregate",<|"ProblemID"->shared["Problem"][[1]],"RequestContract"->shared["RequestContract"]|>];
        AssociateTo[p,"Shared"->payload];AssociateTo[sharedStages,key->stage]]];
    release=Complement[sent,Keys[contexts]];
    sent=Complement[sent,release];
    If[packet["Stage"]==="Realization" && !MemberQ[sent,c],
      If[!KeyExistsQ[contexts,c],Return[Failure["BareSourceDispatchContextMissing",<||>],Module]];
      AssociateTo[p,"Context"->contexts[c]];AppendTo[sent,c]];
    AssociateTo[known,key->sent];AssociateTo[workerKeys,index->key];
    Join[p,<|"ReleaseContexts"->release|>]]];
  accept=Function[{index,response},Module[{binding=expected[index],stage,c,value,n,i,key,aggregationKey,actualKey,member,localIndex,bindings,g,fixed,updated,ready},
    If[!AssociationQ[response] || !KeyExistsQ[response,"Value"] ||
        KeyTake[response,{"Stage","CutIndex","RealizationIndex"}]=!=
          KeyTake[binding,{"Stage","CutIndex","RealizationIndex"}],
      Return[Failure["BareSourceResponseBindingMismatch",<||>],Module]];
    stage=binding["Stage"];c=binding["CutIndex"];value=response["Value"];
    Switch[stage,
      "Prepare",
        If[!AssociationQ[value] || Lookup[value,"CutGraph",None]=!=cuts[[c]] ||
            !AssociationQ[Lookup[value,"Shared",None]],
          Return[Failure["BareSourcePreparedContextMismatch",<||>],Module]];
        n=Lookup[value["Shared"],"RealizationCount",None];
        If[!IntegerQ[n] || n<1,Return[Failure["BareSourceRealizationCountRequired",<||>],Module]];
        AssociateTo[contexts,c->value];AssociateTo[counts,c->n];AssociateTo[finished,c->0];
        AssociateTo[groups,c-><||>];AssociateTo[groupIndices,c-><||>];AssociateTo[received,c-><||>];AssociateTo[groupBindings,c-><||>];
        AssociateTo[nextRealization,c->(Min[workers,n]+1)];
        key=workerKeys[index];AssociateTo[known,key->Union[Lookup[known,key,{}],{c}]];
        add[Table[<|"Stage"->"Realization","CutIndex"->c,"RealizationIndex"->i|>,{i,Min[workers,n]}]],
      "Realization",
        i=binding["RealizationIndex"];
        actualKey=assemblyRealizationKey[cuts[[c,1]],
          assemblyChoiceCombinationAt[contexts[c]["Shared"]["RealizationGroups"],i]];
        If[!AssociationQ[value] || !AssociationQ[Lookup[value,"Member",None]] ||
            !IntegerQ[Lookup[value,"ContextIndex",None]],
          Return[Failure["BareSourceRealizationPacketRequired",<||>],Module]];
        member=value["Member"];localIndex=value["ContextIndex"];
        If[Lookup[member,"ID",None]=!=assemblyBareIntegrandID[cuts[[c,1]],actualKey] ||
            !AssociationQ[Lookup[member,"Provenance",None]] ||
            Lookup[member["Provenance"],"RealizationKey",None]=!=actualKey ||
            !ContainsAll[Keys[member],{"Expression","PolePrescriptions"}] || KeyExistsQ[received[c],i],
          Return[Failure["BareSourceRealizationCoverageMismatch",<||>],Module]];
        key=workerKeys[index];bindings=Lookup[groupBindings[c],key,<||>];
        If[KeyExistsQ[value,"Fixed"],
          fixed=value["Fixed"];
          If[!AssociationQ[fixed] || !ListQ[Lookup[value,"ConstraintSystems",None]] ||
              localIndex=!=Length[bindings]+1,
            Return[Failure["BareSourceAggregationContextMismatch",<||>],Module]];
          aggregationKey=bareAggregationDomain[fixed];
          g=Lookup[groupIndices[c],aggregationKey,None];
          If[g===None,
            g=Length[groups[c]]+1;
            With[{cut=c},integralExecutionAssociate[groups[[Key[cut]]],
              g-><|"Fixed"->fixed,"ConstraintSystems"->value["ConstraintSystems"],"Members"-><||>|>]];
            With[{cut=c},integralExecutionAssociate[groupIndices[[Key[cut]]],aggregationKey->g]]];
          AssociateTo[bindings,localIndex->g];
          groupBindings[[Key[c]]]=Append[groupBindings[c],key->bindings],
          If[!KeyExistsQ[bindings,localIndex],
            Return[Failure["BareSourceAggregationContextMissing",<||>],Module]];
          g=bindings[localIndex]];
        updated=calculationPhaseSpaceAccumulateMember[groups[c][g],i,member];
        If[FailureQ[updated],Return[updated,Module]];
        groups[[Key[c],Key[g]]]=updated;
        received[[Key[c]]]=Append[received[c],i->True];finished[[Key[c]]]++;
        If[nextRealization[c]<=counts[c],
          add[{<|"Stage"->"Realization","CutIndex"->c,
            "RealizationIndex"->nextRealization[c]|>}];nextRealization[[Key[c]]]++];
        If[finished[c]===counts[c],
          If[Sort[Keys[received[c]]]=!=Range[counts[c]],
            Return[Failure["BareSourceRealizationCoverageMismatch",<||>],Module]];
          add[{<|"Stage"->"Aggregate","CutIndex"->c,
            "Groups"->SortBy[Values[groups[c]],Min[Keys[#["Members"]]]&]|>}];
          KeyDropFrom[groups,c];KeyDropFrom[groupIndices,c];KeyDropFrom[received,c];KeyDropFrom[groupBindings,c];KeyDropFrom[contexts,c]],
      "Aggregate",
        If[!MatchQ[value,{__IntegralTaskIR}],
          Return[Failure["BareSourceIntegralTasksRequired",<||>],Module]];
        If[!AllTrue[value,#[[2,"ContributionIdentity","ProblemSignature"]]===Hash[shared["Problem"][[1]],"SHA256"] &&
            #[[2,"ContributionIdentity","CutGraphSignature"]]===Hash[cuts[[c,1]],"SHA256"] &&
            #[[2,"ContributionIdentity","ContributionMetadata"]]===cuts[[c,2,"ContributionMetadata"]]&],
          Return[Failure["BareSourceCutTaskBindingMismatch",<||>],Module]];
        If[streaming,
          ready=bareStreamRegister[stream,value,c];If[FailureQ[ready],Return[ready,Module]];
          add[ready];AssociateTo[cutTasks,c->(First/@value)];
          If[Length[cutTasks]===Length[cuts],
            ready=integralExecutionSealSources[stream[["Execution"]]];
            If[FailureQ[ready],Return[ready,Module]];addIntegral[ready]],
          AssociateTo[cutTasks,c->value]],
      "Admission"|"Integral",
        ready=integralExecutionAccept[stream[["Execution"]],
          KeyTake[binding,{"Kind","Group","SourceIndices"}],value];
        If[FailureQ[ready],Return[ready,Module]];addIntegral[ready]
    ];
    KeyDropFrom[expected,index];KeyDropFrom[workerKeys,index];KeyDropFrom[workBindings,index];Null]];
  enqueue=Function[{index,value},With[{ready=nextItems},nextItems={};ready]];
  worker=With[{sharedContext=If[streaming,Append[integration,"Endpoint"->Unique["scalarEndpoint$"]],None]},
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
  If[Sort[Keys[cutTasks]]=!=Range[Length[cuts]] || contexts=!=<||> || groups=!=<||> || groupIndices=!=<||> || received=!=<||> || groupBindings=!=<||>,
    Return[Failure["BareSourceCollectionCoverageMismatch",<||>]]];
  If[streaming,Return[bareStreamFinish[stream]]];
  allTasks=Flatten[Lookup[cutTasks,Range[Length[cuts]]],1];
  If[!DuplicateFreeQ[First/@allTasks],Failure["DuplicateBareIntegralTaskIdentity",<||>],allTasks]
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

Options[CalculateBareMatrixElement]={"ParallelWorkers"->1,"CliffordBackend"->None};
CalculateBareMatrixElement[declaration_Association,qgraf_QGRAFBackend,context_Association,OptionsPattern[]] :=
  Module[{prepared=integralPrepareContext[context],graphs,request=Lookup[declaration,"Request",None]},
    If[FailureQ[prepared],Return[prepared]];
    If[!MatchQ[request,CalculationRequest[_,_Association]] ||
        Lookup[request[[2]],"TargetStage",None]=!="Bare" ||
        Lookup[request[[2]],"Renormalization",None]=!=None,
      Return[Failure["BareRequestWithoutCountertermsRequired",<||>]]];
    graphs=GenerateMatrixElementGraphs[declaration,qgraf];If[FailureQ[graphs],Return[graphs]];
    bareExecuteRequest[graphs,OptionValue["ParallelWorkers"],OptionValue["CliffordBackend"],False,prepared,context]];
CalculateBareMatrixElement[___] := Failure["PhysicalDeclarationGraphBackendAndIntegrationContextRequired",<||>];
