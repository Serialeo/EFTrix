(* Complete current-source enumeration and assembly, with no integration
   policy. A model supplies the operator, cut rules, prescription and support.
   The ordinary return retains only unevaluated IntegralTaskIR mathematics.
   Cut graphs are retained only when explicitly requested for contribution
   reporting; compiled problems and forward graphs remain construction-local. *)
ClearAll[bareSourcePrepareCut,bareSourceWork,bareRunSourceQueue,
  bareRunRequest,bareSourcePackRealization,$bareSourceContexts,$bareSourceAggregationContexts,BuildBareIntegralSources];
$bareSourceContexts=<||>;
$bareSourceAggregationContexts=<||>;
Options[BuildBareIntegralSources]={"CliffordBackend"->None,"RetainCutGraphs"->False,"ParallelWorkers"->1};

bareSourcePrepareCut[cut_CutGraphIR,shared_Association] := Module[
  {routing,measurement,kinematics,context},
  routing=RouteCutGraphMomenta[cut,shared["SourceContract"]];If[FailureQ[routing],Return[routing]];
  measurement=CompileMeasurement[shared["Measurement"],cut,routing];If[FailureQ[measurement],Return[measurement]];
  kinematics=CompileCutStateKinematics[shared["CutStateKinematics"],cut,routing];
  If[FailureQ[kinematics],Return[kinematics]];
  context=PrepareBareIntegrandAssembly[shared["Problem"],cut,routing,measurement,kinematics,
    "CliffordBackend"->shared["CliffordBackend"]];
  If[FailureQ[context],context,KeyDrop[context[[1]],"Problem"]]
];

(* A worker sends each exact fixed context once per cut. Local context numbers
   are scoped to that worker and cut; they are never mathematical equality
   proofs. The controller compares new contexts with SameQ before interning. *)
bareSourcePackRealization[cutIndex_,source_OnShellPhaseSpaceIR] := Module[
  {fixed,member,contexts,index,packet,context},
  member=calculationPhaseSpaceAggregationMember[source];
  If[FailureQ[member],Return[member]];
  context=calculationPhaseSpaceAggregationContext[source[[2]]];
  If[FailureQ[context],Return[context]];
  fixed=context["Fixed"];
  contexts=Lookup[$bareSourceAggregationContexts,cutIndex,{}];
  index=SelectFirst[Range[Length[contexts]],SameQ[contexts[[#]],fixed]&,None];
  packet=<|"Member"->member|>;
  If[index===None,
    AppendTo[contexts,fixed];index=Length[contexts];
    AssociateTo[$bareSourceAggregationContexts,cutIndex->contexts];
    packet=Join[packet,context]];
  Join[packet,<|"ContextIndex"->index|>]
];

(* The registry belongs only to this invocation's owned kernels (or a local
   Block). A cut context is installed once per worker, never once per choice.
   Completed-cut entries are released on the worker's next packet. *)
bareSourceWork[packet_Association,shared_Association] := Module[
  {stage=packet["Stage"],cutIndex=packet["CutIndex"],value,bare,materialized,context,aggregated},
  KeyDropFrom[$bareSourceContexts,Lookup[packet,"ReleaseContexts",{}]];
  KeyDropFrom[$bareSourceAggregationContexts,Lookup[packet,"ReleaseContexts",{}]];
  If[KeyExistsQ[packet,"Context"],AssociateTo[$bareSourceContexts,cutIndex->packet["Context"]]];
  value=Switch[stage,
    "Prepare",
      context=bareSourcePrepareCut[packet["Cut"],shared];
      If[!FailureQ[context],AssociateTo[$bareSourceContexts,cutIndex->context]];context,
    "Realization",
      If[!KeyExistsQ[$bareSourceContexts,cutIndex],Return[Failure["BareSourceContextNotInstalled",<||>]]];
      context=Join[$bareSourceContexts[cutIndex],<|"Problem"->shared["Problem"]|>];
      bare=assemblyBareIntegrandAt[context["CutGraph"][[1]],context,packet["RealizationIndex"]];
      If[FailureQ[bare],Return[bare]];
      materialized=rapidityMaterializeCutPhaseSpaceIntegrand[
        bare,
        shared["RapidityContext"]
      ];
      bare=.;
      If[FailureQ[materialized],Return[materialized]];
      value=calculationReduceCutPhaseSpace[materialized];
      materialized=.;
      If[FailureQ[value],Return[value]];
      bareSourcePackRealization[cutIndex,value],
    "Admission",
      integralSourcePreparation[packet["Input"],
        integralTaskMathematicalInput[packet["Input"],packet["SourceBinding"]],
        shared["IntegrationContext"],shared["Endpoint"]],
    "Integral",
      value=integralCollectionWork[packet];If[FailureQ[value],Return[value]];value["Value"],
    "Aggregate",
      aggregated=calculationPhaseSpaceCloseAggregate/@packet["Groups"];
      If[AnyTrue[aggregated,FailureQ],Return[Failure["BareSourceAggregationFailed",<|"Cause"->aggregated|>]]];
      value=integralTaskFromContract[#,shared["Problem"][[1]],shared["RequestContract"]]&/@aggregated;
      aggregated=.;value,
    _,Failure["UnknownBareSourceWorkStage",<|"Stage"->stage|>]
  ];
  If[!FreeQ[value,_Failure|$Failed|$Aborted],
    Failure["BareSourceWorkFailed",<|"Stage"->stage,"CutIndex"->cutIndex,"Cause"->value|>],
    Join[KeyTake[packet,{"Stage","CutIndex","RealizationIndex"}],<|"Value"->value|>]]
];

bareRunSourceQueue[cuts_List,shared_Association,workers_Integer] := Module[
  {units,expected=<||>,contexts=<||>,counts=<||>,finished=<||>,groups=<||>,received=<||>,groupBindings=<||>,nextRealization=<||>,
   known=<||>,workerKeys=<||>,nextID=Length[cuts],nextItems={},cutTasks=<||>,
   enqueue,prepare,bind,accept,worker,run,add,allTasks,workBindings,
   streaming=KeyExistsQ[shared,"IntegrationContext"],stream=bareStreamState[],addIntegral},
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
      {"Stage","CutIndex","RealizationIndex","SourceIndices","SourceBinding","Kind","Group"}]];
    KeyDrop[packet,{"SourceIndices","Group"}]]];
  bind=Function[{index,packet,kernel},Module[{key=ToString[kernel,InputForm],sent,release,p=packet,c=packet["CutIndex"]},
    sent=Lookup[known,key,{}];release=Complement[sent,Keys[contexts]];
    sent=Complement[sent,release];
    If[packet["Stage"]==="Realization" && !MemberQ[sent,c],
      If[!KeyExistsQ[contexts,c],Return[Failure["BareSourceDispatchContextMissing",<||>],Module]];
      AssociateTo[p,"Context"->contexts[c]];AppendTo[sent,c]];
    AssociateTo[known,key->sent];AssociateTo[workerKeys,index->key];
    Join[p,<|"ReleaseContexts"->release|>]]];
  accept=Function[{index,response},Module[{binding=expected[index],stage,c,value,n,i,key,actualKey,member,localIndex,bindings,g,fixed,updated,ready},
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
        AssociateTo[groups,c->{}];AssociateTo[received,c-><||>];AssociateTo[groupBindings,c-><||>];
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
          g=SelectFirst[Range[Length[groups[c]]],SameQ[groups[c][[#]]["Fixed"],fixed]&,None];
          If[g===None,
            groups[[Key[c]]]=Append[groups[c],<|"Fixed"->fixed,"ConstraintSystems"->value["ConstraintSystems"],"Members"-><||>|>];
            g=Length[groups[c]]];
          AssociateTo[bindings,localIndex->g];
          groupBindings[[Key[c]]]=Append[groupBindings[c],key->bindings],
          If[!KeyExistsQ[bindings,localIndex],
            Return[Failure["BareSourceAggregationContextMissing",<||>],Module]];
          g=bindings[localIndex]];
        updated=calculationPhaseSpaceAccumulateMember[groups[c][[g]],i,member];
        If[FailureQ[updated],Return[updated,Module]];
        groups[[Key[c],g]]=updated;
        received[[Key[c]]]=Append[received[c],i->True];finished[[Key[c]]]++;
        If[nextRealization[c]<=counts[c],
          add[{<|"Stage"->"Realization","CutIndex"->c,
            "RealizationIndex"->nextRealization[c]|>}];nextRealization[[Key[c]]]++];
        If[finished[c]===counts[c],
          If[Sort[Keys[received[c]]]=!=Range[counts[c]],
            Return[Failure["BareSourceRealizationCoverageMismatch",<||>],Module]];
          add[{<|"Stage"->"Aggregate","CutIndex"->c,
            "Groups"->SortBy[groups[c],Min[Keys[#["Members"]]]&]|>}];
          KeyDropFrom[groups,c];KeyDropFrom[received,c];KeyDropFrom[groupBindings,c];KeyDropFrom[contexts,c]],
      "Aggregate",
        If[!ListQ[value] || !AllTrue[value,MatchQ[#,_IntegralTaskIR]&],
          Return[Failure["BareSourceIntegralTasksRequired",<||>],Module]];
        If[streaming,
          ready=bareStreamRegister[stream,value,c];If[FailureQ[ready],Return[ready,Module]];
          add[ready];AssociateTo[cutTasks,c->(First/@value)];
          If[Length[cutTasks]===Length[cuts],stream[["SourceComplete"]]=True],
          AssociateTo[cutTasks,c->value]],
      "Admission",
        If[!AssociationQ[value],Return[Failure["IntegralAdmissionRequired",<||>],Module]];
        ready=bareStreamAdmit[stream,First[binding["SourceIndices"]],binding["SourceBinding"],value];
        If[FailureQ[ready],Return[ready,Module]];addIntegral[ready],
      "Integral",
        ready=integralExecutionAccept[stream[["Execution"]],
          KeyTake[binding,{"Kind","Group","SourceIndices"}],value];
        If[FailureQ[ready],Return[ready,Module]];addIntegral[ready]
    ];
    If[streaming,
      ready=bareStreamClose[stream];If[FailureQ[ready],Return[ready,Module]];addIntegral[ready]];
    KeyDropFrom[expected,index];KeyDropFrom[workerKeys,index];Null]];
  enqueue=Function[{index,value},With[{ready=nextItems},nextItems={};ready]];
  worker=With[{sharedData=shared},Function[packet,bareSourceWork[packet,sharedData]]];
  run=Block[{$bareSourceContexts=<||>,$bareSourceAggregationContexts=<||>},executionRunBoundedQueue[Range[Length[cuts]],worker,workers,
    prepare,accept,<|"UseWorkers"->(workers>1),"BindPacket"->bind,"Enqueue"->enqueue,"EnqueuePosition"->"Front",
      "WorkerCleanup"->Function[Null,$bareSourceContexts=<||>;$bareSourceAggregationContexts=<||>;Null]|>]];
  If[FailureQ[run],Return[Failure["BareSourceSchedulingIncomplete",<|
    "Cause"->run,"WorkBindings"->workBindings,"CutIDs"->(First/@cuts),
    "EnumeratedRealizationCounts"->counts,"ScheduledRealizationCounts"->Map[#-1&,nextRealization],"CompletedRealizationCounts"->finished,
    "CompletedCutIndices"->Keys[cutTasks],
    "PendingIntegralAdmissions"->If[streaming,stream["PendingAdmissions"],0],
    "CompletedIntegralSourceIndices"->If[streaming,stream["Execution"]["CompletedIndices"],{}],
    "UnpreparedCutIndices"->Complement[Range[Length[cuts]],Keys[counts]]|>]]];
  If[Sort[Keys[cutTasks]]=!=Range[Length[cuts]] || contexts=!=<||> || groups=!=<||> || received=!=<||> || groupBindings=!=<||>,
    Return[Failure["BareSourceCollectionCoverageMismatch",<||>]]];
  If[streaming,Return[bareStreamFinish[stream]]];
  allTasks=Flatten[Lookup[cutTasks,Range[Length[cuts]]],1];
  If[!DuplicateFreeQ[First/@allTasks],Failure["DuplicateBareIntegralTaskIdentity",<||>],allTasks]
];

bareRunRequest[declaration_Association,qgraf_QGRAFBackend,requestedWorkers_,cliffordBackend_,retainCutGraphs_,integration_] :=
 Catch[Module[
  {
    required,
    check,
    request,
    problem,
    compiled,
    job,
    records,
    graphs,
    cuts,
    parallelWorkers,
    shared,
    tasks = {}
  },
  required = {"Model", "SourceContract", "Request", "Measurement",
    "CutStateKinematics", "CutScheme"};
  If[
    ! BooleanQ[retainCutGraphs],
    Return[Failure[
      "BooleanRetainCutGraphsRequired",
      <|"RetainCutGraphs" -> retainCutGraphs|>
    ], Module]
  ];
  parallelWorkers = executionWorkerCount[
    requestedWorkers
  ];
  If[FailureQ[parallelWorkers], Return[parallelWorkers, Module]];
  If[Sort[Keys[declaration]] =!= Sort[required],
    Return[Failure["CompletePhysicalDeclarationRequired", <|"RequiredKeys" -> required|>], Module]];
  check[value_, stage_] := If[! FreeQ[value, _Failure | $Failed | $Aborted],
    Throw[Failure["BareSourceConstructionFailed", <|"Stage" -> stage,
      "Cause" -> value|>], bareSourceConstructionTag], value];
  request = declaration["Request"];
  If[! MatchQ[request, CalculationRequest[_, _Association]] ||
      Lookup[request[[2]], "TargetStage", None] =!= "Bare" ||
      Lookup[request[[2]], "Renormalization", None] =!= None,
    Return[Failure["BareRequestWithoutCountertermsRequired", <||>], Module]];

  compiled = check[compileMatrixElementProblemWithContext[declaration["Model"],
    declaration["SourceContract"], request], "Compile"];
  problem=compiled["Problem"];
  job = check[CompileQGRAF36Job[problem[[1]], problem, qgraf], "GraphJob"];
  check[RunQGRAF36[job], "GraphExecution"];
  records = check[ParseQGRAF36Output[job], "GraphParsingAndCommunicationCleanup"];
  graphs = MapIndexed[
    check[BuildForwardGraphIRFromQGRAF[{problem[[1]], First[#2]}, problem, #1],
      "ForwardGraph"] &, records];
  cuts = check[Flatten[BuildCutGraphRecords[problem, #, declaration["CutScheme"]] & /@ graphs, 1],
    "PhysicalCuts"];
  (* QGRAF records and the separate forward-graph list have no consumer after
     physical cuts are materialized.  Do not keep parallel construction trees
     alive through realization assembly and integral-task construction. *)
  records =.;
  graphs =.;
  job =.;

  shared = <|
    "RequestContract" -> compiled["RequestContract"],
    "RapidityContext" -> check[rapidityContext[problem[[2]]],"RapidityContext"],
    "Problem" -> problem,
    "SourceContract" -> declaration["SourceContract"],
    "Measurement" -> declaration["Measurement"],
    "CutStateKinematics" -> declaration["CutStateKinematics"],
    "CliffordBackend" -> cliffordBackend
  |>;
  If[AssociationQ[integration],shared=Join[shared,<|"IntegrationContext"->integration,
    "Endpoint"->Unique["scalarEndpoint$"]|>]];
  compiled=.;
  tasks=check[bareRunSourceQueue[cuts,shared,parallelWorkers],"SourceScheduling"];
  shared=.;problem=.;

  If[AssociationQ[integration],Return[tasks,Module]];
  If[
    TrueQ[retainCutGraphs],
    <|"IntegralTasks" -> tasks, "CutGraphs" -> cuts|>,
    <|"IntegralTasks" -> tasks|>
  ]
 ], bareSourceConstructionTag];
BuildBareIntegralSources[declaration_Association,qgraf_QGRAFBackend,OptionsPattern[]] :=
  bareRunRequest[declaration,qgraf,OptionValue["ParallelWorkers"],OptionValue["CliffordBackend"],
    OptionValue["RetainCutGraphs"],None];
BuildBareIntegralSources[___] := Failure["PhysicalDeclarationAndExplicitGraphBackendRequired", <||>];
