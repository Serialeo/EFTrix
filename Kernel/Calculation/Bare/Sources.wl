(* Complete current-source enumeration and assembly, with no integration
   policy. A model supplies the operator, cut rules, prescription and support.
   The ordinary return retains only unevaluated IntegralTaskIR mathematics.
   Cut graphs are retained only when explicitly requested for contribution
   reporting; compiled problems and forward graphs remain construction-local. *)
ClearAll[bareSourcePrepareCut,bareSourceWork,bareSourceConstructTasks,
  $bareSourceContexts,BuildBareIntegralSources];
$bareSourceContexts=<||>;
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

(* The registry belongs only to this invocation's owned kernels (or a local
   Block). A cut context is installed once per worker, never once per choice.
   Completed-cut entries are released on the worker's next packet. *)
bareSourceWork[packet_Association,shared_Association] := Module[
  {stage=packet["Stage"],cutIndex=packet["CutIndex"],value,bare,context,aggregated},
  KeyDropFrom[$bareSourceContexts,Lookup[packet,"ReleaseContexts",{}]];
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
      bare=rapidityApplyFromContext[bare,shared["Problem"][[1]],shared["RapidityContext"]];
      If[FailureQ[bare],Return[bare]];
      value=ReduceCutPhaseSpace[bare];bare=.;value,
    "Aggregate",
      aggregated=calculationPhaseSpaceAggregateCompatible[packet["Sources"]];
      If[FailureQ[aggregated],Return[aggregated]];
      value=integralTaskFromContract[#,shared["Problem"][[1]],shared["RequestContract"]]&/@aggregated;
      aggregated=.;value,
    _,Failure["UnknownBareSourceWorkStage",<|"Stage"->stage|>]
  ];
  If[!FreeQ[value,_Failure|$Failed|$Aborted],
    Failure["BareSourceWorkFailed",<|"Stage"->stage,"CutIndex"->cutIndex,"Cause"->value|>],
    Join[KeyTake[packet,{"Stage","CutIndex","RealizationIndex"}],<|"Value"->value|>]]
];

bareSourceConstructTasks[cuts_List,shared_Association,workers_Integer] := Module[
  {units,expected=<||>,contexts=<||>,counts=<||>,finished=<||>,shells=<||>,nextRealization=<||>,
   known=<||>,workerKeys=<||>,nextID=Length[cuts],nextItems={},cutTasks=<||>,
   enqueue,prepare,bind,accept,worker,run,add,allTasks,workBindings},
  units=AssociationThread[Range[Length[cuts]],MapIndexed[
    <|"Stage"->"Prepare","CutIndex"->First[#2],"Cut"->#1|>&,cuts]];
  workBindings=Map[KeyTake[#,{"Stage","CutIndex","RealizationIndex"}]&,units];
  add[records_List] := Module[{ids=Range[nextID+1,nextID+Length[records]]},
    AssociateTo[workBindings,AssociationThread[ids,
      KeyTake[#,{"Stage","CutIndex","RealizationIndex"}]&/@records]];
    AssociateTo[units,AssociationThread[ids,records]];nextID+=Length[records];nextItems=Join[nextItems,ids]];
  prepare=Function[{index,id},Module[{packet=units[id]},
    KeyDropFrom[units,id];AssociateTo[expected,index->KeyTake[packet,{"Stage","CutIndex","RealizationIndex"}]];
    packet]];
  bind=Function[{index,packet,kernel},Module[{key=ToString[kernel,InputForm],sent,release,p=packet,c=packet["CutIndex"]},
    sent=Lookup[known,key,{}];release=Complement[sent,Keys[contexts]];
    sent=Complement[sent,release];
    If[packet["Stage"]==="Realization" && !MemberQ[sent,c],
      If[!KeyExistsQ[contexts,c],Return[Failure["BareSourceDispatchContextMissing",<||>],Module]];
      AssociateTo[p,"Context"->contexts[c]];AppendTo[sent,c]];
    AssociateTo[known,key->sent];AssociateTo[workerKeys,index->key];
    Join[p,<|"ReleaseContexts"->release|>]]];
  accept=Function[{index,response},Module[{binding=expected[index],stage,c,value,n,i,key,actualKey},
    If[!AssociationQ[response] || !KeyExistsQ[response,"Value"] ||
        KeyTake[response,Keys[binding]]=!=binding,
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
        AssociateTo[shells,c-><||>];AssociateTo[nextRealization,c->(Min[workers,n]+1)];
        key=workerKeys[index];AssociateTo[known,key->Union[Lookup[known,key,{}],{c}]];
        add[Table[<|"Stage"->"Realization","CutIndex"->c,"RealizationIndex"->i|>,{i,Min[workers,n]}]],
      "Realization",
        i=binding["RealizationIndex"];
        actualKey=assemblyRealizationKey[cuts[[c,1]],
          assemblyChoiceCombinationAt[contexts[c]["Shared"]["RealizationGroups"],i]];
        If[!MatchQ[value,_OnShellPhaseSpaceIR] ||
            value[[1]]=!=assemblyBareIntegrandID[cuts[[c,1]],actualKey] || KeyExistsQ[shells[c],i],
          Return[Failure["BareSourceRealizationCoverageMismatch",<||>],Module]];
        shells[[Key[c]]]=Append[shells[c],i->value];finished[[Key[c]]]++;
        If[nextRealization[c]<=counts[c],
          add[{<|"Stage"->"Realization","CutIndex"->c,
            "RealizationIndex"->nextRealization[c]|>}];nextRealization[[Key[c]]]++];
        If[finished[c]===counts[c],
          add[{<|"Stage"->"Aggregate","CutIndex"->c,"Sources"->Values[KeySort[shells[c]]]|>}];
          KeyDropFrom[shells,c];KeyDropFrom[contexts,c]],
      "Aggregate",
        If[!ListQ[value] || !AllTrue[value,MatchQ[#,_IntegralTaskIR]&],
          Return[Failure["BareSourceIntegralTasksRequired",<||>],Module]];
        AssociateTo[cutTasks,c->value]
    ];
    KeyDropFrom[expected,index];KeyDropFrom[workerKeys,index];Null]];
  enqueue=Function[{index,value},With[{ready=nextItems},nextItems={};ready]];
  worker=With[{sharedData=shared},Function[packet,bareSourceWork[packet,sharedData]]];
  run=Block[{$bareSourceContexts=<||>},executionRunBoundedQueue[Range[Length[cuts]],worker,workers,
    prepare,accept,<|"UseWorkers"->(workers>1),"BindPacket"->bind,"Enqueue"->enqueue,"EnqueuePosition"->"Front",
      "WorkerCleanup"->Function[Null,$bareSourceContexts=<||>;Null]|>]];
  If[FailureQ[run],Return[Failure["BareSourceSchedulingIncomplete",<|
    "Cause"->run,"WorkBindings"->workBindings,"CutIDs"->(First/@cuts),
    "EnumeratedRealizationCounts"->counts,"ScheduledRealizationCounts"->Map[#-1&,nextRealization],"CompletedRealizationCounts"->finished,
    "CompletedCutIndices"->Keys[cutTasks],
    "UnpreparedCutIndices"->Complement[Range[Length[cuts]],Keys[counts]]|>]]];
  If[Sort[Keys[cutTasks]]=!=Range[Length[cuts]] || contexts=!=<||> || shells=!=<||>,
    Return[Failure["BareSourceCollectionCoverageMismatch",<||>]]];
  allTasks=Flatten[Lookup[cutTasks,Range[Length[cuts]]],1];
  If[!DuplicateFreeQ[First/@allTasks],Failure["DuplicateBareIntegralTaskIdentity",<||>],allTasks]
];

BuildBareIntegralSources[declaration_Association, qgraf_QGRAFBackend, OptionsPattern[]] :=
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
    retainCutGraphs,
    parallelWorkers,
    cliffordBackend,
    shared,
    tasks = {}
  },
  required = {"Model", "SourceContract", "Request", "Measurement",
    "CutStateKinematics", "CutScheme"};
  retainCutGraphs = OptionValue["RetainCutGraphs"];
  If[
    ! BooleanQ[retainCutGraphs],
    Return[Failure[
      "BooleanRetainCutGraphsRequired",
      <|"RetainCutGraphs" -> retainCutGraphs|>
    ], Module]
  ];
  parallelWorkers = executionWorkerCount[
    OptionValue["ParallelWorkers"]
  ];
  If[FailureQ[parallelWorkers], Return[parallelWorkers, Module]];
  cliffordBackend = OptionValue["CliffordBackend"];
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
  compiled=.;
  tasks=check[bareSourceConstructTasks[cuts,shared,parallelWorkers],"SourceScheduling"];
  shared=.;problem=.;

  If[
    TrueQ[retainCutGraphs],
    <|"IntegralTasks" -> tasks, "CutGraphs" -> cuts|>,
    <|"IntegralTasks" -> tasks|>
  ]
 ], bareSourceConstructionTag];
BuildBareIntegralSources[___] := Failure["PhysicalDeclarationAndExplicitGraphBackendRequired", <||>];
