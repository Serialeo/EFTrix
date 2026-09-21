(* One controller for bounded independent work. Request-owned kernels load
   source once; each stage installs and releases its own immutable context.
   Only item packets cross the link during work. User kernels are untouched.
   Nested/light sequential work uses the same failure and coverage boundary.
   Cancellation signals only owned links, receives cleanup outcomes for a
   bounded interval, then closes only owned kernels. *)
ClearAll[
  executionFailure, executionWorkerCount, executionWorkerValue,
  executionInitializeWorker, executionSendWork, executionCleanupWorkers,
  executionRunBoundedQueue, executionQueueInSession, executionQueueWork,
  $executionQueueRunning, executionMapBounded
];
$executionQueueRunning=False;

executionFailure[tag_, data_Association : <||>] := Failure[tag, data];

executionWorkerCount[value_] := If[IntegerQ[value] && value >= 1, value,
  executionFailure["PositiveParallelWorkerCountRequired",
    <|"ParallelWorkers" -> value|>]];

executionWorkerValue[function_Function, item_] := Block[
  {$HistoryLength = 0, $Assumptions = True}, CheckAbort[
  Catch[
    Module[{result = function[item]},
      If[MemberQ[{$Failed, $Aborted}, result],
        executionFailure["ParallelWorkFailed", <|"Cause" -> result|>], result]
    ],
    _, Function[{value, tag}, executionFailure["ParallelWorkThrew",
      <|"Cause" -> value, "Tag" -> tag|>]]
  ],
  executionFailure["ParallelWorkAborted"]
]];

(* Send/ReceiveIfReady target explicit KernelObjects and do not run the global
   ParallelSubmit queue. All captured context crosses the link only here. *)
executionInitializeWorker[kernel_, root_String, identity_Association, threads_] :=
  With[{directory=root,expected=identity,threadCount=threads},
    Parallel`Developer`Send[kernel,Block[{$HistoryLength=0,$Assumptions=True},Module[{loaded},
      loaded=Check[Needs["EFTrix`",FileNameJoin[{directory,"EFTrix.wl"}]];True,False];
      If[!TrueQ[loaded] || EFTrix`Private`$EFTrixLoadedSourceIdentity=!=expected,
        Failure["ParallelKernelInitializationFailed",<|"KernelID"->$KernelID|>],
        If[threadCount=!=Automatic,
          SetSystemOptions["ParallelOptions"->{"MKLThreadNumber"->threadCount,
            "ParallelThreadNumber"->threadCount}]];
        SetSystemOptions["ParallelOptions"->{"RelaunchFailedKernels"->False}];
        If[threadCount=!=Automatic && !AllTrue[{"MKLThreadNumber","ParallelThreadNumber"},
            (# /.("ParallelOptions"/.SystemOptions["ParallelOptions"]))===threadCount&],
          Failure["ParallelThreadControlUnavailable",<|"KernelID"->$KernelID|>],
          {"Initialized",$KernelID}]]
    ]]]];

executionSendWork[kernel_, index_Integer, item_] := With[{i = index, packet = item},
  Parallel`Developer`Send[kernel,
    {i, EFTrix`Private`executionWorkerValue[
      EFTrix`Private`$EFTrixWorkerFunction, packet]}
  ]
];

(* LinkInterrupt[...,3] sends an abort signal without discarding the worker's
   return packet. This lets backend CheckAbort/WithCleanup run and exposes a
   cleanup Failure. Abort[kernel] would flush that packet. No WaitAll drain. *)
executionCleanupWorkers[owned_List, active_List, seconds_] := Module[
  {pending = active, issues = {}, cancellations = {}, value, started = AbsoluteTime[], closed, remaining},
  pending = Select[pending, Function[entry,
    If[MemberQ[Kernels[], entry["Kernel"]], True,
      AppendTo[issues, <|"Stage" -> "WorkerUnavailable",
        "UnconfirmedWork" -> KeyDrop[entry, "Kernel"],
        "ExternalResourceCleanup" -> "Unconfirmed"|>]; False]
  ]];
  Scan[Function[entry,
    value = TimeConstrained[
      Check[LinkInterrupt[LinkObject[entry["Kernel"]], 3], $Failed], seconds, $Failed];
    If[value === $Failed, AppendTo[issues,
      <|"Stage" -> "CancelSignal", "Work" -> KeyDrop[entry, "Kernel"]|>]]
  ], pending];
  While[pending =!= {} && AbsoluteTime[] - started < seconds,
    pending = Select[pending, Function[entry,
      If[!MemberQ[Kernels[], entry["Kernel"]],
        AppendTo[issues, <|"Stage" -> "WorkerUnavailable",
          "UnconfirmedWork" -> KeyDrop[entry, "Kernel"],
          "ExternalResourceCleanup" -> "Unconfirmed"|>]; False,
        value = Check[Parallel`Developer`ReceiveIfReady[entry["Kernel"]], $Failed];
        If[value === Parallel`Developer`$NotReady || value === $Failed, True,
          AppendTo[cancellations, <|"Work" -> KeyDrop[entry, "Kernel"], "Result" -> value|>];
          False
        ]
      ]
    ]];
    If[pending =!= {}, Pause[0.01]]
  ];
  If[pending =!= {}, AppendTo[issues, <|
    "Stage" -> "CancellationTimeout",
    "UnconfirmedWork" -> (KeyDrop[#, "Kernel"] & /@ pending),
    "ExternalResourceCleanup" -> "Unconfirmed"|>]];
  closed = TimeConstrained[
    Check[If[Intersection[owned, Kernels[]] =!= {}, CloseKernels[Intersection[owned, Kernels[]]]]; True, $Failed], seconds, $TimedOut];
  remaining = Intersection[owned, Kernels[]];
  If[closed =!= True || remaining =!= {}, AppendTo[issues,
    <|"Stage" -> "CloseOwnedKernels", "Result" -> closed,
      "RemainingOwnedKernels" -> remaining|>]];
  If[issues === {}, <|"CancelledWorkResults" -> cancellations|>,
    executionFailure["ParallelCleanupIncomplete", <|"Issues" -> issues,
      "CancelledWorkResults" -> cancellations|>]]
];

(* Work indices are stable identities, independent of dispatch priority.
   A front-enqueued successor can consume and release its inputs immediately. *)
executionRunBoundedQueue[items_List,function_Function,requestedWorkers_Integer,
    prepare_Function,accept_Function,limits_Association:<||>] := Module[
  {queueResult=None,outcome,run,progress=<|"DispatchAttemptedIndices"->{},
    "SubmittedIndices"->{},"CompletedIndices"->{},"UnsubmittedIndices"->Range[Length[items]],
    "UnconfirmedIndices"->{},"PeakInFlight"->0|>},
  (* Initialization and cleanup failures have the same coverage contract as
     work failures. No dispatched work exists until the queue has started. *)
  run[] := (queueResult=executionQueueInSession[items,function,requestedWorkers,prepare,accept,limits]);
  outcome=If[TrueQ[Lookup[limits,"UseWorkers",True]] && requestedWorkers>1 && $KernelID===0 &&
      !AssociationQ[$executionSession],
    WithExecutionSession[<|"ParallelWorkers"->requestedWorkers,
        "CleanupTimeSeconds"->Lookup[limits,"CleanupTimeSeconds",10]|>,run[]],run[]];
  If[!FailureQ[outcome] || MatchQ[outcome,Failure["ParallelExecutionIncomplete",_Association]],Return[outcome]];
  If[AssociationQ[queueResult],progress=KeyTake[queueResult,Keys[progress]]];
  If[MatchQ[queueResult,Failure["ParallelExecutionIncomplete",_Association]],
    progress=KeyTake[queueResult[[2]],Keys[progress]]];
  Failure["ParallelExecutionIncomplete",Join[progress,<|"Cause"->outcome|>]]
];

executionQueueInSession[items_List,function_Function,requestedWorkers_Integer,
    prepare_Function,accept_Function,limits_Association] :=
  If[TrueQ[Lookup[limits,"UseWorkers",True]] && requestedWorkers>1 && $KernelID===0,
    If[TrueQ[$executionQueueRunning],executionFailure["NestedControllerParallelQueue"],
      Block[{$executionQueueRunning=True},
        executionQueueWork[items,function,requestedWorkers,prepare,accept,limits]]],
    (* Local callbacks cannot consume another queue's in-flight responses. *)
    Block[{$executionActiveWorkers={},$executionQueueRunning=True},
      executionQueueWork[items,function,requestedWorkers,prepare,accept,limits]]];

executionQueueWork[items_List,function_Function,requestedWorkers_Integer,
    prepare_Function,accept_Function,limits_Association] := Module[
  {count=Length[items],queue=items,pending=Range[Length[items]],enqueue,bindPacket,
   finish,additions,newIndices,acceptWork=accept,workers,useWorkers,runSeconds,
   owned={},available={},attempted={},submitted={},completed={},results,peak=0,
   outcome,packet,sent,response,value,index,kernel,position,stop,run,poll,progress,
   priority,workerCleanup,stageResult,cleanup=True},
  workers=executionWorkerCount[requestedWorkers];If[FailureQ[workers],Return[workers]];
  enqueue=Lookup[limits,"Enqueue",None];
  bindPacket=Lookup[limits,"BindPacket",Function[{index,packet,kernel},packet]];
  workerCleanup=Lookup[limits,"WorkerCleanup",Function[Null,Null]];
  priority=Lookup[limits,"EnqueuePosition","Back"];
  If[!(enqueue===None || MatchQ[enqueue,_Function]) || !MatchQ[bindPacket,_Function] ||
      !MatchQ[workerCleanup,_Function] || !MemberQ[{"Front","Back"},priority],
    Return[executionFailure["InvalidParallelQueueCallbacks"]]];
  useWorkers=TrueQ[Lookup[limits,"UseWorkers",True]] && workers>1 && $KernelID===0;
  runSeconds=Lookup[limits,"RunTimeSeconds",Infinity];
  If[!(runSeconds===Infinity || (NumberQ[runSeconds] && TrueQ[runSeconds>0])),
    Return[executionFailure["InvalidParallelExecutionLimits"]]];
  If[useWorkers,
    If[!AssociationQ[$executionSession] || TrueQ[$executionSession["Failed"]],
      Return[executionFailure["ExecutionSessionUnavailable"]]];
    If[workers>$executionSession["ParallelWorkers"],Return[executionFailure["ExecutionSessionCapacityExceeded"]]];
    owned=Take[$executionSession["Kernels"],workers]];
  results=ConstantArray[Missing["NotCompleted"],count];
  stop[cause_] := Throw[cause,executionQueueTag];
  progress[] := <|"DispatchAttemptedIndices"->attempted,"SubmittedIndices"->submitted,
    "CompletedIndices"->completed,"UnsubmittedIndices"->Complement[Range[count],attempted],
    "UnconfirmedIndices"->Complement[attempted,completed],"PeakInFlight"->peak|>;
  poll[k_] := Check[Parallel`Developer`ReceiveIfReady[k,Function[v,{"Returned",v}]],
    executionFailure["ParallelWorkerReceiveFailed"]];
  finish[i_,returned_] := Module[{accepted=acceptWork[i,returned]},
    If[FailureQ[accepted],stop[accepted]];
    results[[i]]=accepted;AppendTo[completed,i];
    If[enqueue=!=None,
      additions=enqueue[i,accepted];If[FailureQ[additions],stop[additions]];
      If[!ListQ[additions],stop[executionFailure["ParallelQueueItemsRequired"]]];
      newIndices=Range[count+1,count+Length[additions]];
      queue=Join[queue,additions];
      pending=If[priority==="Front",Join[newIndices,pending],Join[pending,newIndices]];
      results=Join[results,ConstantArray[Missing["NotCompleted"],Length[additions]]];
      count+=Length[additions];additions=.]];
  run[] := Catch[
    If[useWorkers,
      stageResult=executionWorkerStage[owned,function,workerCleanup];
      If[FailureQ[stageResult],stop[stageResult]];available=owned];
    While[pending=!={} || $executionActiveWorkers=!={},
      If[!useWorkers,
        index=First[pending];pending=Rest[pending];
        packet=prepare[index,queue[[index]]];queue[[index]]=None;
        If[FailureQ[packet],stop[packet]];
        packet=bindPacket[index,packet,0];If[FailureQ[packet],stop[packet]];
        AppendTo[attempted,index];AppendTo[submitted,index];peak=1;
        value=executionWorkerValue[function,packet];packet=.;
        If[FailureQ[value],stop[value]];finish[index,value];value=.,
        While[pending=!={} && available=!={},
          index=First[pending];pending=Rest[pending];
          packet=prepare[index,queue[[index]]];queue[[index]]=None;
          If[FailureQ[packet],stop[packet]];
          kernel=First[available];available=Rest[available];
          packet=bindPacket[index,packet,kernel];If[FailureQ[packet],stop[packet]];
          AppendTo[attempted,index];AppendTo[$executionActiveWorkers,<|"Kernel"->kernel,"Index"->index|>];
          peak=Max[peak,Length[$executionActiveWorkers]];
          sent=executionSendWork[kernel,index,packet];
          If[sent===$Failed,stop[executionFailure["ParallelWorkerSendFailed",<|"Index"->index|>]]];
          packet=.;AppendTo[submitted,index]];
        position=None;
        Do[response=poll[$executionActiveWorkers[[j,"Kernel"]]];
          If[response=!=Parallel`Developer`$NotReady,position=j;Break[]],{j,Length[$executionActiveWorkers]}];
        If[position===None,Pause[0.01],
          kernel=$executionActiveWorkers[[position,"Kernel"]];index=$executionActiveWorkers[[position,"Index"]];
          If[!MatchQ[response,{"Returned",_}],stop[executionFailure["ParallelWorkerReceiveFailed",<|"Index"->index|>]]];
          $executionActiveWorkers=Delete[$executionActiveWorkers,position];AppendTo[available,kernel];response=response[[2]];
          If[!MatchQ[response,{_Integer,_}] || response[[1]]=!=index,
            stop[executionFailure["ParallelWorkerResponseMismatch",<|"Index"->index,"Cause"->response|>]]];
          value=response[[2]];response=.;If[FailureQ[value],stop[value]];
          finish[index,value];value=.]]];
    Join[<|"Results"->results|>,progress[]],executionQueueTag];
  outcome=CheckAbort[TimeConstrained[run[],runSeconds,executionFailure["ParallelRunTimeout"]],
    executionFailure["ParallelRunAborted"]];
  If[useWorkers,
    If[!FailureQ[outcome],cleanup=executionReleaseWorkerStage[owned]];
    If[FailureQ[outcome] || FailureQ[cleanup],
      AssociateTo[$executionSession,"Failed"->True];
      If[FailureQ[cleanup],outcome=executionFailure["WorkerStageCleanupFailed",<|"Result"->outcome,"Cause"->cleanup|>]];
      cleanup=executionCleanupWorkers[$executionSession["Kernels"],$executionActiveWorkers,
        $executionSession["CleanupTimeSeconds"]];
      $executionActiveWorkers={}],
    cleanup=executionWorkerValue[Function[ignored,workerCleanup[]],Null]];
  If[FailureQ[outcome] || FailureQ[cleanup],
    executionFailure["ParallelExecutionIncomplete",Join[progress[],<|"Cause"->outcome,"Cleanup"->cleanup|>]],outcome]
];

executionMapBounded[items_List, function_Function, requestedWorkers_Integer] := Module[{run},
  run = executionRunBoundedQueue[items, function, requestedWorkers,
    Function[{index, item}, item], Function[{index, value}, value],
    <|"UseWorkers" -> (requestedWorkers > 1 && Length[items] > 1)|>];
  If[FailureQ[run], run, run["Results"]]
];
executionMapBounded[_, _, workers_] := executionFailure[
  "InvalidBoundedParallelMapInput", <|"ParallelWorkers" -> workers|>];
