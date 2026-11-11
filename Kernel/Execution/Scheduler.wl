(* One controller for bounded independent work. Request-owned kernels load
   source once; each stage installs and releases its own immutable context.
   Only item packets cross the link during work. User kernels are untouched.
   Nested/light sequential work uses the same failure and coverage boundary.
   Cancellation signals only owned links, receives cleanup outcomes for a
   bounded interval, then closes only owned kernels. *)
ClearAll[
  executionWorkerCount, executionWorkerValue,
  executionWorkerPacket, executionWorkerPacketValue,
  executionInitializeWorker, executionSendWork, executionCleanupWorkers,
  executionWorkerResident, executionWorkerSpentQ, executionSendStage, executionLaunchReplacement,
  $executionWorkerProcess, $executionWorkerFresh,
  executionRunBoundedQueue, executionQueueInSession, executionQueueWork,
  $executionQueueRunning
];
$executionQueueRunning=False;

executionWorkerCount[value_] := If[IntegerQ[value] && value >= 1, value,
  Failure["PositiveParallelWorkerCountRequired",
    <|"ParallelWorkers" -> value|>]];

executionWorkerValue[function_Function, item_] := Block[
  {$HistoryLength = 0, $Assumptions = True}, CheckAbort[
  Catch[
    Module[{result = function[item]},
      If[MemberQ[{$Failed, $Aborted}, result],
        Failure["ParallelWorkFailed", <|"Cause" -> result|>], result]
    ],
    _, Function[{value, tag}, Failure["ParallelWorkThrew",
      <|"Cause" -> value, "Tag" -> tag|>]]
  ],
  Failure["ParallelWorkAborted",<||>]
]];

(* Send/ReceiveIfReady target explicit KernelObjects and do not run the global
   ParallelSubmit queue. All captured context crosses the link only here. *)
(* A worker defaults to the standalone mathematical package. The physical
   compiler supplies its own initializer only for graph/assembly work. *)
$executionWorkerInitialization=With[{file=FileNameJoin[{$EFTrixKernelDirectory,"Mathematics.wl"}]},HoldComplete[Get[file]]];
executionInitializeWorker[kernel_, threads_] :=
  With[{threadCount=threads,initialization=$executionWorkerInitialization},
    Parallel`Developer`Send[kernel,Block[{$HistoryLength=0,$Assumptions=True},Module[{loaded},
      loaded=Check[ReleaseHold[initialization];True,False];
      If[!TrueQ[loaded] || !TrueQ[EFTrix`Private`$integralReductionCompilationStatus],
        Failure["ParallelKernelInitializationFailed",<|"KernelID"->$KernelID|>],
        If[threadCount=!=Automatic,
          SetSystemOptions["ParallelOptions"->{"MKLThreadNumber"->threadCount,
            "ParallelThreadNumber"->threadCount}]];
        SetSystemOptions["ParallelOptions"->{"RelaunchFailedKernels"->False}];
        If[threadCount=!=Automatic && !AllTrue[{"MKLThreadNumber","ParallelThreadNumber"},
            (# /.("ParallelOptions"/.SystemOptions["ParallelOptions"]))===threadCount&],
          Failure["ParallelThreadControlUnavailable",<|"KernelID"->$KernelID|>],
          EFTrix`Private`$executionWorkerProcess=First[SystemProcesses["PID"->$ProcessID]];
          EFTrix`Private`$executionWorkerFresh=EFTrix`Private`executionWorkerResident[];
          {"Initialized",$KernelID}]]
    ]]]];

(* The resident memory of this worker's process in megabytes. System
   polynomial factorization does not give back all of its working memory:
   over many items a worker's resident memory grows without bound while its
   expressions use a small part of it, and neither clearing caches nor the
   allocator returns it. A worker is spent when the resident memory its
   expressions do not use exceeds what a fresh worker occupies; the
   controller then replaces it by a fresh one. *)
executionWorkerResident[] := QuantityMagnitude[$executionWorkerProcess["Memory"],"Megabytes"];
executionWorkerSpentQ[] := TrueQ[executionWorkerResident[]-MemoryInUse[]/10.^6>$executionWorkerFresh];

(* WSTP transfers expressions, not symbol attributes. Carry only the
   Temporary attributes of symbols actually present in the returned value;
   this is transport metadata, never a scientific field or a stored stage.
   Held symbols are inspected without evaluating any owned definitions.
   Keys of atomic associations require their own traversal; an unevaluated
   Association[...] is an ordinary held expression, already traversed. *)
executionWorkerPacket[value_] := Module[{keys,symbols,temporary},
  keys=Cases[HoldComplete[value],a_Association /; AtomQ[Unevaluated[a]] :> Keys[a,HoldComplete],
    {0,Infinity},Heads->True];
  symbols=DeleteDuplicates@Join[
    Cases[HoldComplete[value],s_Symbol :> HoldComplete[s],{0,Infinity},Heads->True],
    Cases[keys,s_Symbol :> HoldComplete[s],{0,Infinity},Heads->True]];
  temporary=Select[symbols,Replace[#,HoldComplete[s_Symbol] :>
    MemberQ[Attributes[s],Temporary]]&];
  {value,temporary}
];
executionWorkerPacketValue[{value_,temporary:{HoldComplete[_Symbol]...}}] := (
  Scan[Replace[#,HoldComplete[s_Symbol] :> SetAttributes[s,Temporary]]&,temporary];
  value
);
executionWorkerPacketValue[value_] := value;

executionSendWork[kernel_, item_] := With[
  {packet=executionWorkerPacket[item]},
  Parallel`Developer`Send[kernel,
    (* Symbolic system caches retain expressions in each item's generated
       coordinates after its result has been returned. Their lifetime is
       one item on an owned worker, including the transport packet. Keep
       numeric caches and the caller's kernel untouched. *)
    {"Work",WithCleanup[
      EFTrix`Private`executionWorkerPacket[EFTrix`Private`executionWorkerValue[
        EFTrix`Private`$EFTrixWorkerFunction,
        EFTrix`Private`executionWorkerPacketValue[packet]]],
      ClearSystemCache["Symbolic"]],EFTrix`Private`executionWorkerSpentQ[]}
  ]
];

executionSendStage[kernel_,stage_] := Parallel`Developer`Send[kernel,
  EFTrix`Private`$EFTrixWorkerFunction=EFTrix`Private`executionWorkerPacketValue[stage];
  {"StageReady",$KernelID}];

(* A fresh kernel in the place of a spent one in the session, its
   initialization sent; the queue installs the stage when it answers. *)
executionLaunchReplacement[kernel_] := Module[{existing,launched,new},
  Quiet[CloseKernels[kernel]];
  existing=Kernels[];
  launched=TimeConstrained[Check[LaunchKernels[1,ProgressReporting->False],$Failed],
    $executionSession["InitializationTimeSeconds"],$Failed];
  new=Complement[Kernels[],existing];
  AssociateTo[$executionSession,"Kernels"->Join[DeleteCases[$executionSession["Kernels"],kernel],new]];
  If[launched===$Failed || Length[new]=!=1 ||
      executionInitializeWorker[First[new],$executionSession["WorkerThreads"]]===$Failed,
    Failure["ParallelWorkerReplacementFailed",<||>],First[new]]];

(* LinkInterrupt[...,3] sends an abort signal without discarding the worker's
   return packet. This lets backend CheckAbort/WithCleanup run and exposes a
   cleanup Failure. Abort[kernel] would flush that packet. No WaitAll drain. *)
executionCleanupWorkers[owned_List, active_List, seconds_] := Module[
  {pending = active, issues = {}, cancellations = {}, value, started = AbsoluteTime[], closed, remaining, cleanupFailures},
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
        value = Parallel`Developer`ReceiveIfReady[entry["Kernel"]];
        If[value === Parallel`Developer`$NotReady || value === $Failed, True,
          value=executionWorkerPacketValue[Replace[value,{"Work",packet_,_}:>packet]];
          AppendTo[cancellations, <|"Work" -> KeyDrop[entry, "Kernel"], "Result" -> value|>];
          cleanupFailures = Cases[value, failure : Failure[
            "BackendCleanupFailed" | "BackendAbortCleanupFailed" | "BackendResultCleanupFailed" |
              "ExecutionSessionCleanupFailed" | "WorkerStageCleanupFailed" | "ParallelCleanupIncomplete",
            _Association] :> failure, {0, Infinity}];
          If[cleanupFailures =!= {}, AppendTo[issues, <|"Stage" -> "WorkerResourceCleanup",
            "Work" -> KeyDrop[entry, "Kernel"], "Failures" -> cleanupFailures|>]];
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
    Failure["ParallelCleanupIncomplete", <|"Issues" -> issues,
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
  If[AssociationQ[queueResult],progress=<|
    "DispatchAttemptedIndices"->Range[queueResult["EnumeratedCount"]],
    "SubmittedIndices"->Range[queueResult["EnumeratedCount"]],
    "CompletedIndices"->Range[queueResult["EnumeratedCount"]],
    "UnsubmittedIndices"->{},"UnconfirmedIndices"->{},
    "PeakInFlight"->queueResult["PeakInFlight"]|>];
  If[MatchQ[queueResult,Failure["ParallelExecutionIncomplete",_Association]],
    progress=KeyTake[queueResult[[2]],Keys[progress]]];
  Failure["ParallelExecutionIncomplete",Join[progress,<|"Cause"->outcome|>]]
];

executionQueueInSession[items_List,function_Function,requestedWorkers_Integer,
    prepare_Function,accept_Function,limits_Association] :=
  If[TrueQ[Lookup[limits,"UseWorkers",True]] && requestedWorkers>1 && $KernelID===0,
    If[TrueQ[$executionQueueRunning],Failure["NestedControllerParallelQueue",<||>],
      Block[{$executionQueueRunning=True},
        executionQueueWork[items,function,requestedWorkers,prepare,accept,limits]]],
    (* Local callbacks cannot consume another queue's in-flight responses. *)
    Block[{$executionActiveWorkers={},$executionQueueRunning=True},
      executionQueueWork[items,function,requestedWorkers,prepare,accept,limits]]];

executionQueueWork[items_List,function_Function,requestedWorkers_Integer,
    prepare_Function,accept_Function,limits_Association] := Module[
  {count=Length[items],queue=AssociationThread[Range[Length[items]],items],pending=Range[Length[items]],enqueue,
   finish,additions,newIndices,acceptWork=accept,workers,useWorkers,
   owned={},available={},preparing={},stage,spent,fresh,unconfirmed=<||>,peak=0,
   outcome,packet,sent,response,value,index,kernel,position,stop,run,poll,progress,
   stageResult,cleanup=True},
  workers=executionWorkerCount[requestedWorkers];If[FailureQ[workers],Return[workers]];
  enqueue=Lookup[limits,"Enqueue",None];
  useWorkers=TrueQ[Lookup[limits,"UseWorkers",True]] && workers>1 && $KernelID===0;
  If[useWorkers,
    If[!AssociationQ[$executionSession] || TrueQ[$executionSession["Failed"]],
      Return[Failure["ExecutionSessionUnavailable",<||>]]];
    If[workers>$executionSession["ParallelWorkers"],Return[Failure["ExecutionSessionCapacityExceeded",<||>]]];
    owned=Take[$executionSession["Kernels"],workers]];
  stop[cause_] := Throw[cause,executionQueueTag];
  (* Historical index lists are materialized only for an incomplete run.
     During execution only undispatched packets and unconfirmed work survive. *)
  progress[] := Module[{attempted=Complement[Range[count],Keys[queue]],done},
    done=Complement[attempted,Keys[unconfirmed]];
    <|"DispatchAttemptedIndices"->attempted,
      "SubmittedIndices"->Sort[Join[done,Keys[Select[unconfirmed,TrueQ]]]],
      "CompletedIndices"->done,"UnsubmittedIndices"->Keys[queue],
      "UnconfirmedIndices"->Keys[unconfirmed],"PeakInFlight"->peak|>];
  (* Receive also forwards worker messages. They do not invalidate its
     return packet; transport failures are handled by the packet dispatch
     below, including a failed or unevaluated receive. *)
  poll[k_] := Parallel`Developer`ReceiveIfReady[k,Function[v,{"Returned",v}]];
  finish[i_,returned_] := Module[{accepted=acceptWork[i,returned]},
    If[FailureQ[accepted],stop[accepted]];
    KeyDropFrom[unconfirmed,i];
    If[enqueue=!=None,
      additions=enqueue[i,accepted];If[FailureQ[additions],stop[additions]];
      newIndices=Range[count+1,count+Length[additions]];
      AssociateTo[queue,AssociationThread[newIndices,additions]];
      pending=Join[newIndices,pending];
      count+=Length[additions];additions=.]];
  run[] := Catch[
    If[useWorkers,
      stageResult=executionWorkerStage[owned,function];
      If[FailureQ[stageResult],stop[stageResult]];available=owned;
      stage=executionWorkerPacket[function]];
    While[pending=!={} || $executionActiveWorkers=!={} || preparing=!={},
      If[!useWorkers,
        index=First[pending];pending=Rest[pending];
        packet=prepare[index,queue[index]];
        If[FailureQ[packet],stop[packet]];
        KeyDropFrom[queue,index];AssociateTo[unconfirmed,index->True];
        peak=1;
        value=executionWorkerValue[function,packet];packet=.;
        If[FailureQ[value],stop[value]];finish[index,value];value=.,
        While[pending=!={} && available=!={},
          index=First[pending];pending=Rest[pending];
          packet=prepare[index,queue[index]];
          If[FailureQ[packet],stop[packet]];
          kernel=First[available];available=Rest[available];
          KeyDropFrom[queue,index];AssociateTo[unconfirmed,index->False];
          AppendTo[$executionActiveWorkers,<|"Kernel"->kernel,"Index"->index|>];
          peak=Max[peak,Length[$executionActiveWorkers]];
          sent=executionSendWork[kernel,packet];
          If[sent===$Failed,stop[Failure["ParallelWorkerSendFailed",<|"Index"->index|>]]];
          packet=.;AssociateTo[unconfirmed,index->True]];
        (* a replacement answers its initialization, then the stage *)
        preparing=Select[preparing,Function[k,
          response=Parallel`Developer`ReceiveIfReady[k];
          Which[response===Parallel`Developer`$NotReady,True,
            MatchQ[response,{"Initialized",_Integer}],
              If[executionSendStage[k,stage]===$Failed,stop[Failure["ParallelWorkerReplacementFailed",<||>]]];True,
            MatchQ[response,{"StageReady",_Integer}],AppendTo[available,k];False,
            True,stop[Failure["ParallelWorkerReplacementFailed",<|"Cause"->response|>]]]]];
        position=None;
        Do[response=poll[$executionActiveWorkers[[j,"Kernel"]]];
          If[response=!=Parallel`Developer`$NotReady,position=j;Break[]],{j,Length[$executionActiveWorkers]}];
        If[position===None,Pause[0.01],
          kernel=$executionActiveWorkers[[position,"Kernel"]];index=$executionActiveWorkers[[position,"Index"]];
          If[!MatchQ[response,{"Returned",{"Work",_,_}}],stop[Failure["ParallelWorkerReceiveFailed",<|"Index"->index|>]]];
          $executionActiveWorkers=Delete[$executionActiveWorkers,position];
          spent=response[[2,3]];response=executionWorkerPacketValue[response[[2,2]]];
          If[TrueQ[spent] && (pending=!={} || enqueue=!=None),
            fresh=executionLaunchReplacement[kernel];
            If[FailureQ[fresh],stop[fresh]];
            owned=Replace[owned,kernel->fresh,{1}];AppendTo[preparing,fresh];
            fresh=executionLogEvent["WorkerReplaced",<||>];If[FailureQ[fresh],stop[fresh]],
            AppendTo[available,kernel]];
          value=response;response=.;If[FailureQ[value],stop[value]];
          finish[index,value];value=.]]];
    <|"EnumeratedCount"->count,"PeakInFlight"->peak|>,executionQueueTag];
  outcome=CheckAbort[run[],
    Failure["ParallelRunAborted",<||>]];
  If[useWorkers,
    If[!FailureQ[outcome],cleanup=executionReleaseWorkerStage[owned]];
    If[FailureQ[outcome] || FailureQ[cleanup],
      AssociateTo[$executionSession,"Failed"->True];
      If[FailureQ[cleanup],outcome=Failure["WorkerStageCleanupFailed",<|"Result"->outcome,"Cause"->cleanup|>]];
      cleanup=executionCleanupWorkers[$executionSession["Kernels"],$executionActiveWorkers,
        $executionSession["CleanupTimeSeconds"]];
      $executionActiveWorkers={}]];
  With[{result=If[FailureQ[outcome] || FailureQ[cleanup],
      Failure["ParallelExecutionIncomplete",Join[progress[],<|"Cause"->outcome,"Cleanup"->cleanup|>]],outcome]},
    (* Mutation callbacks can keep the local association symbol reachable.
       Transfer the completed value first, then release its private owner;
       this never clears a result or an input still held by the caller. *)
    Clear[queue,unconfirmed,packet,response,value,stage,
      run,finish,progress,poll,stop,acceptWork,enqueue];
    result]
];
