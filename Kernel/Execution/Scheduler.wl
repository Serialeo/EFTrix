(* One controller for bounded independent work. Each parallel invocation owns
   fresh kernels, initializes its immutable worker function once, and sends
   only item packets thereafter. User kernels and their queues are untouched.
   Nested/light sequential work uses the same failure and coverage boundary.
   Cancellation signals only owned links, receives cleanup outcomes for a
   bounded interval, then closes only owned kernels. *)
ClearAll[
  executionFailure, executionWorkerCount, executionWorkerValue,
  executionInitializeWorker, executionSendWork, executionCleanupWorkers,
  executionRunBoundedQueue, executionMapBounded
];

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
executionInitializeWorker[kernel_, root_String, identity_Association, function_Function] :=
  With[{directory = root, expected = identity, work = function},
    Parallel`Developer`Send[kernel,
      Block[{$HistoryLength = 0, $Assumptions = True},
        Module[{loaded},
          loaded = Check[Get[FileNameJoin[{directory, "EFTrix.wl"}]]; True, False];
          If[!TrueQ[loaded] || EFTrix`Private`$EFTrixLoadedSourceIdentity =!= expected,
            Failure["ParallelKernelInitializationFailed", <|"KernelID" -> $KernelID,
              "PackageLoaded" -> loaded,
              "LoadedIdentity" -> If[AssociationQ[EFTrix`Private`$EFTrixLoadedSourceIdentity],
                "Available", EFTrix`Private`$EFTrixLoadedSourceIdentity],
              "ChangedFiles" -> If[AssociationQ[EFTrix`Private`$EFTrixLoadedSourceIdentity],
                Select[Keys[expected], expected[#] =!= Lookup[EFTrix`Private`$EFTrixLoadedSourceIdentity,#] &], {}]|>],
            SetSystemOptions["ParallelOptions" -> {
              "MKLThreadNumber" -> 1, "ParallelThreadNumber" -> 1,
              "RelaunchFailedKernels" -> False}];
            If[!AllTrue[{"MKLThreadNumber" -> 1, "ParallelThreadNumber" -> 1,
                "RelaunchFailedKernels" -> False},
                (First[#] /. ("ParallelOptions" /. SystemOptions["ParallelOptions"])) === Last[#] &],
              Failure["ParallelThreadControlUnavailable", <|"KernelID" -> $KernelID|>],
              EFTrix`Private`$EFTrixWorkerFunction = work;
              {"Initialized", $KernelID}
            ]
          ]
        ]
      ]
    ]
  ];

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

(* prepare/accept are controller-local bookkeeping and validation; only the
   worker function runs remotely. Enqueue adds dependent work after acceptance;
   BindPacket may attach a context on its first use by the selected worker. An accept Failure stops replenishment before
   any further item can be submitted. Results retain original input order. *)
executionRunBoundedQueue[
  items_List, function_Function, requestedWorkers_Integer,
  prepare_Function, accept_Function, limits_Association : <||>
] := Module[
  {count = Length[items], queue=items, enqueue, bindPacket, finish, additions,
   acceptWork=accept,
   workers, useWorkers, runSeconds, cleanupSeconds,
   existing = {}, owned = {}, active = {}, available = {}, attempted = {}, submitted = {}, completed = {},
   results, peak = 0, next = 1, saved = None, cleanup = True, restored = True,
   outcome, packet, sent, response, value, index, kernel,
   position, sourceIdentity, stop, run, poll, launch, progress},
  workers = executionWorkerCount[requestedWorkers];
  If[FailureQ[workers], Return[workers, Module]];
  enqueue=Lookup[limits,"Enqueue",None];
  bindPacket=Lookup[limits,"BindPacket",Function[{index,packet,kernel},packet]];
  If[!(enqueue===None || MatchQ[enqueue,_Function]) || !MatchQ[bindPacket,_Function],
    Return[executionFailure["InvalidParallelQueueCallbacks"],Module]];
  If[enqueue===None,workers=Min[workers,Max[1,count]]];
  useWorkers = TrueQ[Lookup[limits, "UseWorkers", True]] && $KernelID === 0;
  runSeconds = Lookup[limits, "RunTimeSeconds", Infinity];
  cleanupSeconds = Lookup[limits, "CleanupTimeSeconds", 10];
  If[!(runSeconds === Infinity || (NumberQ[runSeconds] && TrueQ[runSeconds > 0])) ||
        !NumberQ[cleanupSeconds] ||
        !TrueQ[0 < cleanupSeconds < Infinity],
    Return[executionFailure["InvalidParallelExecutionLimits"], Module]];
  results = ConstantArray[Missing["NotCompleted"], count];
  stop[cause_] := Throw[cause, executionQueueTag];
  progress[] := <|"DispatchAttemptedIndices" -> attempted,
    "SubmittedIndices" -> submitted, "CompletedIndices" -> completed,
    "UnsubmittedIndices" -> Complement[Range[count], attempted],
    "UnconfirmedIndices" -> Complement[attempted, completed], "PeakInFlight" -> peak|>;
  poll[k_] := Check[Parallel`Developer`ReceiveIfReady[k, Function[value, {"Returned", value}]],
    executionFailure["ParallelWorkerReceiveFailed"]];
  finish[i_,returned_] := Module[{accepted=acceptWork[i,returned]},
    If[FailureQ[accepted],stop[accepted]];
    If[enqueue=!=None,
      additions=enqueue[i,accepted];If[FailureQ[additions],stop[additions]];
      If[!ListQ[additions],stop[executionFailure["ParallelQueueItemsRequired"]]];
      queue=Join[queue,additions];
      results=Join[results,ConstantArray[Missing["NotCompleted"],Length[additions]]];
      count+=Length[additions];additions=.];
    results[[i]]=accepted;AppendTo[completed,i]
  ];
  run[] := Catch[
    If[useWorkers && count > 0,
      (* One admission check per invocation, never per task/chunk. *)
      If[!AssociationQ[$EFTrixLoadedSourceIdentity] ||
          $EFTrixLoadedSourceIdentity =!= eftCurrentSourceIdentity[],
        stop[executionFailure["ParallelSourceReloadRequired"]]];
      sourceIdentity = $EFTrixLoadedSourceIdentity;
      existing = Kernels[];
      saved = SystemOptions["ParallelOptions"];
      SetSystemOptions["ParallelOptions" -> {"MKLThreadNumber" -> 1,
        "ParallelThreadNumber" -> 1, "RelaunchFailedKernels" -> False,
        "RecoveryMode" -> "Abandon"}];
      If[!AllTrue[{"MKLThreadNumber" -> 1, "ParallelThreadNumber" -> 1,
          "RelaunchFailedKernels" -> False, "RecoveryMode" -> "Abandon"},
          (First[#] /. ("ParallelOptions" /. SystemOptions["ParallelOptions"])) === Last[#] &],
        stop[executionFailure["ParallelThreadControlUnavailable"]]];
      launch = Check[LaunchKernels[workers, ProgressReporting -> False], $Failed];
      owned = Complement[Kernels[], existing];
      If[launch === $Failed || Length[owned] =!= workers,
        stop[executionFailure["ParallelWorkerLaunchIncomplete",
          <|"RequestedWorkers" -> workers, "OwnedWorkerCount" -> Length[owned]|>]]];
      Do[
        AppendTo[active, <|"Kernel" -> k, "Index" -> "Initialization"|>];
        sent = executionInitializeWorker[k, $EFTrixKernelDirectory, sourceIdentity, function];
        If[sent === $Failed, stop[executionFailure["ParallelWorkerInitializationSendFailed"]]], {k, owned}];
      While[active =!= {},
        Do[
          response = poll[active[[j,"Kernel"]]];
          If[response =!= Parallel`Developer`$NotReady,
            If[!MatchQ[response, {"Returned", _}],
              stop[executionFailure["ParallelWorkerInitializationReceiveFailed", <|"Cause" -> response|>]]];
            active = Delete[active, j];
            response = response[[2]];
            If[!MatchQ[response, {"Initialized", _Integer}],
              stop[executionFailure["ParallelWorkerInitializationFailed", <|"Cause" -> response|>]]];
            Break[]
          ], {j, Length[active]}];
        If[active =!= {}, Pause[0.01]]
      ];
      available = owned
    ];
    While[next <= count || active =!= {},
      If[!useWorkers,
        packet = prepare[next, queue[[next]]];
        queue[[next]]=None;
        If[FailureQ[packet], stop[packet]];
        packet=bindPacket[next,packet,0];If[FailureQ[packet],stop[packet]];
        AppendTo[attempted, next]; AppendTo[submitted, next]; peak = 1;
        value = executionWorkerValue[function, packet];
        packet =.;
        If[FailureQ[value], stop[value]];
        finish[next,value];value=.;next++,
        While[next <= count && available =!= {},
          packet = prepare[next, queue[[next]]];
        queue[[next]]=None;
          If[FailureQ[packet], stop[packet]];
          kernel = First[available]; available = Rest[available];
          packet=bindPacket[next,packet,kernel];If[FailureQ[packet],stop[packet]];
          (* Register the attempt before transmission: interruption during
             LinkWrite leaves an explicitly unconfirmed, cancellable unit. *)
          AppendTo[attempted, next];
          AppendTo[active, <|"Kernel" -> kernel, "Index" -> next|>];
          peak = Max[peak, Length[active]];
          sent = executionSendWork[kernel, next, packet];
          If[sent === $Failed, stop[executionFailure["ParallelWorkerSendFailed",
            <|"Index" -> next|>]]];
          packet =.;
          AppendTo[submitted, next]; next++
        ];
        position = None;
        Do[
          response = poll[active[[j,"Kernel"]]];
          If[response =!= Parallel`Developer`$NotReady, position = j; Break[]],
          {j, Length[active]}];
        If[position === None, Pause[0.01],
          kernel = active[[position,"Kernel"]]; index = active[[position,"Index"]];
          If[!MatchQ[response, {"Returned", _}],
            stop[executionFailure["ParallelWorkerReceiveFailed",
              <|"Index" -> index, "Cause" -> response|>]]];
          active = Delete[active, position]; AppendTo[available, kernel];
          response = response[[2]];
          If[!MatchQ[response, {_Integer, _}] || response[[1]] =!= index,
            stop[executionFailure["ParallelWorkerResponseMismatch", <|"Index" -> index, "Cause" -> response|>]]];
          value = response[[2]];
          response =.;
          If[FailureQ[value], stop[value]];
          finish[index,value];value=.
        ]
      ]
    ];
    Join[<|"Results" -> results|>, progress[]],
    executionQueueTag
  ];
  outcome = WithCleanup[
    CheckAbort[
      TimeConstrained[run[], runSeconds, executionFailure["ParallelRunTimeout"]],
      executionFailure["ParallelRunAborted"]],
    (* Also recover kernels created if launch was interrupted before returning. *)
    If[saved =!= None, owned = Union[owned, Complement[Kernels[], existing]]];
    cleanup = executionCleanupWorkers[owned, active, cleanupSeconds];
    If[saved =!= None,
      restored = Check[SetSystemOptions[saved]; SystemOptions["ParallelOptions"] === saved, False]]
  ];
  If[FailureQ[outcome] || FailureQ[cleanup] || !TrueQ[restored],
    executionFailure["ParallelExecutionIncomplete", Join[progress[], <|
      "Cause" -> If[FailureQ[outcome], outcome, None],
      "Cleanup" -> cleanup, "ThreadSettingsRestored" -> restored|>]],
    outcome
  ]
];

executionMapBounded[items_List, function_Function, requestedWorkers_Integer] := Module[{run},
  run = executionRunBoundedQueue[items, function, requestedWorkers,
    Function[{index, item}, item], Function[{index, value}, value],
    <|"UseWorkers" -> (requestedWorkers > 1 && Length[items] > 1)|>];
  If[FailureQ[run], run, run["Results"]]
];
executionMapBounded[_, _, workers_] := executionFailure[
  "InvalidBoundedParallelMapInput", <|"ParallelWorkers" -> workers|>];
