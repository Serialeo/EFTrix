(* Bounded local execution of the current inventory algorithm. No arbitrary
   worker callback, backend invocation, all-input broadcast, persistent queue,
   result file, or cross-run cache. Full source evidence is still retained.
   Limits are cooperative WL allocation limits, NOT OS RSS/cgroup limits. *)

ClearAll[
  ibpExecutionBudget, ibpExecutionThreadSettings, ibpExecutionThreadsQ,
  ibpExecutionPacket, ibpExecutionWorker, ibpExecutionValidateResponse,
  ibpExecutionStop, ibpExecutionDefinedExternalQ, ibpExecutionRun, RunIBPFamilyInventory
];

ibpExecutionStop[value_] := Throw[value, ibpExecutionTag];

SetAttributes[ibpExecutionDefinedExternalQ, HoldAllComplete];
ibpExecutionDefinedExternalQ[s_Symbol] :=
  ! MemberQ[{"System`", "EFTrix`", "EFTrix`Private`"}, Context[Unevaluated[s]]] &&
    AnyTrue[{OwnValues[s], DownValues[s], SubValues[s], UpValues[s], NValues[s]}, # =!= {} &];

ibpExecutionBudget[data_Association] := Module[{integers, times, keys},
  integers = {"Workers", "ChunkSize", "CPUThreadBudget", "WorkerMemoryBytes",
    "ControllerMemoryBytes", "TotalMemoryBytes", "MaxPayloadBytes"};
  times = {"ChunkTimeSeconds", "RunTimeSeconds"};
  keys = Join[integers, times];
  If[Sort[Keys[data]] =!= Sort[keys] ||
      ! AllTrue[integers, IntegerQ[data[#]] && data[#] > 0 &] ||
      ! AllTrue[times, MatchQ[data[#], _Integer | _Rational | _Real] &&
        TrueQ[0 < data[#] < Infinity] &],
    Return[Failure["InvalidIBPExecutionBudget", <|"RequiredKeys" -> keys|>], Module]
  ];
  If[data["Workers"] + 1 > data["CPUThreadBudget"] ||
      data["CPUThreadBudget"] > $ProcessorCount,
    Return[Failure["IBPExecutionCPUBudgetExceeded", <|
      "WorkerThreads" -> data["Workers"], "ControllerThreads" -> 1,
      "CPUThreadBudget" -> data["CPUThreadBudget"], "ProcessorCount" -> $ProcessorCount|>], Module]
  ];
  (* Reserve communication space in addition to absolute kernel allocations.
     It is a declared reservation, not a measurement of WSTP's native heap. *)
  If[data["ControllerMemoryBytes"] + data["Workers"] data["WorkerMemoryBytes"] +
        2 data["Workers"] data["MaxPayloadBytes"] > data["TotalMemoryBytes"] ||
      2 data["MaxPayloadBytes"] >= data["WorkerMemoryBytes"],
    Return[Failure["IBPExecutionMemoryBudgetOvercommitted", <|"Budget" -> data|>], Module]
  ];
  data
];

ibpExecutionThreadSettings[] := {"ParallelOptions" -> {
  "MKLThreadNumber" -> 1, "ParallelThreadNumber" -> 1,
  "RelaunchFailedKernels" -> False, "RecoveryMode" -> "Abandon"
}};

ibpExecutionThreadsQ[] := Module[{actual, required},
  actual = Association["ParallelOptions" /. SystemOptions["ParallelOptions"]];
  required = Association["ParallelOptions" /. ibpExecutionThreadSettings[]];
  AllTrue[Keys[required], SameQ[Lookup[actual, #, None], required[#]] &]
];

ibpExecutionPacket[items_List, range_List, sourceIdentity_Association] := With[
  {slice = Take[items, range]},
  <|"SourceIdentity" -> sourceIdentity,
    "InputOffset" -> First[range] - 1, "InputCount" -> Last[range] - First[range] + 1,
    "Items" -> slice|>
];

ibpExecutionWorker[packet_Association] := Module[
  {budget, meta, items, before, start, attempted = {}, processed = {}, builder,
   outcome, response, next, bytes},
  budget = $ibpExecutionBudget;
  meta = KeyTake[packet, {"SourceIdentity", "InputOffset", "InputCount"}];
  before = MemoryInUse[];
  start = AbsoluteTime[];
  If[packet["SourceIdentity"] =!= $EFTrixLoadedSourceIdentity ||
      packet["SourceIdentity"] =!= eftCurrentSourceIdentity[] ||
      ! ibpExecutionThreadsQ[],
    Return[Failure["IBPExecutionWorkerIdentityMismatch", meta], Module]
  ];
  If[before >= budget["WorkerMemoryBytes"],
    Return[Failure["IBPExecutionWorkerMemoryExceeded", Join[meta,
      <|"MemoryInUseBytes" -> before, "AttemptedInputIndices" -> {}|>]], Module]
  ];
  (* The counters live outside the constraints: an interrupted item was
     attempted, but neither it nor the remaining chunk is called completed. *)
  outcome = CheckAbort[TimeConstrained[MemoryConstrained[
    Catch[
      items = packet["Items"];
      If[! ListQ[items] || Length[items] =!= packet["InputCount"],
        ibpExecutionStop[Failure["IBPExecutionInputChangedOnWorker", meta]]
      ];
      builder = BeginIBPFamilyInventory[packet["InputOffset"]];
      Do[
        AppendTo[attempted, packet["InputOffset"] + i];
        next = AppendIBPFamilyInventory[builder, {items[[i]]}];
        If[FailureQ[next], ibpExecutionStop[next]];
        builder = next;
        AppendTo[processed, packet["InputOffset"] + i],
        {i, Length[items]}
      ];
      FinalizeIBPFamilyInventory[builder],
      _, Function[{value, tag}, If[FailureQ[value], value,
        Failure["IBPExecutionUnexpectedThrow", <|"Value" -> HoldForm[value], "Tag" -> HoldForm[tag]|>]]]
    ], budget["WorkerMemoryBytes"] - before,
    Failure["IBPExecutionWorkerMemoryExceeded", meta]],
    budget["ChunkTimeSeconds"], Failure["IBPExecutionChunkTimeout", meta]],
    Failure["IBPExecutionWorkerAborted", meta]
  ];
  If[packet["SourceIdentity"] =!= eftCurrentSourceIdentity[],
    outcome = Failure["IBPExecutionSourceChangedDuringChunk", meta]
  ];
  response = Join[meta, <|
    "InputWitness" -> packet["Items"], "Inventory" -> outcome,
    "AttemptedInputIndices" -> attempted, "ProcessedInputIndices" -> processed,
    "KernelID" -> $KernelID, "ProcessID" -> $ProcessID,
    "StartedAt" -> start, "FinishedAt" -> AbsoluteTime[],
    "MemoryBeforeBytes" -> before, "MemoryAfterBytes" -> MemoryInUse[],
    "KernelLifetimePeakBytes" -> MaxMemoryUsed[]
  |>];
  bytes = ByteCount[response];
  If[bytes > budget["MaxPayloadBytes"],
    Failure["IBPExecutionResultPayloadExceeded", Join[meta,
      <|"ResultBytes" -> bytes, "LimitBytes" -> budget["MaxPayloadBytes"],
        "AttemptedInputIndices" -> attempted, "ProcessedInputIndices" -> processed|>]],
    response
  ]
];

(* The returned full input witness is compared with the original packet,
   followed by exact source and projection/family checks. Hashing the same
   expression on both ends would duplicate that check and materialize its
   large textual representation without adding source evidence. *)
ibpExecutionValidateResponse[response_, packet_Association] := Module[
  {meta, inventory, validated, items, item, expected, failures},
  If[FailureQ[response], Return[response, Module]];
  meta = KeyDrop[packet, {"Items"}];
  If[! AssociationQ[response] ||
      ! AllTrue[Join[Keys[meta], {"InputWitness", "Inventory", "AttemptedInputIndices",
        "ProcessedInputIndices", "KernelID", "ProcessID", "StartedAt", "FinishedAt",
        "MemoryBeforeBytes", "MemoryAfterBytes", "KernelLifetimePeakBytes"}], KeyExistsQ[response, #] &] ||
      KeyTake[response, Keys[meta]] =!= meta ||
      response["InputWitness"] =!= packet["Items"],
    Return[Failure["IBPExecutionResponseIdentityMismatch", meta], Module]
  ];
  inventory = response["Inventory"];
  If[FailureQ[inventory], Return[Failure["IBPExecutionChunkFailed",
    <|"Cause" -> inventory, "WorkerRecord" -> KeyDrop[response, {"InputWitness", "Inventory"}]|>], Module]];
  expected = Range[packet["InputOffset"] + 1, packet["InputOffset"] + packet["InputCount"]];
  If[response["AttemptedInputIndices"] =!= expected ||
      response["ProcessedInputIndices"] =!= expected ||
      ! MatchQ[inventory, IBPFamilyInventoryIR[_, _Association]] ||
      inventory[[2, "InputOffset"]] =!= packet["InputOffset"] ||
      inventory[[2, "InputCount"]] =!= packet["InputCount"],
    Return[Failure["IBPExecutionResponseCoverageMismatch", meta], Module]
  ];
  validated = ValidateIBPFamilyInventoryIR[inventory];
  If[FailureQ[validated], Return[validated, Module]];
  items = packet["Items"];
  Do[
    item = items[[source["InputIndex"] - packet["InputOffset"]]];
    If[! Which[
        MatchQ[item, _IntegralTaskIR], SameQ[item, source["Projection"][[2, "SourceTask"]]],
        MatchQ[item, _IBPFamilyProjectionIR], SameQ[item, source["Projection"]],
        True, False],
      Return[Failure["IBPExecutionSourceInputMismatch", <|"InputIndex" -> source["InputIndex"]|>], Module]
    ],
    {source, inventory[[2, "SourceRecords"]]}
  ];
  failures = inventory[[2, "FailureRecords"]];
  Do[
    item = items[[record["InputIndex"] - packet["InputOffset"]]];
    If[record["InputID"] =!= ibpFamilyInventoryInputID[item] ||
        (FailureQ[item] && record["Failure"] =!= item),
      Return[Failure["IBPExecutionFailureInputMismatch", <|"InputIndex" -> record["InputIndex"]|>], Module]
    ],
    {record, failures}
  ];
  inventory
];

ibpExecutionRun[items_List, budget_Association] := Module[
  {sourceIdentity, owned = {}, saved, result, residual = {}, count = Length[items],
   submitted = {}, confirmed = {}, chunks = {}, records = {}, ranges, packets,
   responses, checked, firstFailure, nextIndex = 1, active, receipt, startup,
   controllerBefore, runStart = AbsoluteTime[], peakInFlight = 0,
   settingsChanged = False, record, inventory},
  If[$KernelID =!= 0 || Kernels[] =!= {},
    Return[Failure["IBPExecutionRequiresUnusedLocalPool", <|"ExistingKernels" -> Kernels[]|>], Module]
  ];
  If[! AssociationQ[$EFTrixLoadedSourceIdentity] ||
      $EFTrixLoadedSourceIdentity =!= eftCurrentSourceIdentity[],
    Return[Failure["IBPExecutionSourceReloadRequired", <||>], Module]
  ];
  sourceIdentity = $EFTrixLoadedSourceIdentity;
  If[count === 0, Return[<|"Status" -> "Inventoried", "Inventory" -> MergeIBPFamilyInventories[{}, 0],
    "ExpectedInputCount" -> 0,
    "SubmittedRanges" -> {}, "ValidatedRanges" -> {}, "ChunkRecords" -> {},
    "PeakInFlightChunks" -> 0, "PhysicalCompletionAsserted" -> False|>, Module]];
  controllerBefore = MemoryInUse[];
  If[controllerBefore + 2 budget["Workers"] budget["MaxPayloadBytes"] >= budget["ControllerMemoryBytes"],
    Return[Failure["IBPExecutionControllerMemoryExceeded", <|"MemoryInUseBytes" -> controllerBefore|>], Module]
  ];
  saved = SystemOptions["ParallelOptions"];
  result = WithCleanup[
    CheckAbort[TimeConstrained[MemoryConstrained[
      Catch[
        settingsChanged = True;
        SetSystemOptions[ibpExecutionThreadSettings[]];
        If[! ibpExecutionThreadsQ[], ibpExecutionStop[Failure["IBPExecutionThreadControlUnavailable", <||>]]];
        (* Keep ownership registration atomic with respect to user aborts.
           Kernel startup and cleanup are not OS-enforced time bounds. *)
        AbortProtect[
          owned = LaunchKernels[budget["Workers"], ProgressReporting -> False];
          If[! ListQ[owned], owned = Kernels[]]
        ];
        If[Length[owned] =!= budget["Workers"],
          ibpExecutionStop[Failure["IBPExecutionWorkerLaunchIncomplete", <|"Requested" -> budget["Workers"], "Launched" -> Length[owned]|>]]
        ];
        startup = With[{root = $EFTrixKernelDirectory, workerBudget = budget},
          ParallelEvaluate[
            $HistoryLength = 0; $Assumptions = True;
            Get[FileNameJoin[{root, "EFTrix.wl"}]];
            $ibpExecutionBudget = workerBudget;
            SetSystemOptions[ibpExecutionThreadSettings[]];
            <|"SourceIdentity" -> $EFTrixLoadedSourceIdentity,
              "ThreadsControlled" -> ibpExecutionThreadsQ[],
              "MemoryInUseBytes" -> MemoryInUse[], "KernelID" -> $KernelID,
              "ProcessID" -> $ProcessID, "Version" -> $Version, "SystemID" -> $SystemID|>,
            owned, DistributedContexts -> None
          ]
        ];
        If[! ListQ[startup] || Length[startup] =!= Length[owned] ||
            ! AllTrue[startup, AssociationQ[#] &&
              Lookup[#, "SourceIdentity", None] === sourceIdentity &&
              TrueQ[Lookup[#, "ThreadsControlled", False]] &&
              Lookup[#, "Version", None] === $Version && Lookup[#, "SystemID", None] === $SystemID &&
              IntegerQ[Lookup[#, "MemoryInUseBytes", None]] &&
              #["MemoryInUseBytes"] + 2 budget["MaxPayloadBytes"] < budget["WorkerMemoryBytes"] &],
          ibpExecutionStop[Failure["IBPExecutionWorkerInitializationFailed", <|"WorkerRecords" -> startup|>]]
        ];
        While[nextIndex <= count,
          If[sourceIdentity =!= eftCurrentSourceIdentity[],
            ibpExecutionStop[Failure["IBPExecutionSourceChanged", <||>]]];
          If[MemoryInUse[] + 2 budget["Workers"] budget["MaxPayloadBytes"] >= budget["ControllerMemoryBytes"],
            ibpExecutionStop[Failure["IBPExecutionControllerMemoryExceeded", <|"MemoryInUseBytes" -> MemoryInUse[]|>]]];
          ranges = Table[{i, Min[i + budget["ChunkSize"] - 1, count]},
            {i, nextIndex, Min[count, nextIndex + (budget["Workers"] - 1) budget["ChunkSize"]], budget["ChunkSize"]}];
          packets = ibpExecutionPacket[items, #, sourceIdentity] & /@ ranges;
          If[AnyTrue[packets, ByteCount[#] > budget["MaxPayloadBytes"] &],
            ibpExecutionStop[Failure["IBPExecutionInputPayloadExceeded", <|"Ranges" -> ranges,
              "PayloadBytes" -> (ByteCount /@ packets), "LimitBytes" -> budget["MaxPayloadBytes"]|>]]];
          active = Take[owned, Length[packets]];
          (* The pool belongs to this invocation, with one synchronous packet
             per worker and no retry or persistent queue. Worker identity,
             input range and the full witness bind each response; no separate
             request token is needed. Stage only the assigned packet. *)
          Do[
            receipt = With[{packet = packets[[j]]}, ParallelEvaluate[
              $ibpExecutionPacket = packet;
              KeyDrop[$ibpExecutionPacket, {"Items"}],
              active[[j]], DistributedContexts -> None]];
            If[receipt =!= KeyDrop[packets[[j]], {"Items"}],
              ibpExecutionStop[Failure["IBPExecutionPacketTransferFailed", <|"Range" -> ranges[[j]]|>]]],
            {j, Length[packets]}
          ];
          submitted = Join[submitted, ranges];
          peakInFlight = Max[peakInFlight, Length[packets]];
          responses = ParallelEvaluate[
            WithCleanup[
              ibpExecutionWorker[$ibpExecutionPacket],
              Clear[$ibpExecutionPacket]
            ], active, DistributedContexts -> None
          ];
          If[! ListQ[responses] || Length[responses] =!= Length[packets],
            ibpExecutionStop[Failure["IBPExecutionWorkerResponseMissing", <|"Ranges" -> ranges|>]]];
          firstFailure = None;
          Do[
            checked = If[AssociationQ[responses[[j]]] &&
                KeyTake[responses[[j]], {"KernelID", "ProcessID"}] =!=
                  KeyTake[startup[[j]], {"KernelID", "ProcessID"}],
              Failure["IBPExecutionWorkerResponseIdentityMismatch", <|"Range" -> ranges[[j]]|>],
              ibpExecutionValidateResponse[responses[[j]], packets[[j]]]
            ];
            record = <|"Range" -> ranges[[j]], "Validated" -> ! FailureQ[checked],
              "WorkerRecord" -> If[AssociationQ[responses[[j]]],
                KeyDrop[responses[[j]], {"Inventory", "InputWitness", "SourceIdentity"}], responses[[j]]]|>;
            If[FailureQ[checked],
              record = Append[record, "Failure" -> checked];
              If[firstFailure === None, firstFailure = checked],
              AppendTo[chunks, checked]; AppendTo[confirmed, ranges[[j]]]
            ];
            AppendTo[records, record],
            {j, Length[packets]}
          ];
          If[FailureQ[firstFailure], ibpExecutionStop[firstFailure]];
          nextIndex = Last[Last[ranges]] + 1;
          packets = {}; responses = {};
        ];
        If[sourceIdentity =!= eftCurrentSourceIdentity[],
          ibpExecutionStop[Failure["IBPExecutionSourceChanged", <||>]]];
        (* Every chunk is the unchanged successful value returned by
           ibpExecutionValidateResponse above; its input validation need not
           run again here. Merge coverage, family maps and the final source
           reconstruction are still checked by the shared implementation. *)
        inventory = ibpFamilyInventoryMergeValidated[chunks, count];
        If[FailureQ[inventory], ibpExecutionStop[inventory]];
        <|"Status" -> If[inventory[[2, "FailureRecords"]] === {} &&
            inventory[[2, "UnclassifiedProblems"]] === {}, "Inventoried", "InventoriedWithFailures"],
          "Inventory" -> inventory,
          "SourceIdentity" -> sourceIdentity, "Budget" -> budget,
          "ExpectedInputCount" -> count, "SubmittedRanges" -> submitted,
          "ValidatedRanges" -> confirmed, "ChunkRecords" -> records,
          "WorkerInitialization" -> startup, "PeakInFlightChunks" -> peakInFlight,
          "ElapsedSeconds" -> AbsoluteTime[] - runStart,
          "ControllerMemoryBeforeBytes" -> controllerBefore,
          "ControllerMemoryAfterBytes" -> MemoryInUse[],
          "MemoryAccounting" -> "WLAllocationNotOSRSS",
          "PhysicalCompletionAsserted" -> False|>,
        _, Function[{value, tag}, If[FailureQ[value], value,
          Failure["IBPExecutionUnexpectedThrow", <|"Value" -> HoldForm[value], "Tag" -> HoldForm[tag]|>]]]
      ], budget["ControllerMemoryBytes"] - controllerBefore,
      Failure["IBPExecutionControllerMemoryExceeded", <||>]],
      budget["RunTimeSeconds"], Failure["IBPExecutionRunTimeout", <||>]],
      Failure["IBPExecutionAborted", <||>]
    ],
    (* No global AbortKernels or CloseKernels[]: never touch a user's pool. *)
    WithCleanup[
      If[owned =!= {}, CloseKernels[owned]];
      residual = Intersection[owned, Kernels[]],
      If[settingsChanged, SetSystemOptions[saved]]
    ]
  ];
  If[residual =!= {} || (settingsChanged && SystemOptions["ParallelOptions"] =!= saved),
    result = Failure["IBPExecutionCleanupIncomplete", <|"Cause" -> result,
      "RemainingOwnedKernels" -> residual, "ThreadSettingsRestored" -> SameQ[SystemOptions["ParallelOptions"], saved]|>]
  ];
  If[FailureQ[result],
    Failure["IBPFamilyInventoryExecutionIncomplete", <|
      "Cause" -> result,
      "ExpectedInputCount" -> count, "SubmittedRanges" -> submitted,
      "ValidatedRanges" -> confirmed, "UnconfirmedRanges" -> Complement[submitted, confirmed],
      "UnsubmittedRange" -> With[{first = If[submitted === {}, 1, Last[Last[submitted]] + 1]},
        If[first > count, {}, {first, count}]],
      "ChunkRecords" -> records, "ValidatedChunkInventories" -> chunks,
      "PeakInFlightChunks" -> peakInFlight, "PhysicalCompletionAsserted" -> False|>],
    result
  ]
];

RunIBPFamilyInventory[items_List, budget_Association] := Module[{validated, external},
  validated = ibpExecutionBudget[budget];
  If[FailureQ[validated], Return[validated, Module]];
  (* Data must be resolved, not dependent on unshipped notebook definitions.
     Assumptions belong to the explicit IR, never a caller's global session. *)
  external = DeleteDuplicates@Cases[items,
    s_Symbol /; ibpExecutionDefinedExternalQ[s] :> HoldForm[s],
    {0, Infinity}, Heads -> True];
  If[external =!= {}, Return[Failure["IBPExecutionUnresolvedExternalDefinitions",
    <|"Symbols" -> external|>], Module]];
  Block[{$HistoryLength = 0, $DistributedContexts = None, $Assumptions = True},
    ibpExecutionRun[items, validated]]
];

RunIBPFamilyInventory[args___] := Failure["InvalidIBPFamilyInventoryExecutionInput",
  <|"Arguments" -> HoldForm[{args}]|>];
