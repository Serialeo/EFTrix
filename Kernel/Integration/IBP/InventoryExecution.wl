(* Bounded local execution of the current inventory algorithm. No arbitrary
   worker callback, backend invocation, all-input broadcast, persistent queue,
   result file, or cross-run cache. Sources are consumed into compact coefficients.
   Memory is reduced by chunk-local packets and shared worker context, not
   by allocation quotas or payload-size rejection. *)

ClearAll[
  ibpExecutionBudget, ibpExecutionPacket, ibpExecutionWorker,
  ibpExecutionValidateResponse, ibpExecutionStop,
  ibpExecutionDefinedExternalQ, ibpExecutionRun, RunIBPFamilyInventory
];

ibpExecutionStop[value_] := Throw[value, ibpExecutionTag];

SetAttributes[ibpExecutionDefinedExternalQ, HoldAllComplete];
ibpExecutionDefinedExternalQ[s_Symbol] :=
  ! MemberQ[{"System`", "EFTrix`", "EFTrix`Private`"}, Context[Unevaluated[s]]] &&
    AnyTrue[{OwnValues[s], DownValues[s], SubValues[s], UpValues[s], NValues[s]}, # =!= {} &];

ibpExecutionBudget[data_Association] := Module[{integers, times, keys},
  integers = {"Workers", "ChunkSize", "CPUThreadBudget"};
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
  data
];

ibpExecutionPacket[items_List, range_List] := With[
  {slice = Take[items, range]},
  <|"InputOffset" -> First[range] - 1, "InputCount" -> Last[range] - First[range] + 1,
    "Items" -> slice|>
];

ibpExecutionWorker[
  packet_Association,
  budget_Association
] := Module[
  {meta, items, before, start, attempted = {}, processed = {}, builder,
   outcome, response, next},
  meta = KeyTake[packet, {"InputOffset", "InputCount"}];
  before = MemoryInUse[];
  start = AbsoluteTime[];
  (* The counters live outside the constraints: an interrupted item was
     attempted, but neither it nor the remaining chunk is called completed. *)
  outcome = CheckAbort[TimeConstrained[
    Catch[
      items = packet["Items"];
      If[! ListQ[items] || Length[items] =!= packet["InputCount"],
        ibpExecutionStop[Failure["IBPExecutionInputChangedOnWorker", meta]]
      ];
      builder=BeginIBPFamilyInventory[packet["InputOffset"]];
      next=ibpFamilyInventoryAccumulateItems[builder[[1]],items,
        Function[{event,index},Switch[event,
          "Attempt",AppendTo[attempted,index],"Processed",AppendTo[processed,index]]]];
      If[FailureQ[next],ibpExecutionStop[next]];
      builder=.;items=.;
      ibpFamilyInventoryFinalizeData[next],
      _, Function[{value, tag}, If[FailureQ[value], value,
        Failure["IBPExecutionUnexpectedThrow", <|"Value" -> HoldForm[value], "Tag" -> HoldForm[tag]|>]]]
    ], budget["ChunkTimeSeconds"], Failure["IBPExecutionChunkTimeout", meta]],
    Failure["IBPExecutionWorkerAborted", meta]
  ];
  response = Join[meta, <|
    "Inventory" -> outcome, "InputSignature" -> Hash[packet["Items"],"SHA256"],
    "AttemptedInputIndices" -> attempted, "ProcessedInputIndices" -> processed,
    "KernelID" -> $KernelID, "ProcessID" -> $ProcessID,
    "StartedAt" -> start, "FinishedAt" -> AbsoluteTime[],
    "MemoryBeforeBytes" -> before, "MemoryAfterBytes" -> MemoryInUse[],
    "KernelLifetimePeakBytes" -> MaxMemoryUsed[]
  |>];
  response
];

(* The worker does not echo the input chunk.  The controller already owns the
   original packet and binds each returned SourceRecord/FailureRecord back to
   that packet exactly.  Returning a second full input tree only duplicates
   memory and WSTP payload without adding source evidence. *)
ibpExecutionValidateResponse[response_, packet_Association] := Module[
  {meta, inventory, validated, items, item, expected, failures},
  If[FailureQ[response], Return[response, Module]];
  meta = KeyDrop[packet, {"Items"}];
  If[! AssociationQ[response] ||
      ! AllTrue[Join[Keys[meta], {"Inventory", "InputSignature", "AttemptedInputIndices",
        "ProcessedInputIndices", "KernelID", "ProcessID", "StartedAt", "FinishedAt",
        "MemoryBeforeBytes", "MemoryAfterBytes", "KernelLifetimePeakBytes"}], KeyExistsQ[response, #] &] ||
      KeyTake[response, Keys[meta]] =!= meta,
    Return[Failure["IBPExecutionResponseIdentityMismatch", meta], Module]
  ];
  inventory = response["Inventory"];
  If[FailureQ[inventory], Return[Failure["IBPExecutionChunkFailed",
    <|"Cause" -> inventory, "WorkerRecord" -> KeyDrop[response, {"Inventory"}]|>], Module]];
  expected = Range[packet["InputOffset"] + 1, packet["InputOffset"] + packet["InputCount"]];
  If[response["AttemptedInputIndices"] =!= expected ||
      response["ProcessedInputIndices"] =!= expected ||
      ! MatchQ[inventory, IBPFamilyInventoryIR[_, _Association]] ||
      inventory[[2, "InputOffset"]] =!= packet["InputOffset"] ||
      inventory[[2, "InputCount"]] =!= packet["InputCount"],
    Return[Failure["IBPExecutionResponseCoverageMismatch", meta], Module]
  ];
  (* The owned worker constructed these unchanged mathematical witnesses.
     Accept checks this invocation's binding/coverage; it does not rebuild them. *)
  If[!ListQ[Lookup[inventory[[2]],"SourceRecords",None]] ||
      !ListQ[Lookup[inventory[[2]],"FailureRecords",None]] ||
      Sort[Join[(Lookup[#,"InputIndex",None]&/@inventory[[2,"SourceRecords"]]),
        (Lookup[#,"InputIndex",None]&/@inventory[[2,"FailureRecords"]])]]=!=expected,
    Return[Failure["IBPExecutionResponseSourceCoverageMismatch",meta],Module]];
  items = packet["Items"];
  If[response["InputSignature"] =!= Hash[items,"SHA256"],
    Return[Failure["IBPExecutionSourceInputMismatch",meta],Module]];
  Do[
    item = items[[source["InputIndex"] - packet["InputOffset"]]];
    If[!SameQ[ibpFamilyInventoryInputID[item],source["InputID"]],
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
  {count = Length[items], ranges, workerCount, before = MemoryInUse[],
   started = AbsoluteTime[], packets = <||>, chunks = {}, records = {},
   confirmed = {}, workerRecords = {}, prepare, accept, worker, execution,
   inventory, submitted, dispatchAttempted, unsubmitted, peak, remaining, result},
  If[$KernelID =!= 0,
    Return[Failure["IBPExecutionControllerKernelRequired",
      <|"KernelID" -> $KernelID|>], Module]];
  ranges = Table[{i, Min[i + budget["ChunkSize"] - 1, count]},
    {i, 1, count, budget["ChunkSize"]}];
  workerCount = Min[budget["Workers"], Max[1, Length[ranges]]];
  prepare = Function[{index, range}, Module[{packet},
    packet = ibpExecutionPacket[items, range];
    AssociateTo[packets, index -> packet];
    packet
  ]];
  accept = Function[{index, response}, Module[{validated, record},
    validated = ibpExecutionValidateResponse[response, packets[index]];
    KeyDropFrom[packets, index];
    record = <|"Range" -> ranges[[index]], "Validated" -> !FailureQ[validated],
      "WorkerRecord" -> If[AssociationQ[response], KeyDrop[response, "Inventory"], response]|>;
    If[AssociationQ[response], AppendTo[workerRecords, KeyTake[response,
      {"KernelID", "ProcessID", "MemoryBeforeBytes", "MemoryAfterBytes", "KernelLifetimePeakBytes"}]]];
    If[FailureQ[validated],
      AppendTo[records, Append[record, "Failure" -> validated]];
      validated,
      AppendTo[chunks, validated]; AppendTo[confirmed, ranges[[index]]];
      AppendTo[records, record]; True
    ]
  ]];
  worker = With[{workBudget = budget}, Function[packet, ibpExecutionWorker[packet, workBudget]]];
  execution = executionRunBoundedQueue[ranges, worker, workerCount, prepare, accept,
    <|"RunTimeSeconds" -> budget["RunTimeSeconds"]|>];
  submitted = ranges[[If[FailureQ[execution], execution[[2,"SubmittedIndices"]], execution["SubmittedIndices"]]]];
  dispatchAttempted = ranges[[If[FailureQ[execution], execution[[2,"DispatchAttemptedIndices"]], execution["DispatchAttemptedIndices"]]]];
  unsubmitted = If[FailureQ[execution], execution[[2,"UnsubmittedIndices"]], execution["UnsubmittedIndices"]];
  peak = If[FailureQ[execution], execution[[2,"PeakInFlight"]], execution["PeakInFlight"]];
  remaining = budget["RunTimeSeconds"] - (AbsoluteTime[] - started);
  result = If[FailureQ[execution], execution,
    (* Only accept-validated chunks reach the merge. *)
    inventory = If[remaining <= 0, Failure["IBPExecutionRunTimeout", <||>],
      CheckAbort[TimeConstrained[
        ibpFamilyInventoryMergeValidated[chunks, count], remaining, Failure["IBPExecutionRunTimeout", <||>]],
        Failure["IBPExecutionAborted", <||>]]];
    If[FailureQ[inventory], inventory,
      <|"Status" -> If[inventory[[2,"FailureRecords"]] === {} &&
          inventory[[2,"UnclassifiedProblems"]] === {}, "Inventoried", "InventoriedWithFailures"],
        "Inventory" -> inventory, "Budget" -> budget,
        "ExpectedInputCount" -> count, "DispatchAttemptedRanges" -> dispatchAttempted, "SubmittedRanges" -> submitted,
        "ValidatedRanges" -> confirmed, "ChunkRecords" -> records,
        "WorkerRecords" -> DeleteDuplicatesBy[workerRecords,
          {Lookup[#, "KernelID", None], Lookup[#, "ProcessID", None]} &],
        "PeakInFlightChunks" -> peak, "ElapsedSeconds" -> AbsoluteTime[] - started,
        "ControllerMemoryBeforeBytes" -> before, "ControllerMemoryAfterBytes" -> MemoryInUse[],
        "MemoryAccounting" -> "WLAllocationNotOSRSS", "PhysicalCompletionAsserted" -> False|>
    ]
  ];
  If[FailureQ[result], Failure["IBPFamilyInventoryExecutionIncomplete", <|
    "Cause" -> result, "ExpectedInputCount" -> count,
    "DispatchAttemptedRanges" -> dispatchAttempted,
    "SubmittedRanges" -> submitted, "ValidatedRanges" -> confirmed,
    "UnconfirmedRanges" -> Select[dispatchAttempted, !MemberQ[confirmed, #] &],
    "UnsubmittedRange" -> If[unsubmitted === {}, {}, {ranges[[First[unsubmitted],1]], count}],
    "ChunkRecords" -> records, "ValidatedChunkInventories" -> chunks,
    "PeakInFlightChunks" -> peak, "PhysicalCompletionAsserted" -> False|>], result]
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
