(* Construct chunk inventories and merge them, returning the inventory together
   with coverage, timing and resource diagnostics. The shared Execution scheduler
   owns concurrency; this module calls no native reduction backend. SourceRecords
   retain componentwise reconstruction coefficients and family measures, while
   NonIBPOutcomes retain exact-zero and pure-Outer routing results. The controller keeps
   the original input list and completed chunk inventories until the final merge;
   chunk-local packets do not make the complete request a constant-memory stream. *)

ClearAll[
  ibpInventoryConstructionBudget, ibpInventoryConstructionPacket, ibpInventoryConstructionWorker,
  ibpInventoryConstructionValidateResponse, ibpInventoryConstructionStop,
  ibpInventoryConstructionDefinedExternalQ, ibpInventoryConstructionReport, BuildIBPFamilyInventoryReport
];

ibpInventoryConstructionStop[value_] := Throw[value, ibpInventoryConstructionTag];

SetAttributes[ibpInventoryConstructionDefinedExternalQ, HoldAllComplete];
ibpInventoryConstructionDefinedExternalQ[s_Symbol] :=
  ! MemberQ[{"System`", "EFTrix`", "EFTrix`Private`"}, Context[Unevaluated[s]]] &&
    AnyTrue[{OwnValues[s], DownValues[s], SubValues[s], UpValues[s], NValues[s]}, # =!= {} &];

ibpInventoryConstructionBudget[data_Association] := Module[{integers, times, keys},
  integers = {"Workers", "ChunkSize"};
  times = {"ChunkTimeSeconds", "RunTimeSeconds"};
  keys = Join[integers, times];
  If[Sort[Keys[data]] =!= Sort[keys] ||
      ! AllTrue[integers, IntegerQ[data[#]] && data[#] > 0 &] ||
      ! AllTrue[times, MatchQ[data[#], _Integer | _Rational | _Real] &&
        TrueQ[0 < data[#] < Infinity] &],
    Return[Failure["InvalidIBPInventoryConstructionBudget", <|"RequiredKeys" -> keys|>], Module]
  ];
  (* Workers bounds independent chunks, not CPU threads. Effective concurrency of
     one runs on the controller. Thread settings belong to the surrounding
     WithExecutionSession; otherwise the scheduler keeps runtime defaults. *)
  data
];

ibpInventoryConstructionPacket[items_List, range_List] := With[
  {slice = Take[items, range]},
  <|"InputOffset" -> First[range] - 1, "InputCount" -> Last[range] - First[range] + 1,
    "Items" -> slice|>
];

ibpInventoryConstructionWorker[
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
        ibpInventoryConstructionStop[Failure["IBPInventoryConstructionInputChangedOnWorker", meta]]
      ];
      builder=BeginIBPFamilyInventory[packet["InputOffset"]];
      next=ibpFamilyInventoryAccumulateItems[builder[[1]],items,
        Function[{event,index},Switch[event,
          "Attempt",AppendTo[attempted,index],"Processed",AppendTo[processed,index]]]];
      If[FailureQ[next],ibpInventoryConstructionStop[next]];
      builder=.;items=.;
      ibpFamilyInventoryFinalizeData[next],
      _, Function[{value, tag}, If[FailureQ[value], value,
        Failure["IBPInventoryConstructionUnexpectedThrow", <|"Value" -> HoldForm[value], "Tag" -> HoldForm[tag]|>]]]
    ], budget["ChunkTimeSeconds"], Failure["IBPInventoryConstructionChunkTimeout", meta]],
    Failure["IBPInventoryConstructionWorkerAborted", meta]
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
   memory and WSTP payload without adding source data. *)
ibpInventoryConstructionValidateResponse[response_, packet_Association] := Module[
  {meta, inventory, validated, items, item, expected, failures, nonIBP},
  If[FailureQ[response], Return[response, Module]];
  meta = KeyDrop[packet, {"Items"}];
  If[! AssociationQ[response] ||
      ! AllTrue[Join[Keys[meta], {"Inventory", "InputSignature", "AttemptedInputIndices",
        "ProcessedInputIndices", "KernelID", "ProcessID", "StartedAt", "FinishedAt",
        "MemoryBeforeBytes", "MemoryAfterBytes", "KernelLifetimePeakBytes"}], KeyExistsQ[response, #] &] ||
      KeyTake[response, Keys[meta]] =!= meta,
    Return[Failure["IBPInventoryConstructionResponseIdentityMismatch", meta], Module]
  ];
  inventory = response["Inventory"];
  If[FailureQ[inventory], Return[Failure["IBPInventoryConstructionChunkFailed",
    <|"Cause" -> inventory, "WorkerRecord" -> KeyDrop[response, {"Inventory"}]|>], Module]];
  expected = Range[packet["InputOffset"] + 1, packet["InputOffset"] + packet["InputCount"]];
  If[response["AttemptedInputIndices"] =!= expected ||
      response["ProcessedInputIndices"] =!= expected ||
      ! MatchQ[inventory, IBPFamilyInventoryIR[_, _Association]] ||
      inventory[[2, "InputOffset"]] =!= packet["InputOffset"] ||
      inventory[[2, "InputCount"]] =!= packet["InputCount"],
    Return[Failure["IBPInventoryConstructionResponseCoverageMismatch", meta], Module]
  ];
  (* The owned worker constructed these mathematical records.
     Accept checks this invocation's binding/coverage; it does not rebuild them. *)
  If[!ListQ[Lookup[inventory[[2]],"SourceRecords",None]] ||
      !ListQ[Lookup[inventory[[2]],"NonIBPOutcomes",None]] ||
      !ListQ[Lookup[inventory[[2]],"FailureRecords",None]] ||
      Sort[Join[(Lookup[#,"InputIndex",None]&/@inventory[[2,"SourceRecords"]]),
        (Lookup[#,"InputIndex",None]&/@inventory[[2,"NonIBPOutcomes"]]),
        (Lookup[#,"InputIndex",None]&/@inventory[[2,"FailureRecords"]])]]=!=expected,
    Return[Failure["IBPInventoryConstructionResponseSourceCoverageMismatch",meta],Module]];
  items = packet["Items"];
  If[response["InputSignature"] =!= Hash[items,"SHA256"],
    Return[Failure["IBPInventoryConstructionSourceInputMismatch",meta],Module]];
  Do[
    item = items[[source["InputIndex"] - packet["InputOffset"]]];
    If[!SameQ[ibpFamilyInventoryInputID[item],source["InputID"]],
      Return[Failure["IBPInventoryConstructionSourceInputMismatch", <|"InputIndex" -> source["InputIndex"]|>], Module]
    ],
    {source, inventory[[2, "SourceRecords"]]}
  ];
  failures = inventory[[2, "FailureRecords"]];
  Do[
    item = items[[record["InputIndex"] - packet["InputOffset"]]];
    If[record["InputID"] =!= ibpFamilyInventoryInputID[item] ||
        (FailureQ[item] && record["Failure"] =!= item),
      Return[Failure["IBPInventoryConstructionFailureInputMismatch", <|"InputIndex" -> record["InputIndex"]|>], Module]
    ],
    {record, failures}
  ];
  nonIBP = inventory[[2, "NonIBPOutcomes"]];
  Do[
    item = items[[record["InputIndex"] - packet["InputOffset"]]];
    If[! MatchQ[item, _IntegralTaskIR] ||
        record["InputID"] =!= ibpFamilyInventoryInputID[item] ||
        record["Outcome"][[2, "Sources"]] =!= {bareEvaluationSourceBinding[item]},
      Return[Failure["IBPInventoryConstructionNonIBPInputMismatch",
        <|"InputIndex" -> record["InputIndex"]|>], Module]
    ],
    {record, nonIBP}
  ];
  inventory
];

ibpInventoryConstructionReport[items_List, budget_Association] := Module[
  {count = Length[items], ranges, workerCount, before = MemoryInUse[],
   started = AbsoluteTime[], packets = <||>, chunks = {}, records = {},
   confirmed = {}, workerRecords = {}, prepare, accept, worker, execution,
   inventory, submitted, dispatchAttempted, unsubmitted, peak, remaining, result},
  If[$KernelID =!= 0,
    Return[Failure["IBPInventoryConstructionControllerKernelRequired",
      <|"KernelID" -> $KernelID|>], Module]];
  ranges = Table[{i, Min[i + budget["ChunkSize"] - 1, count]},
    {i, 1, count, budget["ChunkSize"]}];
  workerCount = Min[budget["Workers"], Max[1, Length[ranges]]];
  prepare = Function[{index, range}, Module[{packet},
    packet = ibpInventoryConstructionPacket[items, range];
    AssociateTo[packets, index -> packet];
    packet
  ]];
  accept = Function[{index, response}, Module[{validated, record},
    validated = ibpInventoryConstructionValidateResponse[response, packets[index]];
    KeyDropFrom[packets, index];
    record = <|"Range" -> ranges[[index]],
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
  worker = With[{workBudget = budget}, Function[packet, ibpInventoryConstructionWorker[packet, workBudget]]];
  execution = executionRunBoundedQueue[ranges, worker, workerCount, prepare, accept,
    <|"RunTimeSeconds" -> budget["RunTimeSeconds"]|>];
  submitted = If[FailureQ[execution],
    ranges[[execution[[2,"SubmittedIndices"]]]], ranges];
  dispatchAttempted = If[FailureQ[execution],
    ranges[[execution[[2,"DispatchAttemptedIndices"]]]], ranges];
  unsubmitted = If[FailureQ[execution],
    execution[[2,"UnsubmittedIndices"]], {}];
  peak = If[FailureQ[execution], execution[[2,"PeakInFlight"]], execution["PeakInFlight"]];
  remaining = budget["RunTimeSeconds"] - (AbsoluteTime[] - started);
  result = If[FailureQ[execution], execution,
    (* Only accept-validated chunks reach the merge. *)
    inventory = If[remaining <= 0, Failure["IBPInventoryConstructionRunTimeout", <||>],
      CheckAbort[TimeConstrained[
        ibpFamilyInventoryMergeValidated[chunks, count], remaining, Failure["IBPInventoryConstructionRunTimeout", <||>]],
        Failure["IBPInventoryConstructionAborted", <||>]]];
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
        "MemoryAccounting" -> "WLAllocationNotOSRSS"|>
    ]
  ];
  If[FailureQ[result], Failure["IBPFamilyInventoryConstructionIncomplete", <|
    "Cause" -> result, "ExpectedInputCount" -> count,
    "DispatchAttemptedRanges" -> dispatchAttempted,
    "SubmittedRanges" -> submitted, "ValidatedRanges" -> confirmed,
    "UnconfirmedRanges" -> Select[dispatchAttempted, !MemberQ[confirmed, #] &],
    "UnsubmittedRange" -> If[unsubmitted === {}, {}, {ranges[[First[unsubmitted],1]], count}],
    "ChunkRecords" -> records, "ValidatedChunkInventories" -> chunks,
    "PeakInFlightChunks" -> peak|>], result]
];

BuildIBPFamilyInventoryReport[items_List, budget_Association] := Module[{validated, external},
  validated = ibpInventoryConstructionBudget[budget];
  If[FailureQ[validated], Return[validated, Module]];
  (* Data must be resolved, not dependent on unshipped notebook definitions.
     Assumptions belong to the explicit IR, never a caller's global session. *)
  external = DeleteDuplicates@Cases[items,
    s_Symbol /; ibpInventoryConstructionDefinedExternalQ[s] :> HoldForm[s],
    {0, Infinity}, Heads -> True];
  If[external =!= {}, Return[Failure["IBPInventoryConstructionUnresolvedExternalDefinitions",
    <|"Symbols" -> external|>], Module]];
  Block[{$HistoryLength = 0, $DistributedContexts = None, $Assumptions = True},
    ibpInventoryConstructionReport[items, validated]]
];

BuildIBPFamilyInventoryReport[args___] := Failure["InvalidIBPFamilyInventoryReportInput",
  <|"Arguments" -> HoldForm[{args}]|>];
