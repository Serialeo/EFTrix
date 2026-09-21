(* Execution owns its temporary directory, streams and child process from
   allocation through cleanup. Callbacks consume current output; this layer
   neither interprets mathematics nor imposes memory/output-size quotas. *)
ClearAll[executionWithOwnedWorkspace, executionCaptureProcess];

executionWithOwnedWorkspace[root_String, prefix_String, operation_Function] := Module[
  {directory=None, stream=None, process=None, write, run, read, check, fail,
   cleanup, cleaned, outcome, tag=Unique["backendExecution"]},
  fail[name_,data_:<||>] := Throw[Failure[name,data],tag];
  check[value_] := If[FailureQ[value],Throw[value,tag],value];
  If[!DirectoryQ[root],Return[Failure["BackendJobRootUnavailable",<|"Directory"->root|>]]];
  cleanup[] := AbortProtect[Module[{failures={},status},
    If[MatchQ[process,_ProcessObject],
      If[Quiet@Check[ProcessStatus[process],$Failed]==="Running",
        Quiet@Check[KillProcess[process],AppendTo[failures,"ProcessTermination"]]];
      status=Quiet@Check[ProcessStatus[process],$Failed];
      Which[status==="Running",AppendTo[failures,"ProcessStillRunning"],
        !StringQ[status],AppendTo[failures,"ProcessCleanupStatusUnavailable"]]];
    If[MatchQ[stream,_OutputStream],
      Quiet@Check[Close[stream];stream=None,AppendTo[failures,"StreamClose"]]];
    If[StringQ[directory] && DirectoryQ[directory],
      Quiet@Check[DeleteDirectory[directory,DeleteContents->True],
        AppendTo[failures,"DirectoryRemoval"]]];
    If[StringQ[directory] && FileExistsQ[directory],AppendTo[failures,"DirectoryRemains"]];
    If[failures==={},True,Failure["BackendCleanupFailed",<|
      "Directory"->directory,"Failures"->DeleteDuplicates[failures]|>]]
  ]];
  write[relative_String,text_String] := Module[{path=FileNameJoin[{directory,relative}],written},
    AbortProtect[stream=Quiet@Check[OpenWrite[path,CharacterEncoding->"UTF-8"],$Failed]];
    If[!MatchQ[stream,_OutputStream],fail["BackendInputOpenFailed",<|"Path"->path|>]];
    written=Quiet@Check[WriteString[stream,text];True,False];
    If[!TrueQ[written],fail["BackendInputWriteFailed",<|"Path"->path|>]];
    AbortProtect[
      If[!TrueQ[Quiet@Check[Close[stream];True,False]],
        fail["BackendInputCloseFailed",<|"Path"->path|>]];
      stream=None];
    path
  ];
  read[connection_,consume_] := Module[{chunk=Quiet@Check[ReadString[connection,EndOfBuffer],$Failed]},
    If[chunk===EndOfFile,Return[False]];
    If[!StringQ[chunk],fail["BackendProcessReadFailed"]];
    If[chunk==="",Return[False]];
    check[consume[chunk]];True
  ];
  run[arguments_List,limit_,consumeOutput_Function,consumeError_Function] := Module[{started,status,code},
    If[!(limit===Infinity || (NumberQ[limit] && TrueQ[limit>0])),
      fail["InvalidBackendTimeConstraint",<|"TimeConstraint"->limit|>]];
    started=AbsoluteTime[];
    AbortProtect[process=Quiet@Check[StartProcess[arguments,ProcessDirectory->directory],$Failed]];
    If[!MatchQ[process,_ProcessObject],fail["BackendProcessStartFailed"]];
    While[True,
      status=Quiet@Check[ProcessStatus[process],$Failed];
      If[!StringQ[status],fail["BackendProcessStatusUnavailable"]];
      If[status=!= "Running",Break[]];
      read[process,consumeOutput];read[ProcessConnection[process,"StandardError"],consumeError];
      If[AbsoluteTime[]-started>limit,
        fail["BackendTimeLimit",<|"TimeConstraint"->limit|>]];
      Pause[0.01]
    ];
    While[read[process,consumeOutput]];
    While[read[ProcessConnection[process,"StandardError"],consumeError]];
    code=Quiet@Check[ProcessInformation[process,"ExitCode"],$Failed];
    If[!IntegerQ[code],fail["BackendExitStatusUnavailable"]];
    <|"ExitCode"->code|>
  ];
  outcome=CheckAbort[Catch[Catch[
    AbortProtect[directory=Quiet@Check[CreateDirectory[
      FileNameJoin[{root,"eftrix-"<>prefix<>"-"<>CreateUUID[]}]],$Failed]];
    If[!StringQ[directory],fail["BackendDirectoryCreationFailed",<|"Root"->root|>]];
    operation[directory,Function[{path,text},write[path,text]],
      Function[{args,limit,out,err},run[args,limit,out,err]]],
    tag],_,Function[{value,thrownTag},Failure["BackendOperationThrew",<|
      "Value"->value,"Tag"->thrownTag|>]]],
    cleaned=cleanup[];
    If[FailureQ[cleaned],Return[Failure["BackendAbortCleanupFailed",<|"Cause"->cleaned|>],Module],Abort[]]
  ];
  cleaned=cleanup[];
  If[FailureQ[cleaned],Failure["BackendResultCleanupFailed",<|
    "Cause"->cleaned,"CalculationResult"->outcome|>],outcome]
];

(* Backend diagnostics are not its mathematical result channel. FORM uses
   a separate streaming consumer; file-protocol tools may retain these logs
   until their exit status has been checked. *)
executionCaptureProcess[run_Function,arguments_List,limit_:Infinity] := Module[
  {output={},errors={},result},
  result=run[arguments,limit,Function[chunk,AppendTo[output,chunk];Null],
    Function[chunk,AppendTo[errors,chunk];Null]];
  If[FailureQ[result],Return[result]];
  output=StringJoin[output];errors=StringJoin[errors];
  Join[result,<|"StandardOutput"->output,"StandardError"->errors|>]
];
