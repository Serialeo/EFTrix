(* Execution owns its temporary directory, streams and child process from
   allocation through cleanup. Callbacks consume current output; this layer
   neither interprets mathematics nor imposes memory/output-size quotas. *)
ClearAll[executionWithOwnedWorkspace, executionCaptureProcess,
  executionCleanupOwnedProcesses,executionExecutablePath];

$executionCleanupHelper = FileNameJoin[{DirectoryName[$InputFileName],"OwnedProcessCleanup.py"}];
executionExecutablePath[name_String] := Module[{search=Environment["PATH"],candidates},
  If[!StringQ[search],Return[Missing["ExecutablePathUnavailable"]]];
  candidates=FileNameJoin[{#,name}]& /@ StringSplit[search,":"];
  SelectFirst[candidates,FileExistsQ,Missing["ExecutableUnavailable",name]]
];
executionCleanupOwnedProcesses[token_String,python_String] := Module[{result},
  result=Quiet@Check[
    TimeConstrained[RunProcess[{python,$executionCleanupHelper,token}],10,$Failed],$Failed];
  If[!AssociationQ[result] || Lookup[result,"ExitCode",None]=!=0,
    Failure["BackendDescendantCleanupFailed",<|"ProcessResult"->result|>],True]
];

executionWithOwnedWorkspace[root_String, prefix_String, operation_Function] := Module[
  {directory=None, stream=None, process=None, write, run, read, check, fail,
   cleanup, cleaned, outcome, tag=Unique["backendExecution",{Temporary}],
   ownershipToken=StringReplace[CreateUUID[],"-"->""],
   envExecutable=None,pythonExecutable=None,probe,processReady=False},
  fail[name_,data_:<||>] := Throw[Failure[name,data],tag];
  check[value_] := If[FailureQ[value],Throw[value,tag],value];
  If[!DirectoryQ[root],Return[Failure["BackendJobRootUnavailable",<|"Directory"->root|>]]];
  envExecutable=executionExecutablePath["env"];
  If[!StringQ[envExecutable],Return[Failure["BackendProcessEnvironmentUnavailable",<||>]]];
  pythonExecutable=executionExecutablePath["python3"];
  If[!StringQ[pythonExecutable] || !FileExistsQ[$executionCleanupHelper],
    Return[Failure["BackendProcessCleanupUnavailable",<||>]]];
  cleanup[] := AbortProtect[Module[{failures={},status},
    If[MatchQ[process,_ProcessObject],
      If[!TrueQ[Quiet@Check[KillProcess[process];True,False]],
        AppendTo[failures,"ProcessRelease"]];
      process=None];
    If[processReady,
      status=Block[{$UserBaseDirectory=directory},executionCleanupOwnedProcesses[ownershipToken,pythonExecutable]];
      If[FailureQ[status],AppendTo[failures,status]]];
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
  run[arguments_List,limit_,consumeOutput_Function,consumeError_Function] := Module[
    {started,status,code,value=Null,pull,chunk,done=False},
    If[!(limit===Infinity || (NumberQ[limit] && TrueQ[limit>0])),
      fail["InvalidBackendTimeConstraint",<|"TimeConstraint"->limit|>]];
    started=AbsoluteTime[];
    AbortProtect[process=Quiet@Check[StartProcess[
      Join[{envExecutable,"EFTRIX_EXECUTION_TOKEN="<>ownershipToken},arguments],
      ProcessDirectory->directory],$Failed]];
    If[!MatchQ[process,_ProcessObject],fail["BackendProcessStartFailed"]];
    pull[] := Module[{},
      If[done,Return[EndOfFile,Module]];
      While[True,
        If[AbsoluteTime[]-started>limit,fail["BackendTimeLimit",<|"TimeConstraint"->limit|>]];
        (* ProcessLink answers EndOfFile when a read finds nothing and the process
           has exited by the time it checks, so output written just before exit
           can be reported as the end. The status is sampled before reading: only
           a process that had already finished makes an empty read final. *)
        status=Quiet@Check[ProcessStatus[process],$Failed];
        If[!StringQ[status],fail["BackendProcessStatusUnavailable"]];
        read[ProcessConnection[process,"StandardError"],consumeError];
        chunk=Quiet@Check[ReadString[process,EndOfBuffer],$Failed];
        If[!StringQ[chunk] && chunk=!=EndOfFile,fail["BackendProcessReadFailed"]];
        read[ProcessConnection[process,"StandardError"],consumeError];
        If[StringQ[chunk] && chunk=!="",Return[chunk,Module]];
        If[status=!= "Running",
          While[read[ProcessConnection[process,"StandardError"],consumeError]];
          done=True;Return[EndOfFile,Module]];
        Pause[0.01]]
    ];
    TimeConstrained[
      value=consumeOutput[Function[Null,pull[]]];
      (* A consumer may reject syntax before EOF. Still obtain the real exit
         status and consume diagnostics, within this same execution deadline. *)
      While[pull[]=!=EndOfFile],limit,
      fail["BackendTimeLimit",<|"TimeConstraint"->limit|>]];
    code=Quiet@Check[ProcessInformation[process,"ExitCode"],$Failed];
    If[!IntegerQ[code],fail["BackendExitStatusUnavailable"]];
    (* KillProcess also closes the managed streams and releases a finished
       process. Dropping the Wolfram reference alone leaves those resources
       registered. Preserve the exit code before releasing the handle. *)
    AbortProtect[
      If[!TrueQ[Quiet@Check[KillProcess[process];True,False]],
        fail["BackendProcessReleaseFailed"]];
      process=None];
    <|"ExitCode"->code,"Value"->value|>
  ];
  outcome=CheckAbort[Catch[Catch[
    AbortProtect[directory=Quiet@Check[CreateDirectory[
      FileNameJoin[{root,prefix<>"-"<>CreateUUID[]}]],$Failed]];
    If[!StringQ[directory],fail["BackendDirectoryCreationFailed",<|"Root"->root|>]];
    (* ProcessLink creates stream endpoints below the kernel user base.
       Keep these transient files in the same owned job as the process. *)
    Block[{$UserBaseDirectory=directory},
      If[!StringQ[Quiet@Check[CreateDirectory[FileNameJoin[{directory,"ApplicationData","ProcessLink","Streams"}],
          CreateIntermediateDirectories->True],$Failed]],fail["BackendStreamDirectoryCreationFailed"]];
      probe=Quiet@Check[TimeConstrained[RunProcess[
        {pythonExecutable,$executionCleanupHelper,"--probe"}],5,$Failed],$Failed];
      If[!AssociationQ[probe] || Lookup[probe,"ExitCode",None]=!=0,
        fail["BackendProcessCleanupUnavailable",<|"Probe"->probe|>]];
      processReady=True;
      operation[directory,Function[{path,text},write[path,text]],
        Function[{args,limit,out,err},run[args,limit,out,err]]]],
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
  result=run[arguments,limit,Function[readRaw,Module[{chunk},
    While[(chunk=readRaw[])=!=EndOfFile,AppendTo[output,chunk]]]],
    Function[chunk,AppendTo[errors,chunk];Null]];
  If[FailureQ[result],Return[result]];
  output=StringJoin[output];errors=StringJoin[errors];
  Join[result,<|"StandardOutput"->output,"StandardError"->errors|>]
];
