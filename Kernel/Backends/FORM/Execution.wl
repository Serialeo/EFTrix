(* FORM result framing and process protocol, shared by exact algebra and Clifford evaluation. *)
ClearAll[formProcessArguments,formExecuteExpression];

formProcessArguments[
  FORMBackend[_, data_Association],
  scriptPath_String
] := If[
  data["Flavor"] === "TFORM",
  {
    data["Executable"],
    "-w" <> ToString[data["Workers"]],
    "-q",
    scriptPath
  },
  {data["Executable"], "-q", scriptPath}
];

formExecuteExpression[script_String,backend_FORMBackend,parse_Function] := Module[
  {data=backend[[2]],validation},
  validation=formBackendValidation[backend];If[FailureQ[validation],Return[validation]];
  If[!FileExistsQ[data["Executable"]],Return[formBackendFailure["FORMExecutableUnavailable"]]];
  executionWithOwnedWorkspace[data["JobDirectory"],"form",Function[{directory,write,run},Module[
    {begin="EFTrixFORMBEGIN:",end=":EFTrixFORMEND",state="Before",pending="",
     parts={},errors={},position,keep,feed,process,index=0,readChunk,path},
    (* Keep only the marker suffix that can straddle a process chunk. Payload
       chunks have a single owner and are released as the lexer consumes them. *)
    feed[chunk_String] := Module[{},
      pending=pending<>chunk;
      If[state==="Before",
        position=StringPosition[pending,begin,1];
        If[position==={},
          pending=StringTake[pending,-Min[StringLength[pending],StringLength[begin]-1]];
          Return[Null,Module]];
        pending=StringDrop[pending,position[[1,2]]];state="Payload"];
      If[state==="Payload",
        position=StringPosition[pending,end,1];
        If[position==={},
          keep=Min[StringLength[pending],StringLength[end]-1];
          If[StringLength[pending]>keep,AppendTo[parts,StringDrop[pending,-keep]]];
          pending=StringTake[pending,-keep];Return[Null,Module]];
        AppendTo[parts,StringTake[pending,position[[1,1]]-1]];
        pending=StringDrop[pending,position[[1,2]]];state="After"];
      If[StringContainsQ[pending,begin],Return[formBackendFailure["FORMResultMarkerRepeated"],Module]];
      pending=StringTake[pending,-Min[StringLength[pending],StringLength[begin]-1]];
      Null
    ];
    path=write["input.frm",formBackendSetup[backend]<>script];
    process=run[formProcessArguments[backend,path],Lookup[data,"TimeConstraint",Infinity],
      Function[chunk,feed[chunk]],Function[chunk,AppendTo[errors,chunk];Null]];
    If[FailureQ[process],Return[process,Module]];
    If[process["ExitCode"]=!=0,Return[formBackendFailure["FORMExecutionFailed",<|
      "ExitCode"->process["ExitCode"],"StandardError"->StringJoin[errors]|>],Module]];
    If[state=!= "After",Return[formBackendFailure["FORMResultMarkerIncomplete",<|
      "State"->state,"StandardError"->StringJoin[errors]|>],Module]];
    errors=.;pending=.;
    readChunk[] := If[++index>Length[parts],EndOfFile,
      With[{part=parts[[index]]},parts[[index]]=None;part]];
    parse[Function[Null,readChunk[]]]
  ]]]
];
