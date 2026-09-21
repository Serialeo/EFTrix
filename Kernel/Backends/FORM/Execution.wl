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
     errors={},position,keep,process,readPayload,path,frameFailure=None},
    path=write["input.frm",formBackendSetup[backend]<>script];
    process=run[formProcessArguments[backend,path],Lookup[data,"TimeConstraint",Infinity],
      executionProcessReader[Function[readRaw,Module[{parsed},
        readPayload[] := Module[{chunk,payload},
          While[True,
            If[state==="Before",
              position=StringPosition[pending,begin,1];
              If[position==={},
                pending=StringTake[pending,-Min[StringLength[pending],StringLength[begin]-1]],
                pending=StringDrop[pending,position[[1,2]]];state="Payload"]];
            If[state==="Payload",
              position=StringPosition[pending,end,1];
              If[position==={},
                keep=Min[StringLength[pending],StringLength[end]-1];
                payload=StringDrop[pending,-keep];pending=StringTake[pending,-keep],
                payload=StringTake[pending,position[[1,1]]-1];
                pending=StringDrop[pending,position[[1,2]]];state="After"];
              If[payload=!= "",Return[payload,Module]]];
            If[state==="After",
              If[StringContainsQ[pending,begin],frameFailure=formBackendFailure["FORMResultMarkerRepeated"]];
              pending=StringTake[pending,-Min[StringLength[pending],StringLength[begin]-1]]];
            chunk=readRaw[];
            If[chunk===EndOfFile,Return[EndOfFile,Module]];
            pending=pending<>chunk]
        ];
        parsed=parse[Function[Null,readPayload[]]];
        While[readPayload[]=!=EndOfFile];
        parsed]]],Function[chunk,AppendTo[errors,chunk];Null]];
    If[FailureQ[process],Return[process,Module]];
    If[process["ExitCode"]=!=0,Return[formBackendFailure["FORMExecutionFailed",<|
      "ExitCode"->process["ExitCode"],"StandardError"->StringJoin[errors]|>],Module]];
    If[state=!= "After",Return[formBackendFailure["FORMResultMarkerIncomplete",<|
      "State"->state,"StandardError"->StringJoin[errors]|>],Module]];
    If[FailureQ[frameFailure],Return[frameFailure,Module]];
    process["Value"]
  ]]]
];
