(* FORM invocation boundary: caller configuration, native setup and process protocol. *)

(* Backend declaration and native setup *)
(* Shared FORM/TFORM backend schema and per-job native setup. *)
ClearAll[formBackendValidation,formBackendSetup];

formBackendValidation[
  data_Association
] := Module[
  {baseRequired, optional, required, allowed, missing, unknown, flavor},
  baseRequired = {"Executable", "Flavor", "JobDirectory"};
  optional = {"MaxTermSize", "TimeConstraint"};
  missing = Select[baseRequired, ! KeyExistsQ[data, #] &];
  If[missing =!= {},
    Return[Failure[
      "InvalidFORMBackend",
      <|"MissingKeys" -> missing|>
    ]]
  ];
  flavor = data["Flavor"];
  If[
    ! MemberQ[{"FORM", "TFORM"}, flavor],
    Return[Failure[
      "InvalidFORMBackendFlavor",
      <|"Flavor" -> flavor|>
    ]]
  ];
  required = If[
    flavor === "TFORM",
    Append[baseRequired, "Workers"],
    baseRequired
  ];
  allowed = Join[required, optional];
  missing = Select[required, ! KeyExistsQ[data, #] &];
  unknown = Complement[Keys[data], allowed];
  If[missing =!= {} || unknown =!= {},
    Return[Failure[
      "InvalidFORMBackend",
      <|
        "MissingKeys" -> missing,
        "UnknownKeys" -> unknown
      |>
    ]]
  ];
  If[
    ! StringQ[data["Executable"]] || StringTrim[data["Executable"]] === "" ||
      ! StringQ[data["JobDirectory"]] || StringTrim[data["JobDirectory"]] === "" ||
      (flavor === "TFORM" &&
        (! IntegerQ[data["Workers"]] || data["Workers"] < 1)) ||
      (KeyExistsQ[data, "MaxTermSize"] &&
        (! IntegerQ[data["MaxTermSize"]] || data["MaxTermSize"] < 200)) ||
      (KeyExistsQ[data,"TimeConstraint"] &&
        !(data["TimeConstraint"]===Infinity ||
          (NumberQ[data["TimeConstraint"]] && TrueQ[data["TimeConstraint"]>0]))),
    Return[Failure[
      "InvalidFORMBackend",
      <|"Backend" -> HoldForm[data]|>
    ]]
  ];
  data
];

formBackendValidation[backend_] := Failure[
  "InvalidFORMBackend",
  <|"Backend" -> HoldForm[backend]|>
];

(* Per-job FORM setup belongs to the caller's resource declaration. The
   header changes storage capacity only; no resource value is inferred from
   an expression, graph label, previous failure or saved result. FORM measures
   MaxTermSize in native words and may enlarge dependent sorting buffers. *)
formBackendSetup[data_Association] :=
  "#: MaxTermSize " <> ToString[Lookup[data, "MaxTermSize", 1000000], InputForm] <> "\n";

(* Process execution and result framing *)
(* FORM result framing and process protocol, shared by exact algebra and Clifford evaluation. *)
ClearAll[formProcessArguments,formExecuteExpression];

formProcessArguments[
  data_Association,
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

formExecuteExpression[script_String,backend_Association,parse_Function] := Module[
  {data=backend},
  If[!FileExistsQ[data["Executable"]],Return[Failure["FORMExecutableUnavailable",<||>]]];
  data=Append[data,"Executable"->ExpandFileName[data["Executable"]]];
  executionWithOwnedWorkspace[data["JobDirectory"],"form",Function[{directory,write,run},Module[
    {begin="EFTrixFORMBEGIN:",end=":EFTrixFORMEND",state="Before",pending="",
     errors={},position,keep,process,readPayload,path,frameFailure=None},
    path=write["input.frm",formBackendSetup[backend]<>script];
    process=run[formProcessArguments[data,path],Lookup[data,"TimeConstraint",Infinity],
      Function[readRaw,Module[{parsed},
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
              If[StringContainsQ[pending,begin],frameFailure=Failure["FORMResultMarkerRepeated",<||>]];
              pending=StringTake[pending,-Min[StringLength[pending],StringLength[begin]-1]]];
            chunk=readRaw[];
            If[chunk===EndOfFile,Return[EndOfFile,Module]];
            pending=pending<>chunk]
        ];
        parsed=parse[Function[Null,readPayload[]]];
        While[readPayload[]=!=EndOfFile];
        parsed]],Function[chunk,AppendTo[errors,chunk];Null]];
    If[FailureQ[process],Return[process,Module]];
    If[process["ExitCode"]=!=0,Return[Failure["FORMExecutionFailed",<|
      "ExitCode"->process["ExitCode"],"StandardError"->StringJoin[errors]|>],Module]];
    If[state=!= "After",Return[Failure["FORMResultMarkerIncomplete",<|
      "State"->state,"StandardError"->StringJoin[errors]|>],Module]];
    If[FailureQ[frameFailure],Return[frameFailure,Module]];
    process["Value"]
  ]]]
];
