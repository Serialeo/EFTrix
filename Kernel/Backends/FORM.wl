(* FORM/TFORM exact-algebra backend. Jobs retain only authoritative inputs;
   qualification and rendering are derived locally at every public boundary.
   Unsupported EFT/cut/distributional structure is never stripped. *)

ClearAll[
  formBackendFailure,
  formBackendValidation,
  formBackendSetup,
  formExactAlgebraContext,
  formExactAlgebraJobContext,
  formExactAlgebraAliasData,
  formExactAlgebraRender,
  formExactAlgebraScript,
  formExactAlgebraArguments,
  formExactAlgebraCleanup,
  formExactAlgebraExtractPayload,
  formExactAlgebraParseOrdinary,
  formExactAlgebraOrdinaryToIR,
  CompileFORMExactAlgebraJob,
  RunFORMExactAlgebra
];

formBackendFailure[tag_, data_Association : <||>] := Failure[tag, data];

formBackendValidation[
  backend : FORMBackend[version_String, data_Association]
] := Module[{required, missing, flavor, workers},
  required = {"Executable", "Flavor", "JobDirectory"};
  missing = Select[required, ! KeyExistsQ[data, #] &];
  If[missing =!= {},
    Return[formBackendFailure[
      "IncompleteFORMBackend",
      <|"Version" -> version, "MissingKeys" -> missing|>
    ]]
  ];
  flavor = data["Flavor"];
  workers = Lookup[data, "Workers", 1];
  If[
    StringTrim[version] === "" ||
      ! StringQ[data["Executable"]] || StringTrim[data["Executable"]] === "" ||
      ! MemberQ[{"FORM", "TFORM"}, flavor] ||
      ! StringQ[data["JobDirectory"]] || StringTrim[data["JobDirectory"]] === "" ||
      ! IntegerQ[workers] || workers < 1 ||
      (flavor === "FORM" && workers =!= 1) ||
      (KeyExistsQ[data, "MaxTermSize"] &&
        (! IntegerQ[data["MaxTermSize"]] || data["MaxTermSize"] < 200)),
    Return[formBackendFailure[
      "InvalidFORMBackend",
      <|"Backend" -> HoldForm[backend]|>
    ]]
  ];
  backend
];

formBackendValidation[backend_] := formBackendFailure[
  "InvalidFORMBackend",
  <|"Backend" -> HoldForm[backend]|>
];

(* Per-job FORM setup belongs to the caller's resource declaration. The
   header changes storage capacity only; no resource value is inferred from
   an expression, graph label, previous failure or saved result. FORM measures
   MaxTermSize in native words and may enlarge dependent sorting buffers. *)
formBackendSetup[FORMBackend[_, data_Association]] :=
  If[KeyExistsQ[data, "MaxTermSize"],
    "#: MaxTermSize " <> ToString[data["MaxTermSize"], InputForm] <> "\n", ""];

(* Qualifications and rendered text are inspection results, never execution
   credentials. Each public boundary derives one local context from the input. *)
formExactAlgebraContext[expression_, requirements_Association, backend_] := Module[
  {validatedBackend, qualification, aliases, script},
  validatedBackend = formBackendValidation[backend];
  If[FailureQ[validatedBackend], Return[validatedBackend]];
  qualification = QualifyFORMExactAlgebraInput[expression, requirements];
  If[FailureQ[qualification], Return[qualification]];
  If[qualification[[2]]["Status"] =!= "Eligible",
    Return[formBackendFailure["FORMExactAlgebraInputIneligible",
      <|"Reasons" -> qualification[[2]]["Reasons"]|>]]];
  aliases = formExactAlgebraAliasData[qualification];
  script = formExactAlgebraScript[qualification, aliases];
  If[FailureQ[script], Return[script]];
  <|"Backend" -> validatedBackend, "Qualification" -> qualification,
    "AliasData" -> aliases, "Script" -> script|>
];

formExactAlgebraJobContext[data_Association] := If[
  Sort[Keys[data]] === Sort[{"Expression", "Requirements", "Backend"}] &&
    AssociationQ[data["Requirements"]],
  formExactAlgebraContext[data["Expression"], data["Requirements"], data["Backend"]],
  formBackendFailure["InvalidFORMExactAlgebraJobData", <|"Keys" -> Keys[data]|>]
];

formExactAlgebraAliasData[qualification_BackendInputQualificationIR] := Module[
  {requirements, declarations, names},
  requirements = qualification[[2]]["Requirements"];
  declarations = Join[
    requirements["Variables"],
    requirements["Parameters"]
  ];
  names = "efv" <> ToString[#] & /@ Range[Length[declarations]];
  <|
    "Declarations" -> declarations,
    "Names" -> names,
    "Forward" -> AssociationThread[declarations, names]
  |>
];

formExactAlgebraRender[value_Integer, _Association] := ToString[value, InputForm];
formExactAlgebraRender[value_Rational, _Association] :=
  "(" <> ToString[Numerator[value], InputForm] <> "/" <>
    ToString[Denominator[value], InputForm] <> ")";
formExactAlgebraRender[value_Symbol, aliases_Association] := Module[{name},
  name = Lookup[aliases, value, Missing["NotDeclared"]];
  If[
    MissingQ[name],
    formBackendFailure[
      "FORMExactAlgebraUndeclaredSymbol",
      <|"Symbol" -> HoldForm[value]|>
    ],
    name
  ]
];
formExactAlgebraRender[expression_Plus, aliases_Association] := Module[{rendered},
  rendered = formExactAlgebraRender[#, aliases] & /@ (List @@ expression);
  If[
    AnyTrue[rendered, FailureQ],
    SelectFirst[rendered, FailureQ],
    "(" <> StringRiffle[rendered, "+"] <> ")"
  ]
];
formExactAlgebraRender[expression_Times, aliases_Association] := Module[{rendered},
  rendered = formExactAlgebraRender[#, aliases] & /@ (List @@ expression);
  If[
    AnyTrue[rendered, FailureQ],
    SelectFirst[rendered, FailureQ],
    "(" <> StringRiffle[rendered, "*"] <> ")"
  ]
];
formExactAlgebraRender[
  expression_Power,
  aliases_Association
] /; MatchQ[Unevaluated[expression], Power[_Symbol, _Integer]] := Module[
  {base, exponent, renderedBase},
  base = expression[[1]];
  exponent = expression[[2]];
  renderedBase = formExactAlgebraRender[base, aliases];
  If[
    FailureQ[renderedBase],
    renderedBase,
    renderedBase <> "^" <> ToString[exponent, InputForm]
  ]
];
formExactAlgebraRender[expression_, _Association] := formBackendFailure[
  "FORMExactAlgebraRenderUnsupported",
  <|"Expression" -> HoldForm[expression]|>
];

formExactAlgebraScript[
  qualification_BackendInputQualificationIR,
  aliasData_Association
] := Module[{domain, ordinary, rendered, symbolLine},
  domain = qualification[[2]]["CoefficientDomain"];
  ordinary = Quiet@Check[
    Expand[domain[[2]]["OrdinaryExpression"]],
    $Failed
  ];
  If[ordinary === $Failed,
    Return[formBackendFailure[
      "FORMExactAlgebraOrdinaryExpressionUnavailable",
      <||>
    ]]
  ];
  rendered = formExactAlgebraRender[ordinary, aliasData["Forward"]];
  If[FailureQ[rendered], Return[rendered]];
  symbolLine = If[
    aliasData["Names"] === {},
    Nothing,
    "Symbols " <> StringRiffle[aliasData["Names"], ","] <> ";"
  ];
  StringRiffle[
    DeleteCases[
      {
        symbolLine,
        "Local EFTrixExpression=" <> rendered <> ";",
        ".sort",
        "#write \"EFTrixFORMBEGIN:%E:EFTrixFORMEND\",EFTrixExpression",
        ".end",
        ""
      },
      Nothing
    ],
    "\n"
  ]
];

formExactAlgebraArguments[
  FORMBackend[_, data_Association],
  scriptPath_String
] := If[
  data["Flavor"] === "TFORM",
  {
    data["Executable"],
    "-w" <> ToString[Lookup[data, "Workers", 1]],
    "-q",
    scriptPath
  },
  {data["Executable"], "-q", scriptPath}
];

formExactAlgebraCleanup[path_String] := Which[
  FileType[path] === None,
    True,
  FileType[path] === File,
    Quiet@Check[DeleteFile[path]; ! FileExistsQ[path], False],
  True,
    False
];

formExactAlgebraExtractPayload[stdout_String] := Module[{matches},
  matches = StringCases[
    stdout,
    RegularExpression["(?s)EFTrixFORMBEGIN:(.*?):EFTrixFORMEND"] -> "$1"
  ];
  If[
    Length[matches] =!= 1,
    formBackendFailure[
      "FORMExactAlgebraResultMarkerInvalid",
      <|"MarkerCount" -> Length[matches]|>
    ],
    StringTrim[First[matches]]
  ]
];

formExactAlgebraParseOrdinary[
  payload_String,
  aliasData_Association
] := Module[
  {identifiers, allowed, parsed, aliasSymbols, rules, declarations},
  If[
    payload === "" ||
      ! StringMatchQ[
        payload,
        RegularExpression["[A-Za-z0-9_+\\-*/^().[:space:]]+"]
      ],
    Return[formBackendFailure[
      "FORMExactAlgebraResultSyntaxUnsupported",
      <|"Payload" -> payload|>
    ]]
  ];
  identifiers = DeleteDuplicates@StringCases[
    payload,
    RegularExpression["[A-Za-z][A-Za-z0-9_]*"]
  ];
  allowed = aliasData["Names"];
  If[Complement[identifiers, allowed] =!= {},
    Return[formBackendFailure[
      "FORMExactAlgebraResultIdentifierUnexpected",
      <|"Identifiers" -> Complement[identifiers, allowed]|>
    ]]
  ];
  parsed = Quiet@Check[
    Block[
      {$Context = "EFTrix`Private`", $ContextPath = {"System`"}},
      (* FORM wraps one expression across lines, including before a leading
         multiplication operator. Fold line endings to spaces so Wolfram
         parses the same expression without joining adjacent token names. *)
      ToExpression[StringReplace[payload,
        {"\r\n" -> " ", "\r" -> " ", "\n" -> " "}], InputForm]
    ],
    $Failed
  ];
  If[parsed === $Failed,
    Return[formBackendFailure[
      "FORMExactAlgebraResultParseFailed",
      <|"Payload" -> payload|>
    ]]
  ];
  aliasSymbols = Symbol["EFTrix`Private`" <> #] & /@ allowed;
  declarations = aliasData["Declarations"];
  rules = Thread[aliasSymbols -> declarations];
  parsed = parsed /. rules;
  If[
    ! formExactAlgebraOrdinaryQ[parsed, declarations],
    Return[formBackendFailure[
      "FORMExactAlgebraResultStructureUnsupported",
      <|"Result" -> HoldForm[parsed]|>
    ]]
  ];
  parsed
];

formExactAlgebraOrdinaryToIR[value_Integer] := IRScalar[value];
formExactAlgebraOrdinaryToIR[value_Rational] := IRScalar[value];
formExactAlgebraOrdinaryToIR[value_Symbol] := IRScalar[value];
formExactAlgebraOrdinaryToIR[expression_Plus] := IRSum[
  formExactAlgebraOrdinaryToIR /@ (List @@ expression)
];
formExactAlgebraOrdinaryToIR[expression_Times] := IRProduct[
  formExactAlgebraOrdinaryToIR /@ (List @@ expression)
];
formExactAlgebraOrdinaryToIR[expression_Power] /;
  MatchQ[Unevaluated[expression], Power[_Symbol, _Integer]] := IRPower[
    formExactAlgebraOrdinaryToIR[expression[[1]]],
    IRScalar[expression[[2]]]
  ];
formExactAlgebraOrdinaryToIR[expression_] := formBackendFailure[
  "FORMExactAlgebraIRReconstructionUnsupported",
  <|"Expression" -> HoldForm[expression]|>
];

CompileFORMExactAlgebraJob[
  workID_, expression_, requirements_Association, backend_FORMBackend
] := Module[{context},
  context = formExactAlgebraContext[expression, requirements, backend];
  If[FailureQ[context], Return[context]];
  FORMExactAlgebraJob[workID, <|
    "Expression" -> expression, "Requirements" -> requirements, "Backend" -> backend
  |>]
];

CompileFORMExactAlgebraJob[arguments___] := formBackendFailure[
  "InvalidFORMExactAlgebraCompileInput", <|"Arguments" -> HoldForm[{arguments}]|>
];

RunFORMExactAlgebra[
  job : FORMExactAlgebraJob[workID_, data_Association]
] := Module[
  {
    context,
    backend,
    backendData,
    qualification,
    aliasData,
    directory,
    scriptPath,
    stream,
    result,
    cleanup,
    payload,
    ordinary,
    irResult
  },
  context = formExactAlgebraJobContext[data];
  If[FailureQ[context], Return[context]];
  backend = context["Backend"];
  qualification = context["Qualification"];
  backendData = backend[[2]];
  aliasData = context["AliasData"];
  directory = backendData["JobDirectory"];
  If[! DirectoryQ[directory],
    Return[formBackendFailure[
      "FORMExactAlgebraJobDirectoryUnavailable",
      <|"Directory" -> directory|>
    ]]
  ];
  If[! FileExistsQ[backendData["Executable"]],
    Return[formBackendFailure[
      "FORMExecutableUnavailable",
      <|"Executable" -> backendData["Executable"]|>
    ]]
  ];
  scriptPath = FileNameJoin[{directory, "eftrix-form.frm"}];
  If[FileType[scriptPath] =!= None,
    Return[formBackendFailure[
      "FORMExactAlgebraCommunicationFileConflict",
      <|"Path" -> scriptPath|>
    ]]
  ];
  stream = Quiet@Check[
    OpenWrite[scriptPath, CharacterEncoding -> "UTF-8"],
    $Failed
  ];
  If[stream === $Failed,
    Return[formBackendFailure[
      "FORMExactAlgebraInputWriteFailed",
      <|"Path" -> scriptPath|>
    ]]
  ];
  WriteString[stream, formBackendSetup[backend], context["Script"]];
  Close[stream];
  CheckAbort[
    result = Quiet@Check[
      RunProcess[
        formExactAlgebraArguments[backend, scriptPath],
        ProcessDirectory -> directory
      ],
      $Failed
    ];
    cleanup = formExactAlgebraCleanup[scriptPath];
    If[! TrueQ[cleanup],
      Return[formBackendFailure[
        "FORMExactAlgebraCleanupFailed",
        <|"Path" -> scriptPath, "ProcessResult" -> result|>
      ]]
    ];
    If[result === $Failed,
      Return[formBackendFailure[
        "FORMExactAlgebraProcessStartFailed",
        <|"Executable" -> backendData["Executable"]|>
      ]]
    ];
    If[result["ExitCode"] =!= 0,
      Return[formBackendFailure[
        "FORMExactAlgebraExecutionFailed",
        <|"ProcessResult" -> result|>
      ]]
    ];
    payload = formExactAlgebraExtractPayload[result["StandardOutput"]];
    If[FailureQ[payload], Return[payload]];
    ordinary = formExactAlgebraParseOrdinary[payload, aliasData];
    If[FailureQ[ordinary], Return[ordinary]];
    irResult = formExactAlgebraOrdinaryToIR[ordinary];
    If[FailureQ[irResult], Return[irResult]];
    FORMExactAlgebraResult[
      CanonicalizeAlgebraIR[irResult],
      <|
        "WorkID" -> workID,
        "BackendVersion" -> backend[[1]],
        "Flavor" -> backendData["Flavor"],
        "Workers" -> Lookup[backendData, "Workers", 1],
        "Qualification" -> qualification
      |>
    ],
    formExactAlgebraCleanup[scriptPath];
    Abort[]
  ]
];

RunFORMExactAlgebra[job_] := formBackendFailure[
  "InvalidFORMExactAlgebraJob",
  <|"Job" -> HoldForm[job]|>
];
