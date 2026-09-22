(* NeatIBP 1.1 -> Kira user-defined-system backend for already-qualified
   polynomial IBP families.  This backend does not construct a family from an
   IntegralTaskIR and does not reinterpret NeatIBP spanning cuts as physical
   cuts.  All communication lives in an execution-owned child of the declared job directory. *)

ClearAll[
  neatIBPBackendFailure,
  neatIBPBackendValidation,
  neatIBPAliasData,
  neatIBPRenderExpression,
  neatIBPGenericPointRules,
  neatIBPRenderKinematics,
  neatIBPRenderTargets,
  neatIBPRenderConfig,
  neatIBPBuildFiles,
  neatIBPReductionContext,
  neatIBPReductionJobContext,
  neatIBPJobPaths,
  neatIBPPreloadedCommand,
  neatIBPParseExpression,
  neatIBPParseReduction,
  neatIBPParseMasters,
  neatIBPCheckPassedQ,
  CompileNeatIBPReductionJob,
  RunNeatIBPReduction
];

neatIBPBackendFailure[tag_, data_Association : <||>] := Failure[tag, data];

neatIBPBackendValidation[
  backend : NeatIBPBackend[revision_String, data_Association]
] := Module[{required, stringKeys, integerKeys, missing},
  required = {
    "PackageRoot",
    "WolframKernel",
    "SingularExecutable",
    "SpaSMLibrary",
    "KiraExecutable",
    "FermatExecutable",
    "JobDirectory",
    "MathKernelLimit",
    "ThreadLimit",
    "FiniteFieldModulus",
    "KiraVersion",
    "FireFlyRevision",
    "SingularVersion",
    "SpaSMRevision"
  };
  stringKeys = {
    "PackageRoot", "WolframKernel", "SingularExecutable", "SpaSMLibrary",
    "KiraExecutable", "FermatExecutable", "JobDirectory", "KiraVersion",
    "FireFlyRevision", "SingularVersion", "SpaSMRevision"
  };
  integerKeys = {"MathKernelLimit", "ThreadLimit", "FiniteFieldModulus"};
  missing = Select[required, ! KeyExistsQ[data, #] &];
  If[
    StringTrim[revision] === "" || missing =!= {} ||
      ! AllTrue[Lookup[data, stringKeys, Missing["NotSpecified"]],
        StringQ[#] && StringTrim[#] =!= "" &] ||
      ! AllTrue[Lookup[data, integerKeys, Missing["NotSpecified"]], IntegerQ] ||
      data["MathKernelLimit"] < 2 || data["ThreadLimit"] < 1 ||
      data["FiniteFieldModulus"] > 46337 ||
      ! TrueQ[PrimeQ[data["FiniteFieldModulus"]]],
    neatIBPBackendFailure[
      "InvalidNeatIBPBackend",
      <|"Backend" -> HoldForm[backend], "MissingKeys" -> missing|>
    ],
    backend
  ]
];

neatIBPBackendValidation[backend_] := neatIBPBackendFailure[
  "InvalidNeatIBPBackend",
  <|"Backend" -> HoldForm[backend]|>
];

neatIBPAliasData[
  IBPReductionProblemIR[_, data_Association]
] := Module[
  {parameters, loops, external, parameterNames, loopNames, externalNames,
   parameterSymbols, loopSymbols, externalSymbols},
  parameters = data["Parameters"];
  loops = data["LoopMomenta"];
  external = data["ExternalMomenta"];
  parameterNames = "efnp" <> ToString[#] & /@ Range[Length[parameters]];
  loopNames = "efnl" <> ToString[#] & /@ Range[Length[loops]];
  externalNames = "efne" <> ToString[#] & /@ Range[Length[external]];
  parameterSymbols = Symbol["EFTrix`Private`" <> #] & /@ parameterNames;
  loopSymbols = Symbol["EFTrix`Private`" <> #] & /@ loopNames;
  externalSymbols = Symbol["EFTrix`Private`" <> #] & /@ externalNames;
  <|
    "Parameters" -> parameters,
    "ParameterNames" -> parameterNames,
    "ParameterSymbols" -> parameterSymbols,
    "Loops" -> loops,
    "LoopNames" -> loopNames,
    "LoopSymbols" -> loopSymbols,
    "External" -> external,
    "ExternalNames" -> externalNames,
    "ExternalSymbols" -> externalSymbols,
    "ForwardRules" -> Join[
      Thread[parameters -> parameterSymbols],
      Thread[loops -> loopSymbols],
      Thread[external -> externalSymbols]
    ]
  |>
];

neatIBPRenderExpression[expression_, aliases_Association] := StringReplace[
  ToString[expression /. aliases["ForwardRules"], InputForm],
  "EFTrix`Private`" -> ""
];

neatIBPGenericPointRules[aliases_Association] := Module[{values},
  values = Table[
    Rational[Prime[7 + i], Prime[19 + i]],
    {i, Length[aliases["ParameterSymbols"]]}
  ];
  Thread[aliases["ParameterSymbols"] -> values]
];

neatIBPRenderKinematics[
  problem : IBPReductionProblemIR[_, data_Association],
  aliases_Association
] := Module[{generic, lines},
  generic = neatIBPGenericPointRules[aliases];
  lines = {
    "LoopMomenta=" <> neatIBPRenderExpression[aliases["LoopSymbols"], aliases] <> ";",
    "ExternalMomenta=" <> neatIBPRenderExpression[aliases["ExternalSymbols"], aliases] <> ";",
    "Propagators=" <> neatIBPRenderExpression[data["Propagators"], aliases] <> ";",
    "Kinematics=" <> neatIBPRenderExpression[data["ScalarProducts"], aliases] <> ";",
    "GenericPoint=" <> neatIBPRenderExpression[generic, aliases] <> ";",
    "GenericD={d->17/29};"
  };
  StringRiffle[lines, "\n"] <> "\n"
];

neatIBPRenderTargets[
  IBPReductionProblemIR[_, data_Association]
] := Module[{targets, rendered},
  targets = data["Targets"];
  rendered = targets /. IBPIntegralIR[_, powers_List] :>
    Symbol["EFTrix`Private`G"] @@ powers;
  StringReplace[ToString[rendered, InputForm], "EFTrix`Private`" -> ""] <> "\n"
];

neatIBPRenderConfig[
  backend : NeatIBPBackend[_, data_Association]
] := Module[{q},
  q[value_String] := ToString[value, InputForm];
  StringRiffle[
    {
      "SingularApp=" <> q[data["SingularExecutable"]] <> ";",
      "SparseRREF`SpaSMLibrary=" <> q[data["SpaSMLibrary"]] <> ";",
      "OutputName=\"eftrix\";",
      "outputPath=Automatic;",
      "FiniteFieldModulus=" <> ToString[data["FiniteFieldModulus"], InputForm] <> ";",
      "UseGNUParallel=False;",
      "ParallelInFindingSectorMaps=False;",
      "ConsistencyCheckParallelization=False;",
      "SPCIBPReductionParallelization=False;",
      "SpanningCutsMode=False;",
      "MathKernelLimit=" <> ToString[data["MathKernelLimit"], InputForm] <> ";",
      "ThreadUsedLimit=" <> ToString[data["ThreadLimit"], InputForm] <> ";",
      "DeleteSingularScriptFiles=True;",
      "DeleteSingularResultFiles=True;",
      "PerformIBPReduction=True;",
      "IBPReductionMethod=\"Kira\";",
      "KiraCommand=" <> q[data["KiraExecutable"]] <> ";",
      "FermatPath=" <> q[data["FermatExecutable"]] <> ";",
      "DeleteKiraDB=True;"
    },
    "\n"
  ] <> "\n"
];

neatIBPBuildFiles[
  problem_IBPReductionProblemIR,
  backend_NeatIBPBackend,
  aliases_Association
] := <|
  "kinematics.txt" -> neatIBPRenderKinematics[problem, aliases],
  "targetIntegrals.txt" -> neatIBPRenderTargets[problem],
  "config.txt" -> neatIBPRenderConfig[backend]
|>;

neatIBPReductionContext[
  problem_IBPReductionProblemIR,
  requirements_Association,
  backend_NeatIBPBackend
] := Module[{validatedBackend, qualification, aliases, files},
  validatedBackend = neatIBPBackendValidation[backend];
  If[FailureQ[validatedBackend], Return[validatedBackend]];
  qualification = QualifyNeatIBPIBPInput[problem, requirements];
  If[FailureQ[qualification], Return[qualification]];
  If[qualification[[2]]["Status"] =!= "Eligible",
    Return[neatIBPBackendFailure[
      "NeatIBPInputIneligible",
      <|"Reasons" -> qualification[[2]]["Reasons"]|>
    ]]
  ];
  aliases = neatIBPAliasData[problem];
  files = neatIBPBuildFiles[problem, backend, aliases];
  <|
    "Backend" -> validatedBackend,
    "Qualification" -> qualification,
    "AliasData" -> aliases,
    "Files" -> files
  |>
];

neatIBPReductionJobContext[data_Association] := Module[
  {required, qualification, aliases, files},
  required = {"Backend", "Qualification", "AliasData", "Files"};
  If[
    Sort[Keys[data]] =!= Sort[required] ||
      ! MatchQ[data["Backend"], _NeatIBPBackend] ||
      ! MatchQ[data["Qualification"], _BackendInputQualificationIR] ||
      ! AssociationQ[data["AliasData"]] ||
      ! AssociationQ[data["Files"]],
    Return[neatIBPBackendFailure[
      "InvalidNeatIBPReductionJobData",
      <|"Keys" -> Keys[data]|>
    ], Module]
  ];
  qualification = ValidateBackendInputQualificationIR[data["Qualification"]];
  aliases = data["AliasData"];
  files = data["Files"];
  If[
    FailureQ[qualification] ||
      qualification[[2, "Status"]] =!= "Eligible" ||
      ! MatchQ[
        qualification[[2, "Requirements", "Problem"]],
        _IBPReductionProblemIR
      ] ||
      ! ContainsAll[
        Keys[aliases],
        {
          "Parameters", "ParameterNames", "ParameterSymbols",
          "Loops", "LoopNames", "LoopSymbols",
          "External", "ExternalNames", "ExternalSymbols", "ForwardRules"
        }
      ] ||
      Sort[Keys[files]] =!=
        Sort[{"kinematics.txt", "targetIntegrals.txt", "config.txt"}] ||
      ! AllTrue[Values[files], StringQ],
    Return[neatIBPBackendFailure[
      "InvalidNeatIBPCompiledContext"
    ], Module]
  ];
  data
];

neatIBPJobPaths[root_String] := Module[{output},
  output = FileNameJoin[{root, "outputs", "eftrix"}];
  <|
    "Kinematics" -> FileNameJoin[{root, "kinematics.txt"}],
    "Targets" -> FileNameJoin[{root, "targetIntegrals.txt"}],
    "Config" -> FileNameJoin[{root, "config.txt"}],
    "Output" -> output,
    "Reduction" -> FileNameJoin[
      {output, "results", "Kira_reduction_results", "reduced_IBP_Table.txt"}
    ],
    "Masters" -> FileNameJoin[{output, "results", "MI_all.txt"}]
  |>
];

(* The NeatIBP SparseRREF LibraryLink object in the locked upstream layout
   resolves SpaSM symbols at load time before SparseRREF.m explicitly loads the
   configured SpaSM library.  Bind the already-declared SpaSMLibrary only for
   this backend's child process tree instead of relying on a caller-global
   LD_PRELOAD or shell profile.  The same declared path is still written to
   config.txt and remains the authoritative SpaSM library identity. *)
neatIBPPreloadedCommand[backendData_Association, command_List] := Join[
  {
    "/usr/bin/env",
    "LD_PRELOAD=" <> backendData["SpaSMLibrary"]
  },
  command
];

neatIBPParseExpression[
  text_String,
  aliases_Association,
  problem : IBPReductionProblemIR[_, problemData_Association]
] := Module[
  {identifiers, allowed, parsed, gSymbol, dSymbol, parameterSymbols, family, rules},
  If[
    StringTrim[text] === "" ||
      ! StringMatchQ[
        text,
        RegularExpression["[A-Za-z0-9_+\\-*/^().,{}\\[\\]>[:space:]]+"]
      ],
    Return[neatIBPBackendFailure[
      "NeatIBPResultSyntaxUnsupported",
      <|"Payload" -> text|>
    ]]
  ];
  identifiers = DeleteDuplicates@StringCases[
    text,
    RegularExpression["[A-Za-z][A-Za-z0-9_]*"]
  ];
  allowed = Join[{"G", "d"}, aliases["ParameterNames"]];
  If[Complement[identifiers, allowed] =!= {},
    Return[neatIBPBackendFailure[
      "NeatIBPResultIdentifierUnexpected",
      <|"Identifiers" -> Complement[identifiers, allowed]|>
    ]]
  ];
  parsed = Quiet@Check[
    Block[
      {$Context = "EFTrix`Private`", $ContextPath = {"System`"}},
      ToExpression[text, InputForm]
    ],
    $Failed
  ];
  If[parsed === $Failed,
    Return[neatIBPBackendFailure["NeatIBPResultParseFailed", <|"Payload" -> text|>]]
  ];
  gSymbol = Symbol["EFTrix`Private`G"];
  dSymbol = Symbol["EFTrix`Private`d"];
  parameterSymbols = Symbol["EFTrix`Private`" <> #] & /@ aliases["ParameterNames"];
  family = problemData["Family"];
  parsed = With[{head = gSymbol, familyName = family},
    parsed /. HoldPattern[head[indices__Integer]] :>
      IBPIntegralIR[familyName, {indices}]
  ];
  rules = Join[
    Thread[parameterSymbols -> aliases["Parameters"]],
    {dSymbol -> problemData["Dimension"]}
  ];
  parsed /. rules
];

neatIBPParseReduction[
  text_String,
  aliases_Association,
  problem_IBPReductionProblemIR
] := neatIBPParseExpression[text, aliases, problem];

neatIBPParseMasters[
  text_String,
  aliases_Association,
  problem_IBPReductionProblemIR
] := Module[{parsed},
  parsed = neatIBPParseExpression[text, aliases, problem];
  If[FailureQ[parsed], Return[parsed]];
  If[
    ! ListQ[parsed] || ! AllTrue[parsed, MatchQ[#, _IBPIntegralIR] &],
    neatIBPBackendFailure["NeatIBPMasterListInvalid", <|"Masters" -> HoldForm[parsed]|>],
    parsed
  ]
];

neatIBPCheckPassedQ[stdout_String] := StringContainsQ[
  stdout,
  "All targets are reduced to MIs."
];

CompileNeatIBPReductionJob[
  workID_,
  problem_IBPReductionProblemIR,
  requirements_Association,
  backend_NeatIBPBackend
] := Module[{context},
  context = neatIBPReductionContext[problem, requirements, backend];
  If[FailureQ[context], Return[context]];
  NeatIBPReductionJob[workID, context]
];

CompileNeatIBPReductionJob[
  workID_,
  projection_IBPFamilyProjectionIR,
  requirements_Association,
  backend_NeatIBPBackend
] := Module[{problem},
  problem = IBPFamilyProjectionProblem[projection];
  If[FailureQ[problem], problem,
    CompileNeatIBPReductionJob[workID, problem, requirements, backend]]
];

CompileNeatIBPReductionJob[arguments___] := neatIBPBackendFailure[
  "InvalidNeatIBPReductionCompileInput",
  <|"Arguments" -> HoldForm[{arguments}]|>
];

RunNeatIBPReduction[
  job : NeatIBPReductionJob[workID_, data_Association]
] := Module[
  {
    context, backend, backendData, qualification, problem, aliases, files, packageRoot,
    dependencyPaths, missingDependencies
  },
  context = neatIBPReductionJobContext[data];
  If[FailureQ[context], Return[context]];
  backend = context["Backend"];
  backendData = backend[[2]];
  qualification = context["Qualification"];
  problem = qualification[[2, "Requirements", "Problem"]];
  aliases = context["AliasData"];
  files = context["Files"];
  packageRoot = backendData["PackageRoot"];
  If[
    ! DirectoryQ[packageRoot] ||
      ! FileExistsQ[FileNameJoin[{packageRoot, "run.sh"}]] ||
      ! FileExistsQ[FileNameJoin[{packageRoot, "CheckIBP.wl"}]],
    Return[neatIBPBackendFailure[
      "NeatIBPPackageRootInvalid",
      <|"PackageRoot" -> packageRoot|>
    ]]
  ];
  dependencyPaths = KeyTake[
    backendData,
    {
      "WolframKernel", "SingularExecutable", "SpaSMLibrary",
      "KiraExecutable", "FermatExecutable"
    }
  ];
  missingDependencies = Select[
    Normal[dependencyPaths],
    ! FileExistsQ[Last[#]] &
  ];
  If[missingDependencies =!= {},
    Return[neatIBPBackendFailure[
      "NeatIBPBackendDependencyMissing",
      <|"MissingDependencies" -> Association[missingDependencies]|>
    ]]
  ];
  executionWithOwnedWorkspace[backendData["JobDirectory"],"neatibp",
    Function[{directory,write,run},Module[
      {paths,runResult,checkResult,reductionText,mastersText,reduction,masters,payload,result},
      paths=neatIBPJobPaths[directory];
      write["kinematics.txt",files["kinematics.txt"]];
      write["targetIntegrals.txt",files["targetIntegrals.txt"]];
      write["config.txt",files["config.txt"]];
      runResult=executionCaptureProcess[run,neatIBPPreloadedCommand[backendData,
        {"/bin/bash",FileNameJoin[{packageRoot,"run.sh"}],paths["Config"]}]];
      If[FailureQ[runResult],Return[runResult,Module]];
      If[runResult["ExitCode"]=!=0,
        Return[neatIBPBackendFailure["NeatIBPExternalExecutionFailed",
          <|"ProcessResult"->runResult|>],Module]];
      If[!FileExistsQ[paths["Reduction"]] || !FileExistsQ[paths["Masters"]],
        Return[neatIBPBackendFailure["NeatIBPOutputMissing",<|
          "ReductionPath"->paths["Reduction"],"MastersPath"->paths["Masters"],
          "ProcessResult"->runResult|>],Module]];
      runResult=.;
      checkResult=executionCaptureProcess[run,neatIBPPreloadedCommand[backendData,
        {backendData["WolframKernel"],"-script",
          FileNameJoin[{packageRoot,"CheckIBP.wl"}],paths["Output"]}]];
      If[FailureQ[checkResult],Return[checkResult,Module]];
      If[checkResult["ExitCode"]=!=0 || !neatIBPCheckPassedQ[checkResult["StandardOutput"]],
        Return[neatIBPBackendFailure["NeatIBPIndependentCheckFailed",
          <|"ProcessResult"->checkResult|>],Module]];
      checkResult=.;
      reductionText=Quiet@Check[Import[paths["Reduction"],"Text"],$Failed];
      If[!StringQ[reductionText],
        Return[neatIBPBackendFailure["NeatIBPOutputReadFailed"],Module]];
      reduction=neatIBPParseReduction[reductionText,aliases,problem];
      reductionText=.;
      If[FailureQ[reduction],Return[reduction,Module]];
      mastersText=Quiet@Check[Import[paths["Masters"],"Text"],$Failed];
      If[!StringQ[mastersText],Return[neatIBPBackendFailure["NeatIBPOutputReadFailed"],Module]];
      masters=neatIBPParseMasters[mastersText,aliases,problem];
      mastersText=.;
      If[FailureQ[masters],Return[masters,Module]];
      payload=ibpValidateReductionRules[reduction,masters,problem];
      reduction=.;masters=.;
      If[FailureQ[payload],Return[payload,Module]];
      result=IBPReductionResultIR[workID,<|
        "ProblemID"->problem[[1]],"Results"->payload["Results"],"Masters"->payload["Masters"],
        "Backend"-><|"Name"->"NeatIBPToKira","NeatIBPRevision"->backend[[1]],
          "KiraVersion"->backendData["KiraVersion"],"FireFlyRevision"->backendData["FireFlyRevision"],
          "SingularVersion"->backendData["SingularVersion"],"SpaSMRevision"->backendData["SpaSMRevision"]|>,
        "ProblemSignature"->Hash[problem,"SHA256"]|>];
      ValidateIBPReductionResultIR[result]
    ]]
  ]
];

RunNeatIBPReduction[job_] := neatIBPBackendFailure[
  "InvalidNeatIBPReductionJob",
  <|"Job" -> HoldForm[job]|>
];
