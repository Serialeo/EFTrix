(* NeatIBP 1.1 -> Kira user-defined-system backend for explicitly declared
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

(* Pick actual sampling data from the current rational input. Only the
   denominators and nonzero coefficients evaluated here constrain this search;
   this is not a certificate for the external reduction. *)
neatIBPGenericPointRules[IBPReductionProblemIR[_, data_Association], modulus_Integer] := Module[
  {parameters, fixed, free, momenta, coefficients, constraints, point, values, count, digits},
  parameters = data["Parameters"]; fixed = data["NumericRules"];
  free = Complement[parameters, First /@ fixed];
  momenta = Join[data["LoopMomenta"], data["ExternalMomenta"]];
  coefficients = Join[
    Flatten[(Last /@ CoefficientRules[#, momenta]) & /@ data["Propagators"]],
    Last /@ data["ScalarProducts"], Last /@ fixed];
  coefficients = Cancel[Together[#]] & /@ (coefficients /. fixed);
  If[!FreeQ[coefficients, Indeterminate | _DirectedInfinity],
    Return[neatIBPBackendFailure["SingularNeatIBPNumericRules"]]];
  constraints = DeleteDuplicates@Join[
    Denominator /@ coefficients, DeleteCases[Numerator /@ coefficients, 0]];
  constraints = PolynomialMod[#, modulus] & /@ constraints;
  If[MemberQ[constraints, 0],
    Return[neatIBPBackendFailure["NeatIBPInputSingularModuloPrime", <|"Modulus" -> modulus|>]]];
  count = modulus^Length[free];
  Do[
    (* An invertible triangular coordinate map varies all coordinates first;
       direct base-p digits would keep leading parameters zero for p^(n-1) steps. *)
    digits = If[free === {}, {}, IntegerDigits[index, modulus, Length[free]]];
    values = Mod[Range[Length[free]] + Reverse[Accumulate[Reverse[digits]]], modulus];
    point = Join[fixed, Thread[free -> values]];
    values = constraints /. point;
    If[AllTrue[values, IntegerQ[#] && Mod[#, modulus] =!= 0 &], Return[point, Module]],
    {index, 0, count - 1}];
  neatIBPBackendFailure["NeatIBPFiniteFieldPointUnavailable", <|"Modulus" -> modulus|>]
];

neatIBPRenderKinematics[
  problem : IBPReductionProblemIR[_, data_Association],
  aliases_Association, generic_List, dimensionPoint_Rational
] := Module[{lines},
  lines = {
    "LoopMomenta=" <> neatIBPRenderExpression[aliases["LoopSymbols"], aliases] <> ";",
    "ExternalMomenta=" <> neatIBPRenderExpression[aliases["ExternalSymbols"], aliases] <> ";",
    "Propagators=" <> neatIBPRenderExpression[data["Propagators"], aliases] <> ";",
    "Kinematics=" <> neatIBPRenderExpression[data["ScalarProducts"], aliases] <> ";",
    "GenericPoint=" <> neatIBPRenderExpression[generic, aliases] <> ";",
    "GenericD={d->" <> ToString[dimensionPoint, InputForm] <> "};"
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
  aliases_Association, point_List
] := <|
  "kinematics.txt" -> neatIBPRenderKinematics[problem, aliases, point, 1/NextPrime[backend[[2,"FiniteFieldModulus"]]]],
  "targetIntegrals.txt" -> neatIBPRenderTargets[problem],
  "config.txt" -> neatIBPRenderConfig[backend]
|>;

neatIBPReductionContext[problem_IBPReductionProblemIR, backend_NeatIBPBackend] := Module[
  {validatedBackend, checked, reasons, aliases, point, files},
  validatedBackend = neatIBPBackendValidation[backend];
  If[FailureQ[validatedBackend], Return[validatedBackend]];
  checked = ValidateIBPReductionProblemIR[problem];
  If[FailureQ[checked], Return[checked]];
  reasons = neatIBPInputReasons[problem];
  If[reasons =!= {}, Return[None]];
  aliases = neatIBPAliasData[problem];
  point = neatIBPGenericPointRules[problem, backend[[2,"FiniteFieldModulus"]]];
  If[FailureQ[point], Return[point]];
  files = neatIBPBuildFiles[problem, backend, aliases, point];
  <|"Backend" -> validatedBackend, "Problem" -> problem, "AliasData" -> aliases, "Files" -> files|>
];

neatIBPReductionJobContext[data_Association] := Module[{checked, aliases, files},
  If[Sort[Keys[data]] =!= Sort[{"Backend", "Problem", "AliasData", "Files"}] ||
      !MatchQ[data["Backend"], _NeatIBPBackend] ||
      !AssociationQ[data["AliasData"]] || !AssociationQ[data["Files"]],
    Return[neatIBPBackendFailure["InvalidNeatIBPReductionJobData", <|"Keys" -> Keys[data]|>]]];
  checked = ValidateIBPReductionProblemIR[data["Problem"]];
  If[FailureQ[checked], Return[checked]];
  aliases = data["AliasData"]; files = data["Files"];
  If[!ContainsAll[Keys[aliases], {"Parameters", "ParameterNames", "ParameterSymbols",
        "Loops", "LoopNames", "LoopSymbols", "External", "ExternalNames", "ExternalSymbols", "ForwardRules"}] ||
      Sort[Keys[files]] =!= Sort[{"kinematics.txt", "targetIntegrals.txt", "config.txt"}] ||
      !AllTrue[Values[files], StringQ],
    Return[neatIBPBackendFailure["InvalidNeatIBPCompiledContext"]]];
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
      ToExpression[text, InputForm, HoldComplete]
    ],
    $Failed
  ];
  If[parsed === $Failed,
    Return[neatIBPBackendFailure["NeatIBPResultParseFailed", <|"Payload" -> text|>]]
  ];
  gSymbol = Symbol["EFTrix`Private`G"];
  dSymbol = Symbol["EFTrix`Private`d"];
  parameterSymbols = Symbol["EFTrix`Private`" <> #] & /@ aliases["ParameterNames"];
  If[!ibpBackendHeldOutputSafeQ[parsed,
      Join[{gSymbol,dSymbol},parameterSymbols]],
    Return[neatIBPBackendFailure["NeatIBPResultExpressionUnsupported",
      <|"Payload"->text|>]]];
  parsed = ReleaseHold[parsed];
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

CompileNeatIBPReductionJob[
  workID_,
  problem_IBPReductionProblemIR,
  backend_NeatIBPBackend
] := Module[{context},
  context = neatIBPReductionContext[problem, backend];
  If[FailureQ[context], Return[context]];
  If[context===None,Return[neatIBPBackendFailure["NeatIBPIBPRepresentationRequired",<|"Problem"->problem|>]]];
  NeatIBPReductionJob[workID, context]
];

CompileNeatIBPReductionJob[
  workID_,
  projection_IBPFamilyProjectionIR,
  backend_NeatIBPBackend
] := Module[{problem},
  problem = IBPFamilyProjectionProblem[projection];
  If[FailureQ[problem], problem,
    CompileNeatIBPReductionJob[workID, problem, backend]]
];

CompileNeatIBPReductionJob[arguments___] := neatIBPBackendFailure[
  "InvalidNeatIBPReductionCompileInput",
  <|"Arguments" -> HoldForm[{arguments}]|>
];

RunNeatIBPReduction[
  job : NeatIBPReductionJob[workID_, data_Association]
] := Module[
  {
    context, backend, backendData, problem, aliases, files, packageRoot,
    dependencyPaths, missingDependencies
  },
  context = neatIBPReductionJobContext[data];
  If[FailureQ[context], Return[context]];
  backend = context["Backend"];
  backendData = backend[[2]];
  problem = context["Problem"];
  aliases = context["AliasData"];
  files = context["Files"];
  packageRoot = backendData["PackageRoot"];
  If[
    ! DirectoryQ[packageRoot] ||
      ! FileExistsQ[FileNameJoin[{packageRoot, "run.sh"}]],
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
      {paths,runResult,reductionText,mastersText,reduction,masters,payload,result},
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
