(* Blade + FiniteFlow IBP backend. Public jobs contain a direct scalar family,
   execution requirements and backend configuration, not qualification tokens
   or editable scripts. No IntegralTaskIR-to-family mapping is implied. *)

ClearAll[
  bladeBackendFailure,
  bladeBackendValidation,
  bladeReductionContext,
  bladeReductionJobContext,
  bladeAliasData,
  bladeReplaceAliases,
  bladeRenderInput,
  bladeRenderIntegral,
  bladeJobPaths,
  bladeCleanupPath,
  bladeCleanupJobPaths,
  bladeBuildScript,
  bladeReductionExpressionQ,
  bladeResultPayloadValidation,
  CompileBladeReductionJob,
  RunBladeReduction
];

bladeBackendFailure[tag_, data_Association : <||>] := Failure[tag, data];

bladeBackendValidation[
  backend : BladeBackend[revision_String, data_Association]
] := Module[{required, missing},
  required = {
    "PackageRoot",
    "WolframKernel",
    "JobDirectory",
    "EFTrixSourceRoot",
    "NThreads"
  };
  missing = Select[required, ! KeyExistsQ[data, #] &];
  If[
    StringTrim[revision] === "" || missing =!= {} ||
      ! AllTrue[Lookup[data, Most[required]], StringQ] ||
      AnyTrue[Lookup[data, Most[required]], StringTrim[#] === "" &] ||
      ! IntegerQ[data["NThreads"]] || data["NThreads"] < 1,
    bladeBackendFailure[
      "InvalidBladeBackend",
      <|"Backend" -> HoldForm[backend], "MissingKeys" -> missing|>
    ],
    backend
  ]
];

bladeBackendValidation[backend_] := bladeBackendFailure[
  "InvalidBladeBackend",
  <|"Backend" -> HoldForm[backend]|>
];

bladeReductionContext[problem_IBPReductionProblemIR, requirements_Association, backend_] := Module[
  {validatedBackend, qualification, aliases, resultPath, script},
  validatedBackend = bladeBackendValidation[backend];
  If[FailureQ[validatedBackend], Return[validatedBackend]];
  qualification = QualifyBladeIBPInput[problem, requirements];
  If[FailureQ[qualification], Return[qualification]];
  If[qualification[[2]]["Status"] =!= "Eligible",
    Return[bladeBackendFailure["BladeIBPInputIneligible",
      <|"Reasons" -> qualification[[2]]["Reasons"]|>]]];
  aliases = bladeAliasData[problem];
  resultPath = FileNameJoin[{backend[[2]]["JobDirectory"], "eftrix-blade-result.wl"}];
  script = bladeBuildScript[qualification, backend, resultPath, aliases];
  If[FailureQ[script], Return[script]];
  <|"Backend" -> validatedBackend, "Qualification" -> qualification,
    "AliasData" -> aliases, "Script" -> script|>
];

bladeReductionJobContext[data_Association] := If[
  Sort[Keys[data]] === Sort[{"Problem", "Requirements", "Backend"}] &&
    MatchQ[data["Problem"], _IBPReductionProblemIR] && AssociationQ[data["Requirements"]],
  bladeReductionContext[data["Problem"], data["Requirements"], data["Backend"]],
  bladeBackendFailure["InvalidBladeReductionJobData", <|"Keys" -> Keys[data]|>]
];

bladeAliasData[
  IBPReductionProblemIR[_, data_Association]
] := Module[{parameters, loops, external, parameterAliases, loopAliases, externalAliases},
  parameters = data["Parameters"];
  loops = data["LoopMomenta"];
  external = data["ExternalMomenta"];
  parameterAliases = Symbol["EFTrix`Private`efbp" <> ToString[#]] & /@
    Range[Length[parameters]];
  loopAliases = Symbol["EFTrix`Private`efbl" <> ToString[#]] & /@
    Range[Length[loops]];
  externalAliases = Symbol["EFTrix`Private`efbe" <> ToString[#]] & /@
    Range[Length[external]];
  <|
    "FamilyAlias" -> Symbol["EFTrix`Private`efbfam"],
    "Parameters" -> parameters,
    "ParameterAliases" -> parameterAliases,
    "Loops" -> loops,
    "LoopAliases" -> loopAliases,
    "External" -> external,
    "ExternalAliases" -> externalAliases,
    "ForwardRules" -> Join[
      Thread[parameters -> parameterAliases],
      Thread[loops -> loopAliases],
      Thread[external -> externalAliases]
    ]
  |>
];

bladeReplaceAliases[expression_, aliasData_Association] :=
  expression /. aliasData["ForwardRules"];

bladeRenderInput[expression_, aliasData_Association] := ToString[
  bladeReplaceAliases[expression, aliasData],
  InputForm
];

bladeRenderIntegral[
  IBPIntegralIR[family_String, powers_List],
  expectedFamily_String,
  familyAlias_Symbol
] := If[
  family === expectedFamily,
  "BL[" <> ToString[familyAlias, InputForm] <> "," <>
    ToString[powers, InputForm] <> "]",
  bladeBackendFailure[
    "BladeIntegralFamilyMismatch",
    <|"Family" -> family, "ExpectedFamily" -> expectedFamily|>
  ]
];

bladeJobPaths[
  BladeReductionJob[_, data_Association]
] := Module[{backendData, directory},
  backendData = data["Backend"][[2]];
  directory = backendData["JobDirectory"];
  <|
    "Script" -> FileNameJoin[{directory, "eftrix-blade.wl"}],
    "Result" -> FileNameJoin[{directory, "eftrix-blade-result.wl"}],
    "Cache" -> FileNameJoin[{directory, "cache"}]
  |>
];

bladeCleanupPath[path_String] := Which[
  FileType[path] === None,
    True,
  FileType[path] === File,
    Quiet@Check[DeleteFile[path]; FileType[path] === None, False],
  FileType[path] === Directory,
    Quiet@Check[DeleteDirectory[path, DeleteContents -> True]; FileType[path] === None, False],
  True,
    False
];

bladeCleanupJobPaths[paths_Association] := Module[{failed},
  failed = Select[Values[paths], ! TrueQ[bladeCleanupPath[#]] &];
  If[
    failed === {},
    True,
    bladeBackendFailure["BladeCommunicationCleanupFailed", <|"Paths" -> failed|>]
  ]
];

bladeBuildScript[
  qualification_BackendInputQualificationIR,
  backend_BladeBackend,
  resultPath_String,
  aliasData_Association
] := Module[
  {
    problem,
    problemData,
    backendData,
    family,
    familyAlias,
    targetStrings,
    preferredStrings,
    parameterPlaceholderRules,
    lines
  },
  problem = qualification[[2]]["Requirements"]["Problem"];
  problemData = problem[[2]];
  backendData = backend[[2]];
  family = problemData["Family"];
  familyAlias = aliasData["FamilyAlias"];
  targetStrings = bladeRenderIntegral[#, family, familyAlias] & /@ problemData["Targets"];
  preferredStrings = bladeRenderIntegral[#, family, familyAlias] & /@
    problemData["PreferredIntegrals"];
  If[AnyTrue[Join[targetStrings, preferredStrings], FailureQ],
    Return[SelectFirst[Join[targetStrings, preferredStrings], FailureQ]]
  ];
  parameterPlaceholderRules = MapIndexed[
    ToString[#1, InputForm] <> "->EFTrix`Private`BladeParameterPlaceholder[" <>
      ToString[First[#2]] <> "]" &,
    aliasData["ParameterAliases"]
  ];
  lines = {
    "Get[" <> ToString[
      FileNameJoin[{backendData["EFTrixSourceRoot"], "Kernel", "EFTrix.wl"}],
      InputForm
    ] <> "];",
    "Get[" <> ToString[
      FileNameJoin[{backendData["PackageRoot"], "Blade.wl"}],
      InputForm
    ] <> "];",
    "$BLWorkingDirectory=" <> ToString[
      FileNameJoin[{backendData["JobDirectory"], "cache"}], InputForm
    ] <> ";",
    "BLPrintLevel=0;",
    "BLNthreads=" <> ToString[backendData["NThreads"]] <> ";",
    "dimension=" <> bladeRenderInput[problemData["Dimension"], aliasData] <> ";",
    "loop=" <> bladeRenderInput[problemData["LoopMomenta"], aliasData] <> ";",
    "leg=" <> bladeRenderInput[problemData["ExternalMomenta"], aliasData] <> ";",
    "conservation=" <> bladeRenderInput[problemData["MomentumConservation"], aliasData] <> ";",
    "replacement=" <> bladeRenderInput[problemData["ScalarProducts"], aliasData] <> ";",
    "propagator=" <> bladeRenderInput[problemData["Propagators"], aliasData] <> ";",
    "topsector=" <> ToString[problemData["TopSector"], InputForm] <> ";",
    "numeric=" <> bladeRenderInput[problemData["NumericRules"], aliasData] <> ";",
    "cut=" <> ToString[problemData["Cut"], InputForm] <> ";",
    "prescription=" <> ToString[problemData["Prescription"], InputForm] <> ";",
    "BLFamilyDefine[" <> ToString[familyAlias, InputForm] <>
      ",dimension,propagator,loop,leg,conservation,replacement,topsector,numeric,cut,prescription];",
    "target={" <> StringRiffle[targetStrings, ","] <> "};",
    "preferred={" <> StringRiffle[preferredStrings, ","] <> "};",
    "res=BLReduce[target,preferred,\"eftrix\",\"ReadCacheQ\"->False,\"DeleteDirectory\"->True];",
    "masters=BLFamilyInf[" <> ToString[familyAlias, InputForm] <> "][\"Masters\"];",
    "payload=<|\"Results\"->res,\"Masters\"->masters|>;",
    "payload=payload/.Blade`BL[" <> ToString[familyAlias, InputForm] <>
      ",p_List]:>EFTrix`IBPIntegralIR[" <> ToString[family, InputForm] <> ",p];",
    If[
      parameterPlaceholderRules === {},
      Null,
      "payload=payload/.{" <> StringRiffle[parameterPlaceholderRules, ","] <> "};"
    ],
    "With[{output=payload},Put[HoldComplete[output]," <>
      ToString[resultPath, InputForm] <> "]];",
    "If[!FreeQ[payload,$Failed|_Failure],Exit[72]];",
    "Exit[0];"
  };
  StringRiffle[DeleteCases[lines, Null], "\n"] <> "\n"
];

bladeReductionExpressionQ[
  expression_,
  family_String,
  propagatorCount_Integer,
  parameters_List
] := Module[{integrals, variables, converted, constant, coefficients},
  If[! FreeQ[HoldComplete[expression], _Real | _Missing | _Failure | $Failed],
    Return[False]
  ];
  integrals = DeleteDuplicates@Cases[expression, _IBPIntegralIR, {0, Infinity}];
  If[
    ! AllTrue[integrals, MatchQ[#, IBPIntegralIR[family, p_List] /;
      Length[p] === propagatorCount && AllTrue[p, IntegerQ]] &],
    Return[False]
  ];
  variables = Table[Unique["ibpMaster"], Length[integrals]];
  converted = Expand[expression /. Thread[integrals -> variables]];
  If[
    ! PolynomialQ[converted, variables] ||
      AnyTrue[variables, Exponent[converted, #] > 1 &],
    Return[False]
  ];
  constant = converted /. Thread[variables -> 0];
  If[! TrueQ[PossibleZeroQ[constant]], Return[False]];
  coefficients = Coefficient[converted, #] & /@ variables;
  AllTrue[coefficients, ibpQualificationRationalScalarQ[#, parameters] &]
];

bladeResultPayloadValidation[
  payload_Association,
  problem : IBPReductionProblemIR[problemID_, problemData_Association]
] := Module[{results, masters, family, count, parameters},
  If[
    Sort[Keys[payload]] =!= Sort[{"Results", "Masters"}] ||
      ! ListQ[payload["Results"]] || ! ListQ[payload["Masters"]],
    Return[bladeBackendFailure[
      "InvalidBladeResultPayload",
      <|"Payload" -> HoldForm[payload]|>
    ]]
  ];
  results = payload["Results"];
  masters = payload["Masters"];
  family = problemData["Family"];
  count = Length[problemData["Propagators"]];
  parameters = problemData["Parameters"];
  If[Length[results] =!= Length[problemData["Targets"]],
    Return[bladeBackendFailure[
      "BladeResultTargetCountMismatch",
      <|"Expected" -> Length[problemData["Targets"]], "Actual" -> Length[results]|>
    ]]
  ];
  If[
    ! AllTrue[masters, MatchQ[#, IBPIntegralIR[family, p_List] /;
      Length[p] === count && AllTrue[p, IntegerQ]] &] ||
      ! AllTrue[results, bladeReductionExpressionQ[#, family, count, parameters] &],
    Return[bladeBackendFailure[
      "InvalidBladeReductionStructure",
      <|"ProblemID" -> problemID, "Payload" -> HoldForm[payload]|>
    ]]
  ];
  <|
    "Results" -> Thread[problemData["Targets"] -> results],
    "Masters" -> masters
  |>
];

CompileBladeReductionJob[
  workID_, problem_IBPReductionProblemIR, requirements_Association, backend_BladeBackend
] := Module[{context},
  context = bladeReductionContext[problem, requirements, backend];
  If[FailureQ[context], Return[context]];
  BladeReductionJob[workID, <|
    "Problem" -> problem, "Requirements" -> requirements, "Backend" -> backend
  |>]
];

CompileBladeReductionJob[arguments___] := bladeBackendFailure[
  "InvalidBladeReductionCompileInput", <|"Arguments" -> HoldForm[{arguments}]|>
];

RunBladeReduction[
  job : BladeReductionJob[workID_, data_Association]
] := Module[
  {
    context,
    backend,
    backendData,
    qualification,
    problem,
    problemData,
    paths,
    conflicts,
    stream,
    process,
    held,
    payload,
    parameters,
    parsed,
    cleanup,
    result,
    validation
  },
  context = bladeReductionJobContext[data];
  If[FailureQ[context], Return[context]];
  backend = context["Backend"];
  qualification = context["Qualification"];
  problem = qualification[[2]]["Requirements"]["Problem"];
  problemData = problem[[2]];
  backendData = backend[[2]];
  If[! DirectoryQ[backendData["JobDirectory"]],
    Return[bladeBackendFailure[
      "BladeJobDirectoryUnavailable",
      <|"Directory" -> backendData["JobDirectory"]|>
    ]]
  ];
  If[
    ! FileExistsQ[backendData["WolframKernel"]] ||
      ! FileExistsQ[FileNameJoin[{backendData["PackageRoot"], "Blade.wl"}]] ||
      ! FileExistsQ[FileNameJoin[{backendData["EFTrixSourceRoot"], "Kernel", "EFTrix.wl"}]],
    Return[bladeBackendFailure[
      "BladeBackendFilesUnavailable",
      <|"Backend" -> backend|>
    ]]
  ];
  paths = bladeJobPaths[job];
  conflicts = Select[Values[paths], FileType[#] =!= None &];
  If[conflicts =!= {},
    Return[bladeBackendFailure[
      "BladeCommunicationPathConflict",
      <|"Paths" -> conflicts|>
    ]]
  ];
  stream = Quiet@Check[OpenWrite[paths["Script"], CharacterEncoding -> "UTF-8"], $Failed];
  If[stream === $Failed,
    Return[bladeBackendFailure["BladeScriptWriteFailed", <|"Path" -> paths["Script"]|>]]
  ];
  WriteString[stream, context["Script"]];
  Close[stream];
  CheckAbort[
    process = Quiet@Check[
      RunProcess[
        {backendData["WolframKernel"], "-noprompt", "-script", paths["Script"]},
        ProcessDirectory -> backendData["JobDirectory"]
      ],
      $Failed
    ];
    If[process === $Failed || process["ExitCode"] =!= 0 || ! FileExistsQ[paths["Result"]],
      cleanup = bladeCleanupJobPaths[paths];
      Return[bladeBackendFailure[
        "BladeReductionExecutionFailed",
        <|"ProcessResult" -> process, "Cleanup" -> cleanup|>
      ]]
    ];
    held = Quiet@Check[Get[paths["Result"]], $Failed];
    If[held === $Failed || ! MatchQ[held, HoldComplete[_Association]],
      cleanup = bladeCleanupJobPaths[paths];
      Return[bladeBackendFailure[
        "BladeResultReadFailed",
        <|"HeldResult" -> HoldForm[held], "Cleanup" -> cleanup|>
      ]]
    ];
    payload = held[[1]];
    parameters = problemData["Parameters"];
    payload = payload /. BladeParameterPlaceholder[index_Integer] :>
      If[1 <= index <= Length[parameters], parameters[[index]],
        Missing["InvalidBladeParameterPlaceholder", index]
      ];
    parsed = bladeResultPayloadValidation[payload, problem];
    If[FailureQ[parsed],
      cleanup = bladeCleanupJobPaths[paths];
      Return[If[FailureQ[cleanup],
        bladeBackendFailure[
          "BladeResultAndCleanupFailed",
          <|"ResultFailure" -> parsed, "CleanupFailure" -> cleanup|>
        ],
        parsed
      ]]
    ];
    cleanup = bladeCleanupJobPaths[paths];
    If[FailureQ[cleanup], Return[cleanup]];
    result = IBPReductionResultIR[
      workID,
      <|
        "ProblemID" -> problem[[1]],
        "Results" -> parsed["Results"],
        "Masters" -> parsed["Masters"],
        "Backend" -> <|
          "Name" -> "Blade",
          "Revision" -> backend[[1]],
          "NThreads" -> backendData["NThreads"]
        |>,
        "Qualification" -> qualification,
        "Verification" -> <|
          "StructureValidated" -> True,
          "ExactCoefficientField" -> True,
          "MasterIntegralsUnevaluated" -> True
        |>,
        "Provenance" -> <|"WorkID" -> workID|>,
        "Diagnostics" -> {}
      |>
    ];
    validation = ValidateIBPReductionResultIR[result];
    If[FailureQ[validation], validation, result],
    bladeCleanupJobPaths[paths];
    Abort[]
  ]
];

RunBladeReduction[job_] := bladeBackendFailure[
  "InvalidBladeReductionJob",
  <|"Job" -> HoldForm[job]|>
];
