(* Kira 3 + external FireFly backend for direct, uncut scalar families.
   Public jobs hold authoritative input only. Qualifications, exact quadratic
   normalization, aliases and communication text are derived locally.
   All physical scales remain symbolic; NumericRules never set a scale to one. *)

ClearAll[
  kiraBackendFailure,
  kiraBackendValidation,
  kiraReductionContext,
  kiraReductionJobContext,
  kiraRestorePropagatorNormalization,
  kiraAliasData,
  kiraLinearMomentumExpressionQ,
  kiraScalarProductPair,
  kiraRenderExpression,
  kiraTopSectorNumber,
  kiraRenderKinematics,
  kiraRenderIntegralFamilies,
  kiraRenderTargets,
  kiraRenderJobs,
  kiraBuildFiles,
  kiraJobPaths,
  kiraCleanupPath,
  kiraCleanupJobPaths,
  kiraFailureWithCleanup,
  kiraAbortWithCleanup,
  kiraWriteFile,
  kiraOutputPayload,
  kiraParseOutputExpression,
  kiraParseMasters,
  kiraValidateReductionPayload,
  CompileKiraReductionJob,
  RunKiraReduction
];

kiraBackendFailure[tag_, data_Association : <||>] := Failure[tag, data];

kiraBackendValidation[
  backend : KiraBackend[version_String, data_Association]
] := Module[{required, missing},
  required = {
    "Executable",
    "FermatExecutable",
    "JobDirectory",
    "Parallel",
    "FireFlyRevision"
  };
  missing = Select[required, ! KeyExistsQ[data, #] &];
  If[
    StringTrim[version] === "" || missing =!= {} ||
      ! StringQ[data["Executable"]] || StringTrim[data["Executable"]] === "" ||
      ! StringQ[data["FermatExecutable"]] || StringTrim[data["FermatExecutable"]] === "" ||
      ! StringQ[data["JobDirectory"]] || StringTrim[data["JobDirectory"]] === "" ||
      ! IntegerQ[data["Parallel"]] || data["Parallel"] < 1 ||
      ! StringQ[data["FireFlyRevision"]] || StringTrim[data["FireFlyRevision"]] === "",
    kiraBackendFailure[
      "InvalidKiraBackend",
      <|"Backend" -> HoldForm[backend], "MissingKeys" -> missing|>
    ],
    backend
  ]
];

kiraBackendValidation[backend_] := kiraBackendFailure[
  "InvalidKiraBackend",
  <|"Backend" -> HoldForm[backend]|>
];

kiraReductionContext[problem_IBPReductionProblemIR, requirements_Association, backend_] := Module[
  {validatedBackend, qualification, aliases, files},
  validatedBackend = kiraBackendValidation[backend];
  If[FailureQ[validatedBackend], Return[validatedBackend]];
  qualification = QualifyKiraIBPInput[problem, requirements];
  If[FailureQ[qualification], Return[qualification]];
  If[qualification[[2]]["Status"] =!= "Eligible",
    Return[kiraBackendFailure["KiraIBPInputIneligible",
      <|"Reasons" -> qualification[[2]]["Reasons"]|>]]];
  aliases = kiraAliasData[qualification];
  files = kiraBuildFiles[qualification, aliases];
  If[FailureQ[files], Return[files]];
  <|"Backend" -> validatedBackend, "Qualification" -> qualification,
    "AliasData" -> aliases, "Files" -> files|>
];

kiraReductionJobContext[data_Association] := If[
  Sort[Keys[data]] === Sort[{"Problem", "Requirements", "Backend"}] &&
    MatchQ[data["Problem"], _IBPReductionProblemIR] && AssociationQ[data["Requirements"]],
  kiraReductionContext[data["Problem"], data["Requirements"], data["Backend"]],
  kiraBackendFailure["InvalidKiraReductionJobData", <|"Keys" -> Keys[data]|>]
];

kiraAliasData[
  qualification_BackendInputQualificationIR
] := Module[
  {
    problem,
    data,
    parameters,
    loops,
    external,
    parameterNames,
    loopNames,
    externalNames
  },
  problem = qualification[[2]]["Requirements"]["Problem"];
  data = problem[[2]];
  parameters = data["Parameters"];
  loops = data["LoopMomenta"];
  external = data["ExternalMomenta"];
  parameterNames = "efkp" <> ToString[#] & /@ Range[Length[parameters]];
  loopNames = "efkl" <> ToString[#] & /@ Range[Length[loops]];
  externalNames = "efke" <> ToString[#] & /@ Range[Length[external]];
  <|
    "FamilyName" -> "efkfam",
    "Parameters" -> parameters,
    "ParameterNames" -> parameterNames,
    "Loops" -> loops,
    "LoopNames" -> loopNames,
    "External" -> external,
    "ExternalNames" -> externalNames,
    "ForwardRules" -> Join[
      Thread[parameters -> (Symbol["EFTrix`Private`" <> #] & /@ parameterNames)],
      Thread[loops -> (Symbol["EFTrix`Private`" <> #] & /@ loopNames)],
      Thread[external -> (Symbol["EFTrix`Private`" <> #] & /@ externalNames)]
    ]
  |>
];

kiraLinearMomentumExpressionQ[expression_, momenta_List] := Module[
  {rules},
  rules = Quiet@Check[CoefficientRules[Expand[expression], momenta], $Failed];
  If[rules === $Failed || rules === {}, Return[False]];
  AllTrue[
    rules,
    Total[First[#]] === 1 &&
      (IntegerQ[Last[#]] || MatchQ[Last[#], _Rational]) &
  ]
];

kiraScalarProductPair[left_, externalMomenta_List] := Which[
  Head[left] === Power && Length[left] === 2 && SameQ[left[[2]], 2] &&
      kiraLinearMomentumExpressionQ[left[[1]], externalMomenta],
    {left[[1]], left[[1]]},
  Head[left] === Times && Length[left] === 2 &&
      AllTrue[List @@ left, kiraLinearMomentumExpressionQ[#, externalMomenta] &],
    List @@ left,
  True,
    kiraBackendFailure[
      "KiraScalarProductRepresentationUnsupported",
      <|"LeftHandSide" -> HoldForm[left]|>
    ]
];

kiraRenderExpression[expression_, aliasData_Association] := StringReplace[
  ToString[
    expression /. aliasData["ForwardRules"],
    InputForm
  ],
  "EFTrix`Private`" -> ""
];

kiraTopSectorNumber[topSector_List] := Total@MapIndexed[
  #1 2^(First[#2] - 1) &,
  topSector
];

kiraRenderKinematics[
  qualification_BackendInputQualificationIR,
  aliasData_Association
] := Module[
  {
    problem,
    data,
    requirements,
    kinematicParameters,
    dimensions,
    scalarPairs,
    scalarLines,
    invariantLines
  },
  problem = qualification[[2]]["Requirements"]["Problem"];
  data = problem[[2]];
  requirements = qualification[[2]]["Requirements"];
  kinematicParameters = requirements["KinematicParameters"];
  dimensions = requirements["KinematicInvariantDimensions"];
  scalarPairs = Map[
    Function[rule,
      With[{pair = kiraScalarProductPair[rule[[1]], data["ExternalMomenta"]]},
        If[FailureQ[pair], pair, {pair, rule[[2]]}]
      ]
    ],
    data["ScalarProducts"]
  ];
  If[AnyTrue[scalarPairs, FailureQ], Return[SelectFirst[scalarPairs, FailureQ]]];
  invariantLines = Map[
    "    - [" <> kiraRenderExpression[#, aliasData] <> ", " <>
      ToString[dimensions[#], InputForm] <> "]" &,
    kinematicParameters
  ];
  scalarLines = Map[
    "    - [[" <>
      kiraRenderExpression[#[[1, 1]], aliasData] <> "," <>
      kiraRenderExpression[#[[1, 2]], aliasData] <> "], " <>
      kiraRenderExpression[#[[2]], aliasData] <> "]" &,
    scalarPairs
  ];
  StringRiffle[
    Join[
      {
        "kinematics:",
        "  incoming_momenta: [" <> StringRiffle[aliasData["ExternalNames"], ","] <> "]",
        "  outgoing_momenta: []",
        "  momentum_conservation: []",
        "  kinematic_invariants:"
      },
      invariantLines,
      {"  scalarproduct_rules:"},
      scalarLines,
      {""}
    ],
    "\n"
  ]
];

kiraRenderIntegralFamilies[
  qualification_BackendInputQualificationIR,
  aliasData_Association
] := Module[
  {problem, data, pairs, propagatorLines},
  problem = qualification[[2]]["Requirements"]["Problem"];
  data = problem[[2]];
  pairs = qualification[[2]]["Requirements"]["PropagatorData"];
  propagatorLines = Map[
    "      - [\"" <> kiraRenderExpression[#["Momentum"], aliasData] <> "\", " <>
      kiraRenderExpression[#["MassSquared"], aliasData] <> "]" &,
    pairs
  ];
  StringRiffle[
    Join[
      {
        "integralfamilies:",
        "  - name: \"" <> aliasData["FamilyName"] <> "\"",
        "    loop_momenta: [" <> StringRiffle[aliasData["LoopNames"], ","] <> "]",
        "    top_level_sectors: [" <> ToString[kiraTopSectorNumber[data["TopSector"]]] <> "]",
        "    propagators:"
      },
      propagatorLines,
      {""}
    ],
    "\n"
  ]
];

kiraRenderTargets[
  qualification_BackendInputQualificationIR,
  aliasData_Association
] := Module[{problem, data},
  problem = qualification[[2]]["Requirements"]["Problem"];
  data = problem[[2]];
  StringRiffle[
    (aliasData["FamilyName"] <> "[" <>
      StringRiffle[ToString[#, InputForm] & /@ #[[2]], ","] <> "]") & /@
      data["Targets"],
    "\n"
  ] <> "\n"
];

kiraRenderJobs[aliasData_Association] := StringRiffle[
  {
    "jobs:",
    "  - reduce_sectors:",
    "      select_integrals:",
    "        select_mandatory_list:",
    "          - [" <> aliasData["FamilyName"] <> ", integrals]",
    "      reduce_automatic: true",
    "      run_initiate: true",
    "      run_firefly: true",
    "  - kira2math:",
    "      target:",
    "        - [" <> aliasData["FamilyName"] <> ", integrals]",
    ""
  },
  "\n"
];

kiraBuildFiles[
  qualification_BackendInputQualificationIR,
  aliasData_Association
] := Module[{kinematics, families, targets},
  kinematics = kiraRenderKinematics[qualification, aliasData];
  If[FailureQ[kinematics], Return[kinematics]];
  families = kiraRenderIntegralFamilies[qualification, aliasData];
  If[FailureQ[families], Return[families]];
  targets = kiraRenderTargets[qualification, aliasData];
  <|
    "Kinematics" -> kinematics,
    "IntegralFamilies" -> families,
    "Targets" -> targets,
    "Jobs" -> kiraRenderJobs[aliasData]
  |>
];

kiraJobPaths[backend_KiraBackend, aliases_Association] := Module[{directory, family},
  directory = backend[[2]]["JobDirectory"];
  family = aliases["FamilyName"];
  <|
    "Config" -> FileNameJoin[{directory, "config"}],
    "Kinematics" -> FileNameJoin[{directory, "config", "kinematics.yaml"}],
    "IntegralFamilies" -> FileNameJoin[{directory, "config", "integralfamilies.yaml"}],
    "Targets" -> FileNameJoin[{directory, "integrals"}],
    "Jobs" -> FileNameJoin[{directory, "jobs.yaml"}],
    "Results" -> FileNameJoin[{directory, "results"}],
    "Result" -> FileNameJoin[{directory, "results", family, "kira_integrals.m"}],
    "Masters" -> FileNameJoin[{directory, "results", family, "masters.final"}],
    "Temporary" -> FileNameJoin[{directory, "tmp"}],
    "SectorMappings" -> FileNameJoin[{directory, "sectormappings"}],
    "FireFlySaves" -> FileNameJoin[{directory, "firefly_saves"}],
    "Log" -> FileNameJoin[{directory, "kira.log"}]
  |>
];

kiraCleanupPath[path_String] := Which[
  FileType[path] === None,
    True,
  FileType[path] === File,
    Quiet@Check[DeleteFile[path]; FileType[path] === None, False],
  FileType[path] === Directory,
    Quiet@Check[DeleteDirectory[path, DeleteContents -> True]; FileType[path] === None, False],
  True,
    False
];

kiraCleanupJobPaths[paths_Association] := Module[{roots, failed},
  roots = DeleteDuplicates@{
    paths["Config"],
    paths["Targets"],
    paths["Jobs"],
    paths["Results"],
    paths["Temporary"],
    paths["SectorMappings"],
    paths["FireFlySaves"],
    paths["Log"]
  };
  failed = Select[roots, ! TrueQ[kiraCleanupPath[#]] &];
  If[
    failed === {},
    True,
    kiraBackendFailure["KiraCommunicationCleanupFailed", <|"Paths" -> failed|>]
  ]
];

kiraFailureWithCleanup[
  combinedTag_String,
  primaryKey_String,
  primaryFailure_Failure,
  cleanup_
] := If[
  FailureQ[cleanup],
  kiraBackendFailure[
    combinedTag,
    <|primaryKey -> primaryFailure, "CleanupFailure" -> cleanup|>
  ],
  primaryFailure
];

kiraAbortWithCleanup[paths_Association, workID_] := Module[{cleanup},
  cleanup = kiraCleanupJobPaths[paths];
  If[
    FailureQ[cleanup],
    kiraBackendFailure[
      "KiraReductionAbortAndCleanupFailed",
      <|
        "AbortFailure" -> kiraBackendFailure[
          "KiraReductionAborted",
          <|"WorkID" -> workID|>
        ],
        "CleanupFailure" -> cleanup
      |>
    ],
    Abort[]
  ]
];

kiraWriteFile[path_String, text_String] := Module[{stream},
  stream = Quiet@Check[OpenWrite[path, CharacterEncoding -> "UTF-8"], $Failed];
  If[stream === $Failed,
    Return[kiraBackendFailure["KiraInputWriteFailed", <|"Path" -> path|>]]
  ];
  WriteString[stream, text];
  Close[stream];
  True
];

kiraOutputPayload[path_String] := Quiet@Check[Import[path, "Text"], $Failed];

kiraParseOutputExpression[
  text_String,
  aliasData_Association,
  problem : IBPReductionProblemIR[_, problemData_Association]
] := Module[
  {
    identifiers,
    allowed,
    parsed,
    familySymbol,
    dimensionSymbol,
    parameterSymbols,
    rules,
    family
  },
  If[
    StringTrim[text] === "" ||
      ! StringMatchQ[
        text,
        RegularExpression["[A-Za-z0-9_+\\-*/^().,{}\\[\\]>[:space:]]+"]
      ],
    Return[kiraBackendFailure[
      "KiraResultSyntaxUnsupported",
      <|"Payload" -> text|>
    ]]
  ];
  identifiers = DeleteDuplicates@StringCases[
    text,
    RegularExpression["[A-Za-z][A-Za-z0-9_]*"]
  ];
  allowed = Join[{aliasData["FamilyName"], "d"}, aliasData["ParameterNames"]];
  If[Complement[identifiers, allowed] =!= {},
    Return[kiraBackendFailure[
      "KiraResultIdentifierUnexpected",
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
    Return[kiraBackendFailure["KiraResultParseFailed", <|"Payload" -> text|>]]
  ];
  familySymbol = Symbol["EFTrix`Private`" <> aliasData["FamilyName"]];
  dimensionSymbol = Symbol["EFTrix`Private`d"];
  parameterSymbols = Symbol["EFTrix`Private`" <> #] & /@ aliasData["ParameterNames"];
  family = problemData["Family"];
  parsed = With[{head = familySymbol, familyName = family},
    parsed /. HoldPattern[head[indices__Integer]] :>
      IBPIntegralIR[familyName, {indices}]
  ];
  rules = Join[
    Thread[parameterSymbols -> aliasData["Parameters"]],
    {dimensionSymbol -> problemData["Dimension"]}
  ];
  parsed /. rules
];

kiraParseMasters[
  text_String,
  aliasData_Association,
  problem_IBPReductionProblemIR
] := Module[{lines, expressions, parsed},
  lines = DeleteCases[
    StringTrim[First[StringSplit[#, "#"]]] & /@ StringSplit[text, {"\r\n", "\n"}],
    ""
  ];
  expressions = kiraParseOutputExpression[#, aliasData, problem] & /@ lines;
  If[AnyTrue[expressions, FailureQ], Return[SelectFirst[expressions, FailureQ]]];
  parsed = expressions;
  If[! AllTrue[parsed, MatchQ[#, _IBPIntegralIR] &],
    kiraBackendFailure["KiraMasterListInvalid", <|"Masters" -> HoldForm[parsed]|>],
    parsed
  ]
];

kiraValidateReductionPayload[
  rules_,
  masters_List,
  problem : IBPReductionProblemIR[_, problemData_Association]
] := Module[{targets, family, count, parameters, left, right, integrals},
  targets = problemData["Targets"];
  family = problemData["Family"];
  count = Length[problemData["Propagators"]];
  parameters = problemData["Parameters"];
  If[
    ! ListQ[rules] || ! AllTrue[rules, MatchQ[#, _Rule] &] ||
      Sort[First /@ rules] =!= Sort[targets],
    Return[kiraBackendFailure[
      "KiraReductionTargetsMismatch",
      <|"ExpectedTargets" -> targets, "Rules" -> HoldForm[rules]|>
    ]]
  ];
  If[
    ! AllTrue[masters, MatchQ[#, IBPIntegralIR[family, p_List] /;
      Length[p] === count && AllTrue[p, IntegerQ]] &],
    Return[kiraBackendFailure[
      "KiraMasterStructureInvalid",
      <|"Masters" -> HoldForm[masters]|>
    ]]
  ];
  Do[
    left = rule[[1]];
    right = rule[[2]];
    If[
      ! bladeReductionExpressionQ[right, family, count, parameters],
      Return[kiraBackendFailure[
        "KiraReductionCoefficientStructureInvalid",
        <|"Target" -> left, "RightHandSide" -> HoldForm[right]|>
      ]]
    ];
    integrals = DeleteDuplicates@Cases[right, _IBPIntegralIR, {0, Infinity}];
    If[! ContainsAll[masters, integrals],
      Return[kiraBackendFailure[
        "KiraReductionUsesUndeclaredMaster",
        <|"Target" -> left, "Integrals" -> integrals, "Masters" -> masters|>
      ]]
    ],
    {rule, rules}
  ];
  <|"Results" -> rules, "Masters" -> masters|>
];

(* For D_i = a_i d_i, I_D(n) = Product[a_i^-n_i] I_d(n).
   Convert both sides of every returned rule back to the original family. *)
kiraRestorePropagatorNormalization[rules_List, qualification_BackendInputQualificationIR] := Module[
  {factors, weight},
  factors = Lookup[qualification[[2]]["Requirements"]["PropagatorData"], "Factor"];
  weight[IBPIntegralIR[_, powers_List]] := Times @@ MapThread[Power, {factors, -powers}];
  Map[Function[rule, rule[[1]] -> Expand[weight[rule[[1]]] *
    (rule[[2]] /. integral_IBPIntegralIR :> integral/weight[integral])]], rules]
];

CompileKiraReductionJob[
  workID_, problem_IBPReductionProblemIR, requirements_Association, backend_KiraBackend
] := Module[{context},
  context = kiraReductionContext[problem, requirements, backend];
  If[FailureQ[context], Return[context]];
  KiraReductionJob[workID, <|
    "Problem" -> problem, "Requirements" -> requirements, "Backend" -> backend
  |>]
];

CompileKiraReductionJob[arguments___] := kiraBackendFailure[
  "InvalidKiraReductionCompileInput", <|"Arguments" -> HoldForm[{arguments}]|>
];

RunKiraReduction[
  job : KiraReductionJob[workID_, data_Association]
] := Module[
  {
    context,
    backend,
    backendData,
    qualification,
    problem,
    paths,
    conflicts,
    writes,
    process,
    outputText,
    masterText,
    parsedRules,
    masters,
    validatedPayload,
    cleanup,
    fireFlyObserved,
    result,
    validation,
    primaryFailure
  },
  context = kiraReductionJobContext[data];
  If[FailureQ[context], Return[context]];
  backend = context["Backend"];
  qualification = context["Qualification"];
  problem = qualification[[2]]["Requirements"]["Problem"];
  backendData = backend[[2]];
  If[
    ! DirectoryQ[backendData["JobDirectory"]] ||
      ! FileExistsQ[backendData["Executable"]] ||
      ! FileExistsQ[backendData["FermatExecutable"]],
    Return[kiraBackendFailure[
      "KiraBackendFilesUnavailable",
      <|"Backend" -> backend|>
    ]]
  ];
  paths = kiraJobPaths[backend, context["AliasData"]];
  conflicts = Select[
    {
      paths["Config"], paths["Targets"], paths["Jobs"], paths["Results"],
      paths["Temporary"], paths["SectorMappings"], paths["FireFlySaves"],
      paths["Log"]
    },
    FileType[#] =!= None &
  ];
  If[conflicts =!= {},
    Return[kiraBackendFailure[
      "KiraCommunicationPathConflict",
      <|"Paths" -> conflicts|>
    ]]
  ];
  If[Quiet@Check[CreateDirectory[paths["Config"]]; True, False] =!= True,
    Return[kiraBackendFailure[
      "KiraConfigDirectoryCreationFailed",
      <|"Directory" -> paths["Config"]|>
    ]]
  ];
  writes = {
    kiraWriteFile[paths["Kinematics"], context["Files"]["Kinematics"]],
    kiraWriteFile[paths["IntegralFamilies"], context["Files"]["IntegralFamilies"]],
    kiraWriteFile[paths["Targets"], context["Files"]["Targets"]],
    kiraWriteFile[paths["Jobs"], context["Files"]["Jobs"]]
  };
  If[AnyTrue[writes, FailureQ],
    cleanup = kiraCleanupJobPaths[paths];
    primaryFailure = SelectFirst[writes, FailureQ];
    Return[kiraFailureWithCleanup[
      "KiraInputWriteAndCleanupFailed",
      "WriteFailure",
      primaryFailure,
      cleanup
    ]]
  ];
  CheckAbort[
    process = Quiet@Check[
      RunProcess[
        {
          "/usr/bin/env",
          "FERMATPATH=" <> backendData["FermatExecutable"],
          backendData["Executable"],
          "--parallel=" <> ToString[backendData["Parallel"]],
          "jobs.yaml"
        },
        ProcessDirectory -> backendData["JobDirectory"]
      ],
      $Failed
    ];
    If[
      process === $Failed || process["ExitCode"] =!= 0 ||
        ! FileExistsQ[paths["Result"]] || ! FileExistsQ[paths["Masters"]],
      cleanup = kiraCleanupJobPaths[paths];
      primaryFailure = kiraBackendFailure[
        "KiraReductionExecutionFailed",
        <|"ProcessResult" -> process|>
      ];
      Return[kiraFailureWithCleanup[
        "KiraReductionExecutionAndCleanupFailed",
        "ExecutionFailure",
        primaryFailure,
        cleanup
      ]]
    ];
    fireFlyObserved = StringContainsQ[
      process["StandardOutput"] <> process["StandardError"],
      "FireFly"
    ];
    If[! fireFlyObserved,
      cleanup = kiraCleanupJobPaths[paths];
      primaryFailure = kiraBackendFailure[
        "KiraFireFlyExecutionEvidenceMissing",
        <|"ProcessResult" -> process|>
      ];
      Return[kiraFailureWithCleanup[
        "KiraFireFlyEvidenceAndCleanupFailed",
        "ExecutionFailure",
        primaryFailure,
        cleanup
      ]]
    ];
    outputText = kiraOutputPayload[paths["Result"]];
    masterText = kiraOutputPayload[paths["Masters"]];
    If[outputText === $Failed || masterText === $Failed,
      cleanup = kiraCleanupJobPaths[paths];
      primaryFailure = kiraBackendFailure[
        "KiraReductionOutputReadFailed",
        <||>
      ];
      Return[kiraFailureWithCleanup[
        "KiraReductionOutputReadAndCleanupFailed",
        "ReadFailure",
        primaryFailure,
        cleanup
      ]]
    ];
    parsedRules = kiraParseOutputExpression[outputText, context["AliasData"], problem];
    If[FailureQ[parsedRules],
      cleanup = kiraCleanupJobPaths[paths];
      Return[kiraFailureWithCleanup[
        "KiraResultParseAndCleanupFailed",
        "ParseFailure",
        parsedRules,
        cleanup
      ]]
    ];
    masters = kiraParseMasters[masterText, context["AliasData"], problem];
    If[FailureQ[masters],
      cleanup = kiraCleanupJobPaths[paths];
      Return[kiraFailureWithCleanup[
        "KiraMasterParseAndCleanupFailed",
        "ParseFailure",
        masters,
        cleanup
      ]]
    ];
    validatedPayload = kiraValidateReductionPayload[parsedRules, masters, problem];
    If[FailureQ[validatedPayload],
      cleanup = kiraCleanupJobPaths[paths];
      Return[kiraFailureWithCleanup[
        "KiraReductionValidationAndCleanupFailed",
        "ValidationFailure",
        validatedPayload,
        cleanup
      ]]
    ];
    parsedRules = kiraRestorePropagatorNormalization[validatedPayload["Results"], qualification];
    validatedPayload = kiraValidateReductionPayload[parsedRules, masters, problem];
    If[FailureQ[validatedPayload],
      cleanup = kiraCleanupJobPaths[paths];
      Return[kiraFailureWithCleanup[
        "KiraReductionValidationAndCleanupFailed",
        "ValidationFailure",
        validatedPayload,
        cleanup
      ]]
    ];
    cleanup = kiraCleanupJobPaths[paths];
    If[FailureQ[cleanup], Return[cleanup]];
    result = IBPReductionResultIR[
      workID,
      <|
        "ProblemID" -> problem[[1]],
        "Results" -> validatedPayload["Results"],
        "Masters" -> validatedPayload["Masters"],
        "Backend" -> <|
          "Name" -> "Kira",
          "Version" -> backend[[1]],
          "FireFlyRevision" -> backendData["FireFlyRevision"],
          "Parallel" -> backendData["Parallel"]
        |>,
        "Qualification" -> qualification,
        "Verification" -> <|
          "StructureValidated" -> True,
          "ExactCoefficientField" -> True,
          "FireFlyObserved" -> True,
          "MasterIntegralsUnevaluated" -> True
        |>,
        "Provenance" -> <|"WorkID" -> workID|>,
        "Diagnostics" -> {}
      |>
    ];
    validation = ValidateIBPReductionResultIR[result];
    If[FailureQ[validation], validation, result],
    kiraAbortWithCleanup[paths, workID]
  ]
];

RunKiraReduction[job_] := kiraBackendFailure[
  "InvalidKiraReductionJob",
  <|"Job" -> HoldForm[job]|>
];
