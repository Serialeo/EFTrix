(* Kira 3 + external FireFly backend for directly representable scalar families.
   Compile performs qualification, exact quadratic normalization, aliasing and
   rendering once; Run consumes the compiled context directly. All physical
   scales remain symbolic; NumericRules never set a scale to one. *)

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
  kiraOutputPayload,
  kiraParseOutputExpression,
  kiraParseMasters,
  kiraCompleteMasterTargets,
  kiraRunReductionAttempt,
  kiraEmptyFireFlyFailureQ,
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

kiraReductionContext[problem_IBPReductionProblemIR, backend_] := Module[
  {validatedBackend, checked, problemData, propagators, reasons, input, aliases, files},
  validatedBackend = kiraBackendValidation[backend];
  If[FailureQ[validatedBackend], Return[validatedBackend]];
  checked = ValidateIBPReductionProblemIR[problem];
  If[FailureQ[checked], Return[checked]];
  problemData = problem[[2]];
  propagators = MapThread[
    ibpKiraPropagatorData[#1, problemData["LoopMomenta"],
      problemData["ExternalMomenta"], problemData["ScalarProducts"],
      kiraIBPKinematicParameters[problem], #2, #3, #4] &,
    Lookup[problemData, {"Propagators", "TopSector", "Cut", "Prescription"}]];
  reasons = kiraIBPInputReasons[problem, propagators];
  If[reasons =!= {}, Return[None]];
  input = <|"Problem" -> problem, "PropagatorData" -> propagators|>;
  aliases = kiraAliasData[input];
  files = kiraBuildFiles[input, aliases];
  If[FailureQ[files], Return[files]];
  Join[input, <|"Backend" -> validatedBackend, "AliasData" -> aliases, "Files" -> files|>]
];

kiraReductionJobContext[data_Association] := Module[{aliases, files},
  If[Sort[Keys[data]] =!= Sort[{"Backend", "Problem", "PropagatorData", "AliasData", "Files"}] ||
      !MatchQ[data["Backend"], _KiraBackend] || !MatchQ[data["Problem"],_IBPReductionProblemIR] || !ListQ[data["PropagatorData"]] ||
      !AssociationQ[data["AliasData"]] || !AssociationQ[data["Files"]],
    Return[kiraBackendFailure["InvalidKiraReductionJobData", <|"Keys" -> Keys[data]|>]]];
  aliases = data["AliasData"]; files = data["Files"];
  If[Length[data["PropagatorData"]] =!= Length[data["Problem"][[2,"Propagators"]]] ||
      !AllTrue[data["PropagatorData"], AssociationQ[#] && KeyExistsQ[#, "Factor"] &] ||
      !ContainsAll[Keys[aliases], {"FamilyName", "Parameters", "ParameterNames",
        "Loops", "LoopNames", "External", "ExternalNames", "ForwardRules"}] ||
      Sort[Keys[files]] =!= Sort[{"Kinematics", "IntegralFamilies", "Targets", "Jobs"}] ||
      !AllTrue[Values[files], StringQ],
    Return[kiraBackendFailure["InvalidKiraCompiledContext"]]];
  data
];

kiraAliasData[
  input_Association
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
  problem = input["Problem"];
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
  input_Association,
  aliasData_Association
] := Module[
  {
    problem,
    data,
    kinematicParameters,
    dimensions,
    scalarPairs,
    scalarLines,
    invariantLines,
    symbolicNames
  },
  problem = input["Problem"];
  data = problem[[2]];
  kinematicParameters = kiraIBPKinematicParameters[problem];
  dimensions = data["KinematicInvariantDimensions"];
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
  symbolicNames = "b" <> ToString[# - 1] & /@ Keys[data["SymbolicIBP"]];
  invariantLines = Join[
    invariantLines,
    ("    - [" <> # <> ", 0]") & /@ symbolicNames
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
      {If[scalarLines==={},"  scalarproduct_rules: []","  scalarproduct_rules:"]},
      scalarLines,
      {""}
    ],
    "\n"
  ]
];

kiraRenderIntegralFamilies[
  input_Association,
  aliasData_Association
] := Module[
  {problem, data, pairs, propagatorLines, cutIndices, symbolicIndices},
  problem = input["Problem"];
  data = problem[[2]];
  pairs = input["PropagatorData"];
  propagatorLines = Map[
    If[#["Kind"] === "Quadratic",
      "      - [\"" <> kiraRenderExpression[#["Momentum"], aliasData] <> "\", " <>
        kiraRenderExpression[#["MassSquared"], aliasData] <> "]",
      "      - [\"" <> kiraRenderExpression[#["Expression"], aliasData] <> "\", 0]"
    ] &,
    pairs
  ];
  cutIndices = Flatten@Position[data["Cut"], 1];
  symbolicIndices = Keys[data["SymbolicIBP"]];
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
      If[cutIndices === {}, {},
        {"    cut_propagators: [" <>
          StringRiffle[ToString /@ cutIndices, ","] <> "]"}],
      If[symbolicIndices === {}, {},
        {"    symbolic_ibp: [" <>
          StringRiffle[ToString /@ symbolicIndices, ","] <> "]"}],
      {""}
    ],
    "\n"
  ]
];

kiraRenderTargets[
  input_Association,
  aliasData_Association
] := Module[{problem, data},
  problem = input["Problem"];
  data = problem[[2]];
  StringRiffle[
    (aliasData["FamilyName"] <> "[" <>
      StringRiffle[ToString[#, InputForm] & /@ #[[2]], ","] <> "]") & /@
      data["Targets"],
    "\n"
  ] <> "\n"
];

kiraRenderJobs[
  aliasData_Association,
  runFireFly : (True | False),
  initialize : (True | False)
] := StringRiffle[
  {
    "jobs:",
    "  - reduce_sectors:",
    "      select_integrals:",
    "        select_mandatory_list:",
    "          - [" <> aliasData["FamilyName"] <> ", integrals]",
    "      reduce_automatic: true",
    "      run_symmetries: " <> ToLowerCase[ToString[initialize]],
    "      run_initiate: " <> ToLowerCase[ToString[initialize]],
    "      run_triangular: " <> ToLowerCase[ToString[!runFireFly]],
    "      run_back_substitution: " <> ToLowerCase[ToString[!runFireFly]],
    "      run_firefly: " <> ToLowerCase[ToString[runFireFly]],
    "  - kira2math:",
    "      target:",
    "        - [" <> aliasData["FamilyName"] <> ", integrals]",
    ""
  },
  "\n"
];

kiraBuildFiles[
  input_Association,
  aliasData_Association
] := Module[{kinematics, families, targets},
  kinematics = kiraRenderKinematics[input, aliasData];
  If[FailureQ[kinematics], Return[kinematics]];
  families = kiraRenderIntegralFamilies[input, aliasData];
  If[FailureQ[families], Return[families]];
  targets = kiraRenderTargets[input, aliasData];
  <|
    "Kinematics" -> kinematics,
    "IntegralFamilies" -> families,
    "Targets" -> targets,
    "Jobs" -> kiraRenderJobs[aliasData, True, True]
  |>
];

kiraJobPaths[directory_String, aliases_Association] := Module[{family},
  family = aliases["FamilyName"];
  <|
    "Config" -> FileNameJoin[{directory, "config"}],
    "Kinematics" -> FileNameJoin[{directory, "config", "kinematics.yaml"}],
    "IntegralFamilies" -> FileNameJoin[{directory, "config", "integralfamilies.yaml"}],
    "Targets" -> FileNameJoin[{directory, "integrals"}],
    "Jobs" -> FileNameJoin[{directory, "jobs.yaml"}],
    "Results" -> FileNameJoin[{directory, "results"}],
    "Result" -> FileNameJoin[{directory, "results", family, "kira_integrals.m"}],
    "Masters" -> FileNameJoin[{directory, "results", family, "masters"}],
    "Temporary" -> FileNameJoin[{directory, "tmp"}],
    "SectorMappings" -> FileNameJoin[{directory, "sectormappings"}],
    "FireFlySaves" -> FileNameJoin[{directory, "firefly_saves"}],
    "Log" -> FileNameJoin[{directory, "kira.log"}]
  |>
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
    symbolicSymbols,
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
  allowed = Join[
    {aliasData["FamilyName"], "d"},
    aliasData["ParameterNames"],
    "b" <> ToString[# - 1] & /@ Keys[problemData["SymbolicIBP"]]
  ];
  If[Complement[identifiers, allowed] =!= {},
    Return[kiraBackendFailure[
      "KiraResultIdentifierUnexpected",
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
    Return[kiraBackendFailure["KiraResultParseFailed", <|"Payload" -> text|>]]
  ];
  familySymbol = Symbol["EFTrix`Private`" <> aliasData["FamilyName"]];
  dimensionSymbol = Symbol["EFTrix`Private`d"];
  parameterSymbols = Symbol["EFTrix`Private`" <> #] & /@ aliasData["ParameterNames"];
  symbolicSymbols = Symbol["EFTrix`Private`b" <> ToString[# - 1]] & /@
    Keys[problemData["SymbolicIBP"]];
  If[!ibpBackendHeldOutputSafeQ[parsed,
      Join[{familySymbol,dimensionSymbol},parameterSymbols,symbolicSymbols]],
    Return[kiraBackendFailure["KiraResultExpressionUnsupported",
      <|"Payload"->text|>]]];
  parsed = ReleaseHold[parsed];
  family = problemData["Family"];
  parsed = With[{head = familySymbol, familyName = family},
    parsed /. HoldPattern[head[indices__Integer]] :>
      IBPIntegralIR[familyName, {indices}]
  ];
  rules = Join[
    Thread[parameterSymbols -> aliasData["Parameters"]],
    Thread[symbolicSymbols -> Values[problemData["SymbolicIBP"]]],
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

(* Kira writes no reduction rule for a requested integral that is itself a
   master; it appears only in the master list. Such a target reduces to
   itself. Every other target must still carry an explicit Kira rule. *)
kiraCompleteMasterTargets[rules_List, masters_List, targets_List] := Join[
  rules,
  (# -> #) & /@ Select[targets,
    MemberQ[masters, #] && ! MemberQ[First /@ rules, #] &]
];

(* For D_i = a_i d_i, the normalization weight uses the effective exponent
   b_i+n_i on symbolic lines and n_i elsewhere. Convert every returned rule
   back to the original family. *)
kiraRestorePropagatorNormalization[rules_List, input_Association] := Module[
  {factors, problemData, weight},
  factors = Lookup[input["PropagatorData"], "Factor"];
  (* Most families already use Kira's normalization. Preserve Kira's factored
     rational coefficients byte-for-byte instead of traversing every RHS. *)
  If[AllTrue[factors, SameQ[#, 1] &], Return[rules, Module]];
  problemData = input["Problem"][[2]];
  weight[integral_IBPIntegralIR] := Times @@ MapThread[
    Power,
    {factors, -ibpIntegralEffectivePowers[integral, problemData]}
  ];
  (* Multiplying the target weight into a complete sum with Expand duplicates
     every large common denominator in Kira's coefficients. Keep that weight
     factored; the reduction validator checks linearity in the masters without
     expanding their scalar coefficients. *)
  Map[Function[rule, rule[[1]] -> weight[rule[[1]]] *
    (rule[[2]] /. integral_IBPIntegralIR :> integral/weight[integral])], rules]
];

CompileKiraReductionJob[
  workID_, problem_IBPReductionProblemIR, backend_KiraBackend
] := Module[{context},
  context = kiraReductionContext[problem, backend];
  If[FailureQ[context], Return[context]];
  If[context===None,Return[kiraBackendFailure["KiraIBPRepresentationRequired",<|"Problem"->problem|>]]];
  KiraReductionJob[workID, context]
];

CompileKiraReductionJob[arguments___] := kiraBackendFailure[
  "InvalidKiraReductionCompileInput", <|"Arguments" -> HoldForm[{arguments}]|>
];

kiraRunReductionAttempt[
  workID_,
  context_Association,
  jobs_String,
  runFireFly : (True | False),
  directory_String, write_Function, run_Function
] := Module[{backend=context["Backend"],backendData=context["Backend"][[2]],
    problem=context["Problem"],paths,process,outputText,masterText,parsedRules,
    masters,payload,result,validation,normalizationRequired},
    paths=kiraJobPaths[directory,context["AliasData"]];
    write["jobs.yaml",jobs];
    process=executionCaptureProcess[run,{"/usr/bin/env","FERMATPATH="<>backendData["FermatExecutable"],
      backendData["Executable"],"--parallel="<>ToString[backendData["Parallel"]],"jobs.yaml"}];
    If[FailureQ[process],Return[process,Module]];
    If[process["ExitCode"]=!=0 || !FileExistsQ[paths["Masters"]],
      Return[kiraBackendFailure["KiraReductionExecutionFailed",<|"ProcessResult"->process|>],Module]];
    process=.;
    outputText=If[FileExistsQ[paths["Result"]],
      kiraOutputPayload[paths["Result"]], ""];
    masterText=kiraOutputPayload[paths["Masters"]];
    If[outputText===$Failed || masterText===$Failed,
      Return[kiraBackendFailure["KiraReductionOutputReadFailed"],Module]];
    parsedRules=If[StringTrim[outputText]==="", {},
      kiraParseOutputExpression[outputText,context["AliasData"],problem]];
    outputText=.;
    If[FailureQ[parsedRules],Return[parsedRules,Module]];
    masters=kiraParseMasters[masterText,context["AliasData"],problem];masterText=.;
    If[FailureQ[masters],Return[masters,Module]];
    If[!ListQ[parsedRules],Return[kiraBackendFailure["KiraResultRulesInvalid"],Module]];
    parsedRules=kiraCompleteMasterTargets[parsedRules,masters,problem[[2,"Targets"]]];
    payload=ibpValidateReductionRules[parsedRules,masters,problem];
    If[FailureQ[payload],Return[payload,Module]];
    normalizationRequired=!AllTrue[
      Lookup[context["PropagatorData"],"Factor"],SameQ[#,1]&];
    If[normalizationRequired,
      parsedRules=kiraRestorePropagatorNormalization[payload["Results"],context];
      payload=ibpValidateReductionRules[parsedRules,masters,problem];
      If[FailureQ[payload],Return[payload,Module]]
    ];
    result=IBPReductionResultIR[workID,<|"ProblemID"->problem[[1]],
      "Results"->payload["Results"],"Masters"->payload["Masters"],
      "Backend"->Join[
        <|"Name"->"Kira","Version"->backend[[1]],
          "RunFireFly"->runFireFly,"Parallel"->backendData["Parallel"]|>,
        If[runFireFly,<|"FireFlyRevision"->backendData["FireFlyRevision"]|>,<||>]],
      "ProblemSignature"->Hash[problem,"SHA256"]|>];
    validation=ValidateIBPReductionResultIR[result];If[FailureQ[validation],validation,result]

];

(* FireFly has no coefficient black box when initialization leaves only
   zero reductions and master identities. Kira can still reduce the same
   mathematical problem through its ordinary Fermat path. Restrict the
   fallback to FireFly's own diagnostic and a real nonzero process exit so
   unrelated execution, output and parsing failures remain visible. *)
kiraEmptyFireFlyFailureQ[
  Failure["KiraReductionExecutionFailed",data_Association]
] := Module[{process,exitCode,diagnostics},
  process=Lookup[data,"ProcessResult",None];
  If[!AssociationQ[process],Return[False]];
  exitCode=Lookup[process,"ExitCode",None];
  diagnostics=StringRiffle[
    Replace[
      Lookup[process,{"StandardOutput","StandardError"},{"",""}],
      Except[_String]->"",
      {1}
    ],
    "\n"
  ];
  IntegerQ[exitCode] && exitCode=!=0 &&
    StringContainsQ[diagnostics,"Black box has no entries"]
];

kiraEmptyFireFlyFailureQ[_] := False;

RunKiraReduction[job:KiraReductionJob[workID_,data_Association]] := Module[
  {context,backendData},
  context=kiraReductionJobContext[data];If[FailureQ[context],Return[context]];
  backendData=context["Backend"][[2]];
  If[!FileExistsQ[backendData["Executable"]] || !FileExistsQ[backendData["FermatExecutable"]],
    Return[kiraBackendFailure["KiraBackendFilesUnavailable"]]];
  (* One owned directory for the entire invocation. A solver hand-off reuses
     this invocation's completed initialization, never an old run's files. *)
  executionWithOwnedWorkspace[backendData["JobDirectory"],"kira",
    Function[{directory,write,run},Module[{paths,primary,fallback},
      paths=kiraJobPaths[directory,context["AliasData"]];
      If[!TrueQ[Quiet@Check[CreateDirectory[paths["Config"]];True,False]],
        Return[kiraBackendFailure["KiraConfigDirectoryCreationFailed"],Module]];
      write[FileNameJoin[{"config","kinematics.yaml"}],context["Files"]["Kinematics"]];
      write[FileNameJoin[{"config","integralfamilies.yaml"}],context["Files"]["IntegralFamilies"]];
      write["integrals",context["Files"]["Targets"]];
      primary=kiraRunReductionAttempt[workID,context,context["Files"]["Jobs"],True,directory,write,run];
      If[!kiraEmptyFireFlyFailureQ[primary],Return[primary,Module]];
      fallback=kiraRunReductionAttempt[workID,context,
        kiraRenderJobs[context["AliasData"],False,False],False,directory,write,run];
      If[FailureQ[fallback],kiraBackendFailure["KiraReductionSolverFallbackFailed",<|
        "PrimaryFailure"->primary,"FallbackFailure"->fallback,"Cause"->fallback|>],fallback]
    ]]]
];

RunKiraReduction[job_] := kiraBackendFailure[
  "InvalidKiraReductionJob",
  <|"Job" -> HoldForm[job]|>
];
