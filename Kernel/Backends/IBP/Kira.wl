(* Kira 3 + external FireFly backend for directly representable scalar families.
   Compile performs qualification, exact quadratic normalization, aliasing and
   rendering once; Run consumes the compiled context directly. All physical
   scales remain symbolic; NumericRules never set a scale to one. *)

ClearAll[
  kiraBackendValidation,
  kiraReductionInput,
  kiraReductionContext,
  kiraReductionJob,
  kiraRestorePropagatorNormalization,
  kiraAliasData,
  kiraLinearMomentumExpressionQ,
  kiraScalarProductPair,
  kiraRenderExpression,
  kiraTopSectorNumber,
  kiraRenderKinematics,
  kiraRenderIntegralFamilies,
  kiraRenderTargets,
  kiraPreserveDirectedDomainQ,
  kiraRenderJobs,
  kiraBuildFiles,
  kiraJobPaths,
  kiraOutputPayload,
  kiraParseOutputExpression,
  kiraParseMasters,
  kiraCompleteMasterTargets,
  kiraExecuteReduction,
  RunKiraReduction
];

kiraBackendValidation[
  data_Association
] := Module[{required, missing},
  required = {
    "Executable",
    "FermatExecutable",
    "JobDirectory",
    "Parallel"
  };
  missing = Select[required, ! KeyExistsQ[data, #] &];
  If[
    missing =!= {} ||
      ! StringQ[data["Executable"]] || StringTrim[data["Executable"]] === "" ||
      ! StringQ[data["FermatExecutable"]] || StringTrim[data["FermatExecutable"]] === "" ||
      ! StringQ[data["JobDirectory"]] || StringTrim[data["JobDirectory"]] === "" ||
      ! IntegerQ[data["Parallel"]] || data["Parallel"] < 1,
    Failure[
      "InvalidKiraBackend",
      <|"Backend" -> HoldForm[data], "MissingKeys" -> missing|>
    ],
    data
  ]
];

kiraBackendValidation[backend_] := Failure[
  "InvalidKiraBackend",
  <|"Backend" -> HoldForm[backend]|>
];

kiraReductionInput[problem_?(RecordQ["IBPProblem"])] := Module[
  {data=problem[[2]],propagators,scalarPairs,kinematicParameters},
  If[!kiraIBPInputQ[problem],Return[None]];
  kinematicParameters=kiraIBPKinematicParameters[problem];
  propagators=MapThread[
    ibpKiraPropagatorData[#1,data["LoopMomenta"],data["ExternalMomenta"],
      data["ScalarProducts"],kinematicParameters,#2,#3,#4]&,
    Lookup[data,{"Propagators","TopSector","Cut","Prescription"}]];
  If[MemberQ[propagators,None],Return[None]];
  scalarPairs=kiraScalarProductPair[First[#],data["ExternalMomenta"]]& /@ data["ScalarProducts"];
  If[MemberQ[scalarPairs,None],Return[None]];
  <|"Problem"->problem,"PropagatorData"->propagators,
    "ScalarProductPairs"->MapThread[List,{scalarPairs,Last/@data["ScalarProducts"]}]|>
];

kiraReductionContext[problem_?(RecordQ["IBPProblem"]),backend_] := Module[{input,aliases},
  input=kiraReductionInput[problem];
  If[input===None,Return[None]];
  aliases=kiraAliasData[input];
  Join[input,<|"Backend"->backend,"AliasData"->aliases,"Files"->kiraBuildFiles[input,aliases]|>]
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
  parameterNames = "p" <> ToString[#] & /@ Range[Length[parameters]];
  loopNames = "k" <> ToString[#] & /@ Range[Length[loops]];
  externalNames = "q" <> ToString[#] & /@ Range[Length[external]];
  <|
    "FamilyName" -> "F",
    "Parameters" -> parameters,
    "ParameterNames" -> parameterNames,
    "LoopNames" -> loopNames,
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
    None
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
  scalarPairs = input["ScalarProductPairs"];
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
      StringRiffle[ToString[#, InputForm] & /@ #[[1, "Powers"]], ","] <> "]") & /@
      data["Targets"],
    "\n"
  ] <> "\n"
];

(* Kira's geometric symmetry search does not carry i0 signs or directed cut
   support. Such families must supply no discrete symmetry relations. *)
kiraPreserveDirectedDomainQ[input_Association] :=
  SubsetQ[input["Problem"][[2,"Prescription"]],{-1,1}] ||
    AnyTrue[Lookup[input["Problem"][[2]],"CutEnergyMomenta",{}],# =!= 0 &] ||
    Lookup[input["Problem"][[2]],"FutureDirections",{}] =!= {};

kiraRenderJobs[input_Association,aliasData_Association] := StringRiffle[
  {
    "jobs:",
    "  - reduce_sectors:",
    "      select_integrals:",
    "        select_mandatory_list:",
    "          - [" <> aliasData["FamilyName"] <> ", integrals]",
    "      reduce_automatic: true",
    "      run_symmetries: " <> If[kiraPreserveDirectedDomainQ[input],"false","true"],
    "      run_initiate: true",
    "      run_triangular: false",
    "      run_back_substitution: false",
    "      run_firefly: true",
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
  families = kiraRenderIntegralFamilies[input, aliasData];
  targets = kiraRenderTargets[input, aliasData];
  <|
    "Kinematics" -> kinematics,
    "IntegralFamilies" -> families,
    "Targets" -> targets,
    "Jobs" -> kiraRenderJobs[input, aliasData]
  |>
];

kiraJobPaths[directory_String, aliases_Association] := Module[{family},
  family = aliases["FamilyName"];
  <|
    "Config" -> FileNameJoin[{directory, "config"}],
    "Result" -> FileNameJoin[{directory, "results", family, "kira_integrals.m"}],
    "Masters" -> FileNameJoin[{directory, "results", family, "masters"}]
  |>
];

kiraOutputPayload[path_String] := Quiet@Check[Import[path, "Text"], $Failed];

kiraParseOutputExpression[
  text_String,
  aliasData_Association,
  (KeyValuePattern[{"Specification"->problemData_Association}]?(RecordQ["IBPProblem"]))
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
    Return[Failure[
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
    Return[Failure[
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
    Return[Failure["KiraResultParseFailed", <|"Payload" -> text|>]]
  ];
  familySymbol = Symbol["EFTrix`Private`" <> aliasData["FamilyName"]];
  dimensionSymbol = Symbol["EFTrix`Private`d"];
  parameterSymbols = Symbol["EFTrix`Private`" <> #] & /@ aliasData["ParameterNames"];
  symbolicSymbols = Symbol["EFTrix`Private`b" <> ToString[# - 1]] & /@
    Keys[problemData["SymbolicIBP"]];
  If[!ibpBackendHeldOutputSafeQ[parsed,
      Join[{familySymbol,dimensionSymbol},parameterSymbols,symbolicSymbols]],
    Return[Failure["KiraResultExpressionUnsupported",
      <|"Payload"->text|>]]];
  parsed = ReleaseHold[parsed];
  family = problemData["Family"];
  parsed = With[{head = familySymbol, familyName = family},
    parsed /. HoldPattern[head[indices__Integer]] :>
      Inactive[Integrate][<|"Family"->familyName,"Powers"->{indices}|>]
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
  problem_?(RecordQ["IBPProblem"])
] := Module[{lines},
  lines = DeleteCases[
    StringTrim[First[StringSplit[#, "#"]]] & /@ StringSplit[text, {"\r\n", "\n"}],
    ""
  ];
  (* One master per line, parsed together as one list: the aliases are
     resolved once for the whole list. *)
  If[lines === {}, {},
    kiraParseOutputExpression["{" <> StringRiffle[lines, ","] <> "}", aliasData, problem]]
];

(* Kira writes no reduction rule for a requested integral that is itself a
   master; it appears only in the master list. Such a target reduces to
   itself. Every other target carries an explicit Kira rule. *)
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
  weight[integral:Inactive[Integrate][_?(RecordQ["FamilyIntegral"])]] := Times @@ MapThread[
    Power,
    {factors, -ibpIntegralEffectivePowers[integral, problemData]}
  ];
  (* Multiplying the target weight into a complete sum with Expand duplicates
     every large common denominator in Kira's coefficients. Keep that weight
     factored. *)
  Map[Function[rule, rule[[1]] -> weight[rule[[1]]] *
    (rule[[2]] /. integral:Inactive[Integrate][_?(RecordQ["FamilyIntegral"])] :> integral/weight[integral])], rules]
];

kiraExecuteReduction[
  workID_,
  context_Association,
  directory_String, write_Function, run_Function
] := Module[{backendData=context["Backend"],
    problem=context["Problem"],paths,process,outputText,masterText,parsedRules,
    masters},
    paths=kiraJobPaths[directory,context["AliasData"]];
    write["jobs.yaml",context["Files"]["Jobs"]];
    process=executionCaptureProcess[run,{"/usr/bin/env","FERMATPATH="<>backendData["FermatExecutable"],
      backendData["Executable"],"--parallel="<>ToString[backendData["Parallel"]],"jobs.yaml"}];
    If[FailureQ[process],Return[process,Module]];
    If[process["ExitCode"]=!=0,
      Return[Failure["KiraReductionExecutionFailed",<|"ProcessResult"->process|>],Module]];
    process=.;
    outputText=kiraOutputPayload[paths["Result"]];
    masterText=kiraOutputPayload[paths["Masters"]];
    If[outputText===$Failed || masterText===$Failed,
      Return[Failure["KiraReductionOutputReadFailed",<||>],Module]];
    parsedRules=kiraParseOutputExpression[outputText,context["AliasData"],problem];
    outputText=.;
    If[FailureQ[parsedRules],Return[parsedRules,Module]];
    masters=kiraParseMasters[masterText,context["AliasData"],problem];masterText=.;
    If[FailureQ[masters],Return[masters,Module]];
    parsedRules=kiraCompleteMasterTargets[parsedRules,masters,problem[[2,"Targets"]]];
    parsedRules=kiraRestorePropagatorNormalization[parsedRules,context];
    <|"ReductionID"->workID,"Reduction"-><|"Results"->parsedRules,"Masters"->masters|>|>
];

(* The reduction job of a problem under a work identifier: its compiled Kira
   context. Preparation does no external execution. A problem Kira does not
   represent (None) is a failure of the job; configuration and construction
   errors propagate. *)
kiraReductionJob[workID_,problem_?(RecordQ["IBPProblem"]),backend_Association] := With[
  {context=kiraReductionContext[problem,backend]},
  Which[FailureQ[context],context,
    context===None,Failure["IBPBackendRepresentationRequired",<|"Problem"->problem|>],
    True,<|"WorkID" -> workID, "KiraInput" -> context|>]];

RunKiraReduction[(KeyValuePattern[{"WorkID" -> workID_, "KiraInput" -> data_Association}]?(RecordQ["KiraJob"]))] := Module[
  {context,backendData},
  context=data;
  backendData=context["Backend"];
  If[!FileExistsQ[backendData["Executable"]] || !FileExistsQ[backendData["FermatExecutable"]],
    Return[Failure["KiraBackendFilesUnavailable",<||>]]];
  backendData=Join[backendData,Map[ExpandFileName,KeyTake[backendData,{"Executable","FermatExecutable"}]]];
  context=Append[context,"Backend"->backendData];
  (* One execution in an invocation-owned directory. Process failures propagate. *)
  executionWithOwnedWorkspace[backendData["JobDirectory"],"kira",
    Function[{directory,write,run},Module[{paths,symmetryDirectory},
      paths=kiraJobPaths[directory,context["AliasData"]];
      If[!TrueQ[Quiet@Check[CreateDirectory[paths["Config"]];True,False]],
        Return[Failure["KiraConfigDirectoryCreationFailed",<||>],Module]];
      write[FileNameJoin[{"config","kinematics.yaml"}],context["Files"]["Kinematics"]];
      write[FileNameJoin[{"config","integralfamilies.yaml"}],context["Files"]["IntegralFamilies"]];
      write["integrals",context["Files"]["Targets"]];
      If[kiraPreserveDirectedDomainQ[context],
        (* run_initiate also imports symmetries. Kira 3 reads these two files
           as the supplied relation set; an empty set keeps the IBP equations
           without imposing transformations of the directed integration domain. *)
        symmetryDirectory=FileNameJoin[{"sectormappings",context["AliasData"]["FamilyName"]}];
        If[!TrueQ[Quiet@Check[
            CreateDirectory[FileNameJoin[{directory,symmetryDirectory}],CreateIntermediateDirectories->True];True,False]],
          Return[Failure["KiraSymmetryDirectoryCreationFailed",<||>],Module]];
        write[FileNameJoin[{symmetryDirectory,"sectorRelations"}],""];
        write[FileNameJoin[{symmetryDirectory,"sectorSymmetries"}],""]];
      kiraExecuteReduction[workID,context,directory,write,run]
    ]]]
];

RunKiraReduction[job_] := Failure[
  "InvalidKiraReductionJob",
  <|"Job" -> HoldForm[job]|>
];
