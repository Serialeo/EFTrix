(* Blade + FiniteFlow IBP backend. Compile qualifies and renders a direct
   scalar family once; Run consumes that compiled script and qualification
   without reconstructing the backend context. No IntegralTaskIR-to-family
   mapping is implied. *)

ClearAll[
  bladeBackendFailure,
  bladeBackendValidation,
  bladeReductionContext,
  bladeReductionJobContext,
  bladeAliasData,
  bladeReplaceAliases,
  bladeRenderInput,
  bladeRenderIntegral,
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
    "NThreads"
  };
  missing = Select[required, ! KeyExistsQ[data, #] &];
  If[
    StringTrim[revision] === "" || missing =!= {} || Complement[Keys[data],required]=!={} ||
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
  {validatedBackend, qualification, aliases, script},
  validatedBackend = bladeBackendValidation[backend];
  If[FailureQ[validatedBackend], Return[validatedBackend]];
  qualification = QualifyBladeIBPInput[problem, requirements];
  If[FailureQ[qualification], Return[qualification]];
  If[qualification[[2]]["Status"] =!= "Eligible",
    Return[bladeBackendFailure["BladeIBPInputIneligible",
      <|"Reasons" -> qualification[[2]]["Reasons"]|>]]];
  aliases = bladeAliasData[problem];
  script = bladeBuildScript[qualification, backend, aliases];
  If[FailureQ[script], Return[script]];
  <|"Backend" -> validatedBackend, "Qualification" -> qualification,
    "Script" -> script|>
];

bladeReductionJobContext[data_Association] := Module[{required, qualification},
  required = {"Backend", "Qualification", "Script"};
  If[
    Sort[Keys[data]] =!= Sort[required] ||
      ! MatchQ[data["Backend"], _BladeBackend] ||
      ! MatchQ[data["Qualification"], _BackendInputQualificationIR] ||
      ! StringQ[data["Script"]],
    Return[bladeBackendFailure[
      "InvalidBladeReductionJobData",
      <|"Keys" -> Keys[data]|>
    ], Module]
  ];
  qualification = ValidateBackendInputQualificationIR[data["Qualification"]];
  If[
    FailureQ[qualification] ||
      qualification[[2, "Status"]] =!= "Eligible" ||
      ! MatchQ[
        qualification[[2, "Requirements", "Problem"]],
        _IBPReductionProblemIR
      ],
    Return[bladeBackendFailure[
      "InvalidBladeCompiledQualification"
    ], Module]
  ];
  data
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

bladeBuildScript[
  qualification_BackendInputQualificationIR,
  backend_BladeBackend,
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
    ToString[#1, InputForm] <> "->EFTrixBackend`Parameter[" <>
      ToString[First[#2]] <> "]" &,
    aliasData["ParameterAliases"]
  ];
  lines = {
    "jobDirectory=DirectoryName[$InputFileName];",
    "Get[" <> ToString[
      FileNameJoin[{backendData["PackageRoot"], "Blade.wl"}],
      InputForm
    ] <> "];",
    "$BLWorkingDirectory=FileNameJoin[{jobDirectory,\"cache\"}];",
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
      ",p_List]:>EFTrixBackend`Integral[" <> ToString[family, InputForm] <> ",p];",
    If[
      parameterPlaceholderRules === {},
      Null,
      "payload=payload/.{" <> StringRiffle[parameterPlaceholderRules, ","] <> "};"
    ],
    "With[{output=payload},Put[HoldComplete[output],FileNameJoin[{jobDirectory,\"eftrix-blade-result.wl\"}]]];",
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
  BladeReductionJob[workID, context]
];

CompileBladeReductionJob[arguments___] := bladeBackendFailure[
  "InvalidBladeReductionCompileInput", <|"Arguments" -> HoldForm[{arguments}]|>
];

RunBladeReduction[job:BladeReductionJob[workID_,data_Association]] := Module[
  {context,backend,backendData,problem,problemData},
  context=bladeReductionJobContext[data];If[FailureQ[context],Return[context]];
  backend=context["Backend"];backendData=backend[[2]];
  problem=context["Qualification"][[2,"Requirements","Problem"]];problemData=problem[[2]];
  If[!FileExistsQ[backendData["WolframKernel"]] ||
      !FileExistsQ[FileNameJoin[{backendData["PackageRoot"],"Blade.wl"}]],
    Return[bladeBackendFailure["BladeBackendFilesUnavailable"]]];
  executionWithOwnedWorkspace[backendData["JobDirectory"],"blade",Function[{directory,write,run},Module[
    {scriptPath,resultPath,process,held,payload,parameters,parsed,result,validation},
    scriptPath=write["eftrix-blade.wl",context["Script"]];
    resultPath=FileNameJoin[{directory,"eftrix-blade-result.wl"}];
    process=executionCaptureProcess[run,{backendData["WolframKernel"],"-noprompt","-script",scriptPath}];
    If[FailureQ[process],Return[process,Module]];
    If[process["ExitCode"]=!=0 || !FileExistsQ[resultPath],
      Return[bladeBackendFailure["BladeReductionExecutionFailed",<|"ProcessResult"->process|>],Module]];
    process=.;
    held=Quiet@Check[Get[resultPath],$Failed];
    If[!MatchQ[held,HoldComplete[_Association]],
      Return[bladeBackendFailure["BladeResultReadFailed"],Module]];
    payload=held[[1]];held=.;parameters=problemData["Parameters"];
    payload=payload/.{
      EFTrixBackend`Parameter[index_Integer]:>If[1<=index<=Length[parameters],
        parameters[[index]],Missing["InvalidBladeParameter",index]],
      EFTrixBackend`Integral[family_String,powers_List]:>IBPIntegralIR[family,powers]};
    parsed=bladeResultPayloadValidation[payload,problem];If[FailureQ[parsed],Return[parsed,Module]];
    payload=.;
    result=IBPReductionResultIR[workID,<|"ProblemID"->problem[[1]],
      "Results"->parsed["Results"],"Masters"->parsed["Masters"],
      "Backend"-><|"Name"->"Blade","Revision"->backend[[1]],"NThreads"->backendData["NThreads"]|>,
      "ProblemSignature"->Hash[problem,"SHA256"]|>];
    validation=ValidateIBPReductionResultIR[result];If[FailureQ[validation],validation,result]
  ]]]
];

RunBladeReduction[job_] := bladeBackendFailure[
  "InvalidBladeReductionJob",
  <|"Job" -> HoldForm[job]|>
];
