(* Blade + FiniteFlow IBP backend. Compile checks and renders a direct
   scalar family once; Run consumes that compiled script and problem
   without reconstructing the backend context. No IntegralTaskIR-to-family
   mapping is implied. *)

ClearAll[
  bladeBackendFailure,
  bladeBackendValidation,
  bladeReductionContext,
  bladeAliasData,
  bladeReplaceAliases,
  bladeRenderInput,
  bladeRenderIntegral,
  bladeBuildScript,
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

bladeReductionContext[problem_IBPReductionProblemIR, backend_] := Module[
  {aliases, script},
  If[!bladeIBPInputQ[problem], Return[None]];
  aliases = bladeAliasData[problem];
  script = bladeBuildScript[problem, backend, aliases];
  <|"Backend" -> backend, "Problem" -> problem, "Script" -> script|>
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
    "ParameterAliases" -> parameterAliases,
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

bladeRenderIntegral[IBPIntegralIR[_,powers_List],familyAlias_Symbol] :=
  "BL[" <> ToString[familyAlias,InputForm] <> "," <> ToString[powers,InputForm] <> "]";

bladeBuildScript[
  problem_IBPReductionProblemIR,
  backend_BladeBackend,
  aliasData_Association
] := Module[
  {
    problemData,
    backendData,
    family,
    familyAlias,
    targetStrings,
    preferredStrings,
    parameterPlaceholderRules,
    lines
  },
  problemData = problem[[2]];
  backendData = backend[[2]];
  family = problemData["Family"];
  familyAlias = aliasData["FamilyAlias"];
  targetStrings = bladeRenderIntegral[#, familyAlias] & /@ problemData["Targets"];
  preferredStrings = bladeRenderIntegral[#, familyAlias] & /@
    problemData["PreferredIntegrals"];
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
    "If[Head[Export[FileNameJoin[{jobDirectory,\"eftrix-blade-result.wxf\"}],payload,\"WXF\"]]=!=String,Exit[73]];",
    "If[!FreeQ[payload,$Failed|_Failure],Exit[72]];",
    "Exit[0];"
  };
  StringRiffle[DeleteCases[lines, Null], "\n"] <> "\n"
];

CompileBladeReductionJob[
  workID_, problem_IBPReductionProblemIR, backend_BladeBackend
] := Module[{context, validatedBackend},
  validatedBackend = bladeBackendValidation[backend];
  If[FailureQ[validatedBackend], Return[validatedBackend]];
  context = bladeReductionContext[problem, validatedBackend];
  If[context===None,Return[None]];
  BladeReductionJob[workID, context]
];

CompileBladeReductionJob[arguments___] := bladeBackendFailure[
  "InvalidBladeReductionCompileInput", <|"Arguments" -> HoldForm[{arguments}]|>
];

RunBladeReduction[BladeReductionJob[workID_,data_Association]] := Module[
  {context,backend,backendData,problem,problemData},
  context=data;
  backend=context["Backend"];backendData=backend[[2]];
  problem=context["Problem"];problemData=problem[[2]];
  If[!FileExistsQ[backendData["WolframKernel"]] ||
      !FileExistsQ[FileNameJoin[{backendData["PackageRoot"],"Blade.wl"}]],
    Return[bladeBackendFailure["BladeBackendFilesUnavailable"]]];
  executionWithOwnedWorkspace[backendData["JobDirectory"],"blade",Function[{directory,write,run},Module[
    {scriptPath,resultPath,process,bytes,held,payload,parameters},
    scriptPath=write["eftrix-blade.wl",context["Script"]];
    resultPath=FileNameJoin[{directory,"eftrix-blade-result.wxf"}];
    process=executionCaptureProcess[run,{backendData["WolframKernel"],"-noprompt","-script",scriptPath}];
    If[FailureQ[process],Return[process,Module]];
    If[process["ExitCode"]=!=0 || !FileExistsQ[resultPath],
      Return[bladeBackendFailure["BladeReductionExecutionFailed",<|"ProcessResult"->process|>],Module]];
    process=.;
    bytes=Quiet@Check[ReadByteArray[resultPath],$Failed];
    If[Head[bytes]=!=ByteArray,
      Return[bladeBackendFailure["BladeResultReadFailed"],Module]];
    held=Quiet@Check[BinaryDeserialize[bytes,HoldComplete],$Failed];
    If[held===$Failed,
      Return[bladeBackendFailure["BladeResultReadFailed"],Module]];
    payload=ReleaseHold[held];held=.;parameters=problemData["Parameters"];
    payload=payload/.{
      EFTrixBackend`Parameter[index_Integer]:>parameters[[index]],
      EFTrixBackend`Integral[family_String,powers_List]:>IBPIntegralIR[family,powers]};
    IBPReductionResultIR[workID,<|"ProblemID"->problem[[1]],
      "Results"->Thread[problemData["Targets"]->payload["Results"]],"Masters"->payload["Masters"],
      "Backend"-><|"Name"->"Blade","Revision"->backend[[1]],"NThreads"->backendData["NThreads"]|>|>]
  ]]]
];

RunBladeReduction[job_] := bladeBackendFailure[
  "InvalidBladeReductionJob",
  <|"Job" -> HoldForm[job]|>
];
