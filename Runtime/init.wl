(* Runtime configuration only: no physics defaults or backend adapters. *)
BeginPackage["EFTrixRuntime`"];

$Configuration::usage = "$Configuration contains the current EFTrix source and explicit external-tool paths. Configured paths do not imply that a tool is installed or that an EFTrix adapter exists.";
$Configuration::source = "Cannot load the EFTrix package at `1`.";

Begin["`Private`"];

requiredEnvironment[name_String] := With[{value = Environment[name]},
  If[StringQ[value] && StringLength[value] > 0, value,
    WriteString[$Output, "Missing runtime environment variable: " <> name <> "\n"];
    Quit[78]
  ]
];

$Configuration = <|
  "SourceRoot" -> requiredEnvironment["EFTRIX_SOURCE_ROOT"],
  "SoftwareRoot" -> requiredEnvironment["EFTRIX_SOFTWARE_ROOT"],
  "Executables" -> <|
    "WolframKernel" -> requiredEnvironment["EFTRIX_WOLFRAM_KERNEL"],
    "QGRAF" -> requiredEnvironment["EFTRIX_QGRAF"],
    "FORM" -> requiredEnvironment["EFTRIX_FORM"],
    "TFORM" -> requiredEnvironment["EFTRIX_TFORM"],
    "Kira" -> requiredEnvironment["EFTRIX_KIRA"],
    "Singular" -> requiredEnvironment["EFTRIX_SINGULAR"],
    "Fermat" -> requiredEnvironment["EFTRIX_FERMAT"]
  |>,
  "WolframPackages" -> <|
    "FiniteFlow" -> FileNameJoin[{requiredEnvironment["EFTRIX_FINITEFLOW_WOLFRAM_ROOT"], "mathlink", "FiniteFlow.m"}],
    "Blade" -> FileNameJoin[{requiredEnvironment["EFTRIX_BLADE_ROOT"], "Blade.wl"}],
    "NeatIBP" -> requiredEnvironment["EFTRIX_NEATIBP_ROOT"],
    "FeynCalc" -> FileNameJoin[{requiredEnvironment["EFTRIX_FEYNCALC_ROOT"], "FeynCalc.m"}]
  |>,
  "LibraryDirectories" -> {requiredEnvironment["EFTRIX_FINITEFLOW_WOLFRAM_ROOT"]}
|>;

sourceFile = FileNameJoin[{$Configuration["SourceRoot"], "Kernel", "EFTrix.wl"}];
If[!FileExistsQ[sourceFile], Message[$Configuration::source, sourceFile]; Quit[66]];

(* Make optional packages discoverable without loading their contexts. *)
$Path = DeleteDuplicates[Join[
  {FileNameJoin[{$Configuration["SourceRoot"], "Kernel"}]},
  Select[{
    DirectoryName[$Configuration["WolframPackages"]["FiniteFlow"]],
    DirectoryName[$Configuration["WolframPackages"]["Blade"]],
    DirectoryName[requiredEnvironment["EFTRIX_FEYNCALC_ROOT"]]
  }, DirectoryQ],
  $Path
]];
$LibraryPath = DeleteDuplicates[Join[
  Select[$Configuration["LibraryDirectories"], DirectoryQ], $LibraryPath
]];

End[];
EndPackage[];

(* Execute Get outside the private context so symbols loaded by the source are
   resolved exactly as in an ordinary top-level EFTrix session. *)
If[Check[Get[EFTrixRuntime`Private`sourceFile], $Failed] === $Failed,
  Message[EFTrixRuntime`$Configuration::source, EFTrixRuntime`Private`sourceFile];
  Quit[65]
];
