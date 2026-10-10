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

configuredEnvironment[name_String] := With[{value=Environment[name]},
  If[StringQ[value] && StringLength[value]>0,value,Missing["NotConfigured"]]
];
configuredPaths[declarations_Association] := Select[
  Map[configuredEnvironment,declarations],StringQ
];
packagePaths=FileNameJoin[{#,"FeynCalc.m"}]&/@configuredPaths[<|"FeynCalc"->"EFTRIX_FEYNCALC_ROOT"|>];
$Configuration = <|
  "SourceRoot" -> requiredEnvironment["EFTRIX_SOURCE_ROOT"],
  "Executables" -> Join[<|"WolframKernel"->requiredEnvironment["EFTRIX_WOLFRAM_KERNEL"]|>,
    configuredPaths[<|"QGRAF"->"EFTRIX_QGRAF","FORM"->"EFTRIX_FORM",
      "TFORM"->"EFTRIX_TFORM","Kira"->"EFTRIX_KIRA","Fermat"->"EFTRIX_FERMAT"|>]],
  "WolframPackages" -> packagePaths
|>;

sourceFile = FileNameJoin[{$Configuration["SourceRoot"], "Kernel", "EFTrix.wl"}];
If[!FileExistsQ[sourceFile], Message[$Configuration::source, sourceFile]; Quit[66]];

(* Optional backend packages are not loaded or made global dependencies of
   an EFTrix session. Their configured paths remain available to explicit use. *)
$Path = DeleteDuplicates[Prepend[$Path,FileNameJoin[{$Configuration["SourceRoot"],"Kernel"}]]];

End[];
EndPackage[];

(* Execute Get outside the private context so symbols loaded by the source are
   resolved exactly as in an ordinary top-level EFTrix session. *)
If[Check[Get[EFTrixRuntime`Private`sourceFile], $Failed] === $Failed,
  Message[EFTrixRuntime`$Configuration::source, EFTrixRuntime`Private`sourceFile];
  Quit[65]
];
