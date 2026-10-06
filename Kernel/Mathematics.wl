(* Standalone mathematics: importing a completed 02 integral requires no
   model, FeynCalc, graph definitions or physical expression registry. *)
BeginPackage["EFTrix`Mathematics`"];
Scan[Symbol["EFTrix`"<>#]&,
  Get[FileNameJoin[{DirectoryName[$InputFileName],"Mathematics","PublicSymbols.wl"}]]];
PrependTo[$ContextPath,"EFTrix`"];
Begin["EFTrix`Private`"];
$EFTrixKernelDirectory=DirectoryName[$InputFileName];
$EFTrixMathematicsFiles=Get[FileNameJoin[{$EFTrixKernelDirectory,"Mathematics","ImplementationFiles.wl"}]];
Module[{file,result,tag},Catch[
  Scan[Function[parts,
    file=FileNameJoin[Prepend[parts,$EFTrixKernelDirectory]];
    result=CheckAbort[Check[Get[file],$Failed],$Aborted];
    If[FailureQ[result] || result===$Failed || result===$Aborted,
      $integralReductionCompilationStatus=If[result===$Failed || result===$Aborted,
        Failure["EFTrixImplementationLoadFailed",<|"File"->file,"Result"->result|>],result];
      Throw[False,tag]]],$EFTrixMathematicsFiles];
  Scan[Function[path,
    result=integralLoadReductionModule[path];
    If[FailureQ[result],$integralReductionCompilationStatus=result;Throw[False,tag]]],
    Sort[FileNames["*.wl",FileNameJoin[{$EFTrixKernelDirectory,"Integration","Reductions"}]]]];
  integralCompileReductionModules[],tag]];
End[];
EndPackage[];

If[!MemberQ[$ContextPath,"EFTrix`"],PrependTo[$ContextPath,"EFTrix`"]];
