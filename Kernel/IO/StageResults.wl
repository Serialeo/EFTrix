(* Explicit stage-file I/O only. No default path, discovery or cache lookup. *)
ClearAll[stageWriteFile,stageDefinedExternalQ,
  stageDataDefinitionCheck,stageWriteResult,stageReadResult];

SetAttributes[stageDefinedExternalQ,HoldAllComplete];
stageDefinedExternalQ[s_Symbol] :=
  !MemberQ[{"System`","EFTrix`"},Context[Unevaluated[s]]] &&
    (OwnValues[s]=!={} || DownValues[s]=!={} || UpValues[s]=!={} || SubValues[s]=!={});
stageDataDefinitionCheck[held_HoldComplete] := Module[{symbols},
  symbols=DeleteDuplicates@Cases[held,s_Symbol:>HoldComplete[s],{0,Infinity},Heads->True];
  If[AnyTrue[symbols,Replace[#,HoldComplete[s_Symbol]:>stageDefinedExternalQ[s]]&],
    Failure["StageDataExternalDefinitions",<|
      "MessageTemplate"->"Stage data must contain explicit definitions and unassigned parameters; external symbol definitions would change its meaning between sessions."|>],True]
];

stageWriteFile[path_String,value_,format_String] := Module[
  {target,temp=None,created,result,cleanup,cleaned},
  target=ExpandFileName[path];
  If[FileExistsQ[target],Return[Failure["StageOutputAlreadyExists",<|"Path"->target|>]]];
  If[!DirectoryQ[DirectoryName[target]],
    Return[Failure["StageOutputDirectoryRequired",<|"Path"->target|>]]];
  cleanup[] := If[StringQ[temp] && FileExistsQ[temp],
    If[TrueQ[Quiet@Check[DeleteFile[temp];True,False]],True,
      Failure["StageOutputCleanupFailed",<|"Path"->temp|>]],True];
  result=CheckAbort[
    created=Quiet@Check[CreateFile[FileNameJoin[{DirectoryName[target],
      ".eftrix-stage-"<>CreateUUID[]}]],$Failed];
    If[!StringQ[created],Failure["StageOutputCreationFailed",<|"Path"->target|>],
      temp=created;
      If[!StringQ[Quiet@Check[If[format==="Text",Export[temp,value,"Text",CharacterEncoding->"UTF-8"],Export[temp,value,format]],$Failed]],
        Failure["StageOutputWriteFailed",<|"Path"->target|>],
        If[StringQ[Quiet@Check[RenameFile[temp,target,OverwriteTarget->False],$Failed]],
          target,Failure["StageOutputPublishFailed",<|"Path"->target|>]]]],
    cleaned=cleanup[];If[FailureQ[cleaned],Print[cleaned]];Abort[]];
  cleaned=cleanup[];
  If[FailureQ[cleaned],Failure["StageOutputCleanupFailed",<|"Cause"->cleaned,"Result"->result|>],result]
];

(* A stage file holds exactly the result produced upstream. Reading trusts that
   upstream: no digest, source binding or structural re-validation. Ordinary
   WXF import evaluates the payload as a fresh expression. *)
stageWriteResult[path_String,result_,tag_String] := stageWriteFile[path,result,"WXF"];

stageReadResult[path_String,tag_String] := Module[{result},
  result=Quiet@Check[Import[path,"WXF"],$Failed];
  If[result===$Failed,Failure[tag<>"ReadFailed",<|"Path"->path|>],result]
];
