(* Explicit stage-file I/O only. No default path, discovery or cache lookup.
   The WXF envelope contains bytes and their digest, not executable source. *)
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

stageWriteResult[path_String,result_,tag_String,validate_Symbol] := Module[{valid,bytes,definitions},
  valid=validate[result];If[FailureQ[valid],Return[valid]];
  definitions=stageDataDefinitionCheck[With[{value=result},HoldComplete[value]]];
  If[FailureQ[definitions],Return[definitions]];
  bytes=Quiet@Check[BinarySerialize[result],$Failed];
  If[Head[bytes]=!=ByteArray,Return[Failure[tag<>"SerializationFailed",<||>]]];
  stageWriteFile[path,{"EFTrix"<>tag,Hash[bytes,"SHA256"],bytes},"WXF"]
];

stageReadResult[path_String,head_Symbol,tag_String,validate_Symbol] := Module[
  {bytes,held,envelope,payload,result,signature,definitions},
  bytes=Quiet@Check[ReadByteArray[path],$Failed];
  If[Head[bytes]=!=ByteArray,Return[Failure[tag<>"ReadFailed",<|"Path"->path|>]]];
  held=Quiet@Check[BinaryDeserialize[bytes,HoldComplete],$Failed];
  If[!With[{label="EFTrix"<>tag},MatchQ[held,HoldComplete[{label,_Integer,_ByteArray}]]],
    Return[Failure["Invalid"<>tag<>"File",<|"Path"->path|>]]];
  envelope=ReleaseHold[held];
  If[Hash[envelope[[3]],"SHA256"]=!=envelope[[2]],
    Return[Failure[tag<>"FileContentMismatch",<|"Path"->path|>]]];
  payload=Quiet@Check[BinaryDeserialize[envelope[[3]],HoldComplete],$Failed];
  If[!With[{h=head},MatchQ[payload,HoldComplete[h[_Association]]]],
    Return[Failure["Invalid"<>tag<>"File",<|"Path"->path|>]]];
  signature=Quiet@Check[Extract[payload,{1,1,Key["SourceSignature"]},HoldComplete],$Failed];
  If[signature=!=With[{current=stageResultSourceSignature[]},HoldComplete[current]],
    Return[Failure[tag<>"SourceMismatch",<|"Path"->path|>]]];
  definitions=stageDataDefinitionCheck[payload];If[FailureQ[definitions],Return[definitions]];
  result=ReleaseHold[payload];
  If[With[{value=result},HoldComplete[value]]=!=payload,
    Return[Failure[tag<>"ReadChangedData",<|"Path"->path|>]]];
  validate[result]
];
