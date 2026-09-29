(* Explicit graph-stage data handoff; shared file mechanics live in StageResults. *)
ClearAll[WriteGraphGenerationResult,ReadGraphGenerationResult];
WriteGraphGenerationResult[path_String,result_GraphGenerationResult] :=
  stageWriteResult[path,result,"GraphGeneration"];
WriteGraphGenerationResult[___] := Failure["ExplicitPathAndGraphGenerationResultRequired",<||>];
ReadGraphGenerationResult[path_String] :=
  stageReadResult[path,"GraphGeneration"];
ReadGraphGenerationResult[___] := Failure["ExplicitGraphGenerationPathRequired",<||>];
