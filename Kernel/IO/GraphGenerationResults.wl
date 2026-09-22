(* Explicit graph-stage data handoff; shared file mechanics live in StageResults. *)
ClearAll[WriteGraphGenerationResult,ReadGraphGenerationResult];
WriteGraphGenerationResult[path_String,result_GraphGenerationResult] :=
  stageWriteResult[path,result,"GraphGeneration",ValidateGraphGenerationResult];
WriteGraphGenerationResult[___] := Failure["ExplicitPathAndGraphGenerationResultRequired",<||>];
ReadGraphGenerationResult[path_String] :=
  stageReadResult[path,GraphGenerationResult,"GraphGeneration",ValidateGraphGenerationResult];
ReadGraphGenerationResult[___] := Failure["ExplicitGraphGenerationPathRequired",<||>];
