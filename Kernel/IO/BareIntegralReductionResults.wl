(* Explicit stage handoff, using the current source contract. *)
ClearAll[WriteBareIntegralReductionResult,ReadBareIntegralReductionResult];
WriteBareIntegralReductionResult[path_String,result_BareIntegralReductionResult] :=
  stageWriteResult[path,result,"BareIntegralReduction"];
WriteBareIntegralReductionResult[___] := Failure["ExplicitPathAndBareIntegralReductionResultRequired",<||>];
ReadBareIntegralReductionResult[path_String] :=
  stageReadResult[path,"BareIntegralReduction"];
ReadBareIntegralReductionResult[___] := Failure["ExplicitBareIntegralReductionPathRequired",<||>];
