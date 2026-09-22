(* Explicit stage handoff, using the current source contract. *)
ClearAll[WriteBareIntegralReductionResult,ReadBareIntegralReductionResult];
WriteBareIntegralReductionResult[path_String,result_BareIntegralReductionResult] :=
  stageWriteResult[path,result,"BareIntegralReduction",ValidateBareIntegralReductionResult];
WriteBareIntegralReductionResult[___] := Failure["ExplicitPathAndBareIntegralReductionResultRequired",<||>];
ReadBareIntegralReductionResult[path_String] :=
  stageReadResult[path,BareIntegralReductionResult,"BareIntegralReduction",ValidateBareIntegralReductionResult];
ReadBareIntegralReductionResult[___] := Failure["ExplicitBareIntegralReductionPathRequired",<||>];
