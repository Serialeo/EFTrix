(* Explicit final-stage delivery; the writer and reader only inspect data. *)
ClearAll[WriteBareMatrixElementResult,ReadBareMatrixElementResult];
WriteBareMatrixElementResult[path_String,result_BareMatrixElementResult] :=
  stageWriteResult[path,result,"BareMatrixElement",ValidateBareMatrixElementResult];
WriteBareMatrixElementResult[___] := Failure["ExplicitPathAndBareMatrixElementResultRequired",<||>];
ReadBareMatrixElementResult[path_String] :=
  stageReadResult[path,BareMatrixElementResult,"BareMatrixElement",ValidateBareMatrixElementResult];
ReadBareMatrixElementResult[___] := Failure["ExplicitBareMatrixElementPathRequired",<||>];
