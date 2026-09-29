(* Explicit paths only; no discovery, checkpoint state or stored answers. *)
ClearAll[WriteBareIntegralAssemblyResult,ReadBareIntegralAssemblyResult];
WriteBareIntegralAssemblyResult[path_String,result_BareIntegralAssemblyResult] :=
  stageWriteResult[path,result,"BareIntegralAssembly"];
WriteBareIntegralAssemblyResult[___] := Failure["ExplicitPathAndBareIntegralAssemblyResultRequired",<||>];
ReadBareIntegralAssemblyResult[path_String] :=
  stageReadResult[path,"BareIntegralAssembly"];
ReadBareIntegralAssemblyResult[___] := Failure["ExplicitBareIntegralAssemblyPathRequired",<||>];
