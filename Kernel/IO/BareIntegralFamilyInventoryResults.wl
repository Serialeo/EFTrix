(* Explicit family-stage handoff; no discovery, cache lookup or reduction. *)
ClearAll[WriteBareIntegralFamilyInventoryResult,ReadBareIntegralFamilyInventoryResult];
WriteBareIntegralFamilyInventoryResult[path_String,result_BareIntegralFamilyInventoryResult] :=
  stageWriteResult[path,result,"BareIntegralFamilyInventory"];
WriteBareIntegralFamilyInventoryResult[___] := Failure["ExplicitPathAndBareIntegralFamilyInventoryResultRequired",<||>];
ReadBareIntegralFamilyInventoryResult[path_String] :=
  stageReadResult[path,"BareIntegralFamilyInventory"];
ReadBareIntegralFamilyInventoryResult[___] := Failure["ExplicitBareIntegralFamilyInventoryPathRequired",<||>];
