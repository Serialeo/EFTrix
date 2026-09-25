(* Explicit projection-stage handoff; no discovery, cache lookup or reduction. *)
ClearAll[WriteIBPFamilyInventory, ReadIBPFamilyInventory];

WriteIBPFamilyInventory[path_String, inventory_IBPFamilyInventoryIR] :=
  stageWriteResult[path, inventory, "IBPFamilyInventory"];

WriteIBPFamilyInventory[___] := Failure[
  "ExplicitPathAndIBPFamilyInventoryRequired",
  <||>
];

ReadIBPFamilyInventory[path_String] :=
  stageReadResult[path, "IBPFamilyInventory"];

ReadIBPFamilyInventory[___] := Failure[
  "ExplicitIBPFamilyInventoryPathRequired",
  <||>
];
