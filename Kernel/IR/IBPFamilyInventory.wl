(* Failure constructor for exact IBP reduction-family classification. *)
ClearAll[ibpFamilyInventoryFailure];

ibpFamilyInventoryFailure[tag_, data_Association : <||>] := Failure[tag, data];
