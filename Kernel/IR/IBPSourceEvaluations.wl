(* Failure constructor for source results assembled from exact family reductions. *)
ClearAll[ibpSourceEvaluationFailure];
ibpSourceEvaluationFailure[tag_,data_Association:<||>] := Failure[tag,data];
