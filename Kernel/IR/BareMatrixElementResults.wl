(* The mathematical result stays compact. Report context contains only declared
   notation and the requested order, never source trees. *)
ClearAll[BareMatrixElementValue];

BareMatrixElementValue[BareMatrixElementResult[data_Association]] :=
  data["MatrixElement"];
BareMatrixElementValue[___] := Failure["BareMatrixElementResultRequired",<||>];
