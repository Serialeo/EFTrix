(* The mathematical result stays compact. Report context contains only declared
   notation and the requested order, never source trees. *)
ClearAll[BareMatrixElementValue];

BareMatrixElementValue[BareMatrixElementResult[data_Association]] :=
  If[MatchQ[Lookup[data,"MatrixElement",None],BareMatrixElementIR["IntegratedBareMatrixElement",_Association]],
    data["MatrixElement"],Failure["BareMatrixElementValueRequired",<||>]];
BareMatrixElementValue[___] := Failure["BareMatrixElementResultRequired",<||>];
