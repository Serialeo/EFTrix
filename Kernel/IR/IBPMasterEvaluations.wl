(* A master-evaluation remainder is the unresolved mathematical family
   problem, not a solver status. Completed values and remaining masters form
   an exact partition of the masters required by the reduction targets. *)

ClearAll[
  ibpMasterEvaluationFailure,
  ibpMasterEvaluationIntegral
];

ibpMasterEvaluationFailure[tag_, data_Association : <||>] := Failure[tag, data];

ibpMasterEvaluationIntegral[
  FamilyIntegralEvaluationIR[_, data_Association]
] := Lookup[data, "Integral", Missing["NotSpecified"]];
