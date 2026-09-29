(* A completed assembly stage contains unevaluated mathematics and a compact
   readable contribution map. It is consumed as produced. *)
ClearAll[BareIntegralAssemblyTasks];

BareIntegralAssemblyTasks[BareIntegralAssemblyResult[data_Association]] :=
  data["IntegralTasks"];
BareIntegralAssemblyTasks[___] := Failure["BareIntegralAssemblyResultRequired",<||>];
