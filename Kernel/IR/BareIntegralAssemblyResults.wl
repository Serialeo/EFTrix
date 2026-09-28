(* A completed assembly stage contains unevaluated mathematics and a compact
   readable contribution map. It is consumed as produced. *)
ClearAll[BareIntegralAssemblyTasks];

BareIntegralAssemblyTasks[BareIntegralAssemblyResult[data_Association]] :=
  If[MatchQ[Lookup[data,"IntegralTasks",None],{___IntegralTaskIR}],data["IntegralTasks"],
    Failure["BareAssemblyIntegralTasksRequired",<||>]];
BareIntegralAssemblyTasks[___] := Failure["BareIntegralAssemblyResultRequired",<||>];
