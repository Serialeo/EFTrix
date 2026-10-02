(* Source-router declaration; implementation is in SourceIntegrals. *)
DefineIntegralReduction["LinearMomentumConstraints", <|
  "Priority" -> 6, "Prepare" -> linearMomentumConstraintsPrepare,
  "Evaluate" -> linearMomentumConstraintsEvaluate|>];
