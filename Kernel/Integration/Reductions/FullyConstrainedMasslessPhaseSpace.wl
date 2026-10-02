(* Source-router declaration; implementation is in SourceIntegrals. *)
DefineIntegralReduction["FullyConstrainedMasslessPhaseSpace", <|
  "Priority" -> 5,
  "Prepare" -> fullyConstrainedMasslessPhaseSpacePrepare,
  "Evaluate" -> fullyConstrainedMasslessPhaseSpaceEvaluate
|>];
