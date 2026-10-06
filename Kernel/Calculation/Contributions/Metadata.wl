(* Structural metadata belongs to the whole cut graph, but is NOT a
   Born-relative R/V classification. A cut particle is not an extra emission. *)
contributionStructureTag[cutMultiplicity_Integer, tLoops_Integer, antiTLoops_Integer] :=
  "CutParticles=" <> ToString[cutMultiplicity] <>
    ";BranchLoops(T=" <> ToString[tLoops] <>
    ",AntiT=" <> ToString[antiTLoops] <> ")";

contributionStructureTags[cutMultiplicity_Integer, tLoops_Integer,
    antiTLoops_Integer] := Join[
  {contributionStructureTag[cutMultiplicity, tLoops, antiTLoops]},
  If[cutMultiplicity > 0, {"HasCutParticles"}, {}],
  If[tLoops + antiTLoops > 0, {"HasBranchLoops"}, {}]
];

contributionMetadata[
  cutMultiplicity_Integer,
  tLoops_Integer,
  antiTLoops_Integer,
  forwardGraphLoopOrder_,
  perturbativeOrder_
] /; And @@ (NonNegative /@ {cutMultiplicity, tLoops, antiTLoops}) :=
  <|
    "MetadataScope" -> "CutGraphStructure",
    "CutParticleMultiplicity" -> cutMultiplicity,
    "TotalBranchLoopOrder" -> tLoops + antiTLoops,
    "BranchLoopOrders" -> <|
      "T" -> tLoops,
      "AntiT" -> antiTLoops
    |>,
    "ForwardGraphLoopOrder" -> forwardGraphLoopOrder,
    "PerturbativeOrder" -> perturbativeOrder,
    "StructureTag" -> contributionStructureTag[cutMultiplicity, tLoops, antiTLoops],
    "Tags" -> contributionStructureTags[cutMultiplicity, tLoops, antiTLoops]
  |>;
