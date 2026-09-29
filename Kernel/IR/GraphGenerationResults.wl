(* Join retained cuts to their forward topology for the current operation.
   The graph stage owns this relationship; consumers use it as produced. *)
ClearAll[graphGenerationResolveCuts];

graphGenerationResolveCuts[GraphGenerationResult[data_Association]] := Module[
  {byID,scheme},
  byID=AssociationThread[First/@data["ForwardGraphs"],data["ForwardGraphs"]];
  scheme=data["CutScheme"];
  Map[Function[cut,Module[{forward},
    forward=Lookup[byID,Key[cut[[1,1]]]];
    CutGraphIR[cut[[1]],Join[cut[[2]],<|
      "ForwardGraph"->forward,
      "CutSchemeID"->scheme[[1]],
      "MomentumSpace"->scheme[[2,"MomentumSpace"]],
      "WeightFactors"->Append[cut[[2,"WeightFactors"]],
        "DiagramCombinatorialFactor"->forward[[2,"CombinatorialFactor"]]]
    |>]]]],data["CutGraphs"]]
];
