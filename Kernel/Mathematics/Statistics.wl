(* Generic Grassmann-sign combinatorics on a fully resolved graph view. *)

ClearAll[
  statisticsOccurrencePairs,
  statisticsPairCrossingQ,
  statisticsOpenChainCrossingCount,
  statisticsOddSlotConnections,
  statisticsOddLineGraph,
  statisticsClosedOddComponents,
  statisticsDirectedEdge,
  statisticsChains,
  statisticsSignFromResolvedGraph
];

statisticsOccurrencePairs[{}] := {};

statisticsOccurrencePairs[occurrences_List] := Map[
  Function[edgeLabel,
    Sort@Flatten@Position[
      Lookup[occurrences, "EdgeLabel"],
      edgeLabel
    ]
  ],
  DeleteDuplicates[Lookup[occurrences, "EdgeLabel"]]
];

statisticsPairCrossingQ[{{a_, b_}, {c_, d_}}] :=
  (a < c < b < d) || (c < a < d < b);

statisticsOpenChainCrossingCount[
  occurrences_List,
  components_List,
  closedComponents_List
] := Module[{openComponents, occurrenceLabels, positionsForEdge},
  openComponents = Complement[components, closedComponents];
  occurrenceLabels = Lookup[occurrences, "EdgeLabel"];
  positionsForEdge[edge_] := Flatten@Position[occurrenceLabels, edge];
  Total@Flatten[
    Map[
      Function[componentPair,
        Count[
          Flatten[
            Outer[
              Function[{leftEdge, rightEdge},
                With[
                  {
                    leftPair = positionsForEdge[leftEdge],
                    rightPair = positionsForEdge[rightEdge]
                  },
                  If[
                    Length[leftPair] === 2 && Length[rightPair] === 2,
                    statisticsPairCrossingQ[{leftPair, rightPair}],
                    False
                  ]
                ]
              ],
              componentPair[[1]],
              componentPair[[2]],
              1
            ],
            1
          ],
          True
        ]
      ],
      Subsets[openComponents, {2}]
    ],
    1
  ]
];

statisticsOddSlotConnections[occurrences_List] := Flatten[
  Partition[Lookup[#, "EdgeLabel"], 2] & /@
    GatherBy[occurrences, Lookup[#, "VertexLabel"] &],
  1
];

statisticsOddLineGraph[edgeLabels_List, connections_List] := Graph[
  edgeLabels,
  UndirectedEdge @@@ connections
];

statisticsClosedOddComponents[
  lineGraph_Graph,
  components_List,
  sourceEdgeLabels_List
] := Select[
  components,
  Intersection[#, sourceEdgeLabels] === {} &&
    And @@ (VertexDegree[lineGraph, #] === 2 & /@ #) &
];

statisticsDirectedEdge[records_List, edgeLabel_] := SelectFirst[
  records,
  SameQ[Lookup[#, "EdgeLabel", Missing["NotSpecified"]], edgeLabel] &,
  Missing["DirectedEdgeNotAvailable", edgeLabel]
];

statisticsChains[
  components_List,
  closedComponents_List,
  directedEdges_List
] := Map[
  <|
    "EdgeLabels" -> #,
    "DirectedEdges" -> (statisticsDirectedEdge[directedEdges, #1] & /@ #)
  |> &,
  Complement[components, closedComponents]
];

statisticsSignFromResolvedGraph[data_Association] := Module[
  {
    requiredKeys,
    missingKeys,
    occurrences,
    pairs,
    connections,
    lineGraph,
    components,
    closedComponents,
    crossings,
    chains,
    value
  },
  requiredKeys = {
    "CutGraphID", "ConventionID", "BranchOrder", "ExternalSourceOrder",
    "PairingCrossingFactor", "ClosedCycleFactor", "Occurrences",
    "OddEdgeLabels", "SourceEdgeLabels", "DirectedEdges"
  };
  missingKeys = Select[requiredKeys, ! KeyExistsQ[data, #] &];
  If[missingKeys =!= {},
    Return[Failure[
      "IncompleteResolvedStatisticsGraph",
      <|"MissingKeys" -> missingKeys|>
    ]]
  ];
  occurrences = data["Occurrences"];
  pairs = statisticsOccurrencePairs[occurrences];
  connections = statisticsOddSlotConnections[occurrences];
  lineGraph = statisticsOddLineGraph[data["OddEdgeLabels"], connections];
  components = ConnectedComponents[lineGraph];
  closedComponents = statisticsClosedOddComponents[
    lineGraph,
    components,
    data["SourceEdgeLabels"]
  ];
  crossings = statisticsOpenChainCrossingCount[
    occurrences,
    components,
    closedComponents
  ];
  chains = statisticsChains[
    components,
    closedComponents,
    data["DirectedEdges"]
  ];
  If[! FreeQ[chains, _Missing],
    Return[Failure[
      "IncompleteDirectedStatisticsGraph",
      <|"DirectedChains" -> chains|>
    ]]
  ];
  value = data["PairingCrossingFactor"]^crossings *
    data["ClosedCycleFactor"]^Length[closedComponents];
  StatisticsSignIR[
    value,
    <|
      "CutGraphID" -> data["CutGraphID"],
      "ConventionID" -> data["ConventionID"],
      "BranchOrder" -> data["BranchOrder"],
      "ExternalSourceOrder" -> data["ExternalSourceOrder"],
      "Occurrences" -> occurrences,
      "Pairings" -> pairs,
      "CrossingCount" -> crossings,
      "OrderedSlotConnections" -> connections,
      "ExternalSourceEdgeLabels" -> data["SourceEdgeLabels"],
      "ClosedOddComponents" -> closedComponents,
      "DirectedChains" -> chains
    |>
  ]
];
