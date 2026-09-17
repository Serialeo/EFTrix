ClearAll[
  graphIRStableKey,
  graphIRCanonicalData,
  graphIRVertexColor,
  graphIREdgeColor,
  graphIRVertexNode,
  graphIREdgeNode,
  graphIRColorAnchor,
  graphIRNodeColorPairs,
  graphIRColorRank,
  graphIRIncidenceArcs,
  graphIRColorArcs,
  graphIRCanonicalIncidenceContent
];

graphIRStableKey[expr_] := ToString[FullForm[expr], InputForm];

graphIRCanonicalData[association_Association] := KeySort@Map[
  graphIRCanonicalData,
  association
];

graphIRCanonicalData[list_List] := graphIRCanonicalData /@ list;

graphIRCanonicalData[expr_] := expr;

graphIRVertexColor[
  GraphVertexIR[_, data_Association]
] := graphIRCanonicalData[data["CanonicalColor"]];

graphIREdgeColor[
  GraphEdgeIR[_, data_Association]
] := graphIRCanonicalData[data["CanonicalColor"]];

graphIRVertexNode[GraphVertexIR[vertexID_, _Association]] := {
  "VertexNode",
  vertexID
};

graphIREdgeNode[GraphEdgeIR[edgeID_, _Association]] := {
  "EdgeNode",
  edgeID
};

graphIRColorAnchor[colorRank_] := {"ColorAnchor", colorRank};

graphIRNodeColorPairs[
  ForwardGraphIR[_, data_Association]
] := Join[
  ({graphIRVertexNode[#], graphIRVertexColor[#]} &) /@
    data["Vertices"],
  ({graphIREdgeNode[#], graphIREdgeColor[#]} &) /@
    data["Edges"]
];

graphIRColorRank[colors_List, color_] := First@FirstPosition[
  colors,
  color
];

graphIRIncidenceArcs[
  ForwardGraphIR[_, data_Association]
] := Flatten[
  Map[
    Function[edge,
      With[
        {edgeData = edge[[2]], edgeNode = graphIREdgeNode[edge]},
        {
          DirectedEdge[
            {"VertexNode", edgeData["Source"]},
            edgeNode
          ],
          DirectedEdge[
            edgeNode,
            {"VertexNode", edgeData["Target"]}
          ]
        }
      ]
    ],
    data["Edges"]
  ]
];

graphIRColorArcs[
  nodeColorPairs_List,
  colors_List
] := Module[{anchors},
  anchors = graphIRColorAnchor /@ Range[Length[colors]];
  Join[
    DirectedEdge[
      #[[1]],
      graphIRColorAnchor[graphIRColorRank[colors, #[[2]]]]
    ] & /@ nodeColorPairs,
    DirectedEdge[#, #] & /@ anchors,
    DirectedEdge @@@ Partition[anchors, 2, 1]
  ]
];

graphIRCanonicalIncidenceContent[
  graph_ForwardGraphIR
] := Module[
  {nodeColorPairs, colors, arcs, canonicalGraph, canonicalArcs},
  nodeColorPairs = graphIRNodeColorPairs[graph];
  colors = SortBy[
    DeleteDuplicates[nodeColorPairs[[All, 2]]],
    graphIRStableKey
  ];
  arcs = Join[
    graphIRIncidenceArcs[graph],
    graphIRColorArcs[nodeColorPairs, colors]
  ];
  canonicalGraph = CanonicalGraph[
    Graph[arcs],
    Method -> "Nauty"
  ];
  canonicalArcs = Sort[
    EdgeList[canonicalGraph] /. DirectedEdge[left_, right_] :>
      {left, right}
  ];
  IncidenceGraphCanonicalContent[
    colors,
    VertexCount[canonicalGraph],
    canonicalArcs
  ]
];

BuildForwardGraphIR[
  forwardGraphID_,
  data_Association
] := CanonicalizeForwardGraph[
  ForwardGraphIR[forwardGraphID, data]
];

CanonicalizeForwardGraph[
  ForwardGraphIR[forwardGraphID_, data_Association]
] := Module[
  {content},
  content = graphIRCanonicalIncidenceContent[
    ForwardGraphIR[forwardGraphID, data]
  ];
  ForwardGraphIR[
    forwardGraphID,
    Join[
      data,
      <|
        "CanonicalContent" -> content
      |>
    ]
  ]
];

ForwardGraphCanonicalContent[
  ForwardGraphIR[_, data_Association]
] := data["CanonicalContent"];
