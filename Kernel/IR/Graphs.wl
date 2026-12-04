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
  (KeyValuePattern[{"VertexID" -> _, "Properties" -> data_Association}]?(RecordQ["GraphVertex"]))
] := graphIRCanonicalData[data["CanonicalColor"]];

graphIREdgeColor[
  (KeyValuePattern[{"EdgeID" -> _, "Properties" -> data_Association}]?(RecordQ["GraphEdge"]))
] := graphIRCanonicalData[data["CanonicalColor"]];

graphIRVertexNode[(KeyValuePattern[{"VertexID" -> vertexID_, "Properties" -> _Association}]?(RecordQ["GraphVertex"]))] := {
  "VertexNode",
  vertexID
};

graphIREdgeNode[(KeyValuePattern[{"EdgeID" -> edgeID_, "Properties" -> _Association}]?(RecordQ["GraphEdge"]))] := {
  "EdgeNode",
  edgeID
};

graphIRColorAnchor[colorRank_] := {"ColorAnchor", colorRank};

graphIRNodeColorPairs[
  (KeyValuePattern[{"ForwardGraphID" -> _, "Graph" -> data_Association}]?(RecordQ["ForwardGraph"]))
] := Join[
  ({graphIRVertexNode[#], graphIRVertexColor[#]} &) /@
    data["Vertices"],
  ({graphIREdgeNode[#], graphIREdgeColor[#]} &) /@
    data["Edges"]
];

graphIRColorRank[colors_List, color_] := FirstArgument@FirstPosition[
  colors,
  color
];

graphIRIncidenceArcs[
  (KeyValuePattern[{"ForwardGraphID" -> _, "Graph" -> data_Association}]?(RecordQ["ForwardGraph"]))
] := Flatten[
  Map[
    Function[edge,
      With[
        {edgeData = ObjectPart[edge, 2], edgeNode = graphIREdgeNode[edge]},
        {
          DirectedEdge[
            {"VertexNode", edgeData["Tail"]},
            edgeNode
          ],
          DirectedEdge[
            edgeNode,
            {"VertexNode", edgeData["Head"]}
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
      ObjectPart[#, 1],
      graphIRColorAnchor[graphIRColorRank[colors, ObjectPart[#, 2]]]
    ] & /@ nodeColorPairs,
    DirectedEdge[#, #] & /@ anchors,
    DirectedEdge @@@ Partition[anchors, 2, 1]
  ]
];

graphIRCanonicalIncidenceContent[
  graph_?(RecordQ["ForwardGraph"])
] := Module[
  {nodeColorPairs, colors, arcs, canonicalGraph, canonicalArcs},
  nodeColorPairs = graphIRNodeColorPairs[graph];
  colors = SortBy[
    DeleteDuplicates[ObjectPart[nodeColorPairs, All, 2]],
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
  <|"NodeColors" -> colors, "NodeCount" -> VertexCount[canonicalGraph], "CanonicalArcs" -> canonicalArcs|>
];

graphIRForwardCanonicalContent[
  (KeyValuePattern[{"ForwardGraphID" -> _, "Graph" -> data_Association}]?(RecordQ["ForwardGraph"]))
] := data["CanonicalContent"];
