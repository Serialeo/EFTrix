(* Pure graph algorithms for cut partitions and marked-graph canonicalization.
   This file does not interpret EFT fields, physical cut payloads, modes,
   measures, on-shell kernels, or source-token names. Physical materialization
   lives in Calculation/Graphs/Cuts.wl. *)

ClearAll[
  cutGraphForwardData,
  cutGraphEdgeData,
  cutGraphVertexIDs,
  cutGraphBranch,
  cutGraphSameColorComponents,
  cutGraphAssignComponent,
  cutGraphComponentAssignment,
  cutGraphComponentAnchorBranch,
  cutGraphCrossEdges,
  cutGraphVirtualEdges,
  cutGraphBranchVertices,
  cutGraphBranchConnectedQ,
  cutGraphColoringAdmissibleQ,
  cutGraphMarkForEdge,
  cutGraphMarkedVertexColor,
  cutGraphMarkedEdgeStatus,
  cutGraphMarkedEdgeColor,
  cutGraphMarkedNodeColorPairs,
  cutGraphMarkedCanonicalization,
  cutGraphCanonicalLabel,
  cutGraphBranchLoopOrder,
  cutGraphEnumeratePartitions,
  cutGraphCanonicalizeMarking
];

cutGraphForwardData[ForwardGraphIR[_, data_Association]] := data;
cutGraphEdgeData[GraphEdgeIR[_, data_Association]] := data;

cutGraphVertexIDs[ForwardGraphIR[_, data_Association]] :=
  data["Vertices"][[All, 1]];

cutGraphBranch[assignments_List, vertexID_] := First@Cases[
  assignments,
  BranchAssignment[vertexID, branch_] :> branch
];

cutGraphSameColorComponents[
  forwardGraph_ForwardGraphIR,
  cuttableEdgeIDs_List
] := Module[{data, vertexIDs, noncuttableEdges},
  data = cutGraphForwardData[forwardGraph];
  vertexIDs = cutGraphVertexIDs[forwardGraph];
  noncuttableEdges = Select[
    data["Edges"],
    ! MemberQ[cuttableEdgeIDs, #[[1]]] &
  ];
  SortBy[
    ConnectedComponents@Graph[
      vertexIDs,
      UndirectedEdge[
        cutGraphEdgeData[#]["Source"],
        cutGraphEdgeData[#]["Target"]
      ] & /@ noncuttableEdges
    ],
    graphIRStableKey
  ]
];

cutGraphAssignComponent[component_List, branch_] :=
  BranchAssignment[#, branch] & /@ component;

cutGraphComponentAssignment[components_List, branches_List] := Flatten[
  MapThread[cutGraphAssignComponent, {components, branches}],
  1
];

cutGraphComponentAnchorBranch[component_List, anchors_List] := Module[
  {branches},
  branches = DeleteDuplicates@Cases[
    anchors,
    BranchAssignment[vertexID_, branch_] /; MemberQ[component, vertexID] :>
      branch
  ];
  Switch[
    Length[branches],
    0, None,
    1, First[branches],
    _, $Failed
  ]
];

cutGraphCrossEdges[edges_List, assignments_List] := Select[
  edges,
  cutGraphBranch[assignments, cutGraphEdgeData[#]["Source"]] =!=
    cutGraphBranch[assignments, cutGraphEdgeData[#]["Target"]] &
];

cutGraphVirtualEdges[edges_List, assignments_List, branch_] := Select[
  edges,
  cutGraphBranch[assignments, cutGraphEdgeData[#]["Source"]] === branch &&
    cutGraphBranch[assignments, cutGraphEdgeData[#]["Target"]] === branch &
];

cutGraphBranchVertices[vertexIDs_List, assignments_List, branch_] := Select[
  vertexIDs,
  cutGraphBranch[assignments, #] === branch &
];

cutGraphBranchConnectedQ[{}, _List] := False;
cutGraphBranchConnectedQ[vertexIDs_List, edges_List] :=
  Length@ConnectedComponents@Graph[
    vertexIDs,
    UndirectedEdge[
      cutGraphEdgeData[#]["Source"],
      cutGraphEdgeData[#]["Target"]
    ] & /@ edges
  ] === 1;

cutGraphColoringAdmissibleQ[
  _ForwardGraphIR,
  _List,
  False
] := True;

cutGraphColoringAdmissibleQ[
  forwardGraph_ForwardGraphIR,
  assignments_List,
  True
] := Module[
  {data, vertexIDs, tVertices, antiTVertices, tEdges, antiTEdges},
  data = cutGraphForwardData[forwardGraph];
  vertexIDs = cutGraphVertexIDs[forwardGraph];
  tVertices = cutGraphBranchVertices[vertexIDs, assignments, "T"];
  antiTVertices = cutGraphBranchVertices[vertexIDs, assignments, "AntiT"];
  tEdges = cutGraphVirtualEdges[data["Edges"], assignments, "T"];
  antiTEdges = cutGraphVirtualEdges[data["Edges"], assignments, "AntiT"];
  cutGraphBranchConnectedQ[tVertices, tEdges] &&
    cutGraphBranchConnectedQ[antiTVertices, antiTEdges]
];

cutGraphEnumeratePartitions[
  forwardGraph_ForwardGraphIR,
  cuttableEdgeIDs_List,
  anchors_List,
  requireConnectedBranches_?BooleanQ
] := Module[{components, assignments},
  If[! AllTrue[anchors, MatchQ[#, BranchAssignment[_, "T" | "AntiT"]] &],
    Return[Failure["InvalidCutBranchAnchors", <|"Anchors" -> anchors|>], Module]
  ];
  components = cutGraphSameColorComponents[forwardGraph, cuttableEdgeIDs];
  If[
    ContainsAll[
      Flatten[components, 1],
      Cases[anchors, BranchAssignment[vertexID_, _] :> vertexID]
    ],
    Module[{componentBranches, branchChoices},
      componentBranches = cutGraphComponentAnchorBranch[#, anchors] & /@ components;
      If[
        MemberQ[componentBranches, $Failed],
        {},
        branchChoices = Replace[
          componentBranches,
          {None -> {"T", "AntiT"}, branch_ :> {branch}},
          {1}
        ];
        assignments = cutGraphComponentAssignment[components, #] & /@
          Tuples[branchChoices];
        Select[
          assignments,
          cutGraphColoringAdmissibleQ[
            forwardGraph,
            #,
            requireConnectedBranches
          ] &
        ]
      ]
    ],
    {}
  ]
];

cutGraphMarkForEdge[marks_List, edgeID_] := First@Cases[
  marks,
  CutEdgeMark[edgeID, mark_] :> mark
];

cutGraphMarkedVertexColor[assignments_List, vertex_GraphVertexIR] := {
  graphIRVertexColor[vertex],
  cutGraphBranch[assignments, vertex[[1]]]
};

cutGraphMarkedEdgeStatus[
  assignments_List,
  marks_List,
  edge_GraphEdgeIR
] := Module[{data, sourceBranch, targetBranch},
  data = cutGraphEdgeData[edge];
  sourceBranch = cutGraphBranch[assignments, data["Source"]];
  targetBranch = cutGraphBranch[assignments, data["Target"]];
  Replace[
    {sourceBranch, targetBranch},
    {
      {"T", "T"} -> "VirtualT",
      {"AntiT", "AntiT"} -> "VirtualAntiT",
      {_, _} :> {"Cut", cutGraphMarkForEdge[marks, edge[[1]]]}
    }
  ]
];

cutGraphMarkedEdgeColor[
  assignments_List,
  marks_List,
  edge_GraphEdgeIR
] := {
  graphIREdgeColor[edge],
  cutGraphMarkedEdgeStatus[assignments, marks, edge]
};

cutGraphMarkedNodeColorPairs[
  forwardGraph_ForwardGraphIR,
  assignments_List,
  marks_List
] := Module[{data},
  data = cutGraphForwardData[forwardGraph];
  Join[
    ({graphIRVertexNode[#], cutGraphMarkedVertexColor[assignments, #]} &) /@
      data["Vertices"],
    ({graphIREdgeNode[#], cutGraphMarkedEdgeColor[assignments, marks, #]} &) /@
      data["Edges"]
  ]
];

cutGraphMarkedCanonicalization[
  forwardGraph_ForwardGraphIR,
  markingContext_,
  assignments_List,
  marks_List
] := Module[
  {nodeColorPairs, colors, arcs, rawGraph, canonicalGraph, canonicalArcs,
   isomorphism},
  nodeColorPairs = cutGraphMarkedNodeColorPairs[
    forwardGraph,
    assignments,
    marks
  ];
  colors = SortBy[
    DeleteDuplicates[nodeColorPairs[[All, 2]]],
    graphIRStableKey
  ];
  arcs = Join[
    graphIRIncidenceArcs[forwardGraph],
    graphIRColorArcs[nodeColorPairs, colors]
  ];
  rawGraph = Graph[arcs];
  canonicalGraph = CanonicalGraph[rawGraph, Method -> "Nauty"];
  canonicalArcs = Sort[
    EdgeList[canonicalGraph] /. DirectedEdge[left_, right_] :> {left, right}
  ];
  isomorphism = FindGraphIsomorphism[rawGraph, canonicalGraph];
  <|
    "Content" -> MarkedCutCanonicalContent[
      markingContext,
      ForwardGraphCanonicalContent[forwardGraph],
      colors,
      VertexCount[canonicalGraph],
      canonicalArcs
    ],
    "Isomorphism" -> isomorphism
  |>
];

cutGraphCanonicalLabel[labels_List, objectID_] := First@Cases[
  labels,
  CanonicalGraphLabel[objectID, label_] :> label
];

cutGraphBranchLoopOrder[vertexLabels_List, edgeLabels_List] :=
  Length[edgeLabels] - Length[vertexLabels] + 1;

cutGraphCanonicalizeMarking[
  forwardGraph_ForwardGraphIR,
  markingContext_,
  assignments_List,
  marks_List
] := Module[
  {data, expectedCutEdges, markedCutEdges, canonicalization, isomorphism,
   vertexLabels, edgeLabels, tVertices, antiTVertices, tVirtualEdges,
   antiTVirtualEdges, canonicalMarks},
  data = cutGraphForwardData[forwardGraph];
  expectedCutEdges = Sort[#[[1]] & /@ cutGraphCrossEdges[
    data["Edges"], assignments
  ]];
  markedCutEdges = Sort[Cases[marks, CutEdgeMark[edgeID_, _] :> edgeID]];
  If[expectedCutEdges =!= markedCutEdges, Return[$Failed]];
  canonicalization = cutGraphMarkedCanonicalization[
    forwardGraph,
    markingContext,
    assignments,
    marks
  ];
  isomorphism = canonicalization["Isomorphism"];
  vertexLabels = CanonicalGraphLabel[
      #[[1]], graphIRVertexNode[#] /. isomorphism
    ] & /@ data["Vertices"];
  edgeLabels = CanonicalGraphLabel[
      #[[1]], graphIREdgeNode[#] /. isomorphism
    ] & /@ data["Edges"];
  tVertices = Sort[
    cutGraphCanonicalLabel[vertexLabels, #] & /@
      Cases[assignments, BranchAssignment[vertexID_, "T"] :> vertexID]
  ];
  antiTVertices = Sort[
    cutGraphCanonicalLabel[vertexLabels, #] & /@
      Cases[assignments, BranchAssignment[vertexID_, "AntiT"] :> vertexID]
  ];
  tVirtualEdges = Sort[
    cutGraphCanonicalLabel[edgeLabels, #[[1]]] & /@
      cutGraphVirtualEdges[data["Edges"], assignments, "T"]
  ];
  antiTVirtualEdges = Sort[
    cutGraphCanonicalLabel[edgeLabels, #[[1]]] & /@
      cutGraphVirtualEdges[data["Edges"], assignments, "AntiT"]
  ];
  canonicalMarks = SortBy[
    marks /. CutEdgeMark[edgeID_, mark_] :>
      CutEdgeMark[cutGraphCanonicalLabel[edgeLabels, edgeID], mark],
    #[[1]] &
  ];
  <|
    "CanonicalContent" -> canonicalization["Content"],
    "ForwardVertexLabels" -> vertexLabels,
    "ForwardEdgeLabels" -> edgeLabels,
    "TVertexLabels" -> tVertices,
    "AntiTVertexLabels" -> antiTVertices,
    "TVirtualEdgeLabels" -> tVirtualEdges,
    "AntiTVirtualEdgeLabels" -> antiTVirtualEdges,
    "CutEdgeMarks" -> canonicalMarks,
    "CutEdgeLabels" -> canonicalMarks[[All, 1]],
    "TBranchLoopOrder" -> cutGraphBranchLoopOrder[tVertices, tVirtualEdges],
    "AntiTBranchLoopOrder" -> cutGraphBranchLoopOrder[
      antiTVertices,
      antiTVirtualEdges
    ]
  |>
];
