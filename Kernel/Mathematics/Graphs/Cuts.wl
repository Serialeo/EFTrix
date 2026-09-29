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
  cutGraphCutLegInSeriesQ,
  cutGraphSingleSourceSubgraphQ,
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

(* Close the momentum flow with one auxiliary edge between the T and AntiT
   anchors; it carries the total transfer, which conservation then equates to
   the sum of the cut momenta.  In the closed graph two edges carry identical
   momentum (up to sign) exactly when they are in series: removing one makes
   the other a new bridge.  An uncut edge in series with a cut edge is a
   propagator on the external leg of that cut particle, including a leg
   between a source and the cut when the cut particle alone carries the
   transfer. *)
cutGraphCutLegInSeriesQ[
  forwardGraph_ForwardGraphIR,
  assignments_List,
  anchors_List
] := Module[{data, vertexIDs, edges, cross, uncut, t, antiT, count},
  data = cutGraphForwardData[forwardGraph];
  vertexIDs = cutGraphVertexIDs[forwardGraph];
  t = Cases[anchors, BranchAssignment[vertexID_, "T"] :> vertexID];
  antiT = Cases[anchors, BranchAssignment[vertexID_, "AntiT"] :> vertexID];
  If[Length[t] =!= 1 || Length[antiT] =!= 1,
    Return[Failure["SingleTAndAntiTAnchorsRequired", <|"Anchors" -> anchors|>]]];
  edges = Append[
    ({#[[1]], cutGraphEdgeData[#]["Source"], cutGraphEdgeData[#]["Target"]} & /@
      data["Edges"]),
    {"TransferClosure", First[t], First[antiT]}];
  cross = cutGraphCrossEdges[data["Edges"], assignments][[All, 1]];
  uncut = Complement[data["Edges"][[All, 1]], cross];
  count[removed_List] := Length@ConnectedComponents@Graph[vertexIDs,
    UndirectedEdge[#[[2]], #[[3]]] & /@ Select[edges, ! MemberQ[removed, #[[1]]] &]];
  With[{closed = count[{}]},
    AnyTrue[cross, Function[c, With[{base = count[{c}]},
      AnyTrue[uncut, Function[e,
        count[{e}] === closed && count[{c, e}] > base]]]]]]
];

(* A subgraph attached to the rest only through one source vertex, reaching
   no other source and containing no cut edge, including a self-loop at that
   vertex.  Momentum conservation gives it zero net momentum from the source. *)
cutGraphSingleSourceSubgraphQ[
  forwardGraph_ForwardGraphIR,
  assignments_List,
  anchors_List
] := Module[{data, edges, cross, sources, attached},
  data = cutGraphForwardData[forwardGraph];
  edges = {#[[1]], cutGraphEdgeData[#]["Source"], cutGraphEdgeData[#]["Target"]} & /@
    data["Edges"];
  cross = cutGraphCrossEdges[data["Edges"], assignments][[All, 1]];
  sources = Cases[anchors, BranchAssignment[vertexID_, _] :> vertexID];
  attached[source_] := Module[{rest, components},
    rest = Select[edges, #[[2]] =!= source && #[[3]] =!= source &];
    components = ConnectedComponents@Graph[
      DeleteCases[cutGraphVertexIDs[forwardGraph], source],
      UndirectedEdge[#[[2]], #[[3]]] & /@ rest];
    MemberQ[edges, {_, source, source}] ||
      AnyTrue[components, Function[component,
        ! IntersectingQ[component, sources] &&
          NoneTrue[Select[edges, IntersectingQ[#[[2 ;; 3]], component] &],
            MemberQ[cross, #[[1]]] &]]]];
  AnyTrue[sources, attached]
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

cutGraphBranchLoopOrder[vertexIDs_List, edges_List] := Module[{components},
  components = Length@ConnectedComponents@Graph[
    vertexIDs,
    UndirectedEdge[
      cutGraphEdgeData[#]["Source"], cutGraphEdgeData[#]["Target"]] & /@ edges];
  Length[edges] - Length[vertexIDs] + components
];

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
    "TBranchLoopOrder" -> cutGraphBranchLoopOrder[
      Cases[assignments, BranchAssignment[id_, "T"] :> id],
      cutGraphVirtualEdges[data["Edges"], assignments, "T"]],
    "AntiTBranchLoopOrder" -> cutGraphBranchLoopOrder[
      Cases[assignments, BranchAssignment[id_, "AntiT"] :> id],
      cutGraphVirtualEdges[data["Edges"], assignments, "AntiT"]
    ]
  |>
];
