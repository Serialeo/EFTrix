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
  cutGraphSourceSubgraphs,
  cutGraphSingleSourceSubgraphQ,
  cutGraphCanonicalizeMarking
];

cutGraphForwardData[(KeyValuePattern[{"DiagramID" -> _, "Topology" -> data_Association}]?(RecordQ["ForwardGraph"]))] := data;
cutGraphEdgeData[(KeyValuePattern[{"EdgeID" -> _, "Properties" -> data_Association}]?(RecordQ["GraphEdge"]))] := data;

cutGraphVertexIDs[(KeyValuePattern[{"DiagramID" -> _, "Topology" -> data_Association}]?(RecordQ["ForwardGraph"]))] :=
  ObjectPart[data["Vertices"], All, 1];

cutGraphBranch[assignments_List, vertexID_] := FirstArgument@Cases[
  assignments,
  (KeyValuePattern[{"VertexLabel" -> vertexID, "Contour" -> branch_}]?(RecordQ["BranchAssignment"])) :> branch
];

cutGraphSameColorComponents[
  forwardGraph_?(RecordQ["ForwardGraph"]),
  cuttableEdgeIDs_List
] := Module[{data, vertexIDs, noncuttableEdges},
  data = cutGraphForwardData[forwardGraph];
  vertexIDs = cutGraphVertexIDs[forwardGraph];
  noncuttableEdges = Select[
    data["Edges"],
    ! MemberQ[cuttableEdgeIDs, ObjectPart[#, 1]] &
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
  <|"VertexLabel" -> #, "Contour" -> branch|> & /@ component;

cutGraphComponentAssignment[components_List, branches_List] := Flatten[
  MapThread[cutGraphAssignComponent, {components, branches}],
  1
];

cutGraphComponentAnchorBranch[component_List, anchors_List] := Module[
  {branches},
  branches = DeleteDuplicates@Cases[
    anchors,
    assignment:(KeyValuePattern[{"VertexLabel" -> vertexID_, "Contour" -> branch_}]?(RecordQ["BranchAssignment"])) /; MemberQ[component, assignment["VertexLabel"]] :>
      branch
  ];
  Switch[
    Length[branches],
    0, None,
    1, FirstArgument[branches],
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
  (_?(RecordQ["ForwardGraph"])),
  _List,
  False
] := True;

cutGraphColoringAdmissibleQ[
  forwardGraph_?(RecordQ["ForwardGraph"]),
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

(* Same-color components are internally connected, so a branch is connected
   exactly when its components are connected in the graph of components.
   With connected branches required, the T branch is grown as a connected
   set of components and kept when the AntiT rest is connected too; no
   disconnected coloring is built. Results follow the order of Tuples over
   the branch choices. *)
cutGraphEnumeratePartitions[
  forwardGraph_?(RecordQ["ForwardGraph"]),
  cuttableEdgeIDs_List,
  anchors_List,
  requireConnectedBranches_?BooleanQ
] := Module[{components, componentBranches, branchChoices, n, owner, links, neighbors,
   connectedQ, fixedT, fixedAntiT, reach, allowed, sets = {}, grow, roots, choices},
  components = cutGraphSameColorComponents[forwardGraph, cuttableEdgeIDs];
  componentBranches = cutGraphComponentAnchorBranch[#, anchors] & /@ components;
  If[MemberQ[componentBranches, $Failed], Return[{}]];
  branchChoices = Replace[
    componentBranches,
    {None -> {"T", "AntiT"}, branch_ :> {branch}},
    {1}
  ];
  If[! requireConnectedBranches,
    Return[cutGraphComponentAssignment[components, #] & /@ Tuples[branchChoices]]];
  n = Length[components];
  owner = Association@Flatten[MapIndexed[Function[{component, position},
    (# -> First[position]) & /@ component], components]];
  links = DeleteDuplicates[Sort /@ Select[
    {owner[cutGraphEdgeData[#]["Source"]], owner[cutGraphEdgeData[#]["Target"]]} & /@
      cutGraphForwardData[forwardGraph]["Edges"], Apply[UnsameQ]]];
  neighbors = Association@Table[i -> Union[Cases[links, {i, j_} :> j], Cases[links, {j_, i} :> j]], {i, n}];
  connectedQ[set_List] := set =!= {} && Length@ConnectedComponents@Graph[set,
    UndirectedEdge @@@ Select[links, SubsetQ[set, #] &]] === 1;
  fixedT = Flatten@Position[componentBranches, "T"];
  fixedAntiT = Flatten@Position[componentBranches, "AntiT"];
  allowed = Complement[Range[n], fixedAntiT];
  (* The connected AntiT branch holds the AntiT anchors, so a component that
     reaches none of them without crossing a T anchor is in T. *)
  reach[start_List, blocked_List] := Module[{seen = start, frontier = start},
    While[frontier =!= {},
      frontier = Complement[Union @@ Lookup[neighbors, frontier], seen, blocked];
      seen = Union[seen, frontier]];
    seen];
  If[fixedAntiT =!= {},
    fixedT = Union[fixedT, Complement[Range[n], fixedT, reach[fixedAntiT, fixedT]]]];
  (* Each connected set containing the root is reached once: a candidate
     passed over is excluded from that whole subtree, which then holds no set
     containing a T component it excludes. *)
  grow[set_List, extension_List, excluded_List] := If[! IntersectingQ[excluded, fixedT],
    If[SubsetQ[set, fixedT], AppendTo[sets, set]];
    Do[grow[Append[set, extension[[i]]],
        Union[Drop[extension, i], Complement[neighbors[extension[[i]]],
          set, excluded, extension, {extension[[i]]}]],
        Union[excluded, Take[extension, i - 1]]],
      {i, Length[extension]}]];
  roots = If[fixedT === {}, allowed, {First[fixedT]}];
  Do[With[{excluded = Union[Complement[Range[n], allowed], TakeWhile[roots, # =!= root &]]},
      grow[{root}, Complement[neighbors[root], excluded, {root}], excluded]],
    {root, roots}];
  choices = Select[Map[Function[set, ReplacePart[ConstantArray["AntiT", n], Thread[set -> "T"]]], sets],
    connectedQ[Flatten@Position[#, "AntiT"]] &];
  cutGraphComponentAssignment[components, #] & /@
    SortBy[choices, Function[choice, Boole[# === "AntiT"] & /@ choice]]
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
  forwardGraph_?(RecordQ["ForwardGraph"]),
  assignments_List,
  anchors_List
] := Module[{data, vertexIDs, edges, cross, uncut, t, antiT, count},
  data = cutGraphForwardData[forwardGraph];
  vertexIDs = cutGraphVertexIDs[forwardGraph];
  t = Cases[anchors, (KeyValuePattern[{"VertexLabel" -> vertexID_, "Contour" -> "T"}]?(RecordQ["BranchAssignment"])) :> vertexID];
  antiT = Cases[anchors, (KeyValuePattern[{"VertexLabel" -> vertexID_, "Contour" -> "AntiT"}]?(RecordQ["BranchAssignment"])) :> vertexID];
  edges = Append[
    ({ObjectPart[#, 1], cutGraphEdgeData[#]["Source"], cutGraphEdgeData[#]["Target"]} & /@
      data["Edges"]),
    {"TransferClosure", FirstArgument[t], FirstArgument[antiT]}];
  cross = ObjectPart[cutGraphCrossEdges[data["Edges"], assignments], All, 1];
  uncut = Complement[ObjectPart[data["Edges"], All, 1], cross];
  count[removed_List] := Length@ConnectedComponents@Graph[vertexIDs,
    UndirectedEdge[ObjectPart[#, 2], ObjectPart[#, 3]] & /@ Select[edges, ! MemberQ[removed, ObjectPart[#, 1]] &]];
  With[{closed = count[{}]},
    AnyTrue[cross, Function[c, With[{base = count[{c}]},
      AnyTrue[uncut, Function[e,
        count[{e}] === closed && count[{c, e}] > base]]]]]]
];

(* A subgraph attached to the rest only through one source vertex, reaching
   no other source and containing no cut edge, including a self-loop at that
   vertex.  Momentum conservation gives it zero net momentum from the source.
   The subgraphs depend on the graph and its sources only: for each source,
   True for a self-loop, else the edge IDs of each component of the graph
   without that source that reaches no other source. A partition has such a
   subgraph when one of them contains no edge it cuts. *)
cutGraphSourceSubgraphs[
  forwardGraph_?(RecordQ["ForwardGraph"]),
  anchors_List
] := Module[{edges, sources},
  edges = {ObjectPart[#, 1], cutGraphEdgeData[#]["Source"], cutGraphEdgeData[#]["Target"]} & /@
    cutGraphForwardData[forwardGraph]["Edges"];
  sources = Cases[anchors, (KeyValuePattern[{"VertexLabel" -> vertexID_, "Contour" -> _}]?(RecordQ["BranchAssignment"])) :> vertexID];
  Map[Function[source, If[MemberQ[edges, {_, source, source}], True,
    Module[{rest, components},
      rest = Select[edges, ObjectPart[#, 2] =!= source && ObjectPart[#, 3] =!= source &];
      components = ConnectedComponents@Graph[
        DeleteCases[cutGraphVertexIDs[forwardGraph], source],
        UndirectedEdge[ObjectPart[#, 2], ObjectPart[#, 3]] & /@ rest];
      Map[Function[component, ObjectPart[Select[edges, IntersectingQ[ObjectPart[#, 2 ;; 3], component] &], All, 1]],
        Select[components, ! IntersectingQ[#, sources] &]]]]],
    sources]
];

cutGraphSingleSourceSubgraphQ[
  forwardGraph_?(RecordQ["ForwardGraph"]),
  subgraphs_List,
  assignments_List
] := With[{cross = ObjectPart[cutGraphCrossEdges[cutGraphForwardData[forwardGraph]["Edges"], assignments], All, 1]},
  AnyTrue[subgraphs, # === True || AnyTrue[#, Function[ids, ! IntersectingQ[ids, cross]]] &]
];

cutGraphMarkForEdge[marks_List, edgeID_] := FirstArgument@Cases[
  marks,
  (KeyValuePattern[{"Edge" -> edgeID, "Direction" -> mark_}]?(RecordQ["CutEdgeMark"])) :> mark
];

cutGraphMarkedVertexColor[assignments_List, vertex_?(RecordQ["GraphVertex"])] := {
  graphIRVertexColor[vertex],
  cutGraphBranch[assignments, ObjectPart[vertex, 1]]
};

cutGraphMarkedEdgeStatus[
  assignments_List,
  marks_List,
  edge_?(RecordQ["GraphEdge"])
] := Module[{data, sourceBranch, targetBranch},
  data = cutGraphEdgeData[edge];
  sourceBranch = cutGraphBranch[assignments, data["Source"]];
  targetBranch = cutGraphBranch[assignments, data["Target"]];
  Replace[
    {sourceBranch, targetBranch},
    {
      {"T", "T"} -> "VirtualT",
      {"AntiT", "AntiT"} -> "VirtualAntiT",
      {_, _} :> {"Cut", cutGraphMarkForEdge[marks, ObjectPart[edge, 1]]}
    }
  ]
];

cutGraphMarkedEdgeColor[
  assignments_List,
  marks_List,
  edge_?(RecordQ["GraphEdge"])
] := {
  graphIREdgeColor[edge],
  cutGraphMarkedEdgeStatus[assignments, marks, edge]
};

cutGraphMarkedNodeColorPairs[
  forwardGraph_?(RecordQ["ForwardGraph"]),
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
  forwardGraph_?(RecordQ["ForwardGraph"]),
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
    DeleteDuplicates[ObjectPart[nodeColorPairs, All, 2]],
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
      graphIRForwardCanonicalContent[forwardGraph],
      colors,
      VertexCount[canonicalGraph],
      canonicalArcs
    ],
    "Isomorphism" -> isomorphism
  |>
];

cutGraphCanonicalLabel[labels_List, objectID_] := FirstArgument@Cases[
  labels,
  (KeyValuePattern[{"CanonicalLabel" -> objectID, "Permutation" -> label_}]?(RecordQ["CanonicalGraphLabel"])) :> label
];

cutGraphBranchLoopOrder[vertexIDs_List, edges_List] := Module[{components},
  components = Length@ConnectedComponents@Graph[
    vertexIDs,
    UndirectedEdge[
      cutGraphEdgeData[#]["Source"], cutGraphEdgeData[#]["Target"]] & /@ edges];
  Length[edges] - Length[vertexIDs] + components
];

cutGraphCanonicalizeMarking[
  forwardGraph_?(RecordQ["ForwardGraph"]),
  markingContext_,
  assignments_List,
  marks_List
] := Module[
  {data, canonicalization, isomorphism,
   vertexLabels, edgeLabels, tVertices, antiTVertices, tVirtualEdges,
   antiTVirtualEdges, canonicalMarks},
  data = cutGraphForwardData[forwardGraph];
  canonicalization = cutGraphMarkedCanonicalization[
    forwardGraph,
    markingContext,
    assignments,
    marks
  ];
  isomorphism = canonicalization["Isomorphism"];
  vertexLabels = <|"CanonicalLabel" -> ObjectPart[#, 1], "Permutation" -> (graphIRVertexNode[#] /. isomorphism)|> & /@ data["Vertices"];
  edgeLabels = <|"CanonicalLabel" -> ObjectPart[#, 1], "Permutation" -> (graphIREdgeNode[#] /. isomorphism)|> & /@ data["Edges"];
  tVertices = Sort[
    cutGraphCanonicalLabel[vertexLabels, #] & /@
      Cases[assignments, (KeyValuePattern[{"VertexLabel" -> vertexID_, "Contour" -> "T"}]?(RecordQ["BranchAssignment"])) :> vertexID]
  ];
  antiTVertices = Sort[
    cutGraphCanonicalLabel[vertexLabels, #] & /@
      Cases[assignments, (KeyValuePattern[{"VertexLabel" -> vertexID_, "Contour" -> "AntiT"}]?(RecordQ["BranchAssignment"])) :> vertexID]
  ];
  tVirtualEdges = Sort[
    cutGraphCanonicalLabel[edgeLabels, ObjectPart[#, 1]] & /@
      cutGraphVirtualEdges[data["Edges"], assignments, "T"]
  ];
  antiTVirtualEdges = Sort[
    cutGraphCanonicalLabel[edgeLabels, ObjectPart[#, 1]] & /@
      cutGraphVirtualEdges[data["Edges"], assignments, "AntiT"]
  ];
  canonicalMarks = SortBy[
    marks /. (KeyValuePattern[{"Edge" -> edgeID_, "Direction" -> mark_}]?(RecordQ["CutEdgeMark"])) :>
      <|"Edge" -> cutGraphCanonicalLabel[edgeLabels, edgeID], "Direction" -> mark|>,
    ObjectPart[#, 1] &
  ];
  <|
    "CanonicalContent" -> canonicalization["Content"],
    "ForwardVertexLabels" -> vertexLabels,
    "ForwardEdgeLabels" -> edgeLabels,
    "TVertexLabels" -> tVertices,
    "AntiTVertexLabels" -> antiTVertices,
    "TVirtualEdgeLabels" -> tVirtualEdges,
    "AntiTVirtualEdgeLabels" -> antiTVirtualEdges,
    "CutEdgeLabels" -> ObjectPart[canonicalMarks, All, 1],
    "TBranchLoopOrder" -> cutGraphBranchLoopOrder[
      Cases[assignments, (KeyValuePattern[{"VertexLabel" -> id_, "Contour" -> "T"}]?(RecordQ["BranchAssignment"])) :> id],
      cutGraphVirtualEdges[data["Edges"], assignments, "T"]],
    "AntiTBranchLoopOrder" -> cutGraphBranchLoopOrder[
      Cases[assignments, (KeyValuePattern[{"VertexLabel" -> id_, "Contour" -> "AntiT"}]?(RecordQ["BranchAssignment"])) :> id],
      cutGraphVirtualEdges[data["Edges"], assignments, "AntiT"]
    ]
  |>
];
