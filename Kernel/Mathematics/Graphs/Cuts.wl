(* Pure graph algorithms for the branch assignments of cuts and marked-graph
   canonicalization.
   This file does not interpret EFT fields, physical cut payloads, modes,
   measures, on-shell kernels, or source-token names. Physical materialization
   lives in Calculation/Graphs/Cuts.wl. *)

ClearAll[
  cutGraphForwardData,
  cutGraphEdgeData,
  cutGraphVertexIDs,
  cutGraphBranch,
  cutGraphSameBranchComponents,
  cutGraphAssignComponent,
  cutGraphComponentAssignment,
  cutGraphComponentSourceVertexBranch,
  cutGraphCrossEdges,
  cutGraphVirtualEdges,
  cutGraphMarkForEdge,
  cutGraphMarkedVertexColor,
  cutGraphMarkedEdgeStatus,
  cutGraphMarkedEdgeColor,
  cutGraphMarkedNodeColorPairs,
  cutGraphMarkedCanonicalization,
  cutGraphCanonicalLabel,
  cutGraphBranchLoopNumber,
  cutGraphEnumerateBranchAssignments,
  cutGraphCutLegInSeriesQ,
  cutGraphSourceSubgraphs,
  cutGraphSingleSourceSubgraphQ,
  cutGraphCanonicalizeMarking
];

cutGraphForwardData[(KeyValuePattern[{"ForwardGraphID" -> _, "Graph" -> data_Association}]?(RecordQ["ForwardGraph"]))] := data;
cutGraphEdgeData[(KeyValuePattern[{"EdgeID" -> _, "Properties" -> data_Association}]?(RecordQ["GraphEdge"]))] := data;

cutGraphVertexIDs[(KeyValuePattern[{"ForwardGraphID" -> _, "Graph" -> data_Association}]?(RecordQ["ForwardGraph"]))] :=
  ObjectPart[data["Vertices"], All, 1];

cutGraphBranch[assignments_List, vertexID_] := FirstArgument@Cases[
  assignments,
  (KeyValuePattern[{"VertexID" -> vertexID, "Branch" -> branch_}]?(RecordQ["BranchAssignment"])) :> branch
];

cutGraphSameBranchComponents[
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
        cutGraphEdgeData[#]["Tail"],
        cutGraphEdgeData[#]["Head"]
      ] & /@ noncuttableEdges
    ],
    graphIRStableKey
  ]
];

cutGraphAssignComponent[component_List, branch_] :=
  <|"VertexID" -> #, "Branch" -> branch|> & /@ component;

cutGraphComponentAssignment[components_List, branches_List] := Flatten[
  MapThread[cutGraphAssignComponent, {components, branches}],
  1
];

cutGraphComponentSourceVertexBranch[component_List, sourceVertexBranches_List] := Module[
  {branches},
  branches = DeleteDuplicates@Cases[
    sourceVertexBranches,
    assignment:(KeyValuePattern[{"VertexID" -> vertexID_, "Branch" -> branch_}]?(RecordQ["BranchAssignment"])) /; MemberQ[component, assignment["VertexID"]] :>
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
  cutGraphBranch[assignments, cutGraphEdgeData[#]["Tail"]] =!=
    cutGraphBranch[assignments, cutGraphEdgeData[#]["Head"]] &
];

cutGraphVirtualEdges[edges_List, assignments_List, branch_] := Select[
  edges,
  cutGraphBranch[assignments, cutGraphEdgeData[#]["Tail"]] === branch &&
    cutGraphBranch[assignments, cutGraphEdgeData[#]["Head"]] === branch &
];

(* The vertices joined by uncuttable edges form same-branch components, each
   internally connected. A component holding source vertices has their
   branch, and one holding sources of both branches admits no assignment.
   Without connected branches required, every choice of branches is
   returned. With them required, a branch is connected exactly when its
   components are connected in the graph of components. The T branch is
   grown as each connected set of components that holds no AntiT source and
   every component that must be in T, reached once; the assignments whose
   AntiT rest is disconnected are then dropped. Results follow the order of
   Tuples over the branch choices. *)
cutGraphEnumerateBranchAssignments[
  forwardGraph_?(RecordQ["ForwardGraph"]),
  cuttableEdgeIDs_List,
  sourceVertexBranches_List,
  requireConnectedBranches_?BooleanQ
] := Module[{components, componentBranches, branchChoices, n, owner, links, neighbors,
   connectedQ, fixedT, fixedAntiT, reach, allowed, sets = {}, grow, roots, choices},
  components = cutGraphSameBranchComponents[forwardGraph, cuttableEdgeIDs];
  componentBranches = cutGraphComponentSourceVertexBranch[#, sourceVertexBranches] & /@ components;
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
    {owner[cutGraphEdgeData[#]["Tail"]], owner[cutGraphEdgeData[#]["Head"]]} & /@
      cutGraphForwardData[forwardGraph]["Edges"], Apply[UnsameQ]]];
  neighbors = Association@Table[i -> Union[Cases[links, {i, j_} :> j], Cases[links, {j_, i} :> j]], {i, n}];
  connectedQ[set_List] := set =!= {} && Length@ConnectedComponents@Graph[set,
    UndirectedEdge @@@ Select[links, SubsetQ[set, #] &]] === 1;
  fixedT = Flatten@Position[componentBranches, "T"];
  fixedAntiT = Flatten@Position[componentBranches, "AntiT"];
  allowed = Complement[Range[n], fixedAntiT];
  (* The connected AntiT branch holds the AntiT source vertices, so a
     component that reaches none of them without crossing a T source
     component is in T. *)
  reach[start_List, blocked_List] := Module[{seen = start, frontier = start},
    While[frontier =!= {},
      frontier = Complement[Union @@ Lookup[neighbors, frontier], seen, blocked];
      seen = Union[seen, frontier]];
    seen];
  If[fixedAntiT =!= {},
    fixedT = Union[fixedT, Complement[Range[n], fixedT, reach[fixedAntiT, fixedT]]]];
  (* Each connected set containing the root is reached once: a component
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
   source vertices; it carries the total transfer, which conservation then
   equates to the sum of the cut momenta.  In the closed graph two edges carry identical
   momentum (up to sign) exactly when they are in series: removing one makes
   the other a new bridge.  An uncut edge in series with a cut edge is a
   propagator on the external leg of that cut particle, including a leg
   between a source and the cut when the cut particle alone carries the
   transfer. *)
cutGraphCutLegInSeriesQ[
  forwardGraph_?(RecordQ["ForwardGraph"]),
  assignments_List,
  sourceVertexBranches_List
] := Module[{data, vertexIDs, edges, cross, uncut, t, antiT, count},
  data = cutGraphForwardData[forwardGraph];
  vertexIDs = cutGraphVertexIDs[forwardGraph];
  t = Cases[sourceVertexBranches, (KeyValuePattern[{"VertexID" -> vertexID_, "Branch" -> "T"}]?(RecordQ["BranchAssignment"])) :> vertexID];
  antiT = Cases[sourceVertexBranches, (KeyValuePattern[{"VertexID" -> vertexID_, "Branch" -> "AntiT"}]?(RecordQ["BranchAssignment"])) :> vertexID];
  edges = Append[
    ({ObjectPart[#, 1], cutGraphEdgeData[#]["Tail"], cutGraphEdgeData[#]["Head"]} & /@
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
   without that source that reaches no other source. A branch assignment has
   such a subgraph when one of them contains no edge it cuts. *)
cutGraphSourceSubgraphs[
  forwardGraph_?(RecordQ["ForwardGraph"]),
  sourceVertexBranches_List
] := Module[{edges, sources},
  edges = {ObjectPart[#, 1], cutGraphEdgeData[#]["Tail"], cutGraphEdgeData[#]["Head"]} & /@
    cutGraphForwardData[forwardGraph]["Edges"];
  sources = Cases[sourceVertexBranches, (KeyValuePattern[{"VertexID" -> vertexID_, "Branch" -> _}]?(RecordQ["BranchAssignment"])) :> vertexID];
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
  (KeyValuePattern[{"Edge" -> edgeID, "CutRuleID" -> ruleID_}]?(RecordQ["CutEdgeMark"])) :> ruleID
];

cutGraphMarkedVertexColor[assignments_List, vertex_?(RecordQ["GraphVertex"])] := {
  graphIRVertexColor[vertex],
  cutGraphBranch[assignments, ObjectPart[vertex, 1]]
};

cutGraphMarkedEdgeStatus[
  assignments_List,
  marks_List,
  edge_?(RecordQ["GraphEdge"])
] := Module[{data, tailBranch, headBranch},
  data = cutGraphEdgeData[edge];
  tailBranch = cutGraphBranch[assignments, data["Tail"]];
  headBranch = cutGraphBranch[assignments, data["Head"]];
  Replace[
    {tailBranch, headBranch},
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
    "Content" -> <|"MarkingContext" -> markingContext, "ForwardCanonicalContent" -> graphIRForwardCanonicalContent[forwardGraph], "NodeColors" -> colors, "NodeCount" -> VertexCount[canonicalGraph], "CanonicalArcs" -> canonicalArcs|>,
    "Isomorphism" -> isomorphism
  |>
];

cutGraphCanonicalLabel[relabeling_List, objectID_] := FirstArgument@Cases[
  relabeling,
  (KeyValuePattern[{"ObjectID" -> objectID, "CanonicalLabel" -> label_}]?(RecordQ["CanonicalGraphLabel"])) :> label
];

cutGraphBranchLoopNumber[vertexIDs_List, edges_List] := Module[{components},
  components = Length@ConnectedComponents@Graph[
    vertexIDs,
    UndirectedEdge[
      cutGraphEdgeData[#]["Tail"], cutGraphEdgeData[#]["Head"]] & /@ edges];
  Length[edges] - Length[vertexIDs] + components
];

cutGraphCanonicalizeMarking[
  forwardGraph_?(RecordQ["ForwardGraph"]),
  markingContext_,
  assignments_List,
  marks_List
] := Module[
  {data, canonicalization, isomorphism,
   vertexRelabeling, edgeRelabeling, tVertices, antiTVertices, tVirtualEdges,
   antiTVirtualEdges, canonicalMarks},
  data = cutGraphForwardData[forwardGraph];
  canonicalization = cutGraphMarkedCanonicalization[
    forwardGraph,
    markingContext,
    assignments,
    marks
  ];
  isomorphism = canonicalization["Isomorphism"];
  vertexRelabeling = <|"ObjectID" -> ObjectPart[#, 1], "CanonicalLabel" -> (graphIRVertexNode[#] /. isomorphism)|> & /@ data["Vertices"];
  edgeRelabeling = <|"ObjectID" -> ObjectPart[#, 1], "CanonicalLabel" -> (graphIREdgeNode[#] /. isomorphism)|> & /@ data["Edges"];
  tVertices = Sort[
    cutGraphCanonicalLabel[vertexRelabeling, #] & /@
      Cases[assignments, (KeyValuePattern[{"VertexID" -> vertexID_, "Branch" -> "T"}]?(RecordQ["BranchAssignment"])) :> vertexID]
  ];
  antiTVertices = Sort[
    cutGraphCanonicalLabel[vertexRelabeling, #] & /@
      Cases[assignments, (KeyValuePattern[{"VertexID" -> vertexID_, "Branch" -> "AntiT"}]?(RecordQ["BranchAssignment"])) :> vertexID]
  ];
  tVirtualEdges = Sort[
    cutGraphCanonicalLabel[edgeRelabeling, ObjectPart[#, 1]] & /@
      cutGraphVirtualEdges[data["Edges"], assignments, "T"]
  ];
  antiTVirtualEdges = Sort[
    cutGraphCanonicalLabel[edgeRelabeling, ObjectPart[#, 1]] & /@
      cutGraphVirtualEdges[data["Edges"], assignments, "AntiT"]
  ];
  canonicalMarks = SortBy[
    marks /. (KeyValuePattern[{"Edge" -> edgeID_, "CutRuleID" -> ruleID_}]?(RecordQ["CutEdgeMark"])) :>
      <|"Edge" -> cutGraphCanonicalLabel[edgeRelabeling, edgeID], "CutRuleID" -> ruleID|>,
    ObjectPart[#, 1] &
  ];
  <|
    "CanonicalContent" -> canonicalization["Content"],
    "ForwardVertexRelabeling" -> vertexRelabeling,
    "ForwardEdgeRelabeling" -> edgeRelabeling,
    "TVertexLabels" -> tVertices,
    "AntiTVertexLabels" -> antiTVertices,
    "TVirtualEdgeLabels" -> tVirtualEdges,
    "AntiTVirtualEdgeLabels" -> antiTVirtualEdges,
    "CutEdgeLabels" -> ObjectPart[canonicalMarks, All, 1],
    "TBranchLoopNumber" -> cutGraphBranchLoopNumber[
      Cases[assignments, (KeyValuePattern[{"VertexID" -> id_, "Branch" -> "T"}]?(RecordQ["BranchAssignment"])) :> id],
      cutGraphVirtualEdges[data["Edges"], assignments, "T"]],
    "AntiTBranchLoopNumber" -> cutGraphBranchLoopNumber[
      Cases[assignments, (KeyValuePattern[{"VertexID" -> id_, "Branch" -> "AntiT"}]?(RecordQ["BranchAssignment"])) :> id],
      cutGraphVirtualEdges[data["Edges"], assignments, "AntiT"]
    ]
  |>
];
