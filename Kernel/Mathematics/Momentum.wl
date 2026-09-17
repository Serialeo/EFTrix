ClearAll[
  momentumForwardData,
  momentumCanonicalLabel,
  momentumRawObjectID,
  momentumRawVertices,
  momentumRawEdges,
  momentumEdgeData,
  momentumEdgeLabel,
  momentumTreeState,
  momentumComponentPosition,
  momentumMergeComponents,
  momentumTreeStep,
  momentumSpanningTree,
  momentumNonTreeEdges,
  momentumCutEndpoint,
  momentumEndpointForBranches,
  momentumIncidenceCoefficient,
  momentumBoundaryCoefficient,
  momentumBoundaryMatrix,
  momentumPadBoundary,
  momentumLoopCoefficientMatrix,
  momentumLoopContribution,
  momentumDeleteRootRow,
  momentumTreeCoefficientMatrix,
  momentumTerm,
  momentumLinearExpression,
  momentumEdgeAssignments,
  momentumTreeEdgeForPair,
  momentumCycleEdgeTerm,
  momentumFundamentalCycle,
  momentumBranchSourceID,
  momentumBranchRouting,
  momentumInsertionPosition,
  momentumCutSum,
  momentumNegativeCutSum,
  momentumSourceRouting
];

momentumForwardData[ForwardGraphIR[_, data_Association]] := data;

momentumCanonicalLabel[labels_List, rawObjectID_] := First@Cases[
  labels,
  CanonicalGraphLabel[rawObjectID, label_] :> label
];

momentumRawObjectID[labels_List, canonicalLabel_] := First@Cases[
  labels,
  CanonicalGraphLabel[rawObjectID_, canonicalLabel] :> rawObjectID
];

momentumRawVertices[
  forwardVertices_List,
  vertexLabels_List,
  canonicalLabels_List
] := Map[
  Function[canonicalLabel,
    Module[{rawID},
      rawID = momentumRawObjectID[vertexLabels, canonicalLabel];
      First@Cases[
        forwardVertices,
        vertex : GraphVertexIR[rawID, _Association] :> vertex
      ]
    ]
  ],
  canonicalLabels
];

momentumRawEdges[
  forwardEdges_List,
  edgeLabels_List,
  canonicalLabels_List
] := Map[
  Function[canonicalLabel,
    Module[{rawID},
      rawID = momentumRawObjectID[edgeLabels, canonicalLabel];
      First@Cases[
        forwardEdges,
        edge : GraphEdgeIR[rawID, _Association] :> edge
      ]
    ]
  ],
  canonicalLabels
];

momentumEdgeData[GraphEdgeIR[_, data_Association]] := data;

momentumEdgeLabel[edgeLabels_List, GraphEdgeIR[edgeID_, _Association]] :=
  momentumCanonicalLabel[edgeLabels, edgeID];

momentumComponentPosition[components_List, vertexID_] :=
  First@FirstPosition[components, component_ /; MemberQ[component, vertexID]];

momentumMergeComponents[
  components_List,
  leftPosition_Integer,
  rightPosition_Integer
] := Join[
  Delete[components, {{leftPosition}, {rightPosition}}],
  {SortBy[
    Join[components[[leftPosition]], components[[rightPosition]]],
    graphIRStableKey
  ]}
];

momentumTreeStep[
  momentumTreeState[components_List, selectedEdges_List],
  edge_GraphEdgeIR
] := Module[
  {data, sourcePosition, targetPosition},
  data = momentumEdgeData[edge];
  sourcePosition = momentumComponentPosition[
    components,
    data["Source"]
  ];
  targetPosition = momentumComponentPosition[
    components,
    data["Target"]
  ];
  If[
    sourcePosition === targetPosition,
    momentumTreeState[components, selectedEdges],
    momentumTreeState[
      momentumMergeComponents[
        components,
        sourcePosition,
        targetPosition
      ],
      Append[selectedEdges, edge]
    ]
  ]
];

momentumSpanningTree[
  vertices_List,
  orderedEdges_List
] := Last@Fold[
  momentumTreeStep,
  momentumTreeState[({#[[1]]} &) /@ vertices, {}],
  orderedEdges
];

momentumNonTreeEdges[orderedEdges_List, treeEdges_List] := Select[
  orderedEdges,
  !MemberQ[treeEdges, #] &
];

momentumCutEndpoint[
  cutData_Association,
  edge_GraphEdgeIR,
  branch_
] := Module[
  {data, sourceLabel, sourceBranch},
  data = momentumEdgeData[edge];
  sourceLabel = momentumCanonicalLabel[
    cutData["ForwardVertexLabels"],
    data["Source"]
  ];
  sourceBranch = Replace[
    sourceLabel,
    {
      label_ /; MemberQ[cutData["TVertexLabels"], label] -> "T",
      label_ /; MemberQ[cutData["AntiTVertexLabels"], label] ->
        "AntiT"
    }
  ];
  momentumEndpointForBranches[
    sourceBranch,
    branch,
    data["Source"],
    data["Target"]
  ]
];

momentumEndpointForBranches["T", "T", source_, target_] := source;

momentumEndpointForBranches[
  "AntiT",
  "AntiT",
  source_,
  target_
] := source;

momentumEndpointForBranches["T", "AntiT", source_, target_] := target;

momentumEndpointForBranches["AntiT", "T", source_, target_] := target;

momentumIncidenceCoefficient[
  vertexID_,
  edge_GraphEdgeIR
] := Boole[momentumEdgeData[edge]["Source"] === vertexID] -
  Boole[momentumEdgeData[edge]["Target"] === vertexID];

momentumBoundaryCoefficient[
  "T",
  vertexID_,
  sourceID_,
  cutData_Association,
  cutEdge_GraphEdgeIR
] := Boole[vertexID === sourceID] -
  Boole[vertexID === momentumCutEndpoint[cutData, cutEdge, "T"]];

momentumBoundaryCoefficient[
  "AntiT",
  vertexID_,
  sourceID_,
  cutData_Association,
  cutEdge_GraphEdgeIR
] := -Boole[vertexID === sourceID] +
  Boole[
    vertexID === momentumCutEndpoint[cutData, cutEdge, "AntiT"]
  ];

momentumBoundaryMatrix[
  branch_,
  vertices_List,
  sourceID_,
  cutData_Association,
  cutEdges_List
] := Table[
  momentumBoundaryCoefficient[
    branch,
    vertex[[1]],
    sourceID,
    cutData,
    cutEdge
  ],
  {vertex, vertices},
  {cutEdge, cutEdges}
];

momentumPadBoundary[boundary_List, 0] := boundary;

momentumPadBoundary[boundary_List, loopCount_Integer] := Join[
  boundary,
  ConstantArray[0, {Length[boundary], loopCount}],
  2
];

momentumLoopCoefficientMatrix[0, cutCount_Integer] := {};

momentumLoopCoefficientMatrix[
  loopCount_Integer,
  cutCount_Integer
] := Join[
  ConstantArray[0, {loopCount, cutCount}],
  IdentityMatrix[loopCount],
  2
];

momentumLoopContribution[
  vertices_List,
  {},
  cutCount_Integer
] := ConstantArray[0, {Length[vertices], cutCount}];

momentumLoopContribution[
  vertices_List,
  nonTreeEdges_List,
  cutCount_Integer
] := Module[
  {incidence, coefficients},
  incidence = Table[
    momentumIncidenceCoefficient[vertex[[1]], edge],
    {vertex, vertices},
    {edge, nonTreeEdges}
  ];
  coefficients = momentumLoopCoefficientMatrix[
    Length[nonTreeEdges],
    cutCount
  ];
  incidence . coefficients
];

momentumDeleteRootRow[
  matrix_List,
  vertices_List,
  rootID_
] := Delete[
  matrix,
  momentumComponentPosition[({#[[1]]} &) /@ vertices, rootID]
];

momentumTreeCoefficientMatrix[
  {},
  vertices_List,
  rootID_,
  rightHandSide_List
] := {};

momentumTreeCoefficientMatrix[
  treeEdges_List,
  vertices_List,
  rootID_,
  rightHandSide_List
] := Module[
  {incidence, reducedIncidence, reducedRightHandSide},
  incidence = Table[
    momentumIncidenceCoefficient[vertex[[1]], edge],
    {vertex, vertices},
    {edge, treeEdges}
  ];
  reducedIncidence = momentumDeleteRootRow[
    incidence,
    vertices,
    rootID
  ];
  reducedRightHandSide = momentumDeleteRootRow[
    rightHandSide,
    vertices,
    rootID
  ];
  LinearSolve[reducedIncidence, reducedRightHandSide]
];

momentumTerm[0, _] := Nothing;
momentumTerm[1, momentum_] := momentum;
momentumTerm[coefficient_, momentum_] := IRProduct[{
  IRScalar[coefficient],
  momentum
}];

momentumLinearExpression[
  coefficients_List,
  basis_List
] := IRSum[MapThread[momentumTerm, {coefficients, basis}]];

momentumEdgeAssignments[
  vertexLabels_List,
  edgeLabels_List,
  edges_List,
  coefficientMatrix_List,
  basis_List,
  branch_
] := MapThread[
  Function[{edge, coefficients},
    EdgeMomentumAssignment[
      momentumEdgeLabel[edgeLabels, edge],
      <|
        "Momentum" -> momentumLinearExpression[coefficients, basis],
        "Orientation" -> <|
          "Source" -> momentumCanonicalLabel[
            vertexLabels,
            momentumEdgeData[edge]["Source"]
          ],
          "Target" -> momentumCanonicalLabel[
            vertexLabels,
            momentumEdgeData[edge]["Target"]
          ]
        |>,
        "Branch" -> branch
      |>
    ]
  ],
  {edges, coefficientMatrix}
];

momentumTreeEdgeForPair[
  treeEdges_List,
  leftVertex_,
  rightVertex_
] := First@Select[
  treeEdges,
  Sort[{
      momentumEdgeData[#]["Source"],
      momentumEdgeData[#]["Target"]
    }] === Sort[{leftVertex, rightVertex}] &
];

momentumCycleEdgeTerm[
  edgeLabels_List,
  edge_GraphEdgeIR,
  leftVertex_,
  rightVertex_
] := CycleEdgeTerm[
  momentumEdgeLabel[edgeLabels, edge],
  If[
    momentumEdgeData[edge]["Source"] === leftVertex &&
      momentumEdgeData[edge]["Target"] === rightVertex,
    1,
    -1
  ]
];

momentumFundamentalCycle[
  vertices_List,
  treeEdges_List,
  edgeLabels_List,
  nonTreeEdge_GraphEdgeIR,
  loopMomentum_
] := Module[
  {data, treeGraph, path, pathPairs, treeTerms},
  data = momentumEdgeData[nonTreeEdge];
  treeGraph = Graph[
    vertices[[All, 1]],
    UndirectedEdge[
      momentumEdgeData[#]["Source"],
      momentumEdgeData[#]["Target"]
    ] & /@ treeEdges
  ];
  path = FindShortestPath[
    treeGraph,
    data["Target"],
    data["Source"]
  ];
  pathPairs = Partition[path, 2, 1];
  treeTerms = Map[
    Function[pair,
      momentumCycleEdgeTerm[
        edgeLabels,
        momentumTreeEdgeForPair[
          treeEdges,
          pair[[1]],
          pair[[2]]
        ],
        pair[[1]],
        pair[[2]]
      ]
    ],
    pathPairs
  ];
  FundamentalCycle[
    loopMomentum,
    <|
      "LoopEdge" -> momentumEdgeLabel[edgeLabels, nonTreeEdge],
      "EdgeTerms" -> Join[
        {
          CycleEdgeTerm[
            momentumEdgeLabel[edgeLabels, nonTreeEdge],
            1
          ]
        },
        treeTerms
      ]
    |>
  ]
];

momentumBranchSourceID[vertices_List, branch_] := Module[{matches},
  matches = Cases[
    vertices,
    GraphVertexIR[vertexID_, data_Association] /;
      data["Kind"] === "Source" &&
      Lookup[data, "ContourBranch", None] === branch :> vertexID
  ];
  If[Length[matches] === 1, First[matches], $Failed]
];

momentumBranchRouting[
  branch_,
  cutData_Association,
  vertices_List,
  orderedVirtualEdges_List,
  orderedCutEdges_List,
  cutMomenta_List,
  edgeLabels_List,
  momentumSpace_
] := Module[
  {
    sourceID,
    treeEdges,
    nonTreeEdges,
    loopMomenta,
    basis,
    boundary,
    rightHandSide,
    treeCoefficients,
    loopCoefficients,
    treeAssignments,
    loopAssignments,
    cycles
  },
  sourceID = momentumBranchSourceID[vertices, branch];
  If[sourceID === $Failed, Return[$Failed]];
  treeEdges = momentumSpanningTree[vertices, orderedVirtualEdges];
  nonTreeEdges = momentumNonTreeEdges[
    orderedVirtualEdges,
    treeEdges
  ];
  loopMomenta = MapIndexed[
    IRMomentum[
      IRDummyMomentum[
        If[branch === "T", "lT", "lA"] <>
          ToString[First[#2]]
      ],
      momentumSpace
    ] &,
    nonTreeEdges
  ];
  basis = Join[cutMomenta, loopMomenta];
  boundary = momentumBoundaryMatrix[
    branch,
    vertices,
    sourceID,
    cutData,
    orderedCutEdges
  ];
  rightHandSide = momentumPadBoundary[
      boundary,
      Length[nonTreeEdges]
    ] - momentumLoopContribution[
      vertices,
      nonTreeEdges,
      Length[orderedCutEdges]
    ];
  treeCoefficients = momentumTreeCoefficientMatrix[
    treeEdges,
    vertices,
    sourceID,
    rightHandSide
  ];
  loopCoefficients = momentumLoopCoefficientMatrix[
    Length[nonTreeEdges],
    Length[orderedCutEdges]
  ];
  treeAssignments = momentumEdgeAssignments[
    cutData["ForwardVertexLabels"],
    edgeLabels,
    treeEdges,
    treeCoefficients,
    basis,
    branch
  ];
  loopAssignments = momentumEdgeAssignments[
    cutData["ForwardVertexLabels"],
    edgeLabels,
    nonTreeEdges,
    loopCoefficients,
    basis,
    branch
  ];
  cycles = MapThread[
    momentumFundamentalCycle[
      vertices,
      treeEdges,
      edgeLabels,
      #1,
      #2
    ] &,
    {nonTreeEdges, loopMomenta}
  ];
  <|
    "RootVertexID" -> sourceID,
    "RootVertexLabel" -> momentumCanonicalLabel[
      cutData["ForwardVertexLabels"],
      sourceID
    ],
    "TreeEdgeLabels" -> Sort[
      momentumEdgeLabel[edgeLabels, #] & /@ treeEdges
    ],
    "LoopEdgeLabels" -> (
      momentumEdgeLabel[edgeLabels, #] & /@ nonTreeEdges
    ),
    "LoopMomentumBasis" -> MapThread[
      MomentumBasisElement,
      {
        momentumEdgeLabel[edgeLabels, #] & /@ nonTreeEdges,
        loopMomenta
      }
    ],
    "EdgeMomentumAssignments" -> Join[
      treeAssignments,
      loopAssignments
    ],
    "CycleBasis" -> cycles
  |>
];

momentumInsertionPosition[
  OperatorInsertion[_, data_Association]
] := data["Position"];

momentumCutSum[cutMomenta_List] := IRSum[cutMomenta];

momentumNegativeCutSum[cutMomenta_List] := Map[
  IRProduct[{IRScalar[-1], #}] &,
  cutMomenta
];

momentumSourceRouting[
  SourceMomentumMode["PositionSpace", modeData_Association],
  contractData_Association,
  cutMomenta_List
] := Module[
  {tPosition, antiTPosition, transfer, displacement},
  tPosition = momentumInsertionPosition[contractData["TInsertion"]];
  antiTPosition = momentumInsertionPosition[
    contractData["AntiTInsertion"]
  ];
  transfer = momentumCutSum[cutMomenta];
  displacement = IRPositionDifference[antiTPosition, tPosition];
  SourceMomentumRouting[
    "PositionSpace",
    <|
      "TransferMomentum" -> transfer,
      "TPosition" -> tPosition,
      "AntiTPosition" -> antiTPosition,
      "Displacement" -> displacement,
      "FourierPhase" -> IRExp[
        IRProduct[{
          IRScalar[modeData["FourierSign"] I],
          IRScalarProduct[
            modeData["MomentumSpace"],
            transfer,
            displacement
          ]
        }]
      ]
    |>
  ]
];

momentumSourceRouting[
  SourceMomentumMode["FixedTransfer", modeData_Association],
  contractData_Association,
  cutMomenta_List
] := Module[
  {transfer, difference},
  transfer = momentumCutSum[cutMomenta];
  difference = IRSum@Join[
    {modeData["Momentum"]},
    momentumNegativeCutSum[cutMomenta]
  ];
  SourceMomentumRouting[
    "FixedTransfer",
    <|
      "TransferMomentum" -> transfer,
      "DeclaredMomentum" -> modeData["Momentum"],
      "MomentumConstraint" -> IRDelta[
        IRTensor[
          "MomentumConstraint",
          {},
          {difference},
          <|"MomentumSpace" -> modeData["MomentumSpace"]|>
        ]
      ]
    |>
  ]
];

RouteCutGraphMomenta[
  cutGraph : CutGraphIR[cutGraphID_, cutData_Association],
  SCETSourceContract[contractID_, contractData_Association]
] := Module[
  {
    forwardGraph,
    forwardData,
    vertexLabels,
    edgeLabels,
    cutEdgeLabels,
    cutEdges,
    cutMomenta,
    cutBasis,
    tVertices,
    antiTVertices,
    tVirtualEdges,
    antiTVirtualEdges,
    tRouting,
    antiTRouting,
    cutEdgeAssignments,
    sourceRouting,
    routingContent
  },
  forwardGraph = cutData["ForwardGraph"];
  forwardData = momentumForwardData[forwardGraph];
  vertexLabels = cutData["ForwardVertexLabels"];
  edgeLabels = cutData["ForwardEdgeLabels"];
  cutEdgeLabels = cutData["CutEdgeLabels"];
  cutEdges = momentumRawEdges[
    forwardData["Edges"],
    edgeLabels,
    cutEdgeLabels
  ];
  cutMomenta = MapIndexed[
    IRMomentum[
      IRDummyMomentum["k" <> ToString[First[#2]]],
      cutData["MomentumSpace"]
    ] &,
    cutEdges
  ];
  cutBasis = MapThread[
    MomentumBasisElement,
    {cutEdgeLabels, cutMomenta}
  ];
  tVertices = momentumRawVertices[
    forwardData["Vertices"],
    vertexLabels,
    cutData["TVertexLabels"]
  ];
  antiTVertices = momentumRawVertices[
    forwardData["Vertices"],
    vertexLabels,
    cutData["AntiTVertexLabels"]
  ];
  tVirtualEdges = momentumRawEdges[
    forwardData["Edges"],
    edgeLabels,
    cutData["TVirtualEdgeLabels"]
  ];
  antiTVirtualEdges = momentumRawEdges[
    forwardData["Edges"],
    edgeLabels,
    cutData["AntiTVirtualEdgeLabels"]
  ];
  tRouting = momentumBranchRouting[
    "T",
    cutData,
    tVertices,
    tVirtualEdges,
    cutEdges,
    cutMomenta,
    edgeLabels,
    cutData["MomentumSpace"]
  ];
  antiTRouting = momentumBranchRouting[
    "AntiT",
    cutData,
    antiTVertices,
    antiTVirtualEdges,
    cutEdges,
    cutMomenta,
    edgeLabels,
    cutData["MomentumSpace"]
  ];
  If[MemberQ[{tRouting, antiTRouting}, $Failed], Return[$Failed]];
  cutEdgeAssignments = MapThread[
    EdgeMomentumAssignment[
      #1,
      <|
        "Momentum" -> #2,
        "Orientation" -> {"T", "AntiT"},
        "Branch" -> "Cut"
      |>
    ] &,
    {cutEdgeLabels, cutMomenta}
  ];
  sourceRouting = momentumSourceRouting[
    contractData["SourceMomentumMode"],
    contractData,
    cutMomenta
  ];
  routingContent = {
    CutGraphCanonicalContent[cutGraph],
    cutBasis,
    tRouting["LoopMomentumBasis"],
    antiTRouting["LoopMomentumBasis"],
    SortBy[
      Join[
        cutEdgeAssignments,
        tRouting["EdgeMomentumAssignments"],
        antiTRouting["EdgeMomentumAssignments"]
      ],
      #[[1]] &
    ],
    sourceRouting,
    Join[tRouting["CycleBasis"], antiTRouting["CycleBasis"]]
  };
  MomentumRoutingIR[
    {cutGraphID, contractID, "CanonicalRouting"},
    <|
      "CutGraphID" -> cutGraphID,
      "SourceContractID" -> contractID,
      "CutMomentumBasis" -> cutBasis,
      "TLoopMomentumBasis" -> tRouting["LoopMomentumBasis"],
      "AntiTLoopMomentumBasis" -> antiTRouting[
        "LoopMomentumBasis"
      ],
      "EdgeMomentumMap" -> routingContent[[5]],
      "SourceMomentumMap" -> sourceRouting,
      "CycleBasis" -> routingContent[[7]],
      "TSpanningTree" -> tRouting["TreeEdgeLabels"],
      "AntiTSpanningTree" -> antiTRouting["TreeEdgeLabels"],
      "CanonicalContent" -> routingContent
    |>
  ]
];
