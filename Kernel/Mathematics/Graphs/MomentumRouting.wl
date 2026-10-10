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
  momentumBranchSourceID,
  momentumBranchRouting,
  momentumInsertionPosition,
  momentumNegativeCutSum,
  momentumSourceRouting
];

momentumForwardData[(KeyValuePattern[{"DiagramID" -> _, "Topology" -> data_Association}]?(RecordQ["ForwardGraph"]))] := data;

momentumCanonicalLabel[labels_List, rawObjectID_] := FirstArgument@Cases[
  labels,
  (KeyValuePattern[{"CanonicalLabel" -> rawObjectID, "Permutation" -> label_}]?(RecordQ["CanonicalGraphLabel"])) :> label
];

momentumRawObjectID[labels_List, canonicalLabel_] := FirstArgument@Cases[
  labels,
  (KeyValuePattern[{"CanonicalLabel" -> rawObjectID_, "Permutation" -> canonicalLabel}]?(RecordQ["CanonicalGraphLabel"])) :> rawObjectID
];

momentumRawVertices[
  forwardVertices_List,
  vertexLabels_List,
  canonicalLabels_List
] := Map[
  Function[canonicalLabel,
    Module[{rawID},
      rawID = momentumRawObjectID[vertexLabels, canonicalLabel];
      FirstArgument@Cases[
        forwardVertices,
        vertex : (KeyValuePattern[{"VertexID" -> rawID, "Properties" -> _Association}]?(RecordQ["GraphVertex"])) :> vertex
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
      FirstArgument@Cases[
        forwardEdges,
        edge : (KeyValuePattern[{"EdgeID" -> rawID, "Properties" -> _Association}]?(RecordQ["GraphEdge"])) :> edge
      ]
    ]
  ],
  canonicalLabels
];

momentumEdgeData[(KeyValuePattern[{"EdgeID" -> _, "Properties" -> data_Association}]?(RecordQ["GraphEdge"]))] := data;

momentumEdgeLabel[edgeLabels_List, (KeyValuePattern[{"EdgeID" -> edgeID_, "Properties" -> _Association}]?(RecordQ["GraphEdge"]))] :=
  momentumCanonicalLabel[edgeLabels, edgeID];

momentumComponentPosition[components_List, vertexID_] :=
  FirstArgument@FirstPosition[components, component_ /; MemberQ[component, vertexID]];

momentumMergeComponents[
  components_List,
  leftPosition_Integer,
  rightPosition_Integer
] := Join[
  Delete[components, {{leftPosition}, {rightPosition}}],
  {SortBy[
    Join[ObjectPart[components, leftPosition], ObjectPart[components, rightPosition]],
    graphIRStableKey
  ]}
];

momentumTreeStep[
  momentumTreeState[components_List, selectedEdges_List],
  edge_?(RecordQ["GraphEdge"])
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
  momentumTreeState[({ObjectPart[#, 1]} &) /@ vertices, {}],
  orderedEdges
];

momentumNonTreeEdges[orderedEdges_List, treeEdges_List] := Select[
  orderedEdges,
  !MemberQ[treeEdges, #] &
];

momentumCutEndpoint[
  cutData_Association,
  edge_?(RecordQ["GraphEdge"]),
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
  edge_?(RecordQ["GraphEdge"])
] := Boole[momentumEdgeData[edge]["Source"] === vertexID] -
  Boole[momentumEdgeData[edge]["Target"] === vertexID];

momentumBoundaryCoefficient[
  "T",
  vertexID_,
  sourceID_,
  cutData_Association,
  cutEdge_?(RecordQ["GraphEdge"])
] := Boole[vertexID === sourceID] -
  Boole[vertexID === momentumCutEndpoint[cutData, cutEdge, "T"]];

momentumBoundaryCoefficient[
  "AntiT",
  vertexID_,
  sourceID_,
  cutData_Association,
  cutEdge_?(RecordQ["GraphEdge"])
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
    ObjectPart[vertex, 1],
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
    momentumIncidenceCoefficient[ObjectPart[vertex, 1], edge],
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
  momentumComponentPosition[({ObjectPart[#, 1]} &) /@ vertices, rootID]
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
    momentumIncidenceCoefficient[ObjectPart[vertex, 1], edge],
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
momentumTerm[coefficient_, momentum_] := Inactive[Apply][Times, {
  (coefficient),
  momentum
}];

momentumLinearExpression[
  coefficients_List,
  basis_List
] := Inactive[Total][MapThread[momentumTerm, {coefficients, basis}]];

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

momentumBranchSourceID[vertices_List, branch_] := Module[{matches},
  matches = Cases[
    vertices,
    vertex:(KeyValuePattern[{"VertexID" -> vertexID_, "Properties" -> data_Association}]?(RecordQ["GraphVertex"])) /;
      vertex["Properties"]["Kind"] === "Source" &&
      Lookup[vertex["Properties"], "ContourBranch", None] === branch :> vertexID
  ];
  FirstArgument[matches]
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
    loopAssignments
  },
  sourceID = momentumBranchSourceID[vertices, branch];
  treeEdges = momentumSpanningTree[vertices, orderedVirtualEdges];
  nonTreeEdges = momentumNonTreeEdges[
    orderedVirtualEdges,
    treeEdges
  ];
  loopMomenta = MapIndexed[
    <|"VectorLabel" -> <|"DummyMomentum" -> If[branch === "T", "lT", "lA"] <>
          ToString[FirstArgument[#2]]|>, "VectorSpace" -> momentumSpace|> &,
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
  <|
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
    ]
  |>
];

momentumInsertionPosition[
  (KeyValuePattern[{"InsertionID" -> _, "Insertion" -> data_Association}]?(RecordQ["OperatorInsertion"]))
] := data["Position"];


momentumNegativeCutSum[cutMomenta_List] := Map[
  Inactive[Apply][Times, {(-1), #}] &,
  cutMomenta
];

momentumSourceRouting[
  (KeyValuePattern[{"RoutingID" -> "PositionSpace", "Convention" -> modeData_Association}]?(RecordQ["SourceMomentumMode"])),
  contractData_Association,
  cutMomenta_List
] := Module[
  {tPosition, antiTPosition, transfer, displacement},
  tPosition = momentumInsertionPosition[contractData["TInsertion"]];
  antiTPosition = momentumInsertionPosition[
    contractData["AntiTInsertion"]
  ];
  transfer = Inactive[Total][cutMomenta];
  displacement = <|"LeftPosition" -> antiTPosition, "RightPosition" -> tPosition|>;
  SourceMomentumRouting[
    "PositionSpace",
    <|
      "TransferMomentum" -> transfer,
      "TPosition" -> tPosition,
      "AntiTPosition" -> antiTPosition,
      "Displacement" -> displacement,
      "FourierPhase" -> Inactive[Exp][Inactive[Apply][Times, {
          (modeData["FourierSign"] I),
          <|"Metric" -> modeData["MomentumSpace"], "LeftVector" -> transfer, "RightVector" -> displacement|>
        }]]
    |>
  ]
];

momentumSourceRouting[
  (KeyValuePattern[{"RoutingID" -> "FixedTransfer", "Convention" -> modeData_Association}]?(RecordQ["SourceMomentumMode"])),
  contractData_Association,
  cutMomenta_List
] := Module[
  {transfer, difference},
  transfer = Inactive[Total][cutMomenta];
  difference = Inactive[Total][Join[
    {modeData["Momentum"]},
    momentumNegativeCutSum[cutMomenta]
  ]];
  SourceMomentumRouting[
    "FixedTransfer",
    <|
      "TransferMomentum" -> transfer,
      "DeclaredMomentum" -> modeData["Momentum"],
      "MomentumConstraint" -> Inactive[DiracDelta][<|"Tensor" -> "MomentumConstraint", "Indices" -> {}, "Arguments" -> {difference}, "Properties" -> <|"MomentumSpace" -> modeData["MomentumSpace"]|>|>]
    |>
  ]
];

RouteCutGraphMomenta[
  cutGraph : (KeyValuePattern[{"CutID" -> cutGraphID_, "Selection" -> cutData_Association}]?(RecordQ["CutGraph"])),
  (KeyValuePattern[{"ContractID" -> contractID_, "Insertions" -> contractData_Association}]?(RecordQ["SourceContract"]))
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
    sourceRouting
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
    <|"VectorLabel" -> <|"DummyMomentum" -> "k" <> ToString[FirstArgument[#2]]|>, "VectorSpace" -> cutData["MomentumSpace"]|> &,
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
  MomentumRoutingIR[
    {cutGraphID, contractID, "CanonicalRouting"},
    <|
      "CutMomentumBasis" -> cutBasis,
      "TLoopMomentumBasis" -> tRouting["LoopMomentumBasis"],
      "AntiTLoopMomentumBasis" -> antiTRouting[
        "LoopMomentumBasis"
      ],
      "EdgeMomentumMap" -> SortBy[Join[cutEdgeAssignments,
        tRouting["EdgeMomentumAssignments"], antiTRouting["EdgeMomentumAssignments"]], ObjectPart[#, 1] &],
      "SourceMomentumMap" -> sourceRouting
    |>
  ]
];
