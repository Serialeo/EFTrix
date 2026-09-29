ClearAll[
  assemblyForwardData,
  assemblySourceCatalogData,
  assemblyIndexedCutData,
  assemblyStatisticsContext,
  assemblyStatisticsSign,
  assemblyCanonicalLabel,
  assemblyRawEdge,
  assemblyVertexBranch,
  assemblyIndicesFromSignature,
  assemblyEndpointField,
  assemblyEndpointIndices,
  assemblyNegativeMomentum,
  assemblyIncidentEdgeEndpoints,
  assemblyGraphRay,
  assemblyIncidentRays,
  assemblyEdgeRays,
  assemblySlotID,
  assemblySlotField,
  assemblySlotIndices,
  assemblySlotsByRays,
  assemblyBulkRayAssignments,
  assemblySourceRayAssignmentsFromRemaining,
  assemblySourceRayAssignments,
  assemblyScopeExpression,
  assemblyMomentumRules,
  assemblyIndexBindings,
  assemblyInsertKernel,
  assemblyOrderedAssignedRays,
  assemblyBulkVertexContributionRecords,
  assemblyVirtualEdgeContributionRecords,
  assemblySourceVertices,
  assemblySourceVertex,
  assemblySourceTermData,
  assemblySourceContraction,
  assemblySourceContributionRecords,
  assemblyChoiceGroup,
  assemblyChoiceRadices,
  assemblyChoiceCount,
  assemblyChoiceCombinationAt,
  assemblyRealizationKey,
  assemblyRealizationRecord,
  assemblyRealizationAt,
  assemblyGraphRealizationGroups,
  assemblyCutKernelBody,
  assemblyResolvedStateQ,
  assemblyCutEndpoint,
  assemblyCutIndexData,
  assemblyCutContribution,
  assemblyCutContributions,
  assemblyCutMeasureData,
  assemblyMeasurementIndexRules,
  assemblySourceMomentumFactor,
  assemblyGrassmannOddEdgeQ,
  assemblyStateSums,
  assemblyCanonicalScope,
  assemblyWeightExpression,
  assemblyBasisMomenta,
  assemblyMomentumDimension,
  assemblyIntegrationMomenta,
  assemblyVirtualMeasureNormalization,
  assemblySharedBareIntegrandData,
  assemblyBareIntegrandID,
  assemblyBareIntegrandForRealization,
  assemblyBareIntegrandAt,
  PrepareBareIntegrandAssembly
];

assemblyForwardData[
  ForwardGraphIR[_, data_Association]
] := data;

assemblySourceCatalogData[
  SourceVertexCatalog[_, data_Association]
] := data;

(* Per-cut lookup tables are built from the current graph and discarded after
   preparation. Their values are upstream data, not a second validation layer. *)
assemblyIndexedCutData[cutData_Association] := Module[
  {vertices, edges, vertexLabels, edgeLabels, incidents},
  vertices = cutData["ForwardVertexLabels"];
  edges = assemblyForwardData[cutData["ForwardGraph"]]["Edges"];
  vertexLabels = Association[vertices /. CanonicalGraphLabel[id_, label_] :>
    (compileIndexKey[id] -> label)];
  edgeLabels = Association[cutData["ForwardEdgeLabels"] /.
    CanonicalGraphLabel[id_, label_] :> (compileIndexKey[id] -> label)];
  incidents = GroupBy[Flatten[Table[{edge, endpoint}, {edge, edges},
      {endpoint, {"Source", "Target"}}], 1],
    compileIndexKey[#[[1, 2]][#[[2]]]] &];
  Join[cutData, <|
    "AssemblyVertexLabels" -> vertexLabels,
    "AssemblyEdgeLabels" -> edgeLabels,
    "AssemblyEdges" -> Association[(compileIndexKey[edgeLabels[compileIndexKey[#[[1]]]]] -> #) & /@ edges],
    "AssemblyIncidents" -> incidents,
    "AssemblyBranches" -> Association@KeyValueMap[
      #1 -> If[MemberQ[cutData["TVertexLabels"], #2], "T", "AntiT"] &, vertexLabels]
  |>]
];

assemblyCanonicalLabel[labels_Association, rawID_] := labels[compileIndexKey[rawID]];

assemblyRawEdge[cutData_Association, edgeLabel_] :=
  cutData["AssemblyEdges"][compileIndexKey[edgeLabel]];

assemblyVertexBranch[cutData_Association, rawVertexID_] :=
  cutData["AssemblyBranches"][compileIndexKey[rawVertexID]];

assemblyIndicesFromSignature[
  signature_List,
  ownerID_
] := MapIndexed[
  Function[{slot, position},
    IRIndex[
      {ownerID, First[position]},
      slot["Space"],
      slot["Variance"],
      IRLocalIndexOwner[ownerID]
    ]
  ],
  signature
];

assemblyEndpointField[edgeData_Association, "Source"] :=
  edgeData["DualField"];

assemblyEndpointField[edgeData_Association, "Target"] :=
  edgeData["Field"];

assemblyEndpointIndices[
  fields_Association,
  edgeLabel_,
  endpoint_,
  edgeData_Association
] := assemblyIndicesFromSignature[
  fields[compileIndexKey[assemblyEndpointField[edgeData, endpoint]]]["IndexSignature"],
  {"GraphEdgeEndpoint", edgeLabel, endpoint}
];

assemblyNegativeMomentum[momentum_] := IRProduct[{
  IRScalar[-1],
  momentum
}];

assemblyIncidentEdgeEndpoints[cutData_Association, rawVertexID_] :=
  Lookup[cutData["AssemblyIncidents"], compileIndexKey[rawVertexID], {}];

assemblyGraphRay[
  database_RuleDatabase,
  cutData_Association,
  routing_MomentumRoutingIR,
  edge : GraphEdgeIR[edgeID_, edgeData_Association],
  endpoint_
] := Module[
  {edgeLabel, rawVertexID, field, momentum, branch},
  edgeLabel = assemblyCanonicalLabel[
    cutData["AssemblyEdgeLabels"],
    edgeID
  ];
  rawVertexID = edgeData[endpoint];
  field = assemblyEndpointField[edgeData, endpoint];
  momentum = cutData["AssemblyMomenta"][compileIndexKey[edgeLabel]];
  branch = assemblyVertexBranch[cutData, rawVertexID];
  momentum = If[
    MemberQ[cutData["CutEdgeLabels"], edgeLabel],
    If[branch === "T", assemblyNegativeMomentum[momentum], momentum],
    If[endpoint === "Source", assemblyNegativeMomentum[momentum], momentum]
  ];
  <|
    "EdgeID" -> edgeID,
    "EdgeLabel" -> edgeLabel,
    "Endpoint" -> endpoint,
    "Field" -> field,
    "Momentum" -> momentum,
    "Indices" -> assemblyEndpointIndices[
      cutData["AssemblyFields"],
      edgeLabel,
      endpoint,
      edgeData
    ]
  |>
];

assemblyIncidentRays[
  database_RuleDatabase,
  cutData_Association,
  routing_MomentumRoutingIR,
  GraphVertexIR[rawVertexID_, _Association]
] := SortBy[
  assemblyGraphRay[
    database,
    cutData,
    routing,
    #[[1]],
    #[[2]]
  ] & /@ assemblyIncidentEdgeEndpoints[
    cutData,
    rawVertexID
  ],
  ToString[FullForm[#1["EdgeLabel"]], InputForm] &
];

assemblyEdgeRays[
  database_RuleDatabase,
  cutData_Association,
  routing_MomentumRoutingIR,
  edge : GraphEdgeIR[_, edgeData_Association]
] := {
  assemblyGraphRay[
    database,
    cutData,
    routing,
    edge,
    "Source"
  ],
  assemblyGraphRay[
    database,
    cutData,
    routing,
    edge,
    "Target"
  ]
};

assemblySlotID[slot_Association] := slot["SlotID"];

assemblySlotID[SourceRaySlot[slotID_, _, _Association]] := slotID;

assemblySlotField[slot_Association] := slot["Field"];

assemblySlotField[SourceRaySlot[_, fieldID_, _Association]] := fieldID;

assemblySlotIndices[slot_Association] := slot["Indices"];

assemblySlotIndices[SourceRaySlot[_, _, data_Association]] :=
  data["Indices"];

assemblySlotsByRays[slots_List, rays_List] := Module[
  {byField, positions = <||>},
  byField = GroupBy[slots, compileIndexKey[assemblySlotField[#]] &];
  Map[Function[ray, With[{key = compileIndexKey[ray["Field"]]},
    AssociateTo[positions, key -> (Lookup[positions, key, 0] + 1)];
    byField[key][[positions[key]]]
  ]], rays]
];

assemblyBulkRayAssignments[data_Association, rays_List] :=
  assemblySlotsByRays[data["Slots"][[#]], rays] & /@ data["SlotSymmetry"];

assemblySourceRayAssignmentsFromRemaining[{}, {}] := {{}};

assemblySourceRayAssignmentsFromRemaining[slots_List, rays_List] := Module[
  {field, choices},
  field = assemblySlotField[First[slots]];
  choices = DeleteDuplicates@Select[
    rays,
    SameQ[#["Field"], field] &
  ];
  Flatten[
    Map[
      Function[ray,
        Prepend[#, ray] & /@ assemblySourceRayAssignmentsFromRemaining[
          Rest[slots],
          DeleteCases[rays, ray, {1}, 1]
        ]
      ],
      choices
    ],
    1
  ]
];

assemblySourceRayAssignments[slots_List, rays_List] := Module[
  {slotFields, rayFields},
  If[
    Length[slots] =!= Length[rays],
    {},
    slotFields = HoldComplete /@ (assemblySlotField /@ slots);
    rayFields = HoldComplete /@ (Function[ray, ray["Field"]] /@ rays);
    If[
      KeySort[Counts[slotFields]] =!= KeySort[Counts[rayFields]],
      {},
      assemblySourceRayAssignmentsFromRemaining[slots, rays]
    ]
  ]
];

assemblyScopeExpression[expr_, scope_] := Module[
  {indices, momenta, indexRules, momentumRules},
  indices = DeleteDuplicates@Cases[
    expr,
    index : IRIndex[_, _, _, _IRLocalIndexOwner] :> index,
    Infinity
  ];
  momenta = DeleteDuplicates@Cases[
    expr,
    momentum : IRMomentum[_IRDummyMomentum, _] :> momentum,
    Infinity
  ];
  indexRules = Map[
    Function[index,
      index -> IRIndex[
        {scope, index[[1]]},
        index[[2]],
        index[[3]],
        IRLocalIndexOwner[{scope, index[[4, 1]]}]
      ]
    ],
    indices
  ];
  momentumRules = Map[
    Function[momentum,
      momentum -> IRMomentum[
        IRDummyMomentum[{scope, momentum[[1, 1]]}],
        momentum[[2]]
      ]
    ],
    momenta
  ];
  expr /. Join[indexRules, momentumRules]
];



assemblyMomentumRules[slots_List, rays_List] := Flatten@MapThread[
  Function[{slot, ray},
    {
      IRRayMomentum[assemblySlotID[slot]] -> ray["Momentum"],
      IRMomentum[
        IRExternalMomentum[assemblySlotID[slot]],
        _
      ] :> ray["Momentum"]
    }
  ],
  {slots, rays}
];

assemblyIndexBindings[slots_List, rays_List] := Flatten@MapThread[
  MapThread[
    IRIndexBinding,
    {assemblySlotIndices[#1], #2["Indices"]}
  ] &,
  {slots, rays}
];

assemblyInsertKernel[
  kernel_,
  allSlots_List,
  declaredBindings_List,
  assignedSlots_List,
  rays_List,
  scope_
] := Module[
  {scoped, scopedKernel, scopedSlots, scopedBindings, slots, slotIndex},
  scoped = assemblyScopeExpression[
    IRBoundExpression[{kernel, allSlots}, declaredBindings],
    scope
  ];
  scopedKernel = scoped[[1, 1]];
  scopedSlots = scoped[[1, 2]];
  scopedBindings = scoped[[2]];
  slotIndex = Association[(compileIndexKey[assemblySlotID[#]] -> #) & /@ scopedSlots];
  slots = slotIndex[compileIndexKey[assemblySlotID[#]]] & /@ assignedSlots;
  IRBoundExpression[
    scopedKernel /. assemblyMomentumRules[slots, rays],
    Join[
      scopedBindings,
      assemblyIndexBindings[slots, rays]
    ]
  ]
];

assemblyOrderedAssignedRays[
  allSlots_List,
  assignedSlots_List,
  rays_List
] := Module[
  {rayBySlot},
  rayBySlot = AssociationThread[assemblySlotID /@ assignedSlots, rays];
  Lookup[rayBySlot, Key /@ (assemblySlotID /@ allSlots)]
];

assemblyBulkVertexContributionRecords[
  problemData_Association,
  cutData_Association,
  routing_MomentumRoutingIR,
  vertex : GraphVertexIR[rawVertexID_, vertexData_Association]
] := Module[
  {
    database,
    branch,
    vertexLabel,
    rays,
    memberRuleIDs,
    records,
    failure
  },
  database = problemData["RuleDatabase"];
  branch = assemblyVertexBranch[cutData, rawVertexID];
  vertexLabel = assemblyCanonicalLabel[
    cutData["AssemblyVertexLabels"],
    rawVertexID
  ];
  rays = assemblyIncidentRays[database, cutData, routing, vertex];
  memberRuleIDs = vertexData["MemberRuleIDs"];
  records = Flatten@MapIndexed[
    Function[{ruleID, rulePosition},
      Module[{data, assignments},
        data = bulkRuleDataForBranch[database, ruleID, branch];
        If[FailureQ[data],
          Return[{
            Failure[
              "BulkVertexRuleMaterializationFailed",
              <|
                "VertexLabel" -> vertexLabel,
                "Branch" -> branch,
                "Cause" -> data
              |>
            ]
          }]
        ];
        assignments = assemblyBulkRayAssignments[data, rays];
        MapIndexed[
          Function[{assignment, assignmentPosition},
            Module[{orderedRays},
              orderedRays = assemblyOrderedAssignedRays[
                data["Slots"],
                assignment,
                rays
              ];
              <|
                "Kind" -> "BulkVertex",
                "ComponentLabel" -> vertexLabel,
                "Branch" -> branch,
                "StatisticsSlots" -> data["Slots"],
                "StatisticsRays" -> orderedRays,
                "Expression" -> assemblyInsertKernel[
                  data["Kernel"],
                  data["Slots"],
                  data["IndexBindings"],
                  assignment,
                  rays,
                  {
                    "BulkVertex",
                    vertexLabel,
                    ruleID,
                    First[rulePosition],
                    First[assignmentPosition]
                  }
                ],
                "ChoiceKey" -> {
                  "BulkVertex",
                  vertexLabel,
                  branch,
                  ruleID,
                  First[rulePosition],
                  First[assignmentPosition]
                }
              |>
            ]
          ],
          assignments
        ]
      ]
    ],
    memberRuleIDs
  ];
  failure = SelectFirst[records, FailureQ, None];
  If[FailureQ[failure], failure, records]
];

assemblyVirtualEdgeContributionRecords[
  problemData_Association,
  cutData_Association,
  routing_MomentumRoutingIR,
  edge : GraphEdgeIR[edgeID_, edgeData_Association]
] := Module[
  {
    database,
    edgeLabel,
    branch,
    rays,
    memberRuleIDs,
    records,
    failure
  },
  database = problemData["RuleDatabase"];
  edgeLabel = assemblyCanonicalLabel[
    cutData["AssemblyEdgeLabels"],
    edgeID
  ];
  branch = assemblyVertexBranch[cutData, edgeData["Source"]];
  rays = assemblyEdgeRays[database, cutData, routing, edge];
  memberRuleIDs = edgeData["MemberRuleIDs"];
  records = Flatten@MapIndexed[
    Function[{ruleID, rulePosition},
      Module[{data, assignments},
        data = bulkRuleDataForBranch[database, ruleID, branch];
        If[FailureQ[data],
          Return[{
            Failure[
              "VirtualEdgeRuleMaterializationFailed",
              <|
                "EdgeLabel" -> edgeLabel,
                "Branch" -> branch,
                "Cause" -> data
              |>
            ]
          }]
        ];
        assignments = assemblyBulkRayAssignments[data, rays];
        MapIndexed[
          Function[{assignment, assignmentPosition},
            Module[{orderedRays},
              orderedRays = assemblyOrderedAssignedRays[
                data["Slots"],
                assignment,
                rays
              ];
              <|
                "Kind" -> "VirtualEdge",
                "ComponentLabel" -> edgeLabel,
                "Branch" -> branch,
                "StatisticsSlots" -> data["Slots"],
                "StatisticsRays" -> orderedRays,
                "WickContractionOrder" -> Lookup[data, "WickContractionOrder", None],
                "Expression" -> assemblyInsertKernel[
                  data["Kernel"],
                  data["Slots"],
                  data["IndexBindings"],
                  assignment,
                  rays,
                  {
                    "VirtualEdge",
                    edgeLabel,
                    ruleID,
                    First[rulePosition],
                    First[assignmentPosition]
                  }
                ],
                "ChoiceKey" -> {
                  "VirtualEdge",
                  edgeLabel,
                  branch,
                  ruleID,
                  First[rulePosition],
                  First[assignmentPosition]
                }
              |>
            ]
          ],
          assignments
        ]
      ]
    ],
    memberRuleIDs
  ];
  failure = SelectFirst[records, FailureQ, None];
  If[FailureQ[failure], failure, records]
];

assemblySourceVertices[problemData_Association] := Module[
  {catalogData},
  catalogData = assemblySourceCatalogData[
    problemData["SourceVertexCatalog"]
  ];
  Join[
    catalogData["TSourceVertices"],
    catalogData["AntiTSourceVertices"]
  ]
];

assemblySourceVertex[problemData_Association, sourceVertexID_] := FirstCase[
  assemblySourceVertices[problemData],
  vertex : SourceVertexIR[id_, _Association] /; SameQ[id, sourceVertexID] :> vertex
];

assemblySourceTermData[
  SourceKernelTerm[_, data_Association]
] := data;

(* Resolve the explicitly declared source contraction against the selected
   source vertices of this realization. This is an ordinary algebra factor:
   color traces, spin projectors and normalization are not metadata-only. *)
assemblySourceContraction[problemData_Association, realization_Association] := Module[
  {kernel, refs, rules, selected, result},
  kernel = problemData["SourceContract"][[2, "SourceContraction"]];
  refs = DeleteDuplicates@Cases[kernel, _SourceOpenIndex, {0, Infinity}];
  selected = Select[realization["SelectedSlotData"], Lookup[#, "Kind"] === "SourceVertex" &];
  rules = Map[Function[ref, Module[{vertices, indices},
    vertices = Select[selected, Lookup[#, "Branch"] === ref[[1]] &];
    indices = DeleteDuplicates@Flatten[
      (assemblySourceVertex[problemData, #["SourceVertexID"]][[2, "OpenIndices"]] &) /@ vertices, 1];
    indices = Select[indices, MatchQ[#, IRIndex[{_, "OpenIndex", name_} /; name === ref[[2]], _, _, _]] &];
    If[Length[indices] =!= 1,
      Failure["SourceContractionIndexUnresolved", <|"Reference" -> ref, "Indices" -> indices|>],
      ref -> First[indices]]
  ]], refs];
  result = SelectFirst[rules, FailureQ, None];
  If[FailureQ[result], result, kernel /. rules]
];

assemblySourceContributionRecords[
  problemData_Association,
  cutData_Association,
  routing_MomentumRoutingIR,
  vertex : GraphVertexIR[rawVertexID_, vertexData_Association]
] := Module[
  {
    database,
    rays,
    vertexLabel,
    branch,
    sourceVertexIDs,
    records
  },
  database = problemData["RuleDatabase"];
  rays = assemblyIncidentRays[database, cutData, routing, vertex];
  vertexLabel = assemblyCanonicalLabel[
    cutData["AssemblyVertexLabels"],
    rawVertexID
  ];
  branch = assemblyVertexBranch[cutData, rawVertexID];
  sourceVertexIDs = vertexData["SourceVertexIDs"];
  records = Flatten@MapIndexed[
    Function[{sourceVertexID, sourcePosition},
      Module[{sourceVertex, sourceData, kernelTerms},
        sourceVertex = assemblySourceVertex[
          problemData,
          sourceVertexID
        ];
        sourceData = sourceVertex[[2]];
        kernelTerms = sourceData["KernelTerms"];
        Flatten@MapIndexed[
          Function[{term, termPosition},
            Module[{termData, assignments},
              termData = assemblySourceTermData[term];
              assignments = assemblySourceRayAssignments[
                termData["RaySlots"],
                rays
              ];
              MapIndexed[
                Function[{assignedRays, assignmentPosition},
                  Module[{ruleIDs},
                    ruleIDs = termData["RuleIDs"];
                    <|
                      "Kind" -> "SourceVertex",
                      "ComponentLabel" -> vertexLabel,
                      "Branch" -> branch,
                      "SourceVertexID" -> sourceVertexID,
                      "StatisticsSlots" -> termData["RaySlots"],
                      "StatisticsRays" -> assignedRays,
                      "Expression" -> assemblyInsertKernel[
                        termData["Kernel"],
                        termData["RaySlots"],
                        termData["IndexBindings"],
                        termData["RaySlots"],
                        assignedRays,
                        {
                          "SourceVertex",
                          vertexLabel,
                          sourceVertexID,
                          First[sourcePosition],
                          First[termPosition],
                          First[assignmentPosition]
                        }
                      ],
                      "ChoiceKey" -> {
                        "SourceVertex",
                        vertexLabel,
                        branch,
                        sourceVertexID,
                        First[sourcePosition],
                        term[[1]],
                        First[termPosition],
                        SortBy[ruleIDs, graphIRStableKey],
                        First[assignmentPosition]
                      }
                    |>
                  ]
                ],
                assignments
              ]
            ]
          ],
          kernelTerms
        ]
      ]
    ],
    sourceVertexIDs
  ];
  records
];

assemblyChoiceGroup[kind_String, componentLabel_, choices_] := If[FailureQ[choices], choices,
  <|
    "Kind" -> kind,
    "ComponentLabel" -> componentLabel,
    "Choices" -> choices
  |>
];

assemblyChoiceRadices[groups_List] := Length[#1["Choices"]] & /@ groups;

assemblyChoiceCount[groups_List] := Times @@ assemblyChoiceRadices[groups];

assemblyChoiceCombinationAt[groups_List, index_Integer] := Module[
  {radices, remainder, positions},
  radices = assemblyChoiceRadices[groups];
  remainder = index - 1;
    positions = ConstantArray[1, Length[radices]];
    Do[
      positions[[position]] = Mod[remainder, radices[[position]]] + 1;
      remainder = Quotient[remainder, radices[[position]]],
      {position, Length[radices], 1, -1}
    ];
    MapThread[
      #1["Choices"][[#2]] &,
      {groups, positions}
    ]
];

assemblyRealizationKey[cutGraphID_, combination_List] := Prepend[
  Map[
    Function[kindAndLabel,
      {kindAndLabel[[2]], Lookup[
        Select[combination, Lookup[#, "Kind", None] === kindAndLabel[[1]] &],
        "ChoiceKey", {}
      ]}
    ],
    {{"SourceVertex", "SourceChoices"}, {"BulkVertex", "BulkVertexChoices"},
     {"VirtualEdge", "VirtualEdgeChoices"}}
  ],
  cutGraphID
];

assemblyRealizationRecord[
  cutGraphID_,
  combination_List
] := Module[
  {
    selectedSlotData,
    key
  },
  key = assemblyRealizationKey[cutGraphID, combination];
  selectedSlotData = Map[
    KeyTake[
      #,
      {"Kind", "ComponentLabel", "Branch", "SourceVertexID", "ChoiceKey",
        "StatisticsSlots", "StatisticsRays", "WickContractionOrder"}
    ] &,
    combination
  ];
  <|
    "Key" -> key,
    "Factors" -> Lookup[combination, "Expression", {}],
    "SelectedSlotData" -> selectedSlotData
  |>
];

assemblyRealizationAt[
  cutGraphID_,
  groups_List,
  index_Integer
] := assemblyRealizationRecord[cutGraphID, assemblyChoiceCombinationAt[groups, index]];

assemblyGraphRealizationGroups[
  problemData_Association,
  CutGraphIR[_, cutData_Association],
  routing_MomentumRoutingIR
] := Module[
  {
    vertices,
    sourceVertices,
    bulkVertices,
    virtualEdgeLabels,
    sourceGroups,
    bulkGroups,
    virtualGroups,
    groups,
    failure
  },
  vertices = assemblyForwardData[cutData["ForwardGraph"]]["Vertices"];
  sourceVertices = SortBy[
    Select[vertices, #[[2]]["Kind"] === "Source" &],
    graphIRStableKey[
      assemblyCanonicalLabel[cutData["AssemblyVertexLabels"], #[[1]]]
    ] &
  ];
  bulkVertices = SortBy[
    Select[vertices, #[[2]]["Kind"] =!= "Source" &],
    graphIRStableKey[
      assemblyCanonicalLabel[cutData["AssemblyVertexLabels"], #[[1]]]
    ] &
  ];
  virtualEdgeLabels = SortBy[
    DeleteDuplicates@Join[
      Lookup[cutData, "TVirtualEdgeLabels", {}],
      Lookup[cutData, "AntiTVirtualEdgeLabels", {}]
    ],
    graphIRStableKey
  ];
  sourceGroups = Map[
    Function[vertex,
      With[
        {
          label = assemblyCanonicalLabel[
            cutData["AssemblyVertexLabels"],
            vertex[[1]]
          ]
        },
        assemblyChoiceGroup[
          "SourceVertex",
          label,
          assemblySourceContributionRecords[
            problemData,
            cutData,
            routing,
            vertex
          ]
        ]
      ]
    ],
    sourceVertices
  ];
  bulkGroups = Map[
    Function[vertex,
      With[
        {
          label = assemblyCanonicalLabel[
            cutData["AssemblyVertexLabels"],
            vertex[[1]]
          ]
        },
        assemblyChoiceGroup[
          "BulkVertex",
          label,
          assemblyBulkVertexContributionRecords[
            problemData,
            cutData,
            routing,
            vertex
          ]
        ]
      ]
    ],
    bulkVertices
  ];
  virtualGroups = Map[
    Function[edgeLabel,
      assemblyChoiceGroup[
        "VirtualEdge",
        edgeLabel,
        assemblyVirtualEdgeContributionRecords[
          problemData,
          cutData,
          routing,
          assemblyRawEdge[cutData, edgeLabel]
        ]
      ]
    ],
    virtualEdgeLabels
  ];
  groups = Join[sourceGroups, bulkGroups, virtualGroups];
  failure = SelectFirst[groups, FailureQ, None];
  If[FailureQ[failure], failure, groups]
];

assemblyCutKernelBody[ResolvedStateKernel[kernel_]] := kernel;

assemblyCutKernelBody[SummedStateKernel[kernel_]] := kernel;

assemblyResolvedStateQ[_ResolvedStateKernel] := True;

assemblyResolvedStateQ[_SummedStateKernel] := False;

assemblyCutEndpoint[
  cutData_Association,
  edgeData_Association,
  branch_
] := First@Select[
  {"Source", "Target"},
  assemblyVertexBranch[
    cutData,
    edgeData[#]
  ] === branch &
];

assemblyCutIndexData[
  particleID_,
  signature_Association
] := <|
  "T" -> assemblyIndicesFromSignature[
    signature["T"],
    {"CutKernel", particleID, "T"}
  ],
  "AntiT" -> assemblyIndicesFromSignature[
    signature["AntiT"],
    {"CutKernel", particleID, "AntiT"}
  ]
|>;

assemblyCutContribution[
  problemData_Association,
  cutData_Association,
  routing_MomentumRoutingIR,
  particle : CutParticleIR[particleID_, particleData_Association]
] := Module[
  {
    database,
    edgeLabel,
    rawEdge,
    edgeData,
    momentum,
    state,
    indices,
    endpoints,
    endpointIndices,
    scoped,
    replacements,
    bindings,
    measurementIndexRules,
    kernel,
    phaseSpaceFactors,
    measure
  },
  database = problemData["RuleDatabase"];
  edgeLabel = particleData["EdgeID"];
  rawEdge = assemblyRawEdge[cutData, edgeLabel];
  edgeData = rawEdge[[2]];
  momentum = cutData["AssemblyMomenta"][compileIndexKey[edgeLabel]];
  state = particleData["StateVariable"];
  indices = assemblyCutIndexData[
    particleID,
    particleData["CutIndexSignature"]
  ];
  endpoints = <|
    "T" -> assemblyCutEndpoint[cutData, edgeData, "T"],
    "AntiT" -> assemblyCutEndpoint[cutData, edgeData, "AntiT"]
  |>;
  endpointIndices = Association@KeyValueMap[
    Function[{branch, endpoint},
      branch -> assemblyEndpointIndices[
        cutData["AssemblyFields"],
        edgeLabel,
        endpoint,
        edgeData
      ]
    ],
    endpoints
  ];
  scoped = assemblyScopeExpression[
    {
      assemblyCutKernelBody[particleData["StateKernel"]],
      particleData["OnShellKernel"],
      particleData["IntegrationMeasure"],
      Lookup[particleData, "PhaseSpaceFactors", {}]
    },
    {"CutParticle", particleID}
  ];
  replacements = Join[
    {
      IRCutMomentum -> momentum,
      IRCutState -> state
    },
    Flatten@KeyValueMap[
      Function[{branch, branchIndices},
        MapIndexed[
          IRCutIndex[branch, First[#2]] -> #1 &,
          branchIndices
        ]
      ],
      indices
    ]
  ];
  bindings = Flatten@KeyValueMap[
    MapThread[
      IRIndexBinding,
      {#2, endpointIndices[#1]}
    ] &,
    indices
  ];
  measurementIndexRules = Flatten@KeyValueMap[
    Function[{branch, branchIndices},
      MapThread[
        CutParticleIndex[
          particleID,
          branch,
          #1[[1]],
          #1[[2]]["Space"],
          #1[[2]]["Variance"]
        ] -> #2 &,
        {
          MapIndexed[{First[#2], #1} &, particleData[
            "CutIndexSignature"
          ][branch]],
          branchIndices
        }
      ]
    ],
    indices
  ];
  kernel = IRBoundExpression[
    IRProduct[scoped[[{1, 2}]] /. replacements],
    bindings
  ];
  phaseSpaceFactors = scoped[[4]] /. replacements;
  measure = IRProduct@Join[
    {scoped[[3]] /. replacements},
    phaseSpaceFactors
  ];
  <|
    "ParticleID" -> particleID,
    "Kernel" -> kernel,
    "Measure" -> measure,
    "MeasurementIndexRules" -> measurementIndexRules,
    "ResolvedState" -> assemblyResolvedStateQ[
      particleData["StateKernel"]
    ],
    "StateVariable" -> state,
    "StateDomain" -> particleData["StateDomain"],
    "CutRuleID" -> particleData["CutRuleID"]
  |>
];

assemblyCutContributions[
  problemData_Association,
  cutData_Association,
  routing_MomentumRoutingIR
] := assemblyCutContribution[
      problemData,
      cutData,
      routing,
      #
    ] & /@ cutData["CutParticles"];

assemblyCutMeasureData[cutContributions_List] := Map[
  <|
    "ParticleID" -> #1["ParticleID"],
    "CutRuleID" -> #1["CutRuleID"],
    "Measure" -> #1["Measure"]
  |> &,
  cutContributions
];

assemblyMeasurementIndexRules[cutContributions_List] := Flatten[
  #1["MeasurementIndexRules"] & /@ cutContributions
];

assemblySourceMomentumFactor[
  SourceMomentumRouting["PositionSpace", data_Association]
] := data["FourierPhase"];

assemblySourceMomentumFactor[
  SourceMomentumRouting["FixedTransfer", data_Association]
] := data["MomentumConstraint"];

assemblyGrassmannOddEdgeQ[
  GraphEdgeIR[_, data_Association]
] := data["Statistics"]["GrassmannParity"] === 1;

(* Vertex order and field parities are fixed by the cut. Only selected slot
   assignments and their Wick pairing vary between realizations. *)
assemblyStatisticsContext[problemData_Association, cutData_Association] := Module[
  {convention, vertices, fieldData, oddEdges, cutOrders},
  convention = problemData["SourceContract"][[2, "StatisticsConvention", 2]];
  vertices = SortBy[assemblyForwardData[cutData["ForwardGraph"]]["Vertices"],
    Function[vertex, With[{data = vertex[[2]], branch = assemblyVertexBranch[cutData, vertex[[1]]]},
      {First@FirstPosition[convention["BranchOrder"], branch],
       If[data["Kind"] === "Source",
         First@FirstPosition[convention["ExternalSourceOrder"], data["ContourBranch"]],
         Length[convention["ExternalSourceOrder"]] + 1],
       graphIRStableKey[assemblyCanonicalLabel[cutData["AssemblyVertexLabels"], vertex[[1]]]]}]]];
  fieldData = Association[(compileIndexKey[#[[1]]] -> #[[2, "Statistics", "GrassmannParity"]]) & /@
    problemData["RuleDatabase"][[2, "Fields"]]];
  oddEdges = Select[assemblyForwardData[cutData["ForwardGraph"]]["Edges"], assemblyGrassmannOddEdgeQ];
  (* Only Grassmann edges carry a Wick endpoint order. *)
  cutOrders = Association[Map[Function[particle,
    compileIndexKey[particle[[2, "EdgeID"]]] -> particle[[2, "WickContractionOrder"]]],
    Select[cutData["CutParticles"],
      KeyExistsQ[#[[2]], "WickContractionOrder"] &]]];
  <|"PairingCrossingFactor" -> convention["PairingCrossingFactor"],
    "Vertices" -> Map[Function[vertex, <|
      "Label" -> assemblyCanonicalLabel[cutData["AssemblyVertexLabels"], vertex[[1]]],
      "Branch" -> assemblyVertexBranch[cutData, vertex[[1]]],
      "Kind" -> vertex[[2, "Kind"]],
      "SourceIdentity" -> vertex[[2, "ContourBranch"]]|>], vertices],
    "FieldParities" -> fieldData,
    "OddEdgeLabels" -> (assemblyCanonicalLabel[cutData["AssemblyEdgeLabels"], #[[1]]] & /@ oddEdges),
    "CutOrders" -> cutOrders|>
];

assemblyStatisticsSign[context_Association, realization_Association] := Module[
  {selected, occurrences, pairs, contractionOrders},
  selected = Association[(compileIndexKey[{#["Kind"], #["ComponentLabel"]}] -> #) & /@
    realization["SelectedSlotData"]];
  occurrences = Flatten[MapIndexed[Function[{vertex, position}, Module[{choice, rays, odd},
    choice = selected[compileIndexKey[{
      If[vertex["Kind"] === "Source", "SourceVertex", "BulkVertex"], vertex["Label"]}]];
    rays = choice["StatisticsRays"];
    odd = Select[Range[Length[rays]], context["FieldParities"][compileIndexKey[rays[[#, "Field"]]]] === 1 &];
    Map[Function[slot, <|"VertexLabel" -> vertex["Label"], "Branch" -> vertex["Branch"],
      "VertexPosition" -> First[position], "SlotPosition" -> slot,
      "EdgeLabel" -> rays[[slot, "EdgeLabel"]], "Endpoint" -> rays[[slot, "Endpoint"]],
      "Field" -> rays[[slot, "Field"]], "VertexKind" -> vertex["Kind"],
      "SourceIdentity" -> vertex["SourceIdentity"], "AssemblyChoiceKey" -> choice["ChoiceKey"]|>], odd]
  ]], context["Vertices"]], 1];
  pairs = GroupBy[occurrences, compileIndexKey[#["EdgeLabel"]] &];
  contractionOrders = Map[Function[label, Module[{key = compileIndexKey[label], pair, choice, endpoints},
    If[KeyExistsQ[context["CutOrders"], key],
      pair = Association[(#["Branch"] -> #["Endpoint"]) & /@ pairs[key]];
      endpoints = Lookup[pair, context["CutOrders"][key]],
      choice = selected[compileIndexKey[{"VirtualEdge", label}]];
      endpoints = Lookup[choice["StatisticsRays"][[choice["WickContractionOrder"]]], "Endpoint"]];
    <|"EdgeLabel" -> label, "OrderedEndpoints" -> endpoints|>
  ]], context["OddEdgeLabels"]];
  statisticsSignFromResolvedGraph[<|"PairingCrossingFactor" -> context["PairingCrossingFactor"],
    "ContractionOrders" -> contractionOrders, "Occurrences" -> occurrences|>]
];

assemblyStateSums[IRScalar[0], _List] := IRScalar[0];

assemblyStateSums[expression_, cutContributions_List] := Fold[
  Function[{body, contribution},
    IRStateSum[
      contribution["StateVariable"],
      contribution["StateDomain"],
      body
    ]
  ],
  expression,
  Select[cutContributions, #1["ResolvedState"] &]
];

(* Dummy momenta are numbered by first occurrence in the coupled scope. The
   routing bases and maps come first, so the labels are fixed by the cut
   graph's momentum routing, shared by every realization of that cut and
   independent of the form in which the algebra reduction returned the
   expression. Equal integrals then carry equal labels and group exactly. *)
assemblyCanonicalScope[
  expression_,
  cutMeasureData_List,
  cutParticles_List,
  measurementExpression_,
  routingData_Association
] := Replace[CanonicalizeAlgebraIR[
  IRBoundExpression[
    {
      routingData["CutMomentumBasis"],
      routingData["TLoopMomentumBasis"],
      routingData["AntiTLoopMomentumBasis"],
      routingData["EdgeMomentumMap"],
      routingData["SourceMomentumMap"],
      cutMeasureData,
      cutParticles,
      measurementExpression,
      expression
    },
    {}
  ]
], IRBoundExpression[{cut_, t_, antiT_, edges_, sources_, measure_, particles_,
    measurement_, body_}, bound_] :> IRBoundExpression[
  {body, measure, particles, cut, t, antiT, edges, sources, measurement}, bound]];

assemblyWeightExpression[
  diagramFactor_,
  orbitMultiplicity_,
  statisticsValue_
] := IRProduct[{
  IRScalar[diagramFactor],
  IRScalar[orbitMultiplicity],
  IRScalar[statisticsValue]
}];

assemblyBasisMomenta[bases__List] := Cases[
  Join[bases],
  MomentumBasisElement[_, momentum_] :> momentum
];

assemblyMomentumDimension[
  IRMomentum[
    _,
    IRAlgebraSpace[
      _,
      KeyValuePattern[{"Dimension" -> dimension_}]
    ]
  ]
] := dimension;

assemblyIntegrationMomenta[
  cutBasis_List,
  tLoopBasis_List,
  antiTLoopBasis_List
] := DeleteDuplicates@assemblyBasisMomenta[
  cutBasis,
  tLoopBasis,
  antiTLoopBasis
];



assemblyVirtualMeasureNormalization[routingData_Association] :=
  IRProduct[
    lorentzMomentumMeasureNormalization[
      assemblyMomentumDimension[#]
    ] & /@ assemblyBasisMomenta[
      routingData["TLoopMomentumBasis"],
      routingData["AntiTLoopMomentumBasis"]
    ]
  ];

assemblySharedBareIntegrandData[
  problem : _[problemID_, problemData_Association],
  cutGraph : CutGraphIR[cutGraphID_, cutData_Association],
  routing : MomentumRoutingIR[routingID_, routingData_Association],
  CompiledMeasurementIR[measurementID_, measurementData_Association],
  compiledKinematics : CompiledCutStateKinematicsIR[_Association]
] := Module[
  {
    realizationGroups,
    realizationCount,
    cutContributions,
    cutKernels,
    cutMeasureData,
    sourceMomentumFactor,
    measurementExpression,
    cutStateMeasurementAppliedQ,
    scalarSpectators,
    matrixElementReusableQ,
    measuredCutKernel,
    virtualMeasureNormalization,
    cutStateKinematicsFactor,
    modelParameters,
    measurementParameters,
    conflictingParameters
  },
  realizationGroups = assemblyGraphRealizationGroups[
    problemData,
    cutGraph,
    routing
  ];
  If[FailureQ[realizationGroups], Return[realizationGroups]];
  realizationCount = assemblyChoiceCount[realizationGroups];
  cutContributions = assemblyCutContributions[
    problemData,
    cutData,
    routing
  ];
  cutKernels = Lookup[cutContributions, "Kernel", {}];
  cutMeasureData = assemblyCutMeasureData[cutContributions];
  sourceMomentumFactor = assemblySourceMomentumFactor[
    routingData["SourceMomentumMap"]
  ];
  measurementExpression = measurementData["Expression"] /.
    assemblyMeasurementIndexRules[cutContributions];
  cutStateMeasurementAppliedQ =
    ! FreeQ[measurementExpression, _IRCutStateOperator];
  measuredCutKernel = ApplyCutStateMeasurement[
    cutKernels,
    measurementExpression
  ];
  If[FailureQ[measuredCutKernel], Return[measuredCutKernel]];
  virtualMeasureNormalization =
    assemblyVirtualMeasureNormalization[routingData];
  cutStateKinematicsFactor = compiledKinematics[[1,"Factor"]];
  scalarSpectators = {
    measurementExpression, virtualMeasureNormalization,
    bareIntegrandCutMeasure[cutMeasureData], sourceMomentumFactor,
    cutStateKinematicsFactor
  };
  (* Absence of a cut-state operator alone does not prove scalarity. Only
     index-free central spectators permit reusing the common matrix element;
     indexed or noncommutative measurements take the full measured path. *)
  matrixElementReusableQ = ! cutStateMeasurementAppliedQ &&
    algebraIndices[scalarSpectators] === {} &&
    FreeQ[scalarSpectators, _IRNCProduct | _IRMatrixElement | _IRTrace | _IRBoundExpression] &&
    ! colorAlgebraRelevantQ[scalarSpectators] &&
    ! diracAlgebraRelevantQ[scalarSpectators];
  modelParameters = Lookup[problemData["RuleDatabase"][[2]], "Parameters", <||>];
  measurementParameters = Lookup[measurementData, "Parameters", <||>];
  conflictingParameters = Select[Intersection[Keys[modelParameters], Keys[measurementParameters]],
    ! SameQ[modelParameters[#], measurementParameters[#]] &];
  If[conflictingParameters =!= {}, Return[Failure["ConflictingCalculationParameters", <|
    "Keys" -> conflictingParameters|>]]];
  <|
    "StatisticsContext" -> assemblyStatisticsContext[problemData, cutData],
    "RealizationGroups" -> realizationGroups,
    "RealizationCount" -> realizationCount,
    "CutContributions" -> cutContributions,
    "CutKernels" -> cutKernels,
    "CutMeasureData" -> cutMeasureData,
    "SourceMomentumFactor" -> sourceMomentumFactor,
    "MeasurementExpression" -> measurementExpression,
    "MatrixElementReusableQ" -> matrixElementReusableQ,
    "MeasuredCutKernel" -> measuredCutKernel,
    "VirtualMeasureNormalization" -> virtualMeasureNormalization,
    "CutStateKinematicsFactor" -> cutStateKinematicsFactor,
    "Parameters" -> Join[modelParameters, measurementParameters],
    "LightConeBasis" -> problemData["LightConeBasis"],
    "DiagramCombinatorialFactor" ->
      cutData["WeightFactors"]["DiagramCombinatorialFactor"],
    "CutOrbitMultiplicity" ->
      cutData["WeightFactors"]["CutOrbitMultiplicity"],
    "Dimension" -> cutData["MomentumSpace"][[2,"Dimension"]],
    "EFTPower" -> problemData["CalculationSpecification"][[2, "PowerCounting", 2, "LeadingPower"]],
    "ContributionMetadata" -> cutData["ContributionMetadata"],
    "MeasurementID" -> measurementID
  |>
];

Options[PrepareBareIntegrandAssembly] = {"CliffordBackend" -> None};
PrepareBareIntegrandAssembly[
  problem : CompiledMatrixElementProblem[_, _Association],
  cutGraph : CutGraphIR[_, _Association],
  routing : MomentumRoutingIR[_, _Association],
  measurement : CompiledMeasurementIR[_, _Association],
  compiledKinematics : CompiledCutStateKinematicsIR[_Association],
  OptionsPattern[]
] := Module[
  {shared, indexedCut, backend = OptionValue["CliffordBackend"]},
  indexedCut = CutGraphIR[cutGraph[[1]], Join[assemblyIndexedCutData[cutGraph[[2]]], <|
    "AssemblyFields" -> Association[(compileIndexKey[#[[1]]] -> #[[2]]) & /@
      problem[[2, "RuleDatabase", 2, "Fields"]]],
    "AssemblyMomenta" -> Association[routing[[2, "EdgeMomentumMap"]] /.
      EdgeMomentumAssignment[label_, assignment_Association] :>
        (compileIndexKey[label] -> assignment["Momentum"])]|>]];
  shared = assemblySharedBareIntegrandData[
    problem,
    indexedCut,
    routing,
    measurement,
    compiledKinematics
  ];
  If[
    FailureQ[shared],
    shared,
    AssociateTo[shared, "CliffordBackend" -> backend];
    <|
      "Problem" -> problem,
      "CutGraph" -> cutGraph,
      "Routing" -> routing,
      "Shared" -> shared
    |>
  ]
];

assemblyBareIntegrandID[baseID_, realizationKey_] := {
  baseID,
  "Realization",
  realizationKey
};

assemblyBareIntegrandForRealization[
  baseID_,
  problem : _[problemID_, problemData_Association],
  CutGraphIR[cutGraphID_, cutData_Association],
  MomentumRoutingIR[routingID_, routingData_Association],
  shared_Association,
  realization_Association
] := Module[
  {
    statistics,
    weight,
    sourceContraction,
    expressionWork,
    matrixElementWork,
    integrationDomainExpression,
    fullReductionInput,
    stateExpression,
    canonicalScope,
    expression,
    canonicalCutMeasureData,
    canonicalCutParticles,
    cutBasis,
    tLoopBasis,
    antiTLoopBasis,
    sourceMomentumMap,
    canonicalMeasurementExpression,
    integrationMomenta,
    canonicalMomentumRules,
    bare,
    realizationKey
  },
  realizationKey = realization["Key"];
  sourceContraction = assemblySourceContraction[problemData, realization];
  If[FailureQ[sourceContraction], Return[sourceContraction]];
  statistics = assemblyStatisticsSign[shared["StatisticsContext"], realization];
  weight = assemblyWeightExpression[
    shared["DiagramCombinatorialFactor"],
    shared["CutOrbitMultiplicity"],
    statistics
  ];
  expressionWork = IRProduct@Join[
    {
      weight,
      shared["VirtualMeasureNormalization"],
      sourceContraction,
      bareIntegrandCutMeasure[shared["CutMeasureData"]],
      shared["SourceMomentumFactor"],
      shared["CutStateKinematicsFactor"]
    },
    realization["Factors"],
    {shared["MeasuredCutKernel"]}
  ];
  (* Keep the integration domain as a compact current datum.  Algebra may
     reduce the numerator to zero, but that must not erase the already-declared
     on-shell/support domain or require retaining the full pre-reduction tree. *)
  integrationDomainExpression = With[
    {factors = Cases[
      expressionWork,
      _IROnShellDelta | _IRPositiveEnergyTheta |
        _IRCutStateConstraintDelta | _IRTheta,
      {0, Infinity}
    ]},
    If[factors === {}, IRScalar[1], IRProduct[factors]]
  ];
  If[
    TrueQ[shared["MatrixElementReusableQ"]],
    matrixElementWork = IRProduct@Join[
      {weight, sourceContraction},
      realization["Factors"],
      shared["CutKernels"]
    ]
  ];
  sourceContraction =.;
  If[
    TrueQ[shared["MatrixElementReusableQ"]],
    (* Reduce the common matrix only when the measured expression actually
       consumes this factorized result. It is not a second output channel. *)
    matrixElementWork = ReduceAlgebraIR[
      matrixElementWork,
      "CliffordBackend" -> shared["CliffordBackend"]
    ];
    If[FailureQ[matrixElementWork],
      Return[Failure[
        "BareIntegrandMatrixElementReductionFailed",
        <|"RealizationKey" -> realizationKey, "Cause" -> matrixElementWork|>
      ]]
    ];
    fullReductionInput = IRProduct[{
      shared["VirtualMeasureNormalization"],
      bareIntegrandCutMeasure[shared["CutMeasureData"]],
      shared["SourceMomentumFactor"],
      shared["CutStateKinematicsFactor"],
      matrixElementWork,
      shared["MeasurementExpression"]
    }];
    expressionWork = ReduceAlgebraIR[
      fullReductionInput,
      "CliffordBackend" -> shared["CliffordBackend"]
    ],
    expressionWork = ReduceAlgebraIR[
      expressionWork,
      "CliffordBackend" -> shared["CliffordBackend"]
    ]
  ];
  If[FailureQ[expressionWork],
    Return[Failure[
      "BareIntegrandAlgebraReductionFailed",
      <|"RealizationKey" -> realizationKey, "Cause" -> expressionWork|>
    ]]
  ];
  stateExpression = assemblyStateSums[
    expressionWork,
    shared["CutContributions"]
  ];
  expressionWork =.;
  matrixElementWork =.;
  fullReductionInput =.;
  canonicalScope = assemblyCanonicalScope[
    stateExpression,
    shared["CutMeasureData"],
    cutData["CutParticles"],
    shared["MeasurementExpression"],
    routingData
  ];
  If[FailureQ[canonicalScope], Return[canonicalScope]];
  expression = canonicalScope[[1, 1]];
  canonicalCutMeasureData = canonicalScope[[1, 2]];
  canonicalCutParticles = canonicalScope[[1, 3]];
  cutBasis = canonicalScope[[1, 4]];
  tLoopBasis = canonicalScope[[1, 5]];
  antiTLoopBasis = canonicalScope[[1, 6]];
  sourceMomentumMap = canonicalScope[[1, 8]];
  canonicalMeasurementExpression = canonicalScope[[1, 9]];
  canonicalScope =.;
  stateExpression =.;
  (* The compact integration-domain expression must use the same canonical routed momenta as
     the final expression, without retaining any pre-reduction expression tree. *)
  canonicalMomentumRules = MapThread[Rule, {
    assemblyBasisMomenta[routingData["CutMomentumBasis"],
      routingData["TLoopMomentumBasis"], routingData["AntiTLoopMomentumBasis"]],
    assemblyBasisMomenta[cutBasis, tLoopBasis, antiTLoopBasis]
  }];
  integrationDomainExpression =
    integrationDomainExpression /. canonicalMomentumRules;
  integrationMomenta = assemblyIntegrationMomenta[
    cutBasis,
    tLoopBasis,
    antiTLoopBasis
  ];
  bare = BareIntegrandIR[
    assemblyBareIntegrandID[baseID, realizationKey],
    <|
      "Expression" -> expression,
      "IntegrationDomainExpression" -> integrationDomainExpression,
      "IntegrationMomenta" -> integrationMomenta,
      "Dimension" -> shared["Dimension"],
      "LightConeBasis" -> shared["LightConeBasis"],
      "Parameters" -> shared["Parameters"],
      "EFTPower" -> shared["EFTPower"],
      "ContributionMetadata" -> shared["ContributionMetadata"],
      "CutMeasureData" -> canonicalCutMeasureData,
      "CutParticles" -> canonicalCutParticles,
      "MeasurementExpression" -> canonicalMeasurementExpression,
      "CutMomentumBasis" -> cutBasis,
      "TLoopMomentumBasis" -> tLoopBasis,
      "AntiTLoopMomentumBasis" -> antiTLoopBasis,
      "SourceMomentumMap" -> sourceMomentumMap,
      "MeasurementID" -> shared["MeasurementID"],
      "CutGraphID" -> cutGraphID,
      "RealizationKey" -> realizationKey
    |>
  ];
  bare
];

assemblyBareIntegrandAt[integrandID_, data_Association, realizationIndex_Integer] :=
  assemblyBareIntegrandForRealization[
    integrandID, data["Problem"], data["CutGraph"], data["Routing"],
    data["Shared"], assemblyRealizationAt[
      data["CutGraph"][[1]], data["Shared"]["RealizationGroups"], realizationIndex
    ]
  ];
