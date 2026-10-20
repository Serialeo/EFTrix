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
  assemblyChoicePlan,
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
  (KeyValuePattern[{"DiagramID" -> _, "Topology" -> data_Association}]?(RecordQ["ForwardGraph"]))
] := data;

assemblySourceCatalogData[
  (KeyValuePattern[{"CatalogID" -> _, "Vertices" -> data_Association}]?(RecordQ["SourceVertices"]))
] := data;

(* Per-cut lookup tables are built from the current graph and discarded after
   preparation. Their values are upstream data, not a second validation layer. *)
assemblyIndexedCutData[cutData_Association] := Module[
  {vertices, edges, vertexLabels, edgeLabels, incidents},
  vertices = cutData["ForwardVertexLabels"];
  edges = assemblyForwardData[cutData["ForwardGraph"]]["Edges"];
  vertexLabels = Association[vertices /. (KeyValuePattern[{"CanonicalLabel" -> id_, "Permutation" -> label_}]?(RecordQ["CanonicalGraphLabel"])) :>
    (calculationIndexKey[id] -> label)];
  edgeLabels = Association[cutData["ForwardEdgeLabels"] /.
    (KeyValuePattern[{"CanonicalLabel" -> id_, "Permutation" -> label_}]?(RecordQ["CanonicalGraphLabel"])) :> (calculationIndexKey[id] -> label)];
  incidents = GroupBy[Flatten[Table[{edge, endpoint}, {edge, edges},
      {endpoint, {"Source", "Target"}}], 1],
    calculationIndexKey[ObjectPart[#, 1, 2][ObjectPart[#, 2]]] &];
  Join[cutData, <|
    "AssemblyVertexLabels" -> vertexLabels,
    "AssemblyEdgeLabels" -> edgeLabels,
    "AssemblyEdges" -> Association[(calculationIndexKey[edgeLabels[calculationIndexKey[ObjectPart[#, 1]]]] -> #) & /@ edges],
    "AssemblyIncidents" -> incidents,
    "AssemblyBranches" -> Association@KeyValueMap[
      #1 -> If[MemberQ[cutData["TVertexLabels"], #2], "T", "AntiT"] &, vertexLabels]
  |>]
];

assemblyCanonicalLabel[labels_Association, rawID_] := labels[calculationIndexKey[rawID]];

assemblyRawEdge[cutData_Association, edgeLabel_] :=
  cutData["AssemblyEdges"][calculationIndexKey[edgeLabel]];

assemblyVertexBranch[cutData_Association, rawVertexID_] :=
  cutData["AssemblyBranches"][calculationIndexKey[rawVertexID]];

assemblyIndicesFromSignature[
  signature_List,
  ownerID_
] := MapIndexed[
  Function[{slot, position},
    <|"IndexLabel" -> {ownerID, FirstArgument[position]}, "IndexSpace" -> slot["Space"], "Variance" -> slot["Variance"], "Scope" -> <|"LocalScope" -> ownerID|>|>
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
  fields[calculationIndexKey[assemblyEndpointField[edgeData, endpoint]]]["IndexSignature"],
  {"GraphEdgeEndpoint", edgeLabel, endpoint}
];

assemblyNegativeMomentum[momentum_] := Inactive[Apply][Times, {
  (-1),
  momentum
}];

assemblyIncidentEdgeEndpoints[cutData_Association, rawVertexID_] :=
  Lookup[cutData["AssemblyIncidents"], calculationIndexKey[rawVertexID], {}];

assemblyGraphRay[
  cutData_Association,
  (KeyValuePattern[{"EdgeID" -> edgeID_, "Properties" -> edgeData_Association}]?(RecordQ["GraphEdge"])),
  endpoint_
] := Module[
  {edgeLabel, rawVertexID, field, momentum, branch},
  edgeLabel = assemblyCanonicalLabel[
    cutData["AssemblyEdgeLabels"],
    edgeID
  ];
  rawVertexID = edgeData[endpoint];
  field = assemblyEndpointField[edgeData, endpoint];
  momentum = cutData["AssemblyMomenta"][calculationIndexKey[edgeLabel]];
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
  cutData_Association,
  (KeyValuePattern[{"VertexID" -> rawVertexID_, "Properties" -> _Association}]?(RecordQ["GraphVertex"]))
] := SortBy[
  assemblyGraphRay[
    cutData,
    ObjectPart[#, 1],
    ObjectPart[#, 2]
  ] & /@ assemblyIncidentEdgeEndpoints[
    cutData,
    rawVertexID
  ],
  ToString[FullForm[#1["EdgeLabel"]], InputForm] &
];

assemblyEdgeRays[
  cutData_Association,
  edge_?(RecordQ["GraphEdge"])
] := {
  assemblyGraphRay[cutData, edge, "Source"],
  assemblyGraphRay[cutData, edge, "Target"]
};

assemblySlotID[slot_Association] := slot["SlotID"];
assemblySlotField[slot_Association] := slot["Field"];
assemblySlotIndices[slot_Association] := If[KeyExistsQ[slot,"Indices"],slot["Indices"],slot["Slot"]["Indices"]];

assemblySlotsByRays[slots_List, rays_List] := Module[
  {byField, positions = <||>},
  byField = GroupBy[slots, calculationIndexKey[assemblySlotField[#]] &];
  Map[Function[ray, With[{key = calculationIndexKey[ray["Field"]]},
    AssociateTo[positions, key -> (Lookup[positions, key, 0] + 1)];
    ObjectPart[byField[key], positions[key]]
  ]], rays]
];

assemblyBulkRayAssignments[data_Association, rays_List] :=
  assemblySlotsByRays[ObjectPart[data["Slots"], #], rays] & /@ data["SlotSymmetry"];

assemblySourceRayAssignmentsFromRemaining[{}, {}] := {{}};

assemblySourceRayAssignmentsFromRemaining[slots_List, rays_List] := Module[
  {field, choices},
  field = assemblySlotField[FirstArgument[slots]];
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
    index : (KeyValuePattern[{"IndexLabel" -> _, "IndexSpace" -> _, "Variance" -> _, "Scope" -> _?(RecordQ["LocalIndexOwner"])}]?(RecordQ["Index"])) :> index,
    Infinity
  ];
  momenta = DeleteDuplicates@Cases[
    expr,
    momentum : (KeyValuePattern[{"VectorLabel" -> _?(RecordQ["DummyMomentum"]), "VectorSpace" -> _}]?(RecordQ["Momentum"])) :> momentum,
    Infinity
  ];
  indexRules = Map[
    Function[index,
      index -> <|"IndexLabel" -> {scope, ObjectPart[index, 1]}, "IndexSpace" -> ObjectPart[index, 2], "Variance" -> ObjectPart[index, 3], "Scope" -> <|"LocalScope" -> {scope, ObjectPart[index, 4, 1]}|>|>
    ],
    indices
  ];
  momentumRules = Map[
    Function[momentum,
      momentum -> <|"VectorLabel" -> <|"DummyMomentum" -> {scope, ObjectPart[momentum, 1, 1]}|>, "VectorSpace" -> ObjectPart[momentum, 2]|>
    ],
    momenta
  ];
  expr /. Join[indexRules, momentumRules]
];



assemblyMomentumRules[slots_List, rays_List] := Flatten@MapThread[
  Function[{slot, ray},
    {
      (KeyValuePattern[{"Ray" -> assemblySlotID[slot]}]?(RecordQ["RayMomentum"])) -> ray["Momentum"],
      (KeyValuePattern[{"VectorLabel" -> (KeyValuePattern[{"ExternalMomentum" -> assemblySlotID[slot]}]?(RecordQ["ExternalMomentum"])), "VectorSpace" -> _}]?(RecordQ["Momentum"])) :> ray["Momentum"]
    }
  ],
  {slots, rays}
];

assemblyIndexBindings[slots_List, rays_List] := Flatten@MapThread[
  MapThread[
    Function[{from,to},<|"FromIndex"->from,"ToIndex"->to|>],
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
    <|"Expression" -> {kernel, allSlots}, "Bindings" -> declaredBindings|>,
    scope
  ];
  scopedKernel = ObjectPart[scoped, 1, 1];
  scopedSlots = ObjectPart[scoped, 1, 2];
  scopedBindings = ObjectPart[scoped, 2];
  slotIndex = Association[(calculationIndexKey[assemblySlotID[#]] -> #) & /@ scopedSlots];
  slots = slotIndex[calculationIndexKey[assemblySlotID[#]]] & /@ assignedSlots;
  <|"Expression" -> (scopedKernel /. assemblyMomentumRules[slots, rays]), "Bindings" -> Join[
      scopedBindings,
      assemblyIndexBindings[slots, rays]
    ]|>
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
  vertex : (KeyValuePattern[{"VertexID" -> rawVertexID_, "Properties" -> vertexData_Association}]?(RecordQ["GraphVertex"]))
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
  rays = assemblyIncidentRays[cutData, vertex];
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
                "PerturbativeOrder" -> data["PerturbativeOrder"],
                "EFTPower" -> data["EFTPower"],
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
                    FirstArgument[rulePosition],
                    FirstArgument[assignmentPosition]
                  }
                ],
                "ChoiceKey" -> {
                  "BulkVertex",
                  vertexLabel,
                  branch,
                  ruleID,
                  FirstArgument[rulePosition],
                  FirstArgument[assignmentPosition]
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
  edge : (KeyValuePattern[{"EdgeID" -> edgeID_, "Properties" -> edgeData_Association}]?(RecordQ["GraphEdge"]))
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
  rays = assemblyEdgeRays[cutData, edge];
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
                "PerturbativeOrder" -> data["PerturbativeOrder"],
                "EFTPower" -> data["EFTPower"],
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
                    FirstArgument[rulePosition],
                    FirstArgument[assignmentPosition]
                  }
                ],
                "ChoiceKey" -> {
                  "VirtualEdge",
                  edgeLabel,
                  branch,
                  ruleID,
                  FirstArgument[rulePosition],
                  FirstArgument[assignmentPosition]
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
  vertex : (KeyValuePattern[{"VertexID" -> id_, "SourceVertex" -> _Association}]?(RecordQ["SourceVertex"])) /; SameQ[vertex["VertexID"], sourceVertexID] :> vertex
];

assemblySourceTermData[
  (KeyValuePattern[{"TermID" -> _, "Kernel" -> data_Association}]?(RecordQ["SourceKernelTerm"]))
] := data;

(* Resolve the explicitly declared source contraction against the selected
   source vertices of this realization. This is an ordinary algebra factor:
   color traces, spin projectors and normalization are not metadata-only. *)
assemblySourceContraction[problemData_Association, realization_Association] := Module[
  {kernel, refs, rules, selected, result},
  kernel = ObjectPart[problemData["SourceContract"], 2, "SourceContraction"];
  refs = DeleteDuplicates@Cases[kernel, (_?(RecordQ["SourceOpenIndex"])), {0, Infinity}];
  selected = Select[realization["SelectedSlotData"], Lookup[#, "Kind"] === "SourceVertex" &];
  rules = Map[Function[ref, Module[{vertices, indices},
    vertices = Select[selected, Lookup[#, "Branch"] === ObjectPart[ref, 1] &];
    indices = DeleteDuplicates@Flatten[
      (ObjectPart[assemblySourceVertex[problemData, #["SourceVertexID"]], 2, "OpenIndices"] &) /@ vertices, 1];
    indices = Select[indices, MatchQ[#, (KeyValuePattern[{"IndexLabel" -> ({_, "OpenIndex", name_} /; name === ObjectPart[ref, 2]), "IndexSpace" -> _, "Variance" -> _, "Scope" -> _}]?(RecordQ["Index"]))] &];
    If[Length[indices] =!= 1,
      Failure["SourceContractionIndexUnresolved", <|"Reference" -> ref, "Indices" -> indices|>],
      ref -> FirstArgument[indices]]
  ]], refs];
  result = SelectFirst[rules, FailureQ, None];
  If[FailureQ[result], result, kernel /. rules]
];

assemblySourceContributionRecords[
  problemData_Association,
  cutData_Association,
  vertex : (KeyValuePattern[{"VertexID" -> rawVertexID_, "Properties" -> vertexData_Association}]?(RecordQ["GraphVertex"]))
] := Module[
  {
    rays,
    vertexLabel,
    branch,
    sourceVertexIDs,
    records
  },
  rays = assemblyIncidentRays[cutData, vertex];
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
        sourceData = ObjectPart[sourceVertex, 2];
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
                      "PerturbativeOrder" -> sourceData["PerturbativeOrder"],
                      "EFTPower" -> sourceData["EFTPower"],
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
                          FirstArgument[sourcePosition],
                          FirstArgument[termPosition],
                          FirstArgument[assignmentPosition]
                        }
                      ],
                      "ChoiceKey" -> {
                        "SourceVertex",
                        vertexLabel,
                        branch,
                        sourceVertexID,
                        FirstArgument[sourcePosition],
                        ObjectPart[term, 1],
                        FirstArgument[termPosition],
                        SortBy[ruleIDs, graphIRStableKey],
                        FirstArgument[assignmentPosition]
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

(* Count complete choices at the declared total grade. Suffix counts retain
   negative grades and assignment multiplicities without enumerating products. *)
assemblyChoicePlan[groups_List,budget_Association,power_] := Module[
  {names=Keys[budget],grades,target,suffix,counts,total,key},
  target=Append[Lookup[budget,names,0],power];
  grades=Map[Append[Lookup[#["PerturbativeOrder"],names,0],#["EFTPower"]]&,Lookup[groups,"Choices",{}],{2}];
  suffix=ConstantArray[<||>,Length[groups]+1];
  suffix[[-1]]=Association[ConstantArray[0,Length[target]]->1];
  Do[counts=Counts[grades[[i]]];total=<||>;
    KeyValueMap[Function[{grade,multiplicity},KeyValueMap[Function[{rest,count},
      key=grade+rest;total[key]=Lookup[total,Key[key],0]+multiplicity count],suffix[[i+1]]]],counts];
    suffix[[i]]=total,{i,Length[groups],1,-1}];
  <|"Groups"->groups,"Grades"->grades,"Target"->target,"SuffixCounts"->suffix,
    "Count"->Lookup[First[suffix],Key[target],0]|>
];

assemblyChoiceCombinationAt[plan_Association,index_Integer] := Module[
  {remaining=plan["Target"],rank=index,chosen={},block,grade},
  Do[Do[grade=plan["Grades"][[i,j]];
      block=Lookup[plan["SuffixCounts"][[i+1]],Key[remaining-grade],0];
      If[rank>block,rank-=block,
        AppendTo[chosen,plan["Groups"][[i,"Choices",j]]];remaining-=grade;Break[]],
      {j,Length[plan["Grades"][[i]]]}],{i,Length[plan["Groups"]]}];
  chosen
];

assemblyRealizationKey[cutGraphID_, combination_List] := Prepend[
  Map[
    Function[kindAndLabel,
      {ObjectPart[kindAndLabel, 2], Lookup[
        Select[combination, Lookup[#, "Kind", None] === ObjectPart[kindAndLabel, 1] &],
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
  plan_Association,
  index_Integer
] := assemblyRealizationRecord[cutGraphID, assemblyChoiceCombinationAt[plan, index]];

assemblyGraphRealizationGroups[
  problemData_Association,
  (KeyValuePattern[{"CutID" -> _, "Selection" -> cutData_Association}]?(RecordQ["CutGraph"]))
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
    Select[vertices, ObjectPart[#, 2]["Kind"] === "Source" &],
    graphIRStableKey[
      assemblyCanonicalLabel[cutData["AssemblyVertexLabels"], ObjectPart[#, 1]]
    ] &
  ];
  bulkVertices = SortBy[
    Select[vertices, ObjectPart[#, 2]["Kind"] =!= "Source" &],
    graphIRStableKey[
      assemblyCanonicalLabel[cutData["AssemblyVertexLabels"], ObjectPart[#, 1]]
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
            ObjectPart[vertex, 1]
          ]
        },
        assemblyChoiceGroup[
          "SourceVertex",
          label,
          assemblySourceContributionRecords[
            problemData,
            cutData,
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
            ObjectPart[vertex, 1]
          ]
        },
        assemblyChoiceGroup[
          "BulkVertex",
          label,
          assemblyBulkVertexContributionRecords[
            problemData,
            cutData,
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

assemblyCutKernelBody[(KeyValuePattern[{"StateKernel" -> kernel_}]?(RecordQ["StateKernel"]))] := kernel;

assemblyCutKernelBody[(KeyValuePattern[{"StateSum" -> kernel_}]?(RecordQ["SummedStateKernel"]))] := kernel;

assemblyResolvedStateQ[(_?(RecordQ["StateKernel"]))] := True;

assemblyResolvedStateQ[(_?(RecordQ["SummedStateKernel"]))] := False;

assemblyCutEndpoint[
  cutData_Association,
  edgeData_Association,
  branch_
] := FirstArgument@Select[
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
  cutData_Association,
  (KeyValuePattern[{"ParticleID" -> particleID_, "State" -> particleData_Association}]?(RecordQ["CutParticle"]))
] := Module[
  {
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
  edgeLabel = particleData["EdgeID"];
  rawEdge = assemblyRawEdge[cutData, edgeLabel];
  edgeData = ObjectPart[rawEdge, 2];
  momentum = cutData["AssemblyMomenta"][calculationIndexKey[edgeLabel]];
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
      CutMomentum -> momentum,
      "CutState" -> state
    },
    Flatten@KeyValueMap[
      Function[{branch, branchIndices},
        MapIndexed[
          (KeyValuePattern[{"ParticleIndex" -> branch, "IndexName" -> FirstArgument[#2]}]?(RecordQ["CutIndex"])) -> #1 &,
          branchIndices
        ]
      ],
      indices
    ]
  ];
  bindings = Flatten@KeyValueMap[
    MapThread[
      Function[{from,to},<|"FromIndex"->from,"ToIndex"->to|>],
      {#2, endpointIndices[#1]}
    ] &,
    indices
  ];
  measurementIndexRules = Flatten@KeyValueMap[
    Function[{branch, branchIndices},
      MapThread[
        <|"CutParticleID" -> particleID, "Contour" -> branch,
          "IndexSlot" -> ObjectPart[#1, 1],
          "IndexSpace" -> ObjectPart[#1, 2]["Space"],
          "Variance" -> ObjectPart[#1, 2]["Variance"]|> -> #2 &,
        {
          MapIndexed[{FirstArgument[#2], #1} &, particleData[
            "CutIndexSignature"
          ][branch]],
          branchIndices
        }
      ]
    ],
    indices
  ];
  kernel = <|"Expression" -> Inactive[Apply][Times, ObjectPart[scoped, {1, 2}] /. replacements], "Bindings" -> bindings|>;
  phaseSpaceFactors = ObjectPart[scoped, 4] /. replacements;
  measure = Inactive[Apply][Times, Join[
    {ObjectPart[scoped, 3] /. replacements},
    phaseSpaceFactors
  ]];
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

assemblyCutContributions[cutData_Association] :=
  assemblyCutContribution[cutData, #] & /@ cutData["CutParticles"];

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
  (KeyValuePattern[{"RoutingMode" -> "PositionSpace", "SourceRouting" -> data_Association}]?(RecordQ["SourceMomentumRouting"]))
] := Inactive[Apply][Times,Prepend[assemblyResidualMomentumFactor/@data["ResidualMomentumConstraints"],data["FourierPhase"]]];

assemblySourceMomentumFactor[
  (KeyValuePattern[{"RoutingMode" -> "FixedTransfer", "SourceRouting" -> data_Association}]?(RecordQ["SourceMomentumRouting"]))
] := Inactive[Apply][Times,Prepend[assemblyResidualMomentumFactor/@data["ResidualMomentumConstraints"],data["MomentumConstraint"]]];

ClearAll[assemblyResidualMomentumFactor];
assemblyResidualMomentumFactor[delta:Inactive[DiracDelta][
  (KeyValuePattern[{"Tensor"->"MomentumConstraint","Properties"->KeyValuePattern["MomentumSpace"->space_]}]?(RecordQ["Tensor"]))]] :=
  Inactive[Apply][Times,{lorentzMomentumMeasureNormalization[algebraSpaceData[space]["Dimension"]]^-1,delta}];

assemblyGrassmannOddEdgeQ[
  (KeyValuePattern[{"EdgeID" -> _, "Properties" -> data_Association}]?(RecordQ["GraphEdge"]))
] := data["Statistics"]["GrassmannParity"] === 1;

(* Vertex order and field parities are fixed by the cut. Only selected slot
   assignments and their Wick pairing vary between realizations. *)
assemblyStatisticsContext[problemData_Association, cutData_Association] := Module[
  {convention, vertices, fieldData, oddEdges, cutOrders},
  convention = ObjectPart[problemData["SourceContract"], 2, "StatisticsConvention", 2];
  vertices = SortBy[assemblyForwardData[cutData["ForwardGraph"]]["Vertices"],
    Function[vertex, With[{data = ObjectPart[vertex, 2], branch = assemblyVertexBranch[cutData, ObjectPart[vertex, 1]]},
      {FirstArgument@FirstPosition[convention["BranchOrder"], branch],
       If[data["Kind"] === "Source",
         FirstArgument@FirstPosition[convention["ExternalSourceOrder"], data["ContourBranch"]],
         Length[convention["ExternalSourceOrder"]] + 1],
       graphIRStableKey[assemblyCanonicalLabel[cutData["AssemblyVertexLabels"], ObjectPart[vertex, 1]]]}]]];
  fieldData = Association[(calculationIndexKey[ObjectPart[#, 1]] -> ObjectPart[#, 2, "Statistics", "GrassmannParity"]) & /@
    ObjectPart[problemData["RuleDatabase"], 2, "Fields"]];
  oddEdges = Select[assemblyForwardData[cutData["ForwardGraph"]]["Edges"], assemblyGrassmannOddEdgeQ];
  (* Only Grassmann edges carry a Wick endpoint order. *)
  cutOrders = Association[Map[Function[particle,
    calculationIndexKey[ObjectPart[particle, 2, "EdgeID"]] -> ObjectPart[particle, 2, "WickContractionOrder"]],
    Select[cutData["CutParticles"],
      KeyExistsQ[ObjectPart[#, 2], "WickContractionOrder"] &]]];
  <|"PairingCrossingFactor" -> convention["PairingCrossingFactor"],
    "Vertices" -> Map[Function[vertex, <|
      "Label" -> assemblyCanonicalLabel[cutData["AssemblyVertexLabels"], ObjectPart[vertex, 1]],
      "Branch" -> assemblyVertexBranch[cutData, ObjectPart[vertex, 1]],
      "Kind" -> ObjectPart[vertex, 2, "Kind"]|>], vertices],
    "FieldParities" -> fieldData,
    "OddEdgeLabels" -> (assemblyCanonicalLabel[cutData["AssemblyEdgeLabels"], ObjectPart[#, 1]] & /@ oddEdges),
    "CutOrders" -> cutOrders|>
];

assemblyStatisticsSign[context_Association, realization_Association] := Module[
  {selected, occurrences, pairs, contractionOrders},
  selected = Association[(calculationIndexKey[{#["Kind"], #["ComponentLabel"]}] -> #) & /@
    realization["SelectedSlotData"]];
  occurrences = Flatten[Map[Function[vertex, Module[{choice, rays, odd},
    choice = selected[calculationIndexKey[{
      If[vertex["Kind"] === "Source", "SourceVertex", "BulkVertex"], vertex["Label"]}]];
    rays = choice["StatisticsRays"];
    odd = Select[Range[Length[rays]], context["FieldParities"][calculationIndexKey[ObjectPart[rays, #, "Field"]]] === 1 &];
    Map[Function[slot, <|"Branch" -> vertex["Branch"],
      "EdgeLabel" -> ObjectPart[rays, slot, "EdgeLabel"], "Endpoint" -> ObjectPart[rays, slot, "Endpoint"]|>], odd]
  ]], context["Vertices"]], 1];
  pairs = GroupBy[occurrences, calculationIndexKey[#["EdgeLabel"]] &];
  contractionOrders = Map[Function[label, Module[{key = calculationIndexKey[label], pair, choice, endpoints},
    If[KeyExistsQ[context["CutOrders"], key],
      pair = Association[(#["Branch"] -> #["Endpoint"]) & /@ pairs[key]];
      endpoints = Lookup[pair, context["CutOrders"][key]],
      choice = selected[calculationIndexKey[{"VirtualEdge", label}]];
      endpoints = Lookup[ObjectPart[choice["StatisticsRays"], choice["WickContractionOrder"]], "Endpoint"]];
    <|"EdgeLabel" -> label, "OrderedEndpoints" -> endpoints|>
  ]], context["OddEdgeLabels"]];
  statisticsSignFromResolvedGraph[<|"PairingCrossingFactor" -> context["PairingCrossingFactor"],
    "ContractionOrders" -> contractionOrders, "Occurrences" -> occurrences|>]
];

(* A sum that vanishes ends the state sums; a body free of a state variable
   is the same for each of its states. *)
assemblyStateSums[expression_, cutContributions_List] := Module[{body = expression},
  Do[
    If[body === 0, Break[]];
    body = canonicalizeIRSum[If[FreeQ[body, contribution["StateVariable"]],
      ConstantArray[body, Length[contribution["StateDomain"]]],
      (body/.contribution["StateVariable"]->#)&/@contribution["StateDomain"]]],
    {contribution, Select[cutContributions, #1["ResolvedState"] &]}];
  body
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
  <|"Expression" -> {
      routingData["CutMomentumBasis"],
      routingData["TLoopMomentumBasis"],
      routingData["AntiTLoopMomentumBasis"],
      routingData["EdgeMomentumMap"],
      routingData["SourceMomentumMap"],
      cutMeasureData,
      cutParticles,
      measurementExpression,
      expression
    }, "Bindings" -> {}|>
], (KeyValuePattern[{"Expression" -> {cut_, t_, antiT_, edges_, sources_, measure_, particles_,
    measurement_, body_}, "Bindings" -> bound_}]?(RecordQ["BoundExpression"])) :> <|"Expression" -> {body, measure, particles, cut, t, antiT, edges, sources, measurement}, "Bindings" -> bound|>];

assemblyWeightExpression[
  diagramFactor_,
  orbitMultiplicity_,
  statisticsValue_
] := Inactive[Apply][Times, {
  (diagramFactor),
  (orbitMultiplicity),
  (statisticsValue)
}];

assemblyBasisMomenta[bases__List] := Cases[
  Join[bases],
  (KeyValuePattern[{"BasisEdge" -> _, "BasisMomentum" -> momentum_}]?(RecordQ["MomentumBasisElement"])) :> momentum
];

assemblyMomentumDimension[(KeyValuePattern[{"VectorLabel" -> _, "VectorSpace" -> space_?(RecordQ["AlgebraSpace"])}]?(RecordQ["Momentum"]))] :=
  algebraSpaceData[space]["Dimension"];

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
  Inactive[Apply][Times, lorentzMomentumMeasureNormalization[
      assemblyMomentumDimension[#]
    ] & /@ assemblyBasisMomenta[
      routingData["TLoopMomentumBasis"],
      routingData["AntiTLoopMomentumBasis"]
    ]];

assemblySharedBareIntegrandData[
  problem : (KeyValuePattern[{"CalculationID" -> _, "Declarations" -> problemData_Association}]?(RecordQ["Calculation"])),
  cutGraph : (KeyValuePattern[{"CutID" -> _, "Selection" -> cutData_Association}]?(RecordQ["CutGraph"])),
  (KeyValuePattern[{"RoutingID" -> _, "MomentumRouting" -> routingData_Association}]?(RecordQ["MomentumRouting"])),
  (KeyValuePattern[{"MeasurementID" -> _, "CompiledMeasurement" -> measurementData_Association}]?(RecordQ["CompiledMeasurement"])),
  compiledKinematics : (KeyValuePattern[{"CompiledKinematics" -> _Association}]?(RecordQ["CompiledCutStateKinematics"]))
] := Module[
  {
    realizationGroups,
    realizationPlan,
    realizationCount,
    cutContributions,
    cutKernels,
    cutMeasureData,
    sourceMomentumFactor,
    measurementExpression,
    scalarSpectators,
    matrixElementReusableQ,
    measuredCutKernel,
    virtualMeasureNormalization,
    cutStateKinematicsFactor,
    parameterDeclarations
  },
  realizationGroups = assemblyGraphRealizationGroups[problemData, cutGraph];
  If[FailureQ[realizationGroups], Return[realizationGroups]];
  realizationPlan=With[{request=problemData["CalculationSpecification"][[2]]},
    assemblyChoicePlan[realizationGroups,request["PerturbativeOrder"],request["PowerCounting"][[2,"LeadingPower"]]]];
  realizationCount = realizationPlan["Count"];
  cutContributions = assemblyCutContributions[cutData];
  cutKernels = Lookup[cutContributions, "Kernel", {}];
  cutMeasureData = assemblyCutMeasureData[cutContributions];
  sourceMomentumFactor = assemblySourceMomentumFactor[
    routingData["SourceMomentumMap"]
  ];
  measurementExpression = measurementData["Expression"] /.
    assemblyMeasurementIndexRules[cutContributions];
  virtualMeasureNormalization =
    assemblyVirtualMeasureNormalization[routingData];
  cutStateKinematicsFactor = ObjectPart[compiledKinematics, 1, "Factor"];
  scalarSpectators = {
    measurementExpression, virtualMeasureNormalization,
    bareIntegrandCutMeasure[cutMeasureData], sourceMomentumFactor,
    cutStateKinematicsFactor
  };
  (* Only index-free central spectators permit reusing the common matrix
     element; indexed or noncommutative measurements take the full measured path. *)
  matrixElementReusableQ =
    NoneTrue[cutContributions,#["ResolvedState"]&] &&
    algebraIndices[scalarSpectators] === {} &&
    FreeQ[scalarSpectators, (_?(RecordQ["NCProduct"])) | (_?(RecordQ["MatrixElement"])) | (_?(RecordQ["Trace"])) | (_?(RecordQ["BoundExpression"]))] &&
    ! colorAlgebraRelevantQ[scalarSpectators] &&
    ! diracAlgebraRelevantQ[scalarSpectators];
  (* The reusable path reduces the matrix element and the measurement
     separately and keeps the measurement factorized; only the full measured
     path distributes the cut kernels over the measurement terms. *)
  measuredCutKernel = If[matrixElementReusableQ,
    Inactive[Apply][Times, Join[cutKernels, {measurementExpression}]],
    ApplyCutStateMeasurement[cutKernels, measurementExpression]];
  parameterDeclarations=DeleteDuplicatesBy[Cases[Join[problemData["ParameterDeclarations"],
    irParameterDeclarations[measurementData["Parameters"]]],(_?(RecordQ["ScalarParameter"]))],irParameterDeclarationKey];
  <|
    "StatisticsContext" -> assemblyStatisticsContext[problemData, cutData],
    "RealizationPlan" -> realizationPlan,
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
    "Parameters" -> Association[(ObjectPart[#, 2, "Expression"]->#)&/@parameterDeclarations],
    "LightConeBasis" -> problemData["LightConeBasis"],
    "DiagramCombinatorialFactor" ->
      cutData["WeightFactors"]["DiagramCombinatorialFactor"],
    "CutOrbitMultiplicity" ->
      cutData["WeightFactors"]["CutOrbitMultiplicity"],
    "Dimension" -> algebraSpaceData[cutData["MomentumSpace"]]["Dimension"],
    "ContributionMetadata" -> cutData["ContributionMetadata"]
  |>
];

Options[PrepareBareIntegrandAssembly] = {"CliffordBackend" -> None};
PrepareBareIntegrandAssembly[
  problem : (KeyValuePattern[{"CalculationID" -> _, "Declarations" -> _Association}]?(RecordQ["Calculation"])),
  cutGraph : (KeyValuePattern[{"CutID" -> _, "Selection" -> _Association}]?(RecordQ["CutGraph"])),
  routing : (KeyValuePattern[{"RoutingID" -> _, "MomentumRouting" -> _Association}]?(RecordQ["MomentumRouting"])),
  measurement : (KeyValuePattern[{"MeasurementID" -> _, "CompiledMeasurement" -> _Association}]?(RecordQ["CompiledMeasurement"])),
  compiledKinematics : (KeyValuePattern[{"CompiledKinematics" -> _Association}]?(RecordQ["CompiledCutStateKinematics"])),
  OptionsPattern[]
] := Module[
  {shared, indexedCut, backend = OptionValue["CliffordBackend"]},
  indexedCut = <|"CutID" -> ObjectPart[cutGraph, 1], "Selection" -> Join[assemblyIndexedCutData[ObjectPart[cutGraph, 2]], <|
    "AssemblyFields" -> Association[(calculationIndexKey[ObjectPart[#, 1]] -> ObjectPart[#, 2]) & /@
      ObjectPart[problem, 2, "RuleDatabase", 2, "Fields"]],
    "AssemblyMomenta" -> Association[ObjectPart[routing, 2, "EdgeMomentumMap"] /.
      (KeyValuePattern[{"EdgeID" -> label_, "MomentumAssignment" -> assignment_Association}]?(RecordQ["EdgeMomentumAssignment"])) :>
        (calculationIndexKey[label] -> assignment["Momentum"])]|>]|>;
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
  problem : (KeyValuePattern[{"CalculationID" -> _, "Declarations" -> problemData_Association}]?(RecordQ["Calculation"])),
  (KeyValuePattern[{"CutID" -> cutGraphID_, "Selection" -> cutData_Association}]?(RecordQ["CutGraph"])),
  (KeyValuePattern[{"RoutingID" -> _, "MomentumRouting" -> routingData_Association}]?(RecordQ["MomentumRouting"])),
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
  expressionWork = Inactive[Apply][Times, Join[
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
  ]];
  (* Keep the integration domain as a compact current datum.  Algebra may
     reduce the numerator to zero, but that must not erase the already-declared
     on-shell/support domain or require retaining the full pre-reduction tree. *)
  integrationDomainExpression = With[
    {factors = Cases[
      expressionWork,
      (_?(RecordQ["OnShellDelta"])) | (_?(RecordQ["PositiveEnergyTheta"])) |
        (_?(RecordQ["CutStateConstraintDelta"])) | (_?(RecordQ["Theta"])),
      {0, Infinity}
    ]},
    If[factors === {}, (1), Inactive[Apply][Times, factors]]
  ];
  If[
    TrueQ[shared["MatrixElementReusableQ"]],
    matrixElementWork = Inactive[Apply][Times, Join[
      {weight, sourceContraction},
      realization["Factors"],
      shared["CutKernels"]
    ]]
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
    fullReductionInput = Inactive[Apply][Times, {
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
      assemblyStateSums[expressionWork,shared["CutContributions"]],
      "CliffordBackend" -> shared["CliffordBackend"]
    ]
  ];
  If[FailureQ[expressionWork],
    Return[Failure[
      "BareIntegrandAlgebraReductionFailed",
      <|"RealizationKey" -> realizationKey, "Cause" -> expressionWork|>
    ]]
  ];
  stateExpression=expressionWork;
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
  expression = ObjectPart[canonicalScope, 1, 1];
  canonicalCutMeasureData = ObjectPart[canonicalScope, 1, 2];
  canonicalCutParticles = ObjectPart[canonicalScope, 1, 3];
  cutBasis = ObjectPart[canonicalScope, 1, 4];
  tLoopBasis = ObjectPart[canonicalScope, 1, 5];
  antiTLoopBasis = ObjectPart[canonicalScope, 1, 6];
  sourceMomentumMap = ObjectPart[canonicalScope, 1, 8];
  canonicalMeasurementExpression = ObjectPart[canonicalScope, 1, 9];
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
  bare = <|"IntegrandID" -> assemblyBareIntegrandID[baseID, realizationKey], "BareIntegrand" -> <|
      "Expression" -> expression,
      "IntegrationDomainExpression" -> integrationDomainExpression,
      "IntegrationMomenta" -> integrationMomenta,
      "Dimension" -> shared["Dimension"],
      "LightConeBasis" -> shared["LightConeBasis"],
      "Parameters" -> shared["Parameters"],
      "ContributionMetadata" -> shared["ContributionMetadata"],
      "CutMeasureData" -> canonicalCutMeasureData,
      "CutParticles" -> canonicalCutParticles,
      "MeasurementExpression" -> canonicalMeasurementExpression,
      "CutMomentumBasis" -> cutBasis,
      "TLoopMomentumBasis" -> tLoopBasis,
      "AntiTLoopMomentumBasis" -> antiTLoopBasis,
      "SourceMomentumMap" -> sourceMomentumMap,
      "CutGraphID" -> cutGraphID,
      "RealizationKey" -> realizationKey
    |>|>;
  bare
];

assemblyBareIntegrandAt[integrandID_, data_Association, realizationIndex_Integer] :=
  assemblyBareIntegrandForRealization[
    integrandID, data["Problem"], data["CutGraph"], data["Routing"],
    data["Shared"], assemblyRealizationAt[
      ObjectPart[data["CutGraph"], 1], data["Shared"]["RealizationPlan"], realizationIndex
    ]
  ];
