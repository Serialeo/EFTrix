ClearAll[
  assemblyCompiledProblemDataQ,
  assemblyProblemData,
  assemblyDatabaseData,
  assemblyForwardData,
  assemblySourceCatalogData,
  assemblyCanonicalLabel,
  assemblyRawEdge,
  assemblyVertexBranch,
  assemblyEdgeMomentum,
  assemblyFieldRecord,
  assemblyFieldData,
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
  assemblySlotOrderMatchesRaysQ,
  assemblySlotsByRays,
  assemblyBulkRayAssignments,
  assemblySourceRayAssignmentsFromRemaining,
  assemblySourceRayAssignments,
  assemblyScopeExpression,
  assemblySlotByID,
  assemblyMomentumRules,
  assemblyIndexBindings,
  assemblyInsertKernel,
  assemblyOrderedAssignedRays,
  assemblyBulkVertexContributionRecords,
  assemblyVirtualEdgeContributionRecords,
  assemblySourceVertices,
  assemblySourceVertex,
  assemblySourceTermData,
  assemblySourceTermAssignmentProvenance,
  assemblySourceOpenIndex,
  assemblySourceContraction,
  assemblyDiracProjectionData,
  assemblyDiracProjectionPairs,
  assemblyResolvedDiracProjection,
  assemblySourceContributionRecords,
  assemblyChoiceGroup,
  assemblyChoiceGroupQ,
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
  assemblyStatisticsRay,
  assemblyStatisticsRays,
  assemblyStatisticsSlots,
  assemblyStatisticsVertexKey,
  assemblyStatisticsOccurrences,
  assemblyOpenIndices,
  assemblyStateSums,
  assemblyCanonicalScope,
  assemblyWeightExpression,
  assemblyBasisMomenta,
  assemblyMomentumDimension,
  assemblyIntegrationMomenta,
  assemblyKinematicRules,
  assemblyPhaseSpaceLightConeBasis,
  assemblyVirtualMeasureNormalization,
  assemblyPerturbativeOrder,
  assemblyContributionMetadata,
  assemblyResolvedBareIntegrandDimension,
  assemblyRealizationChoiceKeys,
  assemblySelectedRecordMatchesProvenanceQ,
  assemblyValidateRealizationSelection,
  assemblySharedBareIntegrandData,
  assemblyBareIntegrandAssemblyContextQ,
  assemblyBareIntegrandID,
  assemblyBareIntegrandForRealization,
  assemblyBareIntegrandAt,
  PrepareBareIntegrandAssembly,
  BareIntegrandRealizationCount,
  AssembleBareIntegrandRealization,
  assemblyValidateBareIntegrandCoverage
];

assemblyRealizationChoiceKeys[key_List] := Join[
  key[[2, 2]],
  key[[3, 2]],
  key[[4, 2]]
];

assemblySelectedRecordMatchesProvenanceQ[
  selected_Association,
  provenance_Association
] := Module[{kind},
  kind = Lookup[selected, "Kind", Missing["NotSpecified"]];
  Switch[
    kind,
    "SourceVertex",
      SameQ[
        {
          Lookup[provenance, "Kind", Missing[]],
          Lookup[provenance, "SourceVertexLabel", Missing[]],
          Lookup[provenance, "SourceVertexID", Missing[]],
          Lookup[provenance, "SourceKernelTermID", Missing[]],
          Lookup[provenance, "AssignmentPosition", Missing[]],
          SortBy[Lookup[provenance, "TermRuleIDs", {}], ToString[FullForm[#], InputForm] &]
        },
        {
          "SourceVertex",
          Lookup[selected, "ComponentLabel", Missing[]],
          Lookup[selected, "SourceVertexID", Missing[]],
          Lookup[selected, "SourceKernelTermID", Missing[]],
          Lookup[selected, "AssignmentPosition", Missing[]],
          SortBy[Lookup[selected, "RuleIDs", {}], ToString[FullForm[#], InputForm] &]
        }
      ],
    "BulkVertex",
      SameQ[
        {
          Lookup[provenance, "Kind", Missing[]],
          Lookup[provenance, "VertexLabel", Missing[]],
          Lookup[provenance, "RuleID", Missing[]],
          Lookup[provenance, "AssignmentPosition", Missing[]]
        },
        {
          "BulkVertex",
          Lookup[selected, "ComponentLabel", Missing[]],
          Lookup[selected, "RuleID", Missing[]],
          Lookup[selected, "AssignmentPosition", Missing[]]
        }
      ],
    "VirtualEdge",
      SameQ[
        {
          Lookup[provenance, "Kind", Missing[]],
          Lookup[provenance, "EdgeLabel", Missing[]],
          Lookup[provenance, "RuleID", Missing[]],
          Lookup[provenance, "AssignmentPosition", Missing[]]
        },
        {
          "VirtualEdge",
          Lookup[selected, "ComponentLabel", Missing[]],
          Lookup[selected, "RuleID", Missing[]],
          Lookup[selected, "AssignmentPosition", Missing[]]
        }
      ],
    _, False
  ]
];

assemblyValidateRealizationSelection[data_Association] := Module[
  {
    key,
    selected,
    actual,
    expectedChoiceKeys,
    selectedChoiceKeys,
    provenanceByKind,
    allProvenance,
    unmatched
  },
  key = data["RealizationKey"];
  selected = data["SelectedSlotData"];
  actual = data["ActualRuleProvenance"];
  If[! bareIntegrandRealizationKeyQ[key],
    Return[bareIntegrandFailure[
      "InvalidBareIntegrandRealizationKey",
      <|"RealizationKey" -> key|>
    ]]
  ];
  If[! SameQ[First[key], data["CutGraphID"]],
    Return[bareIntegrandFailure[
      "BareIntegrandCutGraphRealizationMismatch",
      <|"CutGraphID" -> data["CutGraphID"], "RealizationKey" -> key|>
    ]]
  ];
  If[
    ! ListQ[selected] ||
      ! AllTrue[selected, AssociationQ] ||
      ! AssociationQ[actual] ||
      Sort[Keys[actual]] =!= Sort[{"SourceVertices", "BulkVertices", "VirtualEdges"}] ||
      ! AllTrue[Values[actual], ListQ],
    Return[bareIntegrandFailure[
      "InvalidBareIntegrandRealizationProvenance",
      <|"SelectedSlotData" -> selected, "ActualRuleProvenance" -> actual|>
    ]]
  ];
  expectedChoiceKeys = assemblyRealizationChoiceKeys[key];
  selectedChoiceKeys = If[
    selected === {},
    {},
    Lookup[selected, "ChoiceKey", Missing["NotSpecified"]]
  ];
  If[
    MemberQ[selectedChoiceKeys, _Missing] ||
      ! DuplicateFreeQ[selectedChoiceKeys] ||
      ! SameQ[expectedChoiceKeys, selectedChoiceKeys],
    Return[bareIntegrandFailure[
      "BareIntegrandRealizationChoiceMismatch",
      <|
        "RealizationChoiceKeys" -> expectedChoiceKeys,
        "SelectedChoiceKeys" -> selectedChoiceKeys
      |>
    ]]
  ];
  provenanceByKind = <|
    "SourceVertex" -> actual["SourceVertices"],
    "BulkVertex" -> actual["BulkVertices"],
    "VirtualEdge" -> actual["VirtualEdges"]
  |>;
  allProvenance = Join @@ Values[provenanceByKind];
  If[selected === {} || allProvenance === {},
    Return[bareIntegrandFailure[
      "EmptyBareIntegrandActualProvenance",
      <|"SelectedSlotData" -> selected, "ActualRuleProvenance" -> actual|>
    ]]
  ];
  If[Length[allProvenance] =!= Length[selected],
    Return[bareIntegrandFailure[
      "BareIntegrandRealizationProvenanceCountMismatch",
      <|
        "SelectedCount" -> Length[selected],
        "ProvenanceCount" -> Length[allProvenance]
      |>
    ]]
  ];
  unmatched = Select[
    selected,
    Function[record,
      With[
        {
          candidates = Lookup[
            provenanceByKind,
            Lookup[record, "Kind", Missing["NotSpecified"]],
            {}
          ]
        },
        Count[
          candidates,
          provenance_Association /;
            assemblySelectedRecordMatchesProvenanceQ[record, provenance]
        ] =!= 1
      ]
    ]
  ];
  If[
    unmatched === {},
    True,
    bareIntegrandFailure[
      "BareIntegrandUnmatchedActualProvenance",
      <|"SelectedRecords" -> unmatched, "ActualRuleProvenance" -> actual|>
    ]
  ]
];

assemblyCompiledProblemDataQ[data_Association] := And @@ (
  KeyExistsQ[data, #] & /@ {
    "RuleDatabase",
    "SourceContract",
    "SourceVertexCatalog",
    "CalculationSpecification"
  }
);

assemblyProblemData[
  problem : _[_, data_Association]
] /; assemblyCompiledProblemDataQ[data] := data;

assemblyDatabaseData[
  RuleDatabase[_, data_Association]
] := data;

assemblyForwardData[
  ForwardGraphIR[_, data_Association]
] := data;

assemblySourceCatalogData[
  SourceVertexCatalog[_, data_Association]
] := data;

assemblyCanonicalLabel[labels_List, rawID_] := First@Cases[
  labels,
  CanonicalGraphLabel[rawID, label_] :> label
];

assemblyRawEdge[cutData_Association, edgeLabel_] := Module[
  {rawID, forwardData},
  rawID = First@Cases[
    cutData["ForwardEdgeLabels"],
    CanonicalGraphLabel[id_, edgeLabel] :> id
  ];
  forwardData = assemblyForwardData[cutData["ForwardGraph"]];
  First@Cases[
    forwardData["Edges"],
    edge : GraphEdgeIR[rawID, _Association] :> edge
  ]
];

assemblyVertexBranch[cutData_Association, rawVertexID_] := Module[
  {label},
  label = assemblyCanonicalLabel[
    cutData["ForwardVertexLabels"],
    rawVertexID
  ];
  If[MemberQ[cutData["TVertexLabels"], label], "T", "AntiT"]
];

assemblyEdgeMomentum[
  MomentumRoutingIR[_, data_Association],
  edgeLabel_
] := First@Cases[
  data["EdgeMomentumMap"],
  EdgeMomentumAssignment[edgeLabel, assignment_Association] :>
    assignment["Momentum"]
];

assemblyFieldRecord[fields_List, fieldID_] := SelectFirst[
  fields,
  MatchQ[#, _[fieldID, _Association]] &,
  Missing["FieldNotAvailable", fieldID]
];

assemblyFieldData[database_RuleDatabase, fieldID_] :=
  assemblyFieldRecord[
    assemblyDatabaseData[database]["Fields"],
    fieldID
  ][[2]];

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
  database_RuleDatabase,
  edgeLabel_,
  endpoint_,
  edgeData_Association
] := assemblyIndicesFromSignature[
  assemblyFieldData[
    database,
    assemblyEndpointField[edgeData, endpoint]
  ]["IndexSignature"],
  {"GraphEdgeEndpoint", edgeLabel, endpoint}
];

assemblyNegativeMomentum[momentum_] := IRProduct[{
  IRScalar[-1],
  momentum
}];

assemblyIncidentEdgeEndpoints[
  cutData_Association,
  rawVertexID_
] := Flatten[
  Function[edge,
    Cases[
      {"Source", "Target"},
      endpoint_ /;
        edge[[2]][endpoint] === rawVertexID :> {edge, endpoint}
    ]
  ] /@ assemblyForwardData[
    cutData["ForwardGraph"]
  ]["Edges"],
  1
];

assemblyGraphRay[
  database_RuleDatabase,
  cutData_Association,
  routing_MomentumRoutingIR,
  edge : GraphEdgeIR[edgeID_, edgeData_Association],
  endpoint_
] := Module[
  {edgeLabel, rawVertexID, field, momentum, branch},
  edgeLabel = assemblyCanonicalLabel[
    cutData["ForwardEdgeLabels"],
    edgeID
  ];
  rawVertexID = edgeData[endpoint];
  field = assemblyEndpointField[edgeData, endpoint];
  momentum = assemblyEdgeMomentum[routing, edgeLabel];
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
      database,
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

assemblySlotOrderMatchesRaysQ[slots_List, rays_List] :=
  (assemblySlotField /@ slots) === (#1["Field"] & /@ rays);

assemblySlotsByRays[slots_List, rays_List] := Catch[
  Module[
    {remaining, matches, selected},
  If[Length[slots] =!= Length[rays],
    Throw[
      Failure[
        "AssemblySlotRayCardinalityMismatch",
        <|"SlotCount" -> Length[slots], "RayCount" -> Length[rays]|>
      ],
      assemblySlotAssignmentTag
    ]
  ];
  remaining = slots;
    Map[
      Function[ray,
        matches = Select[
          remaining,
          assemblySlotField[#] === ray["Field"] &
        ];
        If[matches === {},
          Throw[
            Failure[
              "AssemblySlotForRayMissing",
              <|
                "Ray" -> ray,
                "RemainingSlotIDs" -> (assemblySlotID /@ remaining)
              |>
            ],
            assemblySlotAssignmentTag
          ]
        ];
        selected = First[matches];
        remaining = DeleteCases[remaining, selected, {1}, 1];
        selected
      ],
      rays
    ]
  ],
  assemblySlotAssignmentTag
];

assemblyBulkRayAssignments[data_Association, rays_List] := Module[
  {slots, symmetry, invalid, assignments, failure},
  slots = Lookup[data, "Slots", Missing["NotSpecified"]];
  symmetry = Lookup[data, "SlotSymmetry", Missing["NotSpecified"]];
  If[! ListQ[slots] || ! ListQ[symmetry],
    Return[
      Failure[
        "InvalidBulkSlotAssignmentData",
        <|"Slots" -> slots, "SlotSymmetry" -> symmetry|>
      ]
    ]
  ];
  invalid = Select[
    symmetry,
    ! ListQ[#] || Sort[#] =!= Range[Length[slots]] &
  ];
  If[invalid =!= {},
    Return[
      Failure[
        "InvalidBulkSlotSymmetry",
        <|"SlotCount" -> Length[slots], "Assignments" -> invalid|>
      ]
    ]
  ];
  assignments = assemblySlotsByRays[slots[[#]], rays] & /@ symmetry;
  failure = SelectFirst[assignments, FailureQ, None];
  If[FailureQ[failure], failure, assignments]
];

assemblySourceRayAssignmentsFromRemaining[{}, {}] := {{}};

assemblySourceRayAssignmentsFromRemaining[{}, _List] := {};

assemblySourceRayAssignmentsFromRemaining[slots_List, rays_List] := Module[
  {field, choices},
  field = assemblySlotField[First[slots]];
  choices = DeleteDuplicates@Select[
    rays,
    SameQ[Lookup[#, "Field", Missing["NotSpecified"]], field] &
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
    rayFields = HoldComplete /@ (Lookup[#, "Field", Missing["NotSpecified"]] & /@ rays);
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

assemblySlotByID[slots_List, slotID_] := First@Select[
  slots,
  SameQ[assemblySlotID[#], slotID] &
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
  {scoped, scopedKernel, scopedSlots, scopedBindings, slots},
  scoped = assemblyScopeExpression[
    IRBoundExpression[{kernel, allSlots}, declaredBindings],
    scope
  ];
  scopedKernel = scoped[[1, 1]];
  scopedSlots = scoped[[1, 2]];
  scopedBindings = scoped[[2]];
  slots = assemblySlotByID[scopedSlots, assemblySlotID[#]] & /@
    assignedSlots;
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
  {allSlotIDs, assignedSlotIDs, pairs, ordered, failure},
  allSlotIDs = assemblySlotID /@ allSlots;
  assignedSlotIDs = assemblySlotID /@ assignedSlots;
  If[
    Length[allSlots] =!= Length[assignedSlots] ||
      Length[assignedSlots] =!= Length[rays] ||
      ! DuplicateFreeQ[allSlotIDs] ||
      ! DuplicateFreeQ[assignedSlotIDs] ||
      SortBy[allSlotIDs, graphIRStableKey] =!=
        SortBy[assignedSlotIDs, graphIRStableKey],
    Return[
      Failure[
        "InvalidAssemblySlotAssignment",
        <|
          "DeclaredSlotIDs" -> allSlotIDs,
          "AssignedSlotIDs" -> assignedSlotIDs,
          "RayCount" -> Length[rays]
        |>
      ]
    ]
  ];
  pairs = MapThread[
    <|"SlotID" -> #1, "Ray" -> #2|> &,
    {assignedSlotIDs, rays}
  ];
  ordered = Map[
    Function[slotID,
      Module[{matches},
        matches = Select[pairs, SameQ[#1["SlotID"], slotID] &];
        If[
          Length[matches] === 1,
          First[matches]["Ray"],
          Failure[
            "AssemblyAssignedRayResolutionFailed",
            <|"SlotID" -> slotID, "Matches" -> matches|>
          ]
        ]
      ]
    ],
    allSlotIDs
  ];
  failure = SelectFirst[ordered, FailureQ, None];
  If[FailureQ[failure], failure, ordered]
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
    cutData["ForwardVertexLabels"],
    rawVertexID
  ];
  rays = assemblyIncidentRays[database, cutData, routing, vertex];
  memberRuleIDs = Lookup[
    vertexData,
    "MemberRuleIDs",
    Missing["NotSpecified"]
  ];
  If[! ListQ[memberRuleIDs] || memberRuleIDs === {},
    Return[
      Failure[
        "BulkVertexMemberRulesRequired",
        <|"VertexLabel" -> vertexLabel, "MemberRuleIDs" -> memberRuleIDs|>
      ]
    ]
  ];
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
                "RuleID" -> ruleID,
                "Cause" -> data
              |>
            ]
          }]
        ];
        assignments = assemblyBulkRayAssignments[data, rays];
        If[FailureQ[assignments],
          Return[{
            Failure[
              "BulkVertexSlotAssignmentFailed",
              <|
                "VertexLabel" -> vertexLabel,
                "Branch" -> branch,
                "RuleID" -> ruleID,
                "Cause" -> assignments
              |>
            ]
          }]
        ];
        MapIndexed[
          Function[{assignment, assignmentPosition},
            Module[{orderedRays, provenance},
              orderedRays = assemblyOrderedAssignedRays[
                data["Slots"],
                assignment,
                rays
              ];
              If[FailureQ[orderedRays], Return[orderedRays]];
              provenance = <|
                "Kind" -> "BulkVertex",
                "VertexLabel" -> vertexLabel,
                "Branch" -> branch,
                "RuleID" -> ruleID,
                "RulePosition" -> First[rulePosition],
                "AssignmentPosition" -> First[assignmentPosition],
                "SlotAssignmentIDs" -> (assemblySlotID /@ assignment),
                "AssignedEdgeLabels" -> Lookup[rays, "EdgeLabel"]
              |>;
              <|
                "Kind" -> "BulkVertex",
                "ComponentLabel" -> vertexLabel,
                "Branch" -> branch,
                "RuleID" -> ruleID,
                "RulePosition" -> First[rulePosition],
                "AssignmentPosition" -> First[assignmentPosition],
                "SlotAssignment" -> assignment,
                "AssignedRays" -> rays,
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
                },
                "Provenance" -> provenance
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
    cutData["ForwardEdgeLabels"],
    edgeID
  ];
  branch = assemblyVertexBranch[cutData, edgeData["Source"]];
  rays = assemblyEdgeRays[database, cutData, routing, edge];
  memberRuleIDs = Lookup[
    edgeData,
    "MemberRuleIDs",
    Missing["NotSpecified"]
  ];
  If[! ListQ[memberRuleIDs] || memberRuleIDs === {},
    Return[
      Failure[
        "VirtualEdgeMemberRulesRequired",
        <|"EdgeLabel" -> edgeLabel, "MemberRuleIDs" -> memberRuleIDs|>
      ]
    ]
  ];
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
                "RuleID" -> ruleID,
                "Cause" -> data
              |>
            ]
          }]
        ];
        assignments = assemblyBulkRayAssignments[data, rays];
        If[FailureQ[assignments],
          Return[{
            Failure[
              "VirtualEdgeSlotAssignmentFailed",
              <|
                "EdgeLabel" -> edgeLabel,
                "Branch" -> branch,
                "RuleID" -> ruleID,
                "Cause" -> assignments
              |>
            ]
          }]
        ];
        MapIndexed[
          Function[{assignment, assignmentPosition},
            Module[{orderedRays, provenance},
              orderedRays = assemblyOrderedAssignedRays[
                data["Slots"],
                assignment,
                rays
              ];
              If[FailureQ[orderedRays], Return[orderedRays]];
              provenance = <|
                "Kind" -> "VirtualEdge",
                "EdgeLabel" -> edgeLabel,
                "Branch" -> branch,
                "RuleID" -> ruleID,
                "RulePosition" -> First[rulePosition],
                "AssignmentPosition" -> First[assignmentPosition],
                "SlotAssignmentIDs" -> (assemblySlotID /@ assignment),
                "AssignedEndpoints" -> Lookup[rays, "Endpoint"]
              |>;
              <|
                "Kind" -> "VirtualEdge",
                "ComponentLabel" -> edgeLabel,
                "Branch" -> branch,
                "RuleID" -> ruleID,
                "RulePosition" -> First[rulePosition],
                "AssignmentPosition" -> First[assignmentPosition],
                "SlotAssignment" -> assignment,
                "AssignedRays" -> rays,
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
                },
                "Provenance" -> provenance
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

assemblySourceVertex[problemData_Association, sourceVertexID_] := Module[
  {matches},
  matches = Cases[
    assemblySourceVertices[problemData],
    vertex : SourceVertexIR[id_, _Association] /;
      SameQ[id, sourceVertexID] :> vertex
  ];
  If[
    Length[matches] === 1,
    First[matches],
    Failure[
      "SourceVertexResolutionFailed",
      <|"SourceVertexID" -> sourceVertexID, "MatchCount" -> Length[matches]|>
    ]
  ]
];

assemblySourceTermData[
  SourceKernelTerm[_, data_Association]
] := data;

assemblySourceTermAssignmentProvenance[
  sourceVertexID_,
  sourceVertexPosition_Integer,
  sourceVertexLabel_,
  branch_,
  term : SourceKernelTerm[termID_, _Association],
  termPosition_Integer,
  assignmentPosition_Integer,
  assignedRays_List
] := Module[
  {termData, ruleIDs},
  termData = assemblySourceTermData[term];
  ruleIDs = Lookup[termData, "RuleIDs", Missing["NotSpecified"]];
  If[! ListQ[ruleIDs],
    Return[
      Failure[
        "InvalidSourceKernelTermProvenance",
        <|
          "SourceVertexID" -> sourceVertexID,
          "SourceKernelTermID" -> termID,
          "RuleIDs" -> ruleIDs
        |>
      ]
    ]
  ];
  <|
    "Kind" -> "SourceVertex",
    "SourceVertexID" -> sourceVertexID,
    "SourceVertexPosition" -> sourceVertexPosition,
    "SourceVertexLabel" -> sourceVertexLabel,
    "Branch" -> branch,
    "SourceKernelTermID" -> termID,
    "SourceKernelTermPosition" -> termPosition,
    "AssignmentPosition" -> assignmentPosition,
    "TermRuleIDs" -> ruleIDs,
    "AssignedEdgeLabels" -> (Lookup[#, "EdgeLabel"] & /@ assignedRays),
    "AssignedEndpoints" -> (Lookup[#, "Endpoint"] & /@ assignedRays)
  |>
];

assemblySourceOpenIndex[
  problemData_Association,
  cutData_Association,
  branch_String,
  name_String
] := Module[{sourceVertices, matches},
  sourceVertices = Select[
    assemblyForwardData[cutData["ForwardGraph"]]["Vertices"],
    #[[2]]["Kind"] === "Source" &
  ];
  matches = Flatten@Map[
    Function[vertex,
      If[
        assemblyVertexBranch[cutData, vertex[[1]]] === branch,
        Select[
          Flatten[assemblySourceVertex[
            problemData,
            #
          ][[2]]["OpenIndices"] & /@ vertex[[2]]["SourceVertexIDs"]],
          MatchQ[
            #,
            IRIndex[{_, "OpenIndex", name}, _, _, _IRFreeIndexOwner]
          ] &
        ],
        {}
      ]
    ],
    sourceVertices
  ];
  DeleteDuplicates[matches]
];

(* Resolve the explicitly declared source contraction against the selected
   source vertices of this realization. This is an ordinary algebra factor:
   color traces, spin projectors and normalization are not metadata-only. *)
assemblySourceContraction[problemData_Association, realization_Association] := Module[
  {kernel, refs, rules, selected, result},
  kernel = Lookup[problemData["SourceContract"][[2]], "SourceContraction", IRScalar[1]];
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

assemblyDiracProjectionData[problemData_Association] := Lookup[
  problemData["SourceContract"][[2]],
  "DiracProjection",
  None
];

assemblyDiracProjectionPairs[projection_Association] := Module[{pairs},
  pairs = Lookup[projection, "Pairs", Missing["NotSpecified"]];
  If[MissingQ[pairs] &&
      KeyExistsQ[projection, "TIndex"] &&
      KeyExistsQ[projection, "AntiTIndex"],
    pairs = {KeyTake[projection, {
      "TIndex", "AntiTIndex", "Basis", "Direction", "Normalization"
    }]}
  ];
  pairs
];

assemblyResolvedDiracProjection[
  problemData_Association,
  cutData_Association
] := Module[
  {contract, projection, pairs, resolvedPairs},
  contract = problemData["SourceContract"];
  projection = assemblyDiracProjectionData[problemData];
  If[projection === None, Return[Missing["NotDeclared"]]];
  If[!AssociationQ[projection] ||
      !StringQ[Lookup[projection, "Kind", Missing["NotSpecified"]]],
    Return[$Failed]
  ];
  pairs = assemblyDiracProjectionPairs[projection];
  If[!ListQ[pairs] || pairs === {} || !And @@ (AssociationQ /@ pairs),
    Return[$Failed]
  ];
  resolvedPairs = Map[
    Function[pair,
      Module[{tIndices, antiTIndices, tIndex, antiTIndex},
        If[
          !StringQ[Lookup[pair, "TIndex", Missing["NotSpecified"]]] ||
          !StringQ[Lookup[pair, "AntiTIndex", Missing["NotSpecified"]]] ||
          !ListQ[Lookup[pair, "Basis", Missing["NotSpecified"]]] ||
          Lookup[pair, "Basis", {}] === {} ||
          MissingQ[Lookup[pair, "Direction", Missing["NotSpecified"]]] ||
          MissingQ[Lookup[pair, "Normalization", Missing["NotSpecified"]]],
          Return[$Failed]
        ];
        tIndices = assemblySourceOpenIndex[
          problemData, cutData, "T", pair["TIndex"]
        ];
        antiTIndices = assemblySourceOpenIndex[
          problemData, cutData, "AntiT", pair["AntiTIndex"]
        ];
        If[!MatchQ[tIndices, {_IRIndex}] ||
            !MatchQ[antiTIndices, {_IRIndex}],
          Return[$Failed]
        ];
        {tIndex, antiTIndex} = {First[tIndices], First[antiTIndices]};
        If[
          !SameQ[tIndex[[2]], antiTIndex[[2]]] ||
          SameQ[tIndex[[3]], antiTIndex[[3]]],
          Return[$Failed]
        ];
        Join[pair, <|"OpenIndexPair" -> {tIndex, antiTIndex}|>]
      ]
    ],
    pairs
  ];
  If[MemberQ[resolvedPairs, $Failed] ||
      !DuplicateFreeQ[Flatten[Lookup[resolvedPairs, "OpenIndexPair"]]],
    Return[$Failed]
  ];
  <|
    "Status" -> "Resolved",
    "Kind" -> projection["Kind"],
    "Pairs" -> resolvedPairs,
    "OpenIndexPairs" -> Lookup[resolvedPairs, "OpenIndexPair"],
    "Declaration" -> projection,
    "SourceContract" -> contract
  |>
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
    records,
    failure
  },
  database = problemData["RuleDatabase"];
  rays = assemblyIncidentRays[database, cutData, routing, vertex];
  vertexLabel = assemblyCanonicalLabel[
    cutData["ForwardVertexLabels"],
    rawVertexID
  ];
  branch = assemblyVertexBranch[cutData, rawVertexID];
  sourceVertexIDs = Lookup[
    vertexData,
    "SourceVertexIDs",
    Missing["NotSpecified"]
  ];
  If[! ListQ[sourceVertexIDs] || sourceVertexIDs === {},
    Return[
      Failure[
        "SourceVertexChoicesRequired",
        <|"VertexLabel" -> vertexLabel, "SourceVertexIDs" -> sourceVertexIDs|>
      ]
    ]
  ];
  records = Flatten@MapIndexed[
    Function[{sourceVertexID, sourcePosition},
      Module[{sourceVertex, sourceData, kernelTerms},
        sourceVertex = assemblySourceVertex[
          problemData,
          sourceVertexID
        ];
        If[FailureQ[sourceVertex],
          Return[{
            Failure[
              "SourceVertexMaterializationFailed",
              <|
                "VertexLabel" -> vertexLabel,
                "SourceVertexID" -> sourceVertexID,
                "Cause" -> sourceVertex
              |>
            ]
          }]
        ];
        sourceData = sourceVertex[[2]];
        kernelTerms = Lookup[
          sourceData,
          "KernelTerms",
          Missing["NotSpecified"]
        ];
        If[! ListQ[kernelTerms] || kernelTerms === {},
          Return[{
            Failure[
              "SourceKernelTermsRequired",
              <|
                "VertexLabel" -> vertexLabel,
                "SourceVertexID" -> sourceVertexID,
                "KernelTerms" -> kernelTerms
              |>
            ]
          }]
        ];
        Flatten@MapIndexed[
          Function[{term, termPosition},
            Module[{termData, assignments},
              termData = assemblySourceTermData[term];
              assignments = assemblySourceRayAssignments[
                termData["RaySlots"],
                rays
              ];
              If[assignments === {},
                Return[{
                  Failure[
                    "SourceRayAssignmentMissing",
                    <|
                      "VertexLabel" -> vertexLabel,
                      "SourceVertexID" -> sourceVertexID,
                      "SourceKernelTermID" -> term[[1]],
                      "RayFields" -> Lookup[rays, "Field"]
                    |>
                  ]
                }]
              ];
              MapIndexed[
                Function[{assignedRays, assignmentPosition},
                  Module[{provenance, ruleIDs},
                    provenance = assemblySourceTermAssignmentProvenance[
                      sourceVertexID,
                      First[sourcePosition],
                      vertexLabel,
                      branch,
                      term,
                      First[termPosition],
                      First[assignmentPosition],
                      assignedRays
                    ];
                    If[FailureQ[provenance], Return[provenance]];
                    ruleIDs = provenance["TermRuleIDs"];
                    <|
                      "Kind" -> "SourceVertex",
                      "ComponentLabel" -> vertexLabel,
                      "Branch" -> branch,
                      "SourceVertexID" -> sourceVertexID,
                      "SourceVertexPosition" -> First[sourcePosition],
                      "SourceKernelTermID" -> term[[1]],
                      "SourceKernelTermPosition" -> First[termPosition],
                      "RuleIDs" -> ruleIDs,
                      "AssignmentPosition" -> First[assignmentPosition],
                      "SlotAssignment" -> termData["RaySlots"],
                      "AssignedRays" -> assignedRays,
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
                      },
                      "Provenance" -> provenance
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
  failure = SelectFirst[records, FailureQ, None];
  If[FailureQ[failure], failure, records]
];

assemblyChoiceGroup[kind_String, componentLabel_, choices_] := Module[
  {choiceKeys},
  If[FailureQ[choices], Return[choices]];
  If[! ListQ[choices] || choices === {} || ! AllTrue[choices, AssociationQ],
    Return[
      Failure[
        "InvalidAssemblyChoiceGroup",
        <|
          "Kind" -> kind,
          "ComponentLabel" -> componentLabel,
          "Choices" -> choices
        |>
      ]
    ]
  ];
  If[
    ! AllTrue[
      choices,
      SameQ[Lookup[#, "Kind", Missing["NotSpecified"]], kind] &&
        SameQ[
          Lookup[#, "ComponentLabel", Missing["NotSpecified"]],
          componentLabel
        ] &
    ],
    Return[
      Failure[
        "AssemblyChoiceComponentMismatch",
        <|"Kind" -> kind, "ComponentLabel" -> componentLabel|>
      ]
    ]
  ];
  choiceKeys = Lookup[choices, "ChoiceKey", Missing["NotSpecified"]];
  If[
    MemberQ[choiceKeys, _Missing] || ! DuplicateFreeQ[choiceKeys],
    Return[
      Failure[
        "InvalidAssemblyChoiceKeys",
        <|
          "Kind" -> kind,
          "ComponentLabel" -> componentLabel,
          "ChoiceKeys" -> choiceKeys
        |>
      ]
    ]
  ];
  <|
    "Kind" -> kind,
    "ComponentLabel" -> componentLabel,
    "Choices" -> choices
  |>
];

assemblyChoiceGroupQ[group_Association] := Module[
  {kind, componentLabel, choices, choiceKeys},
  kind = Lookup[group, "Kind", Missing["NotSpecified"]];
  componentLabel = Lookup[group, "ComponentLabel", Missing["NotSpecified"]];
  choices = Lookup[group, "Choices", Missing["NotSpecified"]];
  If[
    ! StringQ[kind] || MissingQ[componentLabel] ||
      ! ListQ[choices] || choices === {} || ! AllTrue[choices, AssociationQ],
    False,
    choiceKeys = Lookup[choices, "ChoiceKey", Missing["NotSpecified"]];
    ! MemberQ[choiceKeys, _Missing] && DuplicateFreeQ[choiceKeys] &&
      AllTrue[
        choices,
        SameQ[Lookup[#, "Kind", Missing["NotSpecified"]], kind] &&
          SameQ[
            Lookup[#, "ComponentLabel", Missing["NotSpecified"]],
            componentLabel
          ] &
      ]
  ]
];

assemblyChoiceGroupQ[_] := False;

assemblyChoiceRadices[groups_List] := Length[#1["Choices"]] & /@ groups;

assemblyChoiceCount[groups_List] := Times @@ assemblyChoiceRadices[groups];

assemblyChoiceCombinationAt[groups_List, index_Integer] := Module[
  {radices, count, remainder, positions},
  radices = assemblyChoiceRadices[groups];
  count = Times @@ radices;
  If[
    index < 1 || index > count,
    Failure[
      "AssemblyRealizationIndexOutOfRange",
      <|"RequestedIndex" -> index, "RealizationCount" -> count|>
    ],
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
    sourceRecords,
    bulkRecords,
    virtualRecords,
    selectedSlotData,
    key
  },
  sourceRecords = Select[
    combination,
    Lookup[#, "Kind", Missing[]] === "SourceVertex" &
  ];
  bulkRecords = Select[
    combination,
    Lookup[#, "Kind", Missing[]] === "BulkVertex" &
  ];
  virtualRecords = Select[
    combination,
    Lookup[#, "Kind", Missing[]] === "VirtualEdge" &
  ];
  key = assemblyRealizationKey[cutGraphID, combination];
  selectedSlotData = Map[
    KeyTake[
      #,
      {
        "Kind",
        "ComponentLabel",
        "Branch",
        "RuleID",
        "RuleIDs",
        "RulePosition",
        "SourceVertexID",
        "SourceVertexPosition",
        "SourceKernelTermID",
        "SourceKernelTermPosition",
        "AssignmentPosition",
        "ChoiceKey",
        "SlotAssignment",
        "AssignedRays",
        "StatisticsSlots",
        "StatisticsRays",
        "WickContractionOrder"
      }
    ] &,
    combination
  ];
  <|
    "Key" -> key,
    "Factors" -> Lookup[combination, "Expression", {}],
    "SelectedExpressions" -> Lookup[combination, "Expression", {}],
    "ActualRuleProvenance" -> <|
      "SourceVertices" -> Lookup[sourceRecords, "Provenance", {}],
      "BulkVertices" -> Lookup[bulkRecords, "Provenance", {}],
      "VirtualEdges" -> Lookup[virtualRecords, "Provenance", {}]
    |>,
    "SelectedSlotData" -> selectedSlotData
  |>
];

assemblyRealizationAt[
  cutGraphID_,
  groups_List,
  index_Integer
] := Module[{combination},
  combination = assemblyChoiceCombinationAt[groups, index];
  If[
    FailureQ[combination],
    combination,
    assemblyRealizationRecord[cutGraphID, combination]
  ]
];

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
      assemblyCanonicalLabel[cutData["ForwardVertexLabels"], #[[1]]]
    ] &
  ];
  bulkVertices = SortBy[
    Select[vertices, #[[2]]["Kind"] =!= "Source" &],
    graphIRStableKey[
      assemblyCanonicalLabel[cutData["ForwardVertexLabels"], #[[1]]]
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
            cutData["ForwardVertexLabels"],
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
            cutData["ForwardVertexLabels"],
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
  momentum = assemblyEdgeMomentum[routing, edgeLabel];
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
        database,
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
  If[! ListQ[phaseSpaceFactors],
    Return[Failure[
      "InvalidMaterializedCutPhaseSpaceFactors",
      <|"ParticleID" -> particleID, "Factors" -> phaseSpaceFactors|>
    ]]
  ];
  measure = IRProduct@Join[
    {scoped[[3]] /. replacements},
    phaseSpaceFactors
  ];
  <|
    "ParticleID" -> particleID,
    "Kernel" -> kernel,
    "Measure" -> measure,
    "PhaseSpaceFactors" -> phaseSpaceFactors,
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

assemblyStatisticsRay[
  cutData_Association,
  GraphEdgeIR[edgeID_, edgeData_Association],
  endpoint_
] := <|
  "EdgeLabel" -> assemblyCanonicalLabel[
    cutData["ForwardEdgeLabels"],
    edgeID
  ],
  "Endpoint" -> endpoint,
  "Field" -> assemblyEndpointField[edgeData, endpoint]
|>;

assemblyStatisticsRays[
  cutData_Association,
  GraphVertexIR[rawVertexID_, _Association]
] := SortBy[
  assemblyStatisticsRay[
    cutData,
    #[[1]],
    #[[2]]
  ] & /@ assemblyIncidentEdgeEndpoints[
    cutData,
    rawVertexID
  ],
  ToString[FullForm[#1["EdgeLabel"]], InputForm] &
];

assemblyStatisticsSlots[
  realization_Association,
  cutData_Association,
  vertex : GraphVertexIR[rawVertexID_, vertexData_Association]
] := Module[
  {
    vertexLabel,
    expectedKind,
    selectedSlotData,
    matches,
    selected,
    slots,
    rays,
    expectedRays,
    rayIdentity
  },
  vertexLabel = assemblyCanonicalLabel[
    cutData["ForwardVertexLabels"],
    rawVertexID
  ];
  expectedKind = If[
    vertexData["Kind"] === "Source",
    "SourceVertex",
    "BulkVertex"
  ];
  selectedSlotData = Lookup[
    realization,
    "SelectedSlotData",
    Missing["NotSpecified"]
  ];
  If[! ListQ[selectedSlotData],
    Return[
      Failure[
        "AssemblyRealizationSlotDataRequired",
        <|"VertexLabel" -> vertexLabel, "SelectedSlotData" -> selectedSlotData|>
      ]
    ]
  ];
  matches = Select[
    selectedSlotData,
    SameQ[Lookup[#, "Kind", Missing[]], expectedKind] &&
      SameQ[Lookup[#, "ComponentLabel", Missing[]], vertexLabel] &
  ];
  If[Length[matches] =!= 1,
    Return[
      Failure[
        "AssemblyStatisticsChoiceResolutionFailed",
        <|
          "VertexLabel" -> vertexLabel,
          "ExpectedKind" -> expectedKind,
          "MatchCount" -> Length[matches]
        |>
      ]
    ]
  ];
  selected = First[matches];
  slots = Lookup[selected, "StatisticsSlots", Missing["NotSpecified"]];
  rays = Lookup[selected, "StatisticsRays", Missing["NotSpecified"]];
  If[
    ! ListQ[slots] || ! ListQ[rays] || Length[slots] =!= Length[rays] ||
      ! assemblySlotOrderMatchesRaysQ[slots, rays],
    Return[
      Failure[
        "InvalidAssemblyStatisticsSlotData",
        <|
          "VertexLabel" -> vertexLabel,
          "StatisticsSlots" -> slots,
          "StatisticsRays" -> rays
        |>
      ]
    ]
  ];
  expectedRays = assemblyStatisticsRays[cutData, vertex];
  rayIdentity[ray_Association] := {
    Lookup[ray, "EdgeLabel", Missing["NotSpecified"]],
    Lookup[ray, "Endpoint", Missing["NotSpecified"]],
    Lookup[ray, "Field", Missing["NotSpecified"]]
  };
  If[
    SortBy[rayIdentity /@ rays, graphIRStableKey] =!=
      SortBy[rayIdentity /@ expectedRays, graphIRStableKey],
    Return[
      Failure[
        "AssemblyStatisticsRayCoverageMismatch",
        <|
          "VertexLabel" -> vertexLabel,
          "SelectedRays" -> rays,
          "ExpectedRays" -> expectedRays
        |>
      ]
    ]
  ];
  <|
    "Slots" -> slots,
    "Rays" -> rays,
    "ChoiceKey" -> Lookup[selected, "ChoiceKey", Missing["NotSpecified"]]
  |>
];

assemblyStatisticsVertexKey[
  problemData_Association,
  cutData_Association,
  conventionData_Association,
  vertex : GraphVertexIR[rawVertexID_, data_Association]
] := Module[{branch, label, sourceRank},
  branch = assemblyVertexBranch[cutData, rawVertexID];
  label = assemblyCanonicalLabel[
    cutData["ForwardVertexLabels"],
    rawVertexID
  ];
  sourceRank = If[
    data["Kind"] === "Source",
    First@FirstPosition[
      conventionData["ExternalSourceOrder"],
      data["ContourBranch"]
    ],
    Length[conventionData["ExternalSourceOrder"]] + 1
  ];
  {
    First@FirstPosition[conventionData["BranchOrder"], branch],
    sourceRank,
    ToString[FullForm[label], InputForm]
  }
];

assemblyStatisticsOccurrences[
  problem_,
  cutData_Association,
  conventionData_Association,
  realization_Association
] := Module[
  {
    problemData,
    database,
    vertices,
    orderedVertices,
    occurrenceGroups,
    failure
  },
  problemData = assemblyProblemData[problem];
  database = problemData["RuleDatabase"];
  vertices = assemblyForwardData[cutData["ForwardGraph"]]["Vertices"];
  orderedVertices = SortBy[
    vertices,
    assemblyStatisticsVertexKey[
      problemData,
      cutData,
      conventionData,
      #
    ] &
  ];
  occurrenceGroups = MapIndexed[
    Function[{vertex, vertexPosition},
      Module[
        {
          slotData,
          orderedRays,
          oddPositions,
          vertexLabel,
          choiceKey
        },
        slotData = assemblyStatisticsSlots[
          realization,
          cutData,
          vertex
        ];
        If[FailureQ[slotData], Return[slotData]];
        orderedRays = slotData["Rays"];
        choiceKey = slotData["ChoiceKey"];
        oddPositions = Select[
          Range[Length[orderedRays]],
          assemblyFieldData[
            database,
            orderedRays[[#]]["Field"]
          ]["Statistics"]["GrassmannParity"] === 1 &
        ];
        vertexLabel = assemblyCanonicalLabel[
          cutData["ForwardVertexLabels"],
          vertex[[1]]
        ];
        Map[
          Function[slotPosition,
            With[{ray = orderedRays[[slotPosition]]},
              <|
                "VertexLabel" -> vertexLabel,
                "Branch" -> assemblyVertexBranch[cutData,vertex[[1]]],
                "VertexPosition" -> First[vertexPosition],
                "SlotPosition" -> slotPosition,
                "EdgeLabel" -> ray["EdgeLabel"],
                "Endpoint" -> ray["Endpoint"],
                "Field" -> ray["Field"],
                "VertexKind" -> vertex[[2]]["Kind"],
                "SourceIdentity" -> vertex[[2]]["ContourBranch"],
                "AssemblyChoiceKey" -> choiceKey
              |>
            ]
          ],
          oddPositions
        ]
      ]
    ],
    orderedVertices
  ];
  failure = SelectFirst[occurrenceGroups, FailureQ, None];
  If[FailureQ[failure], failure, Flatten[occurrenceGroups, 1]]
];


ComputeStatisticsSign[
  problem_,
  CutGraphIR[cutGraphID_, cutData_Association],
  realization_Association
] := Module[
  {
    problemData,
    contractData,
    convention,
    conventionData,
    forwardData,
    oddEdges,
    oddEdgeLabels,
    occurrences,
    realizationKey,
    selectedSlotData,
    contractionOrders,
    result
  },
  realizationKey = Lookup[
    realization,
    "Key",
    Missing["NotSpecified"]
  ];
  selectedSlotData = Lookup[
    realization,
    "SelectedSlotData",
    Missing["NotSpecified"]
  ];
  If[MissingQ[realizationKey] || ! ListQ[selectedSlotData],
    Return[
      Failure[
        "InvalidStatisticsAssemblyRealization",
        <|
          "RealizationKey" -> realizationKey,
          "SelectedSlotData" -> selectedSlotData
        |>
      ]
    ]
  ];
  problemData = assemblyProblemData[problem];
  contractData = problemData["SourceContract"][[2]];
  convention = contractData["StatisticsConvention"];
  conventionData = convention[[2]];
  forwardData = assemblyForwardData[cutData["ForwardGraph"]];
  oddEdges = Select[forwardData["Edges"], assemblyGrassmannOddEdgeQ];
  oddEdgeLabels = assemblyCanonicalLabel[
      cutData["ForwardEdgeLabels"],
      #1[[1]]
    ] & /@ oddEdges;
  occurrences = assemblyStatisticsOccurrences[
    problem,
    cutData,
    conventionData,
    realization
  ];
  If[FailureQ[occurrences], Return[occurrences]];
  contractionOrders=Map[Function[edgeLabel,Module[{pair,particle,choice,order,endpoints},
    pair=Select[occurrences,#["EdgeLabel"]===edgeLabel&];
    If[Length[pair]=!=2,Return[Failure["WickEdgeRequiresTwoOccurrences",<|"EdgeLabel"->edgeLabel|>],Module]];
    If[MemberQ[cutData["CutEdgeLabels"],edgeLabel],
      particle=Select[cutData["CutParticles"],#[[2,"EdgeID"]]===edgeLabel&];
      If[Length[particle]=!=1,Return[Failure["WickCutParticleUnresolved",<||>],Module]];
      order=Lookup[First[particle][[2]],"WickContractionOrder",None];
      If[!ListQ[order] || Sort[order]=!=Sort[Lookup[pair,"Branch"]],
        Return[Failure["WickCutContractionOrderRequired",<|"EdgeLabel"->edgeLabel|>],Module]];
      endpoints=Table[First[Select[pair,#["Branch"]===br&]]["Endpoint"],{br,order}],
      choice=Select[selectedSlotData,#["Kind"]==="VirtualEdge"&&#["ComponentLabel"]===edgeLabel&];
      If[Length[choice]=!=1,Return[Failure["WickVirtualChoiceUnresolved",<||>],Module]];
      choice=First[choice];order=Lookup[choice,"WickContractionOrder",None];
      If[!ListQ[order] || Sort[order]=!={1,2} || Length[choice["StatisticsRays"]]=!=2,
        Return[Failure["WickVirtualContractionOrderRequired",<|"EdgeLabel"->edgeLabel|>],Module]];
      endpoints=Lookup[choice["StatisticsRays"][[order]],"Endpoint"]
    ];
    <|"EdgeLabel"->edgeLabel,"OrderedEndpoints"->endpoints|>
  ]],oddEdgeLabels];
  result=SelectFirst[contractionOrders,FailureQ,None];If[FailureQ[result],Return[result]];
  result = statisticsSignFromResolvedGraph[
    <|
      "CutGraphID" -> cutGraphID,
      "ConventionID" -> convention[[1]],
      "BranchOrder" -> conventionData["BranchOrder"],
      "ExternalSourceOrder" -> conventionData["ExternalSourceOrder"],
      "PairingCrossingFactor" -> conventionData["PairingCrossingFactor"],
      "ContractionOrders" -> contractionOrders,
      "Occurrences" -> occurrences,
      "OddEdgeLabels" -> oddEdgeLabels
    |>
  ];
  If[FailureQ[result], Return[result]];
  result /. StatisticsSignIR[value_, data_Association] :>
    StatisticsSignIR[
      value,
      Join[data, <|"AssemblyRealizationKey" -> realizationKey|>]
    ]
];

ComputeStatisticsSign[
  _,
  CutGraphIR[cutGraphID_, _Association]
] := Failure[
  "AssemblyRealizationRequiredForStatistics",
  <|"CutGraphID" -> cutGraphID|>
];

assemblyOpenIndices[
  problemData_Association,
  cutData_Association
] := Module[{sourceIDGroups, sourceIDs},
  sourceIDGroups = Cases[
    assemblyForwardData[cutData["ForwardGraph"]]["Vertices"],
    GraphVertexIR[_, data_Association] /;
      data["Kind"] === "Source" :> data["SourceVertexIDs"]
  ];
  sourceIDs = Apply[Join, sourceIDGroups];
  DeleteDuplicates@Flatten[
    assemblySourceVertex[problemData, #][[2]]["OpenIndices"] & /@
      sourceIDs
  ]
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
  StatisticsSignIR[statisticsValue_, _Association]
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
  _,
  cutBasis_List,
  tLoopBasis_List,
  antiTLoopBasis_List
] := DeleteDuplicates@assemblyBasisMomenta[
  cutBasis,
  tLoopBasis,
  antiTLoopBasis
];

assemblyKinematicRules[problemData_Association] :=
  problemData["SourceContract"][[2]]["Kinematics"][
    "TransverseRelations"
  ];

assemblyPhaseSpaceLightConeBasis[problemData_Association] := Module[
  {resolvedPowerCounting, definition, basis},
  resolvedPowerCounting = resolvedPowerCountingData[
    resolvedCalculationData[
      problemData["CalculationSpecification"]
    ]["PowerCounting"]
  ];
  definition = Lookup[
    resolvedPowerCounting,
    "Definition",
    <||>
  ];
  basis = Lookup[
    definition,
    "LightConeBasis",
    Missing["NotDeclared"]
  ];
  If[AssociationQ[basis], basis, Missing["NotDeclared"]]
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

assemblyPerturbativeOrder[problemData_Association] := Lookup[
  resolvedCalculationData[problemData["CalculationSpecification"]],
  "PerturbativeOrder",
  Missing["NotSpecified"]
];

assemblyContributionMetadata[
  cutData_Association,
  _Association
] := cutData["ContributionMetadata"];

assemblyResolvedBareIntegrandDimension[routingData_Association, declaredSpace_] := Module[
  {momenta, invalid, dimensions, declaredDimension},
  If[! MatchQ[declaredSpace, IRAlgebraSpace[_, KeyValuePattern[{"Dimension" -> _}]]],
    Return[Failure["BareIntegrandDeclaredMomentumSpaceRequired", <|"Space" -> declaredSpace|>]]];
  declaredDimension = declaredSpace[[2, "Dimension"]];
  momenta = DeleteDuplicates@Cases[
    {
      Lookup[routingData, "CutMomentumBasis", {}],
      Lookup[routingData, "TLoopMomentumBasis", {}],
      Lookup[routingData, "AntiTLoopMomentumBasis", {}],
      Lookup[routingData, "EdgeMomentumMap", {}],
      Lookup[routingData, "SourceMomentumMap", {}]
    },
    momentum_IRMomentum :> momentum,
    Infinity
  ];
  invalid = Select[
    momenta,
    ! MatchQ[
      #,
      IRMomentum[
        _,
        IRAlgebraSpace[_, KeyValuePattern[{"Dimension" -> _}]]
      ]
    ] &
  ];
  If[invalid =!= {},
    Return[Failure[
      "InvalidBareIntegrandMomentumSpace",
      <|"Momenta" -> invalid|>
    ]]
  ];
  dimensions = DeleteDuplicates[Prepend[assemblyMomentumDimension /@ momenta, declaredDimension]];
  If[
    Length[dimensions] =!= 1,
    Failure[
      "BareIntegrandMomentumDimensionUnresolved",
      <|"Momenta" -> momenta, "Dimensions" -> dimensions|>
    ],
    First[dimensions]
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
    failure,
    cutKernels,
    cutMeasureData,
    sourceMomentumFactor,
    measurementExpression,
    expandedMeasurementExpression,
    cutStateMeasurementAppliedQ,
    scalarSpectators,
    matrixElementReusableQ,
    measuredCutKernel,
    virtualMeasureNormalization,
    cutStateKinematicsFactor,
    openDiracProjection,
    modelParameters,
    measurementParameters,
    conflictingParameters,
    dimension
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
  failure = SelectFirst[cutContributions, FailureQ, None];
  If[FailureQ[failure], Return[failure]];
  cutKernels = Lookup[cutContributions, "Kernel", {}];
  cutMeasureData = assemblyCutMeasureData[cutContributions];
  sourceMomentumFactor = assemblySourceMomentumFactor[
    routingData["SourceMomentumMap"]
  ];
  measurementExpression = measurementData["Expression"] /.
    assemblyMeasurementIndexRules[cutContributions];
  expandedMeasurementExpression = cutMeasurementExpand[measurementExpression];
  cutStateMeasurementAppliedQ =
    ! FreeQ[expandedMeasurementExpression, _IRCutStateOperator];
  measuredCutKernel = ApplyCutStateMeasurement[
    cutKernels,
    measurementExpression
  ];
  If[FailureQ[measuredCutKernel], Return[measuredCutKernel]];
  virtualMeasureNormalization =
    assemblyVirtualMeasureNormalization[routingData];
  cutStateKinematicsFactor = AssembleCutStateKinematics[
    compiledKinematics
  ];
  If[FailureQ[cutStateKinematicsFactor], Return[cutStateKinematicsFactor]];
  scalarSpectators = {
    expandedMeasurementExpression, virtualMeasureNormalization,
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
  openDiracProjection = assemblyResolvedDiracProjection[
    problemData,
    cutData
  ];
  If[openDiracProjection === $Failed,
    Return[Failure[
      "BareIntegrandDiracProjectionResolutionFailed",
      <|"CutGraphID" -> cutGraphID|>
    ]]
  ];
  dimension = assemblyResolvedBareIntegrandDimension[routingData, cutData["MomentumSpace"]];
  If[FailureQ[dimension], Return[dimension]];
  modelParameters = Lookup[problemData["RuleDatabase"][[2]], "Parameters", <||>];
  measurementParameters = Lookup[measurementData, "Parameters", <||>];
  If[! AssociationQ[modelParameters] || ! AssociationQ[measurementParameters],
    Return[Failure["InvalidCalculationParameters", <|
      "ModelParameters" -> modelParameters, "MeasurementParameters" -> measurementParameters|>]]];
  conflictingParameters = Select[Intersection[Keys[modelParameters], Keys[measurementParameters]],
    ! SameQ[modelParameters[#], measurementParameters[#]] &];
  If[conflictingParameters =!= {}, Return[Failure["ConflictingCalculationParameters", <|
    "Keys" -> conflictingParameters|>]]];
  <|
    "RealizationGroups" -> realizationGroups,
    "RealizationCount" -> realizationCount,
    "CutContributions" -> cutContributions,
    "CutKernels" -> cutKernels,
    "CutMeasureData" -> cutMeasureData,
    "SourceMomentumFactor" -> sourceMomentumFactor,
    "MeasurementExpression" -> measurementExpression,
    "ExpandedMeasurementExpression" -> expandedMeasurementExpression,
    "CutStateMeasurementAppliedQ" -> cutStateMeasurementAppliedQ,
    "MatrixElementReusableQ" -> matrixElementReusableQ,
    "MeasuredCutKernel" -> measuredCutKernel,
    "VirtualMeasureNormalization" -> virtualMeasureNormalization,
    "CutStateKinematicsFactor" -> cutStateKinematicsFactor,
    "Parameters" -> Join[modelParameters, measurementParameters],
    "KinematicRules" -> assemblyKinematicRules[problemData],
    "LightConeBasis" -> assemblyPhaseSpaceLightConeBasis[problemData],
    "OpenIndices" -> assemblyOpenIndices[problemData, cutData],
    "OpenDiracProjection" -> openDiracProjection,
    "PolarizationSums" -> Map[
      <|
        "ParticleID" -> #1["ParticleID"],
        "StateVariable" -> #1["StateVariable"],
        "StateDomain" -> #1["StateDomain"]
      |> &,
      Select[cutContributions, #1["ResolvedState"] &]
    ],
    "DiagramCombinatorialFactor" ->
      cutData["WeightFactors"]["DiagramCombinatorialFactor"],
    "CutOrbitMultiplicity" ->
      cutData["WeightFactors"]["CutOrbitMultiplicity"],
    "Dimension" -> dimension,
    "PerturbativeOrder" -> assemblyPerturbativeOrder[problemData],
    "EFTPower" -> Lookup[
      resolvedPowerCountingData[
        resolvedCalculationData[
          problemData["CalculationSpecification"]
        ]["PowerCounting"]
      ],
      "LeadingPower",
      Missing["NotSpecified"]
    ],
    "ContributionMetadata" -> assemblyContributionMetadata[
      cutData,
      problemData
    ],
    "ProblemID" -> problemID,
    "MeasurementID" -> measurementID,
    "CutGraphID" -> cutGraphID,
    "MomentumRoutingID" -> routingID
  |>
];

assemblyBareIntegrandAssemblyContextQ[
  BareIntegrandAssemblyContext[data_Association]
] := Module[{required, problem, cutGraph, routing, shared, groups, count},
  required = {"Problem", "CutGraph", "Routing", "Shared"};
  If[
    ! ContainsAll[Keys[data], required],
    False,
    problem = data["Problem"];
    cutGraph = data["CutGraph"];
    routing = data["Routing"];
    shared = data["Shared"];
    If[
      ! MatchQ[problem, _[_, _Association]] ||
        ! assemblyCompiledProblemDataQ[problem[[2]]] ||
        ! MatchQ[cutGraph, CutGraphIR[_, _Association]] ||
        ! MatchQ[routing, MomentumRoutingIR[_, _Association]] ||
        ! AssociationQ[shared] ||
        ! ContainsAll[
          Keys[shared],
          {"RealizationGroups", "RealizationCount", "CliffordBackend", "ProblemID", "CutGraphID",
           "MomentumRoutingID"}
        ],
      False,
      groups = shared["RealizationGroups"];
      count = shared["RealizationCount"];
      (shared["CliffordBackend"] === None ||
        ! FailureQ[formBackendValidation[shared["CliffordBackend"]]]) &&
        ListQ[groups] && AllTrue[groups, assemblyChoiceGroupQ] &&
        IntegerQ[count] && count >= 1 &&
        SameQ[count, assemblyChoiceCount[groups]] &&
        SameQ[shared["ProblemID"], problem[[1]]] &&
        SameQ[shared["CutGraphID"], cutGraph[[1]]] &&
        SameQ[shared["MomentumRoutingID"], routing[[1]]]
    ]
  ]
];

assemblyBareIntegrandAssemblyContextQ[_] := False;

Options[PrepareBareIntegrandAssembly] = {"CliffordBackend" -> None};
PrepareBareIntegrandAssembly[
  problem : _[_, problemData_Association],
  cutGraph : CutGraphIR[_, _Association],
  routing : MomentumRoutingIR[_, _Association],
  measurement : CompiledMeasurementIR[_, _Association],
  compiledKinematics : CompiledCutStateKinematicsIR[_Association],
  OptionsPattern[]
] /; assemblyCompiledProblemDataQ[problemData] := Module[
  {shared, context, backend = OptionValue["CliffordBackend"], validation},
  If[backend =!= None,
    validation = formBackendValidation[backend];
    If[FailureQ[validation], Return[validation, Module]]];
  shared = assemblySharedBareIntegrandData[
    problem,
    cutGraph,
    routing,
    measurement,
    compiledKinematics
  ];
  If[
    FailureQ[shared],
    shared,
    AssociateTo[shared, "CliffordBackend" -> backend];
    context = BareIntegrandAssemblyContext[<|
      "Problem" -> problem,
      "CutGraph" -> cutGraph,
      "Routing" -> routing,
      "Shared" -> shared
    |>];
    If[
      assemblyBareIntegrandAssemblyContextQ[context],
      context,
      Failure["InvalidPreparedBareIntegrandAssembly", <||>]
    ]
  ]
];

PrepareBareIntegrandAssembly[arguments___] := Failure[
  "InvalidPrepareBareIntegrandAssemblyInput",
  <|"Arguments" -> HoldForm[{arguments}]|>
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
    sourceContractionIndices,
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
    edgeMomentumMap,
    sourceMomentumMap,
    canonicalMeasurementExpression,
    integrationMomenta,
    canonicalMomentumRules,
    provenanceValidation,
    bare,
    validation,
    realizationKey
  },
  realizationKey = realization["Key"];
  sourceContraction = assemblySourceContraction[problemData, realization];
  If[FailureQ[sourceContraction], Return[sourceContraction]];
  sourceContractionIndices = algebraIndices[sourceContraction];
  statistics = ComputeStatisticsSign[
    problem,
    CutGraphIR[cutGraphID, cutData],
    realization
  ];
  If[FailureQ[statistics], Return[statistics]];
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
      shared["ExpandedMeasurementExpression"]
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
  edgeMomentumMap = canonicalScope[[1, 7]];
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
    expression,
    cutBasis,
    tLoopBasis,
    antiTLoopBasis
  ];
  provenanceValidation = assemblyValidateRealizationSelection[<|
    "RealizationKey" -> realizationKey,
    "CutGraphID" -> cutGraphID,
    "ActualRuleProvenance" -> realization["ActualRuleProvenance"],
    "SelectedSlotData" -> (realization["SelectedSlotData"] /. canonicalMomentumRules)
  |>];
  If[FailureQ[provenanceValidation], Return[provenanceValidation]];
  bare = BareIntegrandIR[
    assemblyBareIntegrandID[baseID, realizationKey],
    <|
      "Expression" -> expression,
      "IntegrationDomainExpression" -> integrationDomainExpression,
      "CutStateMeasurementAppliedQ" ->
        TrueQ[shared["CutStateMeasurementAppliedQ"]],
      "IntegrationMomenta" -> integrationMomenta,
      "Dimension" -> shared["Dimension"],
      "KinematicRules" -> shared["KinematicRules"],
      "LightConeBasis" -> shared["LightConeBasis"],
      "Parameters" -> shared["Parameters"],
      "PerturbativeOrder" -> shared["PerturbativeOrder"],
      "EFTPower" -> shared["EFTPower"],
      "GraphVertexEFTPowers" -> Map[
        <|"VertexID" -> #[[1]], "EFTPower" -> #[[2]]["EFTPower"]|> &,
        assemblyForwardData[cutData["ForwardGraph"]]["Vertices"]
      ],
      "ContributionMetadata" -> shared["ContributionMetadata"],
      "GraphWeight" -> weight,
      "WeightFactors" -> <|
        "DiagramCombinatorialFactor" -> shared["DiagramCombinatorialFactor"],
        "CutOrbitMultiplicity" -> shared["CutOrbitMultiplicity"],
        "StatisticsSign" -> statistics
      |>,
      "CutMeasureData" -> canonicalCutMeasureData,
      "CutParticles" -> canonicalCutParticles,
      "MeasurementExpression" -> canonicalMeasurementExpression,
      "CutMomentumBasis" -> cutBasis,
      "TLoopMomentumBasis" -> tLoopBasis,
      "AntiTLoopMomentumBasis" -> antiTLoopBasis,
      "EdgeMomentumMap" -> edgeMomentumMap,
      "SourceMomentumMap" -> sourceMomentumMap,
      "OpenIndices" -> Complement[shared["OpenIndices"], sourceContractionIndices],
      "OpenDiracProjection" -> shared["OpenDiracProjection"],
      "PolarizationSums" -> shared["PolarizationSums"],
      "ProblemID" -> problemID,
      "MeasurementID" -> shared["MeasurementID"],
      "ForwardGraphID" -> cutGraphID[[1]],
      "CutGraphID" -> cutGraphID,
      "GraphPerturbativeOrder" -> assemblyForwardData[
        cutData["ForwardGraph"]
      ]["PerturbativeOrder"],
      "MomentumRoutingID" -> routingID,
      "CanonicalCutContent" -> cutData["CanonicalContent"],
      "RealizationKey" -> realizationKey
    |>
  ];
  validation = ValidateBareIntegrandIR[bare];
  If[FailureQ[validation],
    Failure[
      "BareIntegrandValidationFailed",
      <|"RealizationKey" -> realizationKey, "Cause" -> validation|>
    ],
    bare
  ]
];

assemblyValidateBareIntegrandCoverage[
  contextData_Association,
  bareIntegrands_List
] := Module[
  {actualKeys, ids, shared, groups, expectedCount, cutGraphID, keysMatch},
  shared = contextData["Shared"];
  groups = shared["RealizationGroups"];
  expectedCount = shared["RealizationCount"];
  cutGraphID = contextData["CutGraph"][[1]];
  actualKeys = Cases[
    bareIntegrands,
    BareIntegrandIR[_, data_Association] :> Lookup[
      data,
      "RealizationKey",
      Missing["NotSpecified"]
    ]
  ];
  ids = Cases[bareIntegrands, BareIntegrandIR[id_, _Association] :> id];
  (* Check the actual choice identity at each position without constructing
     or retaining a second list of full realization records. *)
  keysMatch = Length[actualKeys] === expectedCount && AllTrue[
    Range[expectedCount],
    SameQ[actualKeys[[#]], assemblyRealizationKey[
      cutGraphID, assemblyChoiceCombinationAt[groups, #]
    ]] &
  ];
  If[
    Length[bareIntegrands] =!= expectedCount ||
      Length[actualKeys] =!= expectedCount ||
      MemberQ[actualKeys, _Missing] ||
      ! keysMatch ||
      ! DuplicateFreeQ[actualKeys] ||
      ! DuplicateFreeQ[ids],
    Return[Failure[
      "BareIntegrandRealizationCoverageFailed",
      <|
        "ExpectedRealizationCount" -> expectedCount,
        "ActualRealizationKeys" -> actualKeys,
        "BareIntegrandIDs" -> ids
      |>
    ]]
  ];
  bareIntegrands
];


BareIntegrandRealizationCount[BareIntegrandAssemblyContext[data_Association]] := Module[
  {shared=Lookup[data,"Shared",None],count},
  If[!AssociationQ[shared],Return[Failure["InvalidBareIntegrandAssemblyContext",<||>]]];
  count=Lookup[shared,"RealizationCount",None];
  If[IntegerQ[count] && count>=1,count,Failure["InvalidBareIntegrandRealizationCount",<||>]]
];

BareIntegrandRealizationCount[arguments___] := Failure[
  "InvalidBareIntegrandRealizationCountInput",
  <|"Arguments" -> HoldForm[{arguments}]|>
];

assemblyBareIntegrandAt[integrandID_, data_Association, realizationIndex_Integer] :=
 Module[{realization},
  realization = assemblyRealizationAt[
    data["CutGraph"][[1]], data["Shared"]["RealizationGroups"], realizationIndex
  ];
  If[FailureQ[realization], realization,
    assemblyBareIntegrandForRealization[
      integrandID, data["Problem"], data["CutGraph"], data["Routing"],
      data["Shared"], realization
    ]
  ]
];

AssembleBareIntegrandRealization[
  integrandID_,
  context : BareIntegrandAssemblyContext[data_Association],
  realizationIndex_Integer
] := Module[{},
  If[
    ! assemblyBareIntegrandAssemblyContextQ[context],
    Failure[
      "InvalidBareIntegrandAssemblyContext",
      <|"Context" -> HoldForm[context]|>
    ],
    assemblyBareIntegrandAt[integrandID, data, realizationIndex]
  ]
];

AssembleBareIntegrandRealization[arguments___] := Failure[
  "InvalidBareIntegrandRealizationInput",
  <|"Arguments" -> HoldForm[{arguments}]|>
];
Options[AssembleBareIntegrand] = Join[
  Options[PrepareBareIntegrandAssembly],
  {"ParallelWorkers" -> 1}
];
AssembleBareIntegrand[
  integrandID_,
  problem : _[_, problemData_Association],
  cutGraph : CutGraphIR[_, _Association],
  routing : MomentumRoutingIR[_, _Association],
  measurement : CompiledMeasurementIR[_, _Association],
  compiledKinematics : CompiledCutStateKinematicsIR[_Association],
  OptionsPattern[]
] /; assemblyCompiledProblemDataQ[problemData] := Module[
  {
    context,
    count,
    bareIntegrands,
    failure,
    workers,
    worker
  },
  workers = executionWorkerCount[OptionValue["ParallelWorkers"]];
  If[FailureQ[workers], Return[workers, Module]];
  context = PrepareBareIntegrandAssembly[
    problem,
    cutGraph,
    routing,
    measurement,
    compiledKinematics,
    "CliffordBackend" -> OptionValue["CliffordBackend"]
  ];
  If[
    FailureQ[context],
    context,
    count = context[[1, "Shared", "RealizationCount"]];
    If[
      FailureQ[count],
      count,
      (* Only realization indices are sent after worker initialization. *)
      worker = With[{id = integrandID, contextData = context[[1]]},
        Function[index, assemblyBareIntegrandAt[id, contextData, index]]];
      bareIntegrands = executionMapBounded[Range[count], worker, workers];
      If[
        FailureQ[bareIntegrands],
        bareIntegrands,
        assemblyValidateBareIntegrandCoverage[context[[1]],bareIntegrands]
      ]
    ]
  ]
];
