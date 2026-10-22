(* EFT/Calculation-side projection into the backend-neutral QGRAF 4 contract.
   This file may understand compiled EFT structures.  Backends/QGRAF.wl must not. *)

ClearAll[
  qgrafProjectionProblemData,
  qgrafProjectionDatabaseData,
  qgrafProjectionSlotDescriptor,
  qgrafProjectionBulkTopologyKey,
  qgrafProjectionCompileBulkTopologyVertex,
  qgrafProjectionSourceVertices,
  qgrafProjectionSourceRole,
  qgrafProjectionSourceTopologyKey,
  qgrafProjectionCandidateSourceRuleIDs,
  qgrafProjectionCompileSourceTopologyVertex,
  qgrafProjectionCompileTopologyVertices,
  qgrafProjectionPropagatorKey,
  qgrafProjectionCompilePropagatorTopology,
  qgrafProjectionCompilePropagatorTopologies,
  qgrafProjectionMakeAliasTable,
  qgrafProjectionFieldRecord,
  qgrafProjectionFieldStatistics,
  qgrafProjectionCompileSourceStatistics,
  qgrafProjectionCompileSourceScaffolding,
  qgrafProjectionCompileExternalDeclarations,
  qgrafProjectionProjectSourcePropagators,
  qgrafProjectionProjectPropagator,
  qgrafProjectionProjectTopologyVertex,
  qgrafProjectionPropagatorAliasKey,
  qgrafProjectionTopologyLoopOrder,
  qgrafProjectionBuild,
  CompileQGRAF4Job
];

qgrafProjectionProblemData[
  (KeyValuePattern[{"CalculationID" -> _, "Declarations" -> data_Association}]?(RecordQ["Calculation"]))
] := data;

qgrafProjectionDatabaseData[
  (KeyValuePattern[{"ModelID" -> _, "Rules" -> data_Association}]?(RecordQ["Rules"]))
] := data;

qgrafProjectionSlotDescriptor[slot_Association] := {
  slot["Field"],
  slot["Orientation"]
};

qgrafProjectionBulkTopologyKey[
  (KeyValuePattern[{"RuleID" -> _, "Interaction" -> data_Association}]?(RecordQ["BulkVertexRule"]))
] := <|"TopologyFields" -> SortBy[
    qgrafProjectionSlotDescriptor /@ data["Slots"],
    graphIRStableKey
  ], "PerturbativeOrder" -> KeySort[data["PerturbativeOrder"]], "EFTPower" -> data["EFTPower"], "TopologyRole" -> data["TopologyRole"]|>;

qgrafProjectionCompileBulkTopologyVertex[
  key_?(RecordQ["TopologyVertexKey"]),
  rules_List
] := <|"VertexID" -> {"Bulk", key}, "VertexTopology" -> <|
    "TopologyKey" -> key,
    "Fields" -> ObjectPart[key, 1],
    "PerturbativeOrder" -> ObjectPart[key, 2],
    "EFTPower" -> ObjectPart[key, 3],
    "Role" -> "Bulk",
    "MemberRuleIDs" -> (ObjectPart[#, 1] & /@ rules),
    "SourceVertexIDs" -> {}
  |>|>;

qgrafProjectionSourceVertices[
  (KeyValuePattern[{"CatalogID" -> _, "Vertices" -> data_Association}]?(RecordQ["SourceVertices"]))
] := Join[
  data["TSourceVertices"],
  data["AntiTSourceVertices"]
];

qgrafProjectionSourceRole["T"] := {"Source", "T"};
qgrafProjectionSourceRole["AntiT"] := {"Source", "AntiT"};

qgrafProjectionSourceTopologyKey[
  (KeyValuePattern[{"VertexID" -> _, "SourceVertex" -> data_Association}]?(RecordQ["SourceVertex"]))
] := <|"TopologyFields" -> data["TopologyFields"], "PerturbativeOrder" -> KeySort[data["PerturbativeOrder"]], "EFTPower" -> data["EFTPower"], "TopologyRole" -> qgrafProjectionSourceRole[data["Branch"]]|>;

qgrafProjectionCandidateSourceRuleIDs[
  (KeyValuePattern[{"VertexID" -> _, "SourceVertex" -> data_Association}]?(RecordQ["SourceVertex"]))
] := SortBy[
  DeleteDuplicates@Flatten[
    data["KernelTerms"] /. (KeyValuePattern[{"TermID" -> _, "Kernel" -> term_Association}]?(RecordQ["SourceKernelTerm"])) :>
      term["RuleIDs"],
    1
  ],
  graphIRStableKey
];

qgrafProjectionCompileSourceTopologyVertex[
  key_?(RecordQ["TopologyVertexKey"]),
  vertices_List
] := Module[{firstData},
  firstData = ObjectPart[vertices, 1, 2];
  <|"VertexID" -> {"Source", key}, "VertexTopology" -> <|
      "TopologyKey" -> key,
      "Fields" -> ObjectPart[key, 1],
      "PerturbativeOrder" -> ObjectPart[key, 2],
      "EFTPower" -> ObjectPart[key, 3],
      "Role" -> qgrafProjectionSourceRole[firstData["Branch"]],
      "MemberRuleIDs" -> SortBy[
        DeleteDuplicates@Flatten[
          qgrafProjectionCandidateSourceRuleIDs /@ vertices,
          1
        ],
        graphIRStableKey
      ],
      "SourceVertexIDs" -> (ObjectPart[#, 1] & /@ vertices)
    |>|>
];

qgrafProjectionCompileTopologyVertices[
  problem_?(RecordQ["Calculation"])
] := Module[
  {
    problemData,
    bulkRules,
    sourceVertices,
    bulkGroups,
    sourceGroups
  },
  problemData = qgrafProjectionProblemData[problem];
  (* Keep the finite model intact. The generated vsum constraints select the
     requested total order; pre-pruning all positive-order vertices can make
     QGRAF's zero-weight model enumeration empty even at Born level. *)
  bulkRules = bulkVertexRuleRecords[problemData["RuleDatabase"]];
  sourceVertices = qgrafProjectionSourceVertices[
    problemData["SourceVertexCatalog"]
  ];
  bulkGroups = GroupBy[bulkRules, qgrafProjectionBulkTopologyKey];
  sourceGroups = GroupBy[sourceVertices, qgrafProjectionSourceTopologyKey];
  SortBy[
    Join[
      KeyValueMap[qgrafProjectionCompileBulkTopologyVertex, bulkGroups],
      KeyValueMap[qgrafProjectionCompileSourceTopologyVertex, sourceGroups]
    ],
    graphIRStableKey[ObjectPart[#, 1]] &
  ]
];

qgrafProjectionPropagatorKey[
  (KeyValuePattern[{"RuleID" -> _, "Propagator" -> data_Association}]?(RecordQ["BulkPropagatorRule"]))
] := SortBy[
  qgrafProjectionSlotDescriptor /@ data["Slots"],
  graphIRStableKey
];

qgrafProjectionCompilePropagatorTopology[
  fields_List,
  rules_List
] := <|"PropagatorID" -> {"Propagator", fields}, "PropagatorTopology" -> <|
    "Fields" -> fields,
    "MemberRuleIDs" -> (ObjectPart[#, 1] & /@ rules)
  |>|>;

qgrafProjectionCompilePropagatorTopologies[
  problem_?(RecordQ["Calculation"])
] := Module[{rules, groups},
  rules = bulkPropagatorRuleRecords[
    qgrafProjectionProblemData[problem]["RuleDatabase"]
  ];
  groups = GroupBy[
    rules,
    qgrafProjectionPropagatorKey
  ];
  SortBy[
    KeyValueMap[qgrafProjectionCompilePropagatorTopology, groups],
    graphIRStableKey[ObjectPart[#, 1]] &
  ]
];

qgrafProjectionMakeAliasTable[ids_List, prefix_String] := Module[
  {orderedIDs, aliases},
  orderedIDs = SortBy[DeleteDuplicates[ids], graphIRStableKey];
  aliases = MapIndexed[prefix <> ToString[FirstArgument[#2]] &, orderedIDs];
  AssociationThread[orderedIDs, aliases]
];

qgrafProjectionFieldRecord[
  fields_List,
  fieldID_
] := FirstArgument@Cases[
  fields,
  field : (KeyValuePattern[{"FieldID" -> fieldID, "Definition" -> _Association}]?(RecordQ["Field"])) :> field
];

qgrafProjectionFieldStatistics[
  (KeyValuePattern[{"FieldID" -> _, "Definition" -> data_Association}]?(RecordQ["Field"]))
] := data["Statistics"]["QGRAFSign"];

qgrafProjectionCompileSourceStatistics[
  topologyVertices_List,
  fields_List
] := Module[{sourceFields, fieldSigns},
  sourceFields = FirstArgument@Cases[
    topologyVertices,
    (KeyValuePattern[{"VertexID" -> _, "VertexTopology" -> data_Association}]?(RecordQ["CompiledTopologyVertex"])) /;
      data["Role"] === {"Source", "T"} :> data["Fields"]
  ];
  fieldSigns = Map[
    qgrafProjectionFieldStatistics[
      qgrafProjectionFieldRecord[fields, ObjectPart[#, 1]]
    ] &,
    sourceFields
  ];
  If[OddQ[Count[fieldSigns, "-"]], "-", "+"]
];

qgrafProjectionCompileSourceScaffolding[] := <|
  "T" -> <|
    "SourceAlias" -> "jt",
    "AuxiliaryAlias" -> "at",
    "BridgeAlias" -> "xb"
  |>,
  "AntiT" -> <|
    "SourceAlias" -> "ja",
    "AuxiliaryAlias" -> "aa",
    "BridgeAlias" -> "xb"
  |>
|>;

qgrafProjectionCompileExternalDeclarations[
  sourceScaffolding_Association
] := <|
  "In" -> {
    <|
      "QGRAFProcessFieldAlias" -> sourceScaffolding["T"]["SourceAlias"],
      "MomentumLabel" -> "q"
    |>,
    <|
      "QGRAFProcessFieldAlias" -> sourceScaffolding["T"]["AuxiliaryAlias"],
      "MomentumLabel" -> "qaux"
    |>
  },
  "Out" -> {
    <|
      "QGRAFProcessFieldAlias" -> sourceScaffolding["T"]["SourceAlias"],
      "MomentumLabel" -> "qo"
    |>,
    <|
      "QGRAFProcessFieldAlias" -> sourceScaffolding["T"]["AuxiliaryAlias"],
      "MomentumLabel" -> "qauxo"
    |>
  }
|>;

qgrafProjectionProjectSourcePropagators[
  sourceScaffolding_Association,
  sourceStatistics_
] := {
  <|
    "FieldAliases" -> {
      sourceScaffolding["T"]["SourceAlias"],
      sourceScaffolding["AntiT"]["SourceAlias"]
    },
    "Statistics" -> sourceStatistics,
    "Properties" -> {"external"}
  |>,
  <|
    "FieldAliases" -> {
      sourceScaffolding["T"]["AuxiliaryAlias"],
      sourceScaffolding["AntiT"]["AuxiliaryAlias"]
    },
    "Statistics" -> "+",
    "Properties" -> {"external"}
  |>,
  (* A distinguished nonphysical edge connects the two labelled insertions.
     Removing it is a bijection onto physical graphs whose every component
     contains an insertion. Its unique endpoints preserve automorphism groups.
     It carries no physical propagator, coupling, cut or integration measure. *)
  <|
    "FieldAliases" -> Lookup[Values[sourceScaffolding], "BridgeAlias"],
    "Statistics" -> "+", "Properties" -> {}
  |>
};

qgrafProjectionProjectPropagator[
  (KeyValuePattern[{"PropagatorID" -> _, "PropagatorTopology" -> data_Association}]?(RecordQ["CompiledPropagatorTopology"])),
  fieldAliases_Association,
  fields_List
] := Module[{fieldIDs},
  fieldIDs = ObjectPart[data["Fields"], All, 1];
  <|
    "FieldAliases" -> (fieldAliases[#] & /@ fieldIDs),
    "Statistics" -> qgrafProjectionFieldStatistics[
      qgrafProjectionFieldRecord[fields, FirstArgument[fieldIDs]]
    ],
    "Properties" -> {}
  |>
];

qgrafProjectionProjectTopologyVertex[
  (KeyValuePattern[{"VertexID" -> vertexID_, "VertexTopology" -> data_Association}]?(RecordQ["CompiledTopologyVertex"])),
  fieldAliases_Association,
  vertexAliases_Association,
  perturbativeOrderAliases_Association,
  perturbativeOrderNames_List,
  sourceScaffolding_Association
] := Module[
  {
    physicalFieldAliases,
    scaffoldAliases,
    vertexAlias,
    propertyAssignments
  },
  physicalFieldAliases = fieldAliases[#] & /@
    ObjectPart[data["Fields"], All, 1];
  scaffoldAliases = Replace[
    data["Role"],
    {
      "Bulk" :> {},
      {"Source", branch_} :> {
        sourceScaffolding[branch]["SourceAlias"],
        sourceScaffolding[branch]["AuxiliaryAlias"],
        sourceScaffolding[branch]["BridgeAlias"]
      }
    }
  ];
  vertexAlias = vertexAliases[vertexID];
  propertyAssignments = Join[
    {{"v", vertexAlias}},
    Map[
      {
        perturbativeOrderAliases[#],
        ToString[data["PerturbativeOrder"][#]]
      } &,
      perturbativeOrderNames
    ]
  ];
  <|
    "FieldAliases" -> Join[scaffoldAliases, physicalFieldAliases],
    "PropertyAssignments" -> propertyAssignments
  |>
];

qgrafProjectionPropagatorAliasKey[aliases_List] :=
  graphIRStableKey[Sort[aliases]];

(* Determine the augmented graph loop count from a verified valence/coupling
   identity, not from a process name, a Born multiplicity guess, or a requested
   loop label. For bulk vertices the weight is degree-2; for an insertion it is
   the physical degree. With two external labelled insertions and one unique
   auxiliary bridge the handshake lemma gives L_aug = sum(weights)/2.
   The current single-job interface rejects models where the coupling budget
   does not determine a unique integer topology loop count. *)
qgrafProjectionTopologyLoopOrder[vertices_List, names_List, budget_Association] := Module[
  {matrix, rhs, solution, target, null, order, rows},
  rows = Map[Function[vertex, Module[{data = ObjectPart[vertex, 2], role, source},
    role = data["Role"];
    source = Switch[role, "Bulk", {0, 0}, {"Source", "T"}, {1, 0},
      {"Source", "AntiT"}, {0, 1}];
    {Join[Lookup[data["PerturbativeOrder"], names], source],
     Length[data["Fields"]] - If[role === "Bulk", 2, 0]}
  ]], vertices];
  matrix = FirstArgument /@ rows; rhs = Last /@ rows;
  target = Join[Lookup[budget, names], {1, 1}];
  solution = Quiet[Check[LinearSolve[matrix, rhs], $Failed]];
  If[! ListQ[solution],
    Return[Failure["ValenceCouplingLoopOrderUnresolved", <|"Matrix" -> matrix, "Valences" -> rhs|>]]];
  null = NullSpace[matrix];
  If[! AllTrue[null, target.# === 0 &],
    Return[Failure["AmbiguousTopologyLoopOrder", <|"Target" -> target, "NullSpace" -> null|>]]];
  order = target.solution/2;
  If[! IntegerQ[order] || order < 0,
    Return[Failure["InvalidAugmentedTopologyLoopOrder", <|"LoopOrder" -> order|>]]];
  order
];

qgrafProjectionBuild[
  problem_?(RecordQ["Calculation"])
] := Module[
  {
    problemData,
    databaseData,
    fields,
    topologyVertices,
    topologyLoopOrder,
    auxiliaryPropagators,
    propagatorTopologies,
    perturbativeOrderNames,
    targetPerturbativeOrder,
    fieldIDs,
    vertexIDs,
    fieldAliases,
    vertexAliases,
    perturbativeOrderAliases,
    sourceStatistics,
    sourceScaffolding,
    externalDeclarations,
    qgrafPhysicalPropagators,
    qgrafPropagators,
    qgrafVertices,
    vertexAliasToRecord,
    propagatorAliasPairToRecord
  },
  problemData = qgrafProjectionProblemData[problem];
  databaseData = qgrafProjectionDatabaseData[problemData["RuleDatabase"]];
  fields = databaseData["Fields"];
  topologyVertices = qgrafProjectionCompileTopologyVertices[problem];
  propagatorTopologies = qgrafProjectionCompilePropagatorTopologies[problem];
  perturbativeOrderNames = databaseData["PerturbativeOrderNames"];
  targetPerturbativeOrder =
    ObjectPart[problemData["CalculationSpecification"], 2]["PerturbativeOrder"];
  topologyLoopOrder = qgrafProjectionTopologyLoopOrder[
    topologyVertices, perturbativeOrderNames, targetPerturbativeOrder];
  If[FailureQ[topologyLoopOrder], Return[topologyLoopOrder]];
  fieldIDs = DeleteDuplicates@Join[
    Flatten[(ObjectPart[ObjectPart[#, 2]["Fields"], All, 1]) & /@ propagatorTopologies],
    Flatten[(ObjectPart[ObjectPart[#, 2]["Fields"], All, 1]) & /@ topologyVertices]
  ];
  vertexIDs = ObjectPart[topologyVertices, All, 1];
  fieldAliases = qgrafProjectionMakeAliasTable[fieldIDs, "f"];
  vertexAliases = qgrafProjectionMakeAliasTable[vertexIDs, "v"];
  perturbativeOrderAliases =
    qgrafProjectionMakeAliasTable[perturbativeOrderNames, "o"];
  sourceStatistics = qgrafProjectionCompileSourceStatistics[
    topologyVertices,
    fields
  ];
  sourceScaffolding = qgrafProjectionCompileSourceScaffolding[];
  externalDeclarations = qgrafProjectionCompileExternalDeclarations[
    sourceScaffolding
  ];
  qgrafPhysicalPropagators = qgrafProjectionProjectPropagator[
      #,
      fieldAliases,
      fields
    ] & /@ propagatorTopologies;
  qgrafPropagators = Join[
    qgrafProjectionProjectSourcePropagators[
      sourceScaffolding,
      sourceStatistics
    ],
    qgrafPhysicalPropagators
  ];
  qgrafVertices = qgrafProjectionProjectTopologyVertex[
      #,
      fieldAliases,
      vertexAliases,
      perturbativeOrderAliases,
      perturbativeOrderNames,
      sourceScaffolding
    ] & /@ topologyVertices;
  auxiliaryPropagators = {<|
    "FieldAliases" -> Lookup[Values[sourceScaffolding], "BridgeAlias"]
  |>};
  vertexAliasToRecord = Association@Map[
    Function[
      vertex,
      vertexAliases[ObjectPart[vertex, 1]] ->
        <|"ID" -> ObjectPart[vertex, 1], "Data" -> ObjectPart[vertex, 2]|>
    ],
    topologyVertices
  ];
  propagatorAliasPairToRecord = Association@MapThread[
    Function[
      {projected, topology},
      qgrafProjectionPropagatorAliasKey[projected["FieldAliases"]] ->
        <|"ID" -> ObjectPart[topology, 1], "Data" -> ObjectPart[topology, 2]|>
    ],
    {qgrafPhysicalPropagators, propagatorTopologies}
  ];
  <|
    "QGRAFPropagators" -> qgrafPropagators,
    "QGRAFVertices" -> qgrafVertices,
    "ExternalDeclarations" -> externalDeclarations,
    "PerturbativeOrderAliases" -> perturbativeOrderAliases,
    "PerturbativeOrderNames" -> perturbativeOrderNames,
    "TargetPerturbativeOrder" -> targetPerturbativeOrder,
    "LoopOrder" -> topologyLoopOrder,
    "ReverseProjection" -> <|
      "StableFieldAliases" -> AssociationThread[
        Values[fieldAliases],
        Keys[fieldAliases]
      ],
      "AuxiliaryPropagators" -> auxiliaryPropagators,
      "VertexAliasToRecord" -> vertexAliasToRecord,
      "PropagatorAliasPairToRecord" -> propagatorAliasPairToRecord
    |>
  |>
];

CompileQGRAF4Job[
  workID_,
  problem_?(RecordQ["Calculation"]),
  backend_Association
] := Module[{projection = qgrafProjectionBuild[problem]},
  If[FailureQ[projection], projection, qgraf4BuildJob[workID, projection, backend]]
];
