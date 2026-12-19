(* Projection of compiled EFT structures into the EFT-independent QGRAF 4 job
   of Backends/QGRAF.wl. This file may understand compiled EFT structures;
   Backends/QGRAF.wl must not. *)

ClearAll[
  qgrafProjectionProblemData,
  qgrafProjectionDatabaseData,
  qgrafProjectionSlotDescriptor,
  qgrafProjectionBulkTopologyKey,
  qgrafProjectionCompileBulkVertex,
  qgrafProjectionSourceVertices,
  qgrafProjectionSourceRole,
  qgrafProjectionSourceTopologyKey,
  qgrafProjectionSourceVertexRuleIDs,
  qgrafProjectionCompileSourceVertex,
  qgrafProjectionCompileVertices,
  qgrafProjectionPropagatorKey,
  qgrafProjectionCompilePropagator,
  qgrafProjectionCompilePropagators,
  qgrafProjectionMakeAliasTable,
  qgrafProjectionFieldRecord,
  qgrafProjectionFieldQGRAFSign,
  qgrafProjectionSourceQGRAFSign,
  qgrafProjectionCompileSourceScaffolding,
  qgrafProjectionCompileExternalDeclarations,
  qgrafProjectionProjectSourcePropagators,
  qgrafProjectionProjectPropagator,
  qgrafProjectionProjectVertex,
  qgrafProjectionAugmentedLoopNumber,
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
  ], "PerturbativeOrder" -> KeySort[data["PerturbativeOrder"]], "EFTPower" -> data["EFTPower"], "Role" -> "Bulk"|>;

qgrafProjectionCompileBulkVertex[
  key_?(RecordQ["TopologyVertexKey"]),
  rules_List
] := <|"VertexID" -> {"Bulk", key}, "CompiledVertex" -> <|
    "TopologyKey" -> key,
    "Fields" -> ObjectPart[key, 1],
    "PerturbativeOrder" -> ObjectPart[key, 2],
    "EFTPower" -> ObjectPart[key, 3],
    "Role" -> ObjectPart[key, 4],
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
] := <|"TopologyFields" -> data["TopologyFields"], "PerturbativeOrder" -> KeySort[data["PerturbativeOrder"]], "EFTPower" -> data["EFTPower"], "Role" -> qgrafProjectionSourceRole[data["Branch"]]|>;

qgrafProjectionSourceVertexRuleIDs[
  (KeyValuePattern[{"VertexID" -> _, "SourceVertex" -> data_Association}]?(RecordQ["SourceVertex"]))
] := SortBy[
  DeleteDuplicates@Flatten[
    data["KernelTerms"] /. (KeyValuePattern[{"TermID" -> _, "Term" -> term_Association}]?(RecordQ["SourceKernelTerm"])) :>
      term["RuleIDs"],
    1
  ],
  graphIRStableKey
];

qgrafProjectionCompileSourceVertex[
  key_?(RecordQ["TopologyVertexKey"]),
  vertices_List
] := <|"VertexID" -> {"Source", key}, "CompiledVertex" -> <|
    "TopologyKey" -> key,
    "Fields" -> ObjectPart[key, 1],
    "PerturbativeOrder" -> ObjectPart[key, 2],
    "EFTPower" -> ObjectPart[key, 3],
    "Role" -> ObjectPart[key, 4],
    "MemberRuleIDs" -> SortBy[
      DeleteDuplicates@Flatten[
        qgrafProjectionSourceVertexRuleIDs /@ vertices,
        1
      ],
      graphIRStableKey
    ],
    "SourceVertexIDs" -> (ObjectPart[#, 1] & /@ vertices)
  |>|>;

qgrafProjectionCompileVertices[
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
  (* All bulk vertex rules enter the model; the vsum constraints select the
     requested perturbative order. *)
  bulkRules = bulkVertexRuleRecords[problemData["RuleDatabase"]];
  sourceVertices = qgrafProjectionSourceVertices[
    problemData["SourceVertexCatalog"]
  ];
  bulkGroups = GroupBy[bulkRules, qgrafProjectionBulkTopologyKey];
  sourceGroups = GroupBy[sourceVertices, qgrafProjectionSourceTopologyKey];
  SortBy[
    Join[
      KeyValueMap[qgrafProjectionCompileBulkVertex, bulkGroups],
      KeyValueMap[qgrafProjectionCompileSourceVertex, sourceGroups]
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

qgrafProjectionCompilePropagator[
  fields_List,
  rules_List
] := <|"PropagatorID" -> {"Propagator", fields}, "CompiledPropagator" -> <|
    "Fields" -> fields,
    "MemberRuleIDs" -> (ObjectPart[#, 1] & /@ rules)
  |>|>;

qgrafProjectionCompilePropagators[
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
    KeyValueMap[qgrafProjectionCompilePropagator, groups],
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

qgrafProjectionFieldQGRAFSign[
  (KeyValuePattern[{"FieldID" -> _, "Definition" -> data_Association}]?(RecordQ["Field"]))
] := data["Statistics"]["QGRAFSign"];

qgrafProjectionSourceQGRAFSign[
  compiledVertices_List,
  fields_List
] := Module[{sourceFields, fieldSigns},
  sourceFields = FirstArgument@Cases[
    compiledVertices,
    (KeyValuePattern[{"VertexID" -> _, "CompiledVertex" -> data_Association}]?(RecordQ["CompiledVertex"])) /;
      data["Role"] === {"Source", "T"} :> data["Fields"]
  ];
  fieldSigns = Map[
    qgrafProjectionFieldQGRAFSign[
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
    "SourceLinkAlias" -> "xb"
  |>,
  "AntiT" -> <|
    "SourceAlias" -> "ja",
    "AuxiliaryAlias" -> "aa",
    "SourceLinkAlias" -> "xb"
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
  sourceSign_
] := {
  <|
    "FieldAliases" -> {
      sourceScaffolding["T"]["SourceAlias"],
      sourceScaffolding["AntiT"]["SourceAlias"]
    },
    "Sign" -> sourceSign,
    "Properties" -> {"external"}
  |>,
  <|
    "FieldAliases" -> {
      sourceScaffolding["T"]["AuxiliaryAlias"],
      sourceScaffolding["AntiT"]["AuxiliaryAlias"]
    },
    "Sign" -> "+",
    "Properties" -> {"external"}
  |>,
  (* The source link, a distinguished nonphysical edge, connects the two labelled
     source vertices. Removing it is a bijection onto physical graphs whose
     every component contains a source vertex. Its unique endpoints preserve
     automorphism groups. It carries no physical propagator, coupling, cut or
     integration measure. *)
  <|
    "FieldAliases" -> Lookup[Values[sourceScaffolding], "SourceLinkAlias"],
    "Sign" -> "+", "Properties" -> {}
  |>
};

qgrafProjectionProjectPropagator[
  (KeyValuePattern[{"PropagatorID" -> _, "CompiledPropagator" -> data_Association}]?(RecordQ["CompiledPropagator"])),
  fieldAliases_Association,
  fields_List
] := Module[{fieldIDs},
  fieldIDs = ObjectPart[data["Fields"], All, 1];
  (* The expansion is about the vacuum, where one-point functions vanish: no
     physical propagator carries an identically zero momentum, so diagrams
     with a tadpole are not generated. The keyword marks physical propagators
     only; the source scaffolding and the auxiliary propagators of split
     vertices are not one-point insertions. *)
  <|
    "FieldAliases" -> (fieldAliases[#] & /@ fieldIDs),
    "Sign" -> qgrafProjectionFieldQGRAFSign[
      qgrafProjectionFieldRecord[fields, FirstArgument[fieldIDs]]
    ],
    "Properties" -> {"notadpole"}
  |>
];

qgrafProjectionProjectVertex[
  (KeyValuePattern[{"VertexID" -> vertexID_, "CompiledVertex" -> data_Association}]?(RecordQ["CompiledVertex"])),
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
        sourceScaffolding[branch]["SourceLinkAlias"]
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

(* Loop number of the augmented graph: the forward graph plus the source link, with
   the external legs on the two labelled source vertices. Weights: degree-2 for
   bulk vertices, the physical degree for source vertices; by the handshake
   lemma L_aug = sum(weights)/2. The weights must be one linear function of each
   vertex's perturbative orders and source-vertex indicators; evaluated on the
   target perturbative order it gives L_aug. Models where it is not unique, not
   an integer or negative are rejected. *)
qgrafProjectionAugmentedLoopNumber[vertices_List, names_List, targetPerturbativeOrder_Association] := Module[
  {matrix, weights, solution, couplingTarget, null, loopNumber, rows},
  rows = Map[Function[vertex, Module[{data = ObjectPart[vertex, 2], role, source},
    role = data["Role"];
    source = Switch[role, "Bulk", {0, 0}, {"Source", "T"}, {1, 0},
      {"Source", "AntiT"}, {0, 1}];
    {Join[Lookup[data["PerturbativeOrder"], names], source],
     Length[data["Fields"]] - If[role === "Bulk", 2, 0]}
  ]], vertices];
  matrix = FirstArgument /@ rows; weights = Last /@ rows;
  couplingTarget = Join[Lookup[targetPerturbativeOrder, names], {1, 1}];
  solution = Quiet[Check[LinearSolve[matrix, weights], $Failed]];
  If[! ListQ[solution],
    Return[Failure["AugmentedLoopNumberUnresolved", <|"Matrix" -> matrix, "Weights" -> weights|>]]];
  null = NullSpace[matrix];
  If[! AllTrue[null, couplingTarget.# === 0 &],
    Return[Failure["AmbiguousAugmentedLoopNumber", <|"CouplingTarget" -> couplingTarget, "NullSpace" -> null|>]]];
  loopNumber = couplingTarget.solution/2;
  If[! IntegerQ[loopNumber] || loopNumber < 0,
    Return[Failure["InvalidAugmentedLoopNumber", <|"AugmentedLoopNumber" -> loopNumber|>]]];
  loopNumber
];

qgrafProjectionBuild[
  problem_?(RecordQ["Calculation"])
] := Module[
  {
    problemData,
    databaseData,
    fields,
    compiledVertices,
    augmentedLoopNumber,
    sourceLinkPropagators,
    compiledPropagators,
    perturbativeOrderNames,
    targetPerturbativeOrder,
    fieldIDs,
    vertexIDs,
    fieldAliases,
    vertexAliases,
    perturbativeOrderAliases,
    sourceSign,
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
  compiledVertices = qgrafProjectionCompileVertices[problem];
  compiledPropagators = qgrafProjectionCompilePropagators[problem];
  perturbativeOrderNames = databaseData["PerturbativeOrderNames"];
  targetPerturbativeOrder =
    ObjectPart[problemData["CalculationSpecification"], 2]["PerturbativeOrder"];
  augmentedLoopNumber = qgrafProjectionAugmentedLoopNumber[
    compiledVertices, perturbativeOrderNames, targetPerturbativeOrder];
  If[FailureQ[augmentedLoopNumber], Return[augmentedLoopNumber]];
  fieldIDs = DeleteDuplicates@Join[
    Flatten[(ObjectPart[ObjectPart[#, 2]["Fields"], All, 1]) & /@ compiledPropagators],
    Flatten[(ObjectPart[ObjectPart[#, 2]["Fields"], All, 1]) & /@ compiledVertices]
  ];
  vertexIDs = ObjectPart[compiledVertices, All, 1];
  fieldAliases = qgrafProjectionMakeAliasTable[fieldIDs, "f"];
  vertexAliases = qgrafProjectionMakeAliasTable[vertexIDs, "v"];
  perturbativeOrderAliases =
    qgrafProjectionMakeAliasTable[perturbativeOrderNames, "o"];
  sourceSign = qgrafProjectionSourceQGRAFSign[
    compiledVertices,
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
    ] & /@ compiledPropagators;
  qgrafPropagators = Join[
    qgrafProjectionProjectSourcePropagators[
      sourceScaffolding,
      sourceSign
    ],
    qgrafPhysicalPropagators
  ];
  qgrafVertices = qgrafProjectionProjectVertex[
      #,
      fieldAliases,
      vertexAliases,
      perturbativeOrderAliases,
      perturbativeOrderNames,
      sourceScaffolding
    ] & /@ compiledVertices;
  sourceLinkPropagators = {<|
    "FieldAliases" -> Lookup[Values[sourceScaffolding], "SourceLinkAlias"]
  |>};
  vertexAliasToRecord = Association@Map[
    Function[
      vertex,
      vertexAliases[ObjectPart[vertex, 1]] ->
        <|"ID" -> ObjectPart[vertex, 1], "Data" -> ObjectPart[vertex, 2]|>
    ],
    compiledVertices
  ];
  propagatorAliasPairToRecord = Association@MapThread[
    Function[
      {projected, compiled},
      qgraf4PropagatorAliasKey[projected["FieldAliases"]] ->
        <|"ID" -> ObjectPart[compiled, 1], "Data" -> ObjectPart[compiled, 2]|>
    ],
    {qgrafPhysicalPropagators, compiledPropagators}
  ];
  <|
    "QGRAFPropagators" -> qgrafPropagators,
    "QGRAFVertices" -> qgrafVertices,
    "ExternalDeclarations" -> externalDeclarations,
    "PerturbativeOrderAliases" -> perturbativeOrderAliases,
    "PerturbativeOrderNames" -> perturbativeOrderNames,
    "TargetPerturbativeOrder" -> targetPerturbativeOrder,
    "AugmentedLoopNumber" -> augmentedLoopNumber,
    "ReverseProjection" -> <|
      "FieldAliasToField" -> AssociationThread[
        Values[fieldAliases],
        Keys[fieldAliases]
      ],
      "SourceLinkPropagators" -> sourceLinkPropagators,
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
