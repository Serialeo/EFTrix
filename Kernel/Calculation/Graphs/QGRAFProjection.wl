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
  qgrafProjectionTopologyLoopOrders,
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
  (* Keep the finite model intact. Incidence and grade bounds select candidate
     loop counts; exact vertex and propagator choices enforce the total order
     after the cut has selected the edge kernels. *)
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
        ToString[Lookup[data["PerturbativeOrder"],#,0]]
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

(* Candidate loop counts follow from incidence and all declared grades.
   A cut replaces its edge kernel and therefore contributes zero propagator
   grade. Field balance is a safe superset of the connected cut topologies;
   realization choices impose the exact budget after cuts are selected. *)
qgrafProjectionTopologyLoopOrders[vertices_List,propagators_List,cuts_List,
    names_List,budget_Association,power_] := Module[
  {vd=vertices[[All,2]],edges,vf,ef,vg,eg,vc,ec,variables,fields,roles,
   target,domain,loop,lower,upper,minimum,maximum,reachable,links},
  edges=DeleteDuplicates@Join[
    Map[Function[rule,With[{data=rule[[2]]},
      {Lookup[data["Slots"],"Field"],Append[Lookup[data["PerturbativeOrder"],names,0],data["EFTPower"]]}]],propagators],
    Map[{calculationCutRuleFieldPair[#],ConstantArray[0,Length[names]+1]}&,cuts]];
  (* Every physical component must reach a source insertion. Close over
     complete vertex incidences and both virtual and cut field pairs before
     relaxing the topology to field counts. *)
  reachable=Union@@(First/@#["Fields"]&/@Select[vd,MatchQ[#["Role"],{"Source",_}]&]);
  links=Join[First/@#["Fields"]&/@vd,If[edges==={},{},edges[[All,1]]]];
  reachable=FixedPoint[Function[current,Union[current,Flatten[Select[links,IntersectingQ[#,current]&],1]]],reachable];
  vd=Select[vd,MatchQ[#["Role"],{"Source",_}] || IntersectingQ[First/@#["Fields"],reachable]&];
  edges=Select[edges,IntersectingQ[First[#],reachable]&];
  vf=Map[First/@#["Fields"]&,vd];ef=If[edges==={},{},edges[[All,1]]];
  vg=Append[Lookup[#["PerturbativeOrder"],names,0],#["EFTPower"]]&/@vd;
  eg=If[edges==={},{},edges[[All,2]]];
  vc=Table[executionSymbol["vertexCount"],{Length[vd]}];
  ec=Table[executionSymbol["edgeCount"],{Length[edges]}];
  variables=Join[vc,ec];fields=Union[Flatten[vf,1],Flatten[ef,1]];roles=Lookup[vd,"Role"];
  target=Append[Lookup[budget,names,0],power];
  domain=And@@Flatten[{Thread[variables>=0],
    {Total[MapThread[If[#2==={"Source","T"},#1,0]&,{vc,roles}]]==1,
     Total[MapThread[If[#2==={"Source","AntiT"},#1,0]&,{vc,roles}]]==1},
    Thread[Total[MapThread[Times,{vc,vg}]]+Total[MapThread[Times,{ec,eg}]]==target],
    Table[vc.(Count[#,field]&/@vf)==ec.(Count[#,field]&/@ef),{field,fields}]},1];
  loop=Total[ec]-Total[MapThread[If[#2==="Bulk",#1,0]&,{vc,roles}]];
  minimum=Minimize[{loop,domain},variables,Integers];
  maximum=Maximize[{loop,domain},variables,Integers];
  If[!MatchQ[{minimum,maximum},{{_,_List},{_,_List}}],
    Return[Failure["GraphCountOptimizationFailed",<|"Minimum"->minimum,"Maximum"->maximum|>]]];
  {lower,upper}={First[minimum],First[maximum]};
  If[lower===Infinity || upper===-Infinity,Return[{}]];
  If[!IntegerQ[lower] || !IntegerQ[upper],
    Return[Failure["GraphCandidateCountNotFinite",<|"LoopBounds"->{lower,upper},"CountDomain"->domain|>]]];
  Range[Max[0,lower],upper]
];

qgrafProjectionBuild[
  problem_?(RecordQ["Calculation"])
] := Module[
  {
    problemData,
    databaseData,
    fields,
    topologyVertices,
    topologyLoopOrders,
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
  topologyLoopOrders = qgrafProjectionTopologyLoopOrders[
    topologyVertices,bulkPropagatorRuleRecords[problemData["RuleDatabase"]],databaseData["CutRules"],
    perturbativeOrderNames,targetPerturbativeOrder,
    problemData["CalculationSpecification"][[2,"PowerCounting",2,"LeadingPower"]]];
  If[FailureQ[topologyLoopOrders], Return[topologyLoopOrders]];
  fieldIDs = DeleteDuplicates@Join[
    Flatten[(ObjectPart[ObjectPart[#, 2]["Fields"], All, 1]) & /@ propagatorTopologies,1],
    Flatten[(ObjectPart[ObjectPart[#, 2]["Fields"], All, 1]) & /@ topologyVertices,1]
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
    "LoopOrders" -> topologyLoopOrders,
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
