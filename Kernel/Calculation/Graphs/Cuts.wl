(* Physical cut materialization. Graph partitioning and canonicalization are
   delegated to Mathematics/Graphs/Cuts.wl. This layer interprets CutRule/CutScheme
   data and constructs the CutParticle and CutGraph records. *)

ClearAll[
  calculationCutDatabaseData,
  calculationCutRuleID,
  calculationCutRuleData,
  calculationCutSelectedRules,
  calculationCutEdgeFieldPair,
  calculationCutRuleFieldPair,
  calculationCutRuleMatchesFieldPairQ,
  calculationCuttableEdgeIDs,
  calculationCutBranchAnchors,
  calculationCutRequireConnectedBranches,
  calculationCutAmputatedLegs,
  calculationCutVanishingSourceSubgraphs,
  calculationCutEdgeOrientation,
  calculationCutRuleCompatibleQ,
  calculationCutRuleOptions,
  calculationCutRuleMarks,
  calculationCutFieldRecord,
  calculationCutFieldData,
  calculationCutRuleByID,
  calculationCutParticle,
  calculationCutParticles,
  calculationCutBuildCandidate,
  calculationCutCandidatesForPartition,
  calculationCanonicalCutParticle,
  cutGraphRawCutEdgeMarks,
  calculationCutSetOrbitMultiplicity
];

calculationCutDatabaseData[(KeyValuePattern[{"ModelID" -> _, "Rules" -> data_Association}]?(RecordQ["Rules"]))] := data;
calculationCutRuleID[(KeyValuePattern[{"RuleID" -> ruleID_, "CutKernel" -> _Association}]?(RecordQ["CutRule"]))] := ruleID;
calculationCutRuleData[(KeyValuePattern[{"RuleID" -> _, "CutKernel" -> data_Association}]?(RecordQ["CutRule"]))] := data;

calculationCutSelectedRules[
  (KeyValuePattern[{"CalculationID" -> _, "Declarations" -> problemData_Association}]?(RecordQ["Calculation"])),
  (KeyValuePattern[{"SchemeID" -> _, "Prescription" -> schemeData_Association}]?(RecordQ["CutScheme"]))
] := Module[{rules, requested, available, unknown},
  rules = calculationCutDatabaseData[problemData["RuleDatabase"]]["CutRules"];
  requested = Lookup[schemeData, "CutRuleIDs", None];
  If[!ListQ[requested] || !DuplicateFreeQ[requested],
    Return[Failure["DistinctCutRuleIDsRequired", <||>]]];
  available = calculationCutRuleID /@ rules;
  If[!DuplicateFreeQ[available], Return[Failure["DuplicateCutRuleDefinition", <||>]]];
  unknown = Complement[requested, available];
  If[unknown =!= {}, Return[Failure["UnknownCutRuleIDs", <|"CutRuleIDs" -> unknown|>]]];
  Select[rules, MemberQ[requested, calculationCutRuleID[#]] &]
];

calculationCutEdgeFieldPair[edge_?(RecordQ["GraphEdge"])] := SortBy[
  {
    cutGraphEdgeData[edge]["Field"],
    cutGraphEdgeData[edge]["DualField"]
  },
  graphIRStableKey
];

calculationCutRuleFieldPair[(KeyValuePattern[{"RuleID" -> _, "CutKernel" -> data_Association}]?(RecordQ["CutRule"]))] := SortBy[
  ExpressionArguments[data["Orientation"]],
  graphIRStableKey
];

calculationCutRuleMatchesFieldPairQ[rule_?(RecordQ["CutRule"]), edge_?(RecordQ["GraphEdge"])] :=
  calculationCutRuleFieldPair[rule] === calculationCutEdgeFieldPair[edge];

calculationCuttableEdgeIDs[
  forwardGraph_?(RecordQ["ForwardGraph"]),
  rules_List
] := Cases[
  cutGraphForwardData[forwardGraph]["Edges"],
  edge_?(RecordQ["GraphEdge"]) /; AnyTrue[
    rules,
    calculationCutRuleMatchesFieldPairQ[#, edge] &
  ] :> ObjectPart[edge, 1]
];

calculationCutBranchAnchors[forwardGraph_?(RecordQ["ForwardGraph"])] := SortBy[
  Cases[
    cutGraphForwardData[forwardGraph]["Vertices"],
    vertex:(KeyValuePattern[{"VertexID" -> vertexID_, "Properties" -> data_Association}]?(RecordQ["GraphVertex"])) /;
      vertex["Properties"]["Kind"] === "Source" &&
      MemberQ[{"T", "AntiT"}, Lookup[vertex["Properties"], "ContourBranch", None]] :>
        <|"VertexLabel" -> vertexID, "Contour" -> data["ContourBranch"]|>
  ],
  graphIRStableKey
];

calculationCutRequireConnectedBranches[(KeyValuePattern[{"SchemeID" -> _, "Prescription" -> data_Association}]?(RecordQ["CutScheme"]))] :=
  Lookup[data, "RequireConnectedBranches", Missing["NotSpecified"]];

(* True: cut particles are amputated external states (LSZ); a cut whose leg
   carries a propagator in series with it is not a contribution. *)
calculationCutAmputatedLegs[(KeyValuePattern[{"SchemeID" -> _, "Prescription" -> data_Association}]?(RecordQ["CutScheme"]))] :=
  Lookup[data, "AmputatedCutLegs", Missing["NotSpecified"]];

(* True: a purely virtual subgraph attached only to one source vertex carries
   no external scale and vanishes; cuts of such graphs are not contributions. *)
calculationCutVanishingSourceSubgraphs[(KeyValuePattern[{"SchemeID" -> _, "Prescription" -> data_Association}]?(RecordQ["CutScheme"]))] :=
  Lookup[data, "VanishingSourceSubgraphs", Missing["NotSpecified"]];

calculationCutEdgeOrientation[
  edge_?(RecordQ["GraphEdge"]),
  assignments_List
] := Module[{data, sourceBranch},
  data = cutGraphEdgeData[edge];
  sourceBranch = cutGraphBranch[assignments, data["Source"]];
  Replace[
    sourceBranch,
    {
      "T" -> <|"SourceField" -> data["DualField"], "TargetField" -> data["Field"]|>,
      "AntiT" -> <|"SourceField" -> data["Field"], "TargetField" -> data["DualField"]|>
    }
  ]
];

calculationCutRuleCompatibleQ[
  rule_?(RecordQ["CutRule"]),
  edge_?(RecordQ["GraphEdge"]),
  assignments_List
] := calculationCutRuleData[rule]["Orientation"] ===
  calculationCutEdgeOrientation[edge, assignments];

calculationCutRuleOptions[
  edge_?(RecordQ["GraphEdge"]),
  assignments_List,
  rules_List
] := Select[
  rules,
  calculationCutRuleCompatibleQ[#, edge, assignments] &
];

calculationCutRuleMarks[
  crossEdges_List,
  assignments_List,
  rules_List
] := Map[
  Function[ruleChoice,
    MapThread[
      <|"Edge" -> ObjectPart[#1, 1], "Direction" -> calculationCutRuleID[#2]|> &,
      {crossEdges, ruleChoice}
    ]
  ],
  Tuples[
    calculationCutRuleOptions[#, assignments, rules] & /@ crossEdges
  ]
];

calculationCutFieldRecord[fields_List, fieldID_] := FirstArgument@Cases[
  fields,
  field : (KeyValuePattern[{"FieldID" -> fieldID, "Definition" -> _Association}]?(RecordQ["Field"])) :> field
];

calculationCutFieldData[fields_List, fieldID_] :=
  ObjectPart[calculationCutFieldRecord[fields, fieldID], 2];

calculationCutRuleByID[rules_List, ruleID_] := FirstArgument@Cases[
  rules,
  rule : (KeyValuePattern[{"RuleID" -> ruleID, "CutKernel" -> _Association}]?(RecordQ["CutRule"])) :> rule
];

calculationCutParticle[
  fields_List,
  rules_List,
  schemeData_Association,
  (KeyValuePattern[{"Edge" -> edgeID_, "Direction" -> ruleID_}]?(RecordQ["CutEdgeMark"]))
] := Module[{rule, ruleData, tFieldData, phaseSpaceFactors, particleField},
  rule = calculationCutRuleByID[rules, ruleID];
  ruleData = calculationCutRuleData[rule];
  phaseSpaceFactors = Lookup[ruleData,"PhaseSpaceFactors",{}];
  particleField = ruleData["ParticleField"];
  tFieldData = calculationCutFieldData[fields, particleField];
  <|"ParticleID" -> {"RawCutParticle", edgeID}, "State" -> <|
      "EdgeID" -> edgeID,
      "CutRuleID" -> ruleID,
      "Field" -> particleField,
      "Mode" -> ruleData["Mode"],
      "Sector" -> tFieldData["Sector"],
      "Spin" -> tFieldData["Spin"],
      "SpinRepresentation" -> tFieldData["SpinRepresentation"],
      "QuantumNumbers" -> tFieldData["QuantumNumbers"],
      "MomentumPlaceholder" -> <|"VectorLabel" -> <|"DummyMomentum" -> {"CutEdge", edgeID}|>, "VectorSpace" -> schemeData["MomentumSpace"]|>,
      "CutIndexSignature" -> ruleData["CutIndexSignature"],
      "StateVariable" -> <|"Particle" -> ruleData["StateVariable"], "StateVariable" -> {"RawCutParticle", edgeID}|>,
      "StateDomain" -> ruleData["StateDomain"],
      "StateKernel" -> ruleData["StateKernel"],
      "WickContractionOrder" -> Lookup[ruleData, "WickContractionOrder", None],
      "OnShellKernel" -> ruleData["OnShellKernel"],
      "IntegrationMeasure" -> ruleData["IntegrationMeasure"],
      "PhaseSpaceFactors" -> phaseSpaceFactors
    |>|>
];

calculationCutParticles[
  fields_List,
  rules_List,
  schemeData_Association,
  marks_List
] := Module[{particles, failure},
  particles = calculationCutParticle[
      fields,
      rules,
      schemeData,
      #
    ] & /@ marks;
  failure = SelectFirst[particles, FailureQ, None];
  If[FailureQ[failure], failure, particles]
];

calculationCutBuildCandidate[
  (KeyValuePattern[{"CalculationID" -> _, "Declarations" -> problemData_Association}]?(RecordQ["Calculation"])),
  forwardGraph : (KeyValuePattern[{"DiagramID" -> forwardGraphID_, "Topology" -> forwardData_Association}]?(RecordQ["ForwardGraph"])),
  (KeyValuePattern[{"SchemeID" -> schemeID_, "Prescription" -> schemeData_Association}]?(RecordQ["CutScheme"])),
  rules_List,
  assignments_List,
  marks_List
] := Module[{fields, particles},
  fields = calculationCutDatabaseData[problemData["RuleDatabase"]]["Fields"];
  particles = calculationCutParticles[
    fields,
    rules,
    schemeData,
    marks
  ];
  If[FailureQ[particles], Return[particles]];
  <|"CutID" -> {forwardGraphID, "RawCut", assignments}, "Selection" -> <|
      "ForwardGraph" -> forwardGraph,
      "CutSchemeID" -> schemeID,
      "MomentumSpace" -> schemeData["MomentumSpace"],
      "ForwardGraphLoopOrder" -> forwardData["LoopOrder"],
      "PerturbativeOrder" -> Lookup[
        resolvedCalculationData[problemData["CalculationSpecification"]],
        "PerturbativeOrder",
        Missing["NotSpecified"]
      ],
      "RawVertexBranches" -> assignments,
      "RawCutEdgeMarks" -> marks,
      "RawCutParticles" -> particles,
      "DiagramCombinatorialFactor" -> forwardData["CombinatorialFactor"]
    |>|>
];

calculationCutCandidatesForPartition[
  problem_?(RecordQ["Calculation"]),
  forwardGraph_?(RecordQ["ForwardGraph"]),
  cutScheme_?(RecordQ["CutScheme"]),
  rules_List,
  assignments_List
] := Module[{crossEdges, markChoices},
  crossEdges = cutGraphCrossEdges[
    cutGraphForwardData[forwardGraph]["Edges"],
    assignments
  ];
  markChoices = calculationCutRuleMarks[crossEdges, assignments, rules];
  calculationCutBuildCandidate[
    problem,
    forwardGraph,
    cutScheme,
    rules,
    assignments,
    #
  ] & /@ markChoices
];

EnumeratePhysicalCuts[
  problem_?(RecordQ["Calculation"]),
  forwardGraph_?(RecordQ["ForwardGraph"]),
  cutScheme_?(RecordQ["CutScheme"])
] := Module[
  {rules, cuttableEdgeIDs, anchors, requireConnectedBranches,
   amputatedLegs, vanishingSourceSubgraphs, series, attached, partitions},
  rules = calculationCutSelectedRules[problem, cutScheme];
  If[FailureQ[rules], Return[rules]];
  cuttableEdgeIDs = calculationCuttableEdgeIDs[forwardGraph, rules];
  anchors = calculationCutBranchAnchors[forwardGraph];
  requireConnectedBranches = calculationCutRequireConnectedBranches[cutScheme];
  If[! BooleanQ[requireConnectedBranches],
    Return[Failure[
      "CutSchemeBranchConnectivityRequired",
      <|"CutScheme" -> cutScheme|>
    ]]
  ];
  amputatedLegs = calculationCutAmputatedLegs[cutScheme];
  If[! BooleanQ[amputatedLegs],
    Return[Failure[
      "CutSchemeLegAmputationRequired",
      <|"CutScheme" -> cutScheme|>
    ]]
  ];
  vanishingSourceSubgraphs = calculationCutVanishingSourceSubgraphs[cutScheme];
  If[! BooleanQ[vanishingSourceSubgraphs],
    Return[Failure[
      "CutSchemeSourceSubgraphConventionRequired",
      <|"CutScheme" -> cutScheme|>
    ]]
  ];
  partitions = cutGraphEnumeratePartitions[
    forwardGraph,
    cuttableEdgeIDs,
    anchors,
    requireConnectedBranches
  ];
  If[amputatedLegs,
    series = cutGraphCutLegInSeriesQ[forwardGraph, #, anchors] & /@ partitions;
    partitions = Pick[partitions, series, False]];
  If[vanishingSourceSubgraphs,
    attached = With[{subgraphs = cutGraphSourceSubgraphs[forwardGraph, anchors]},
      cutGraphSingleSourceSubgraphQ[forwardGraph, subgraphs, #] & /@ partitions];
    partitions = Pick[partitions, attached, False]];
  Module[{candidates, failure},
    candidates = Flatten[
      calculationCutCandidatesForPartition[
        problem,
        forwardGraph,
        cutScheme,
        rules,
        #
      ] & /@ partitions,
      1
    ];
    failure = SelectFirst[candidates, FailureQ, None];
    If[FailureQ[failure], failure, candidates]
  ]
];

calculationCanonicalCutParticle[
  edgeLabels_List,
  (KeyValuePattern[{"ParticleID" -> _, "State" -> data_Association}]?(RecordQ["CutParticle"]))
] := Module[{edgeLabel, momentumSpace},
  edgeLabel = cutGraphCanonicalLabel[edgeLabels, data["EdgeID"]];
  momentumSpace = ObjectPart[data["MomentumPlaceholder"], 2];
  <|"ParticleID" -> {"CutParticle", edgeLabel}, "State" -> Join[
      data,
      <|
        "EdgeID" -> edgeLabel,
        "MomentumPlaceholder" -> <|"VectorLabel" -> <|"DummyMomentum" -> {"CutEdge", edgeLabel}|>, "VectorSpace" -> momentumSpace|>,
        "StateVariable" -> <|"Particle" -> ObjectPart[data["StateVariable"], 1], "StateVariable" -> {"CutParticle", edgeLabel}|>
      |>
    ]|>
];

CanonicalizeCutGraph[
  (KeyValuePattern[{"CutID" -> rawCutID_, "Selection" -> data_Association}]?(RecordQ["CutGraph"]))
] := Module[
  {forwardGraph, marking, particles,
   retainedData, tBranchLoopOrder, antiTBranchLoopOrder},
  forwardGraph = data["ForwardGraph"];
  marking = cutGraphCanonicalizeMarking[
    forwardGraph,
    data["CutSchemeID"],
    data["RawVertexBranches"],
    data["RawCutEdgeMarks"]
  ];
  particles = SortBy[
    calculationCanonicalCutParticle[marking["ForwardEdgeLabels"], #] & /@
      data["RawCutParticles"],
    ObjectPart[#, 2]["EdgeID"] &
  ];
  tBranchLoopOrder = marking["TBranchLoopOrder"];
  antiTBranchLoopOrder = marking["AntiTBranchLoopOrder"];
  retainedData = KeyDrop[
    data,
    {"RawVertexBranches", "RawCutEdgeMarks", "RawCutParticles",
      "ForwardGraphLoopOrder", "PerturbativeOrder", "DiagramCombinatorialFactor"}
  ];
  <|"CutID" -> rawCutID, "Selection" -> Join[
      retainedData,
      <|
        "TVertexLabels" -> marking["TVertexLabels"],
        "AntiTVertexLabels" -> marking["AntiTVertexLabels"],
        "CutEdgeLabels" -> marking["CutEdgeLabels"],
        "TVirtualEdgeLabels" -> marking["TVirtualEdgeLabels"],
        "AntiTVirtualEdgeLabels" -> marking["AntiTVirtualEdgeLabels"],
        "CutParticles" -> particles,
        "ContributionMetadata" -> contributionMetadata[
          Length[particles],
          tBranchLoopOrder,
          antiTBranchLoopOrder,
          data["ForwardGraphLoopOrder"],
          data["PerturbativeOrder"]
        ],
        "ForwardVertexLabels" -> marking["ForwardVertexLabels"],
        "ForwardEdgeLabels" -> marking["ForwardEdgeLabels"],
        "WeightFactors" -> <|
          "DiagramCombinatorialFactor" -> data["DiagramCombinatorialFactor"]
        |>,
        "CanonicalContent" -> marking["CanonicalContent"]
      |>
    ]|>
];

calculationCutGraphCanonicalContent[(KeyValuePattern[{"CutID" -> _, "Selection" -> data_Association}]?(RecordQ["CutGraph"]))] :=
  data["CanonicalContent"];


cutGraphRawCutEdgeMarks[(KeyValuePattern[{"CutID" -> _, "Selection" -> data_Association}]?(RecordQ["CutGraph"]))] := Module[
  {labels=data["ForwardEdgeLabels"]},
  SortBy[Map[Function[particle,With[{canonical=ObjectPart[particle, 2, "EdgeID"]},
    <|"Edge" -> FirstArgument@Cases[labels,(KeyValuePattern[{"CanonicalLabel" -> raw_, "Permutation" -> canonical}]?(RecordQ["CanonicalGraphLabel"])):>raw], "Direction" -> ObjectPart[particle, 2, "CutRuleID"]|>
  ]],data["CutParticles"]],FirstArgument]
];

calculationCutSetOrbitMultiplicity[
  (KeyValuePattern[{"CutID" -> cutGraphID_, "Selection" -> data_Association}]?(RecordQ["CutGraph"])),
  multiplicity_Integer
] := <|"CutID" -> cutGraphID, "Selection" -> Join[
    data,
    <|
      "WeightFactors" -> Join[
        data["WeightFactors"],
        <|"CutOrbitMultiplicity" -> multiplicity|>
      ]
    |>
  ]|>;

BuildCutGraphRecords[
  problem_?(RecordQ["Calculation"]),
  forwardGraph_?(RecordQ["ForwardGraph"]),
  cutScheme_?(RecordQ["CutScheme"])
] := Module[{rawCuts, canonicalCuts, orbits},
  rawCuts = EnumeratePhysicalCuts[problem, forwardGraph, cutScheme];
  If[FailureQ[rawCuts], Return[rawCuts]];
  canonicalCuts = CanonicalizeCutGraph /@ rawCuts;
  orbits = GatherBy[canonicalCuts, calculationCutGraphCanonicalContent];
  calculationCutSetOrbitMultiplicity[FirstArgument[#], Length[#]] & /@ orbits
];
