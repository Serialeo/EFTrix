(* Physical cut materialization. Branch assignment and canonicalization are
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
  calculationCutSourceVertexBranches,
  calculationCutRequireConnectedBranches,
  calculationCutAmputatedLegs,
  calculationCutVanishingSourceSubgraphs,
  calculationCutEdgeBranchFields,
  calculationCutRuleCompatibleQ,
  calculationCutRuleOptions,
  calculationCutRuleMarkChoices,
  calculationCutFieldRecord,
  calculationCutFieldData,
  calculationCutRuleByID,
  calculationCutParticle,
  calculationCutParticles,
  calculationCutRawCutGraph,
  calculationCutRawCutGraphsForBranchAssignment,
  calculationCanonicalCutParticle,
  calculationCutRawEdgeMarks,
  calculationCutSetOrbitMultiplicity
];

calculationCutDatabaseData[(KeyValuePattern[{"ModelID" -> _, "Rules" -> data_Association}]?(RecordQ["Rules"]))] := data;
calculationCutRuleID[(KeyValuePattern[{"RuleID" -> ruleID_, "Definition" -> _Association}]?(RecordQ["CutRule"]))] := ruleID;
calculationCutRuleData[(KeyValuePattern[{"RuleID" -> _, "Definition" -> data_Association}]?(RecordQ["CutRule"]))] := data;

calculationCutSelectedRules[
  (KeyValuePattern[{"CalculationID" -> _, "Declarations" -> problemData_Association}]?(RecordQ["Calculation"])),
  (KeyValuePattern[{"SchemeID" -> _, "Prescription" -> schemeData_Association}]?(RecordQ["CutScheme"]))
] := Module[{rules, requested, available, unknown},
  rules = calculationCutDatabaseData[problemData["RuleDatabase"]]["CutRules"];
  requested = Lookup[schemeData, "CutRuleIDs", None];
  If[!ListQ[requested] || !DuplicateFreeQ[requested],
    Return[Failure["DistinctCutRuleIDsRequired", <||>]]];
  available = calculationCutRuleID /@ rules;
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

calculationCutRuleFieldPair[(KeyValuePattern[{"RuleID" -> _, "Definition" -> data_Association}]?(RecordQ["CutRule"]))] := SortBy[
  Lookup[data["BranchFields"], {"T", "AntiT"}],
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

calculationCutSourceVertexBranches[forwardGraph_?(RecordQ["ForwardGraph"])] := SortBy[
  Cases[
    cutGraphForwardData[forwardGraph]["Vertices"],
    (KeyValuePattern[{"VertexID" -> vertexID_, "Properties" -> data_Association}]?(RecordQ["GraphVertex"])) /;
      data["Kind"] === "Source" :>
        <|"VertexID" -> vertexID, "Branch" -> data["Branch"]|>
  ],
  graphIRStableKey
];

calculationCutRequireConnectedBranches[(KeyValuePattern[{"SchemeID" -> _, "Prescription" -> data_Association}]?(RecordQ["CutScheme"]))] :=
  Lookup[data, "RequireConnectedBranches", Missing["NotSpecified"]];

(* True: cut particles are amputated external states (LSZ). A branch
   assignment is dropped, with all its cut-rule choices, when an uncut edge is
   in series with one of its cut edges (cutGraphCutLegInSeriesQ), that is,
   when a propagator sits on the external leg of a cut particle. *)
calculationCutAmputatedLegs[(KeyValuePattern[{"SchemeID" -> _, "Prescription" -> data_Association}]?(RecordQ["CutScheme"]))] :=
  Lookup[data, "AmputatedCutLegs", Missing["NotSpecified"]];

(* True: a purely virtual subgraph attached to the rest only through one
   source vertex carries no external scale and vanishes. A branch assignment
   is dropped, with all its cut-rule choices, when it cuts no edge of such a
   subgraph (cutGraphSingleSourceSubgraphQ); a self-loop at a source vertex
   is never cut, so a forward graph with one keeps no cut. *)
calculationCutVanishingSourceSubgraphs[(KeyValuePattern[{"SchemeID" -> _, "Prescription" -> data_Association}]?(RecordQ["CutScheme"]))] :=
  Lookup[data, "VanishingSourceSubgraphs", Missing["NotSpecified"]];

(* The fields at the T and AntiT ends of an edge between the branches; a
   cut rule applies when its BranchFields are the same. *)
calculationCutEdgeBranchFields[
  edge_?(RecordQ["GraphEdge"]),
  assignments_List
] := Module[{data, tailBranch},
  data = cutGraphEdgeData[edge];
  tailBranch = cutGraphBranch[assignments, data["Tail"]];
  Replace[
    tailBranch,
    {
      "T" -> <|"T" -> data["DualField"], "AntiT" -> data["Field"]|>,
      "AntiT" -> <|"T" -> data["Field"], "AntiT" -> data["DualField"]|>
    }
  ]
];

calculationCutRuleCompatibleQ[
  rule_?(RecordQ["CutRule"]),
  edge_?(RecordQ["GraphEdge"]),
  assignments_List
] := calculationCutRuleData[rule]["BranchFields"] ===
  calculationCutEdgeBranchFields[edge, assignments];

calculationCutRuleOptions[
  edge_?(RecordQ["GraphEdge"]),
  assignments_List,
  rules_List
] := Select[
  rules,
  calculationCutRuleCompatibleQ[#, edge, assignments] &
];

calculationCutRuleMarkChoices[
  crossEdges_List,
  assignments_List,
  rules_List
] := Map[
  Function[ruleChoice,
    MapThread[
      <|"Edge" -> ObjectPart[#1, 1], "CutRuleID" -> calculationCutRuleID[#2]|> &,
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
  rule : (KeyValuePattern[{"RuleID" -> ruleID, "Definition" -> _Association}]?(RecordQ["CutRule"])) :> rule
];

calculationCutParticle[
  fields_List,
  rules_List,
  (KeyValuePattern[{"Edge" -> edgeID_, "CutRuleID" -> ruleID_}]?(RecordQ["CutEdgeMark"]))
] := Module[{rule, ruleData, particleFieldData, phaseSpaceFactors, particleField},
  rule = calculationCutRuleByID[rules, ruleID];
  ruleData = calculationCutRuleData[rule];
  phaseSpaceFactors = Lookup[ruleData,"PhaseSpaceFactors",{}];
  particleField = ruleData["ParticleField"];
  particleFieldData = calculationCutFieldData[fields, particleField];
  <|"ParticleID" -> {"RawCutParticle", edgeID}, "State" -> <|
      "EdgeID" -> edgeID,
      "CutRuleID" -> ruleID,
      "Field" -> particleField,
      "Mode" -> ruleData["Mode"],
      "Sector" -> particleFieldData["Sector"],
      "Spin" -> particleFieldData["Spin"],
      "SpinRepresentation" -> particleFieldData["SpinRepresentation"],
      "QuantumNumbers" -> particleFieldData["QuantumNumbers"],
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
  marks_List
] := calculationCutParticle[fields,rules,#]& /@ marks;

calculationCutRawCutGraph[
  (KeyValuePattern[{"CalculationID" -> _, "Declarations" -> problemData_Association}]?(RecordQ["Calculation"])),
  forwardGraph : (KeyValuePattern[{"ForwardGraphID" -> forwardGraphID_, "Graph" -> forwardData_Association}]?(RecordQ["ForwardGraph"])),
  (KeyValuePattern[{"SchemeID" -> schemeID_, "Prescription" -> schemeData_Association}]?(RecordQ["CutScheme"])),
  rules_List,
  assignments_List,
  marks_List
] := Module[{fields, particles},
  fields = calculationCutDatabaseData[problemData["RuleDatabase"]]["Fields"];
  particles = calculationCutParticles[
    fields,
    rules,
    marks
  ];
  <|"CutID" -> {forwardGraphID, assignments, Lookup[marks, "CutRuleID"]}, "Cut" -> <|
      "ForwardGraph" -> forwardGraph,
      "CutSchemeID" -> schemeID,
      "MomentumSpace" -> schemeData["MomentumSpace"],
      "ForwardGraphLoopNumber" -> forwardData["LoopNumber"],
      "PerturbativeOrder" ->
        resolvedCalculationData[problemData["CalculationSpecification"]]["PerturbativeOrder"],
      "RawBranchAssignment" -> assignments,
      "RawCutEdgeMarks" -> marks,
      "RawCutParticles" -> particles,
      "CombinatorialFactor" -> forwardData["CombinatorialFactor"]
    |>|>
];

calculationCutRawCutGraphsForBranchAssignment[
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
  markChoices = calculationCutRuleMarkChoices[crossEdges, assignments, rules];
  calculationCutRawCutGraph[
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
  {rules, cuttableEdgeIDs, sourceVertexBranches, requireConnectedBranches,
   amputatedLegs, vanishingSourceSubgraphs, series, attached, branchAssignments},
  rules = calculationCutSelectedRules[problem, cutScheme];
  If[FailureQ[rules], Return[rules]];
  cuttableEdgeIDs = calculationCuttableEdgeIDs[forwardGraph, rules];
  sourceVertexBranches = calculationCutSourceVertexBranches[forwardGraph];
  requireConnectedBranches = calculationCutRequireConnectedBranches[cutScheme];
  If[! BooleanQ[requireConnectedBranches],
    Return[Failure[
      "RequireConnectedBranchesDeclarationRequired",
      <|"CutScheme" -> cutScheme|>
    ]]
  ];
  amputatedLegs = calculationCutAmputatedLegs[cutScheme];
  If[! BooleanQ[amputatedLegs],
    Return[Failure[
      "AmputatedCutLegsDeclarationRequired",
      <|"CutScheme" -> cutScheme|>
    ]]
  ];
  vanishingSourceSubgraphs = calculationCutVanishingSourceSubgraphs[cutScheme];
  If[! BooleanQ[vanishingSourceSubgraphs],
    Return[Failure[
      "VanishingSourceSubgraphsDeclarationRequired",
      <|"CutScheme" -> cutScheme|>
    ]]
  ];
  branchAssignments = cutGraphEnumerateBranchAssignments[
    forwardGraph,
    cuttableEdgeIDs,
    sourceVertexBranches,
    requireConnectedBranches
  ];
  If[amputatedLegs,
    series = cutGraphCutLegInSeriesQ[forwardGraph, #, sourceVertexBranches] & /@ branchAssignments;
    branchAssignments = Pick[branchAssignments, series, False]];
  If[vanishingSourceSubgraphs,
    attached = With[{subgraphs = cutGraphSourceSubgraphs[forwardGraph, sourceVertexBranches]},
      cutGraphSingleSourceSubgraphQ[forwardGraph, subgraphs, #] & /@ branchAssignments];
    branchAssignments = Pick[branchAssignments, attached, False]];
  Flatten[
    calculationCutRawCutGraphsForBranchAssignment[
      problem,
      forwardGraph,
      cutScheme,
      rules,
      #
    ] & /@ branchAssignments,
    1
  ]
];

calculationCanonicalCutParticle[
  edgeRelabeling_List,
  (KeyValuePattern[{"ParticleID" -> _, "State" -> data_Association}]?(RecordQ["CutParticle"]))
] := Module[{edgeLabel},
  edgeLabel = cutGraphCanonicalLabel[edgeRelabeling, data["EdgeID"]];
  <|"ParticleID" -> {"CutParticle", edgeLabel}, "State" -> Join[
      data,
      <|
        "EdgeID" -> edgeLabel,
        "StateVariable" -> <|"Particle" -> ObjectPart[data["StateVariable"], 1], "StateVariable" -> {"CutParticle", edgeLabel}|>
      |>
    ]|>
];

CanonicalizeCutGraph[
  (KeyValuePattern[{"CutID" -> rawCutID_, "Cut" -> data_Association}]?(RecordQ["CutGraph"]))
] := Module[
  {forwardGraph, marking, particles,
   retainedData, tBranchLoopNumber, antiTBranchLoopNumber},
  forwardGraph = data["ForwardGraph"];
  marking = cutGraphCanonicalizeMarking[
    forwardGraph,
    data["CutSchemeID"],
    data["RawBranchAssignment"],
    data["RawCutEdgeMarks"]
  ];
  particles = SortBy[
    calculationCanonicalCutParticle[marking["ForwardEdgeRelabeling"], #] & /@
      data["RawCutParticles"],
    ObjectPart[#, 2]["EdgeID"] &
  ];
  tBranchLoopNumber = marking["TBranchLoopNumber"];
  antiTBranchLoopNumber = marking["AntiTBranchLoopNumber"];
  retainedData = KeyDrop[
    data,
    {"RawBranchAssignment", "RawCutEdgeMarks", "RawCutParticles",
      "ForwardGraphLoopNumber", "PerturbativeOrder", "CombinatorialFactor"}
  ];
  <|"CutID" -> rawCutID, "Cut" -> Join[
      retainedData,
      <|
        "TVertexLabels" -> marking["TVertexLabels"],
        "AntiTVertexLabels" -> marking["AntiTVertexLabels"],
        "CutEdgeLabels" -> marking["CutEdgeLabels"],
        "TVirtualEdgeLabels" -> marking["TVirtualEdgeLabels"],
        "AntiTVirtualEdgeLabels" -> marking["AntiTVirtualEdgeLabels"],
        "CutParticles" -> particles,
        "CutStructure" -> cutStructure[
          Length[particles],
          tBranchLoopNumber,
          antiTBranchLoopNumber,
          data["ForwardGraphLoopNumber"],
          data["PerturbativeOrder"]
        ],
        "ForwardVertexRelabeling" -> marking["ForwardVertexRelabeling"],
        "ForwardEdgeRelabeling" -> marking["ForwardEdgeRelabeling"],
        "WeightFactors" -> <|
          "CombinatorialFactor" -> data["CombinatorialFactor"]
        |>,
        "CanonicalContent" -> marking["CanonicalContent"]
      |>
    ]|>
];

calculationCutGraphCanonicalContent[(KeyValuePattern[{"CutID" -> _, "Cut" -> data_Association}]?(RecordQ["CutGraph"]))] :=
  data["CanonicalContent"];


calculationCutRawEdgeMarks[(KeyValuePattern[{"CutID" -> _, "Cut" -> data_Association}]?(RecordQ["CutGraph"]))] := Module[
  {relabeling=data["ForwardEdgeRelabeling"]},
  SortBy[Map[Function[particle,With[{canonical=ObjectPart[particle, 2, "EdgeID"]},
    <|"Edge" -> FirstArgument@Cases[relabeling,(KeyValuePattern[{"ObjectID" -> raw_, "CanonicalLabel" -> canonical}]?(RecordQ["CanonicalGraphLabel"])):>raw], "CutRuleID" -> ObjectPart[particle, 2, "CutRuleID"]|>
  ]],data["CutParticles"]],FirstArgument]
];

calculationCutSetOrbitMultiplicity[
  (KeyValuePattern[{"CutID" -> cutGraphID_, "Cut" -> data_Association}]?(RecordQ["CutGraph"])),
  multiplicity_Integer
] := <|"CutID" -> cutGraphID, "Cut" -> Join[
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
