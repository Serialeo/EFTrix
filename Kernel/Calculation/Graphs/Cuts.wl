(* Physical cut materialization. Graph partitioning and canonicalization are
   delegated to Mathematics/Graphs/Cuts.wl. This layer interprets CutRule/CutScheme
   data and constructs CutParticleIR/CutGraphIR objects. *)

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
  calculationCutEdgeOrientation,
  calculationCutRuleCompatibleQ,
  calculationCutRuleOptions,
  calculationCutRuleMarks,
  calculationCutFieldRecord,
  calculationCutFieldData,
  calculationCutRuleByID,
  calculationCutPhaseSpaceFactors,
  calculationCutParticle,
  calculationCutParticles,
  calculationCutBuildCandidate,
  calculationCutCandidatesForPartition,
  calculationCanonicalCutParticle,
  calculationCutForwardRuleIDs,
  calculationCutForwardCandidateSourceRuleIDs,
  calculationCutSetOrbitMultiplicity
];

calculationCutDatabaseData[RuleDatabase[_, data_Association]] := data;
calculationCutRuleID[CutRule[ruleID_, _Association]] := ruleID;
calculationCutRuleData[CutRule[_, data_Association]] := data;

calculationCutSelectedRules[
  CompiledMatrixElementProblem[_, problemData_Association],
  CutScheme[_, schemeData_Association]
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

calculationCutEdgeFieldPair[edge_GraphEdgeIR] := SortBy[
  {
    cutGraphEdgeData[edge]["Field"],
    cutGraphEdgeData[edge]["DualField"]
  },
  graphIRStableKey
];

calculationCutRuleFieldPair[CutRule[_, data_Association]] := SortBy[
  List @@ data["Orientation"],
  graphIRStableKey
];

calculationCutRuleMatchesFieldPairQ[rule_CutRule, edge_GraphEdgeIR] :=
  calculationCutRuleFieldPair[rule] === calculationCutEdgeFieldPair[edge];

calculationCuttableEdgeIDs[
  forwardGraph_ForwardGraphIR,
  rules_List
] := Cases[
  cutGraphForwardData[forwardGraph]["Edges"],
  edge_GraphEdgeIR /; AnyTrue[
    rules,
    calculationCutRuleMatchesFieldPairQ[#, edge] &
  ] :> edge[[1]]
];

calculationCutBranchAnchors[forwardGraph_ForwardGraphIR] := SortBy[
  Cases[
    cutGraphForwardData[forwardGraph]["Vertices"],
    GraphVertexIR[vertexID_, data_Association] /;
      data["Kind"] === "Source" &&
      MemberQ[{"T", "AntiT"}, Lookup[data, "ContourBranch", None]] :>
        BranchAssignment[vertexID, data["ContourBranch"]]
  ],
  graphIRStableKey
];

calculationCutRequireConnectedBranches[CutScheme[_, data_Association]] :=
  Lookup[data, "RequireConnectedBranches", Missing["NotSpecified"]];

calculationCutEdgeOrientation[
  edge_GraphEdgeIR,
  assignments_List
] := Module[{data, sourceBranch},
  data = cutGraphEdgeData[edge];
  sourceBranch = cutGraphBranch[assignments, data["Source"]];
  Replace[
    sourceBranch,
    {
      "T" -> CutOrientation[data["DualField"], data["Field"]],
      "AntiT" -> CutOrientation[data["Field"], data["DualField"]]
    }
  ]
];

calculationCutRuleCompatibleQ[
  rule_CutRule,
  edge_GraphEdgeIR,
  assignments_List
] := calculationCutRuleData[rule]["Orientation"] ===
  calculationCutEdgeOrientation[edge, assignments];

calculationCutRuleOptions[
  edge_GraphEdgeIR,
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
      CutEdgeMark[#1[[1]], calculationCutRuleID[#2]] &,
      {crossEdges, ruleChoice}
    ]
  ],
  Tuples[
    calculationCutRuleOptions[#, assignments, rules] & /@ crossEdges
  ]
];

calculationCutFieldRecord[fields_List, fieldID_] := First@Cases[
  fields,
  field : EFTField[fieldID, _Association] :> field
];

calculationCutFieldData[fields_List, fieldID_] :=
  calculationCutFieldRecord[fields, fieldID][[2]];

calculationCutRuleByID[rules_List, ruleID_] := First@Cases[
  rules,
  rule : CutRule[ruleID, _Association] :> rule
];

calculationCutPhaseSpaceFactors[ruleID_, ruleData_Association] := Module[
  {factors, invalid},
  factors = Lookup[ruleData, "PhaseSpaceFactors", {}];
  If[! ListQ[factors],
    Return[Failure[
      "InvalidCutPhaseSpaceFactors",
      <|"CutRuleID" -> ruleID, "PhaseSpaceFactors" -> factors|>
    ]]
  ];
  invalid = Select[
    factors,
    ! MatchQ[#, IRCutPhaseSpaceFactor[_, IRCutMomentum]] &
  ];
  If[invalid =!= {},
    Return[Failure[
      "InvalidCutPhaseSpaceFactor",
      <|"CutRuleID" -> ruleID, "Factors" -> invalid|>
    ]]
  ];
  If[! DuplicateFreeQ[factors],
    Return[Failure[
      "DuplicateCutPhaseSpaceFactor",
      <|"CutRuleID" -> ruleID, "PhaseSpaceFactors" -> factors|>
    ]]
  ];
  factors
];

calculationCutParticle[
  fields_List,
  rules_List,
  schemeData_Association,
  assignments_List,
  forwardEdges_List,
  CutEdgeMark[edgeID_, ruleID_]
] := Module[{edge, orientation, rule, ruleData, tFieldData, phaseSpaceFactors, particleField},
  edge = First@Cases[
    forwardEdges,
    selected : GraphEdgeIR[edgeID, _Association] :> selected
  ];
  orientation = calculationCutEdgeOrientation[edge, assignments];
  rule = calculationCutRuleByID[rules, ruleID];
  ruleData = calculationCutRuleData[rule];
  phaseSpaceFactors = calculationCutPhaseSpaceFactors[ruleID, ruleData];
  If[FailureQ[phaseSpaceFactors], Return[phaseSpaceFactors]];
  particleField = Lookup[ruleData, "ParticleField", Missing["NotDeclared"]];
  If[MissingQ[particleField], Return[Failure["CutParticleFieldRequired", <|"CutRuleID" -> ruleID|>]]];
  tFieldData = calculationCutFieldData[fields, particleField];
  CutParticleIR[
    {"RawCutParticle", edgeID},
    <|
      "EdgeID" -> edgeID,
      "CutRuleID" -> ruleID,
      "Field" -> particleField,
      "AntiField" -> tFieldData["ConjugateField"],
      "Mode" -> ruleData["Mode"],
      "OverlapRegions" -> Lookup[ruleData, "OverlapRegions", {}],
      "Sector" -> tFieldData["Sector"],
      "Mass" -> tFieldData["Mass"],
      "Spin" -> tFieldData["Spin"],
      "SpinRepresentation" -> tFieldData["SpinRepresentation"],
      "QuantumNumbers" -> tFieldData["QuantumNumbers"],
      "MomentumPlaceholder" -> IRMomentum[
        IRDummyMomentum[{"CutEdge", edgeID}],
        schemeData["MomentumSpace"]
      ],
      "CutIndexSignature" -> ruleData["CutIndexSignature"],
      "StateVariable" -> CutStateVariable[
        ruleData["StateVariable"],
        {"RawCutParticle", edgeID}
      ],
      "StateDomain" -> ruleData["StateDomain"],
      "StateKernel" -> ruleData["StateKernel"],
      "WickContractionOrder" -> Lookup[ruleData, "WickContractionOrder", None],
      "OnShellKernel" -> ruleData["OnShellKernel"],
      "IntegrationMeasure" -> ruleData["IntegrationMeasure"],
      "PhaseSpaceFactors" -> phaseSpaceFactors,
      "Orientation" -> orientation,
      "PositiveEnergyDirection" -> {"T", "AntiT"}
    |>
  ]
];

calculationCutParticles[
  fields_List,
  rules_List,
  schemeData_Association,
  assignments_List,
  forwardEdges_List,
  marks_List
] := Module[{particles, failure},
  particles = calculationCutParticle[
      fields,
      rules,
      schemeData,
      assignments,
      forwardEdges,
      #
    ] & /@ marks;
  failure = SelectFirst[particles, FailureQ, None];
  If[FailureQ[failure], failure, particles]
];

calculationCutBuildCandidate[
  CompiledMatrixElementProblem[problemID_, problemData_Association],
  forwardGraph : ForwardGraphIR[forwardGraphID_, forwardData_Association],
  CutScheme[schemeID_, schemeData_Association],
  rules_List,
  assignments_List,
  marks_List
] := Module[{fields, particles, cutEdgeIDs},
  fields = calculationCutDatabaseData[problemData["RuleDatabase"]]["Fields"];
  particles = calculationCutParticles[
    fields,
    rules,
    schemeData,
    assignments,
    forwardData["Edges"],
    marks
  ];
  If[FailureQ[particles], Return[particles]];
  cutEdgeIDs = Cases[marks, CutEdgeMark[edgeID_, _] :> edgeID];
  CutGraphIR[
    {forwardGraphID, "RawCut", assignments, cutEdgeIDs},
    <|
      "ProblemID" -> problemID,
      "ForwardGraphID" -> forwardGraphID,
      "ForwardGraph" -> forwardGraph,
      "CutSchemeID" -> schemeID,
      "MomentumSpace" -> schemeData["MomentumSpace"],
      "ForwardGraphLoopOrder" -> forwardData["LoopOrder"],
      "PerturbativeOrder" -> Lookup[
        resolvedCalculationData[problemData["CalculationSpecification"]],
        "PerturbativeOrder",
        Missing["NotSpecified"]
      ],
      "EFTPower" -> Lookup[
        resolvedPowerCountingData[
          resolvedCalculationData[
            problemData["CalculationSpecification"]
          ]["PowerCounting"]
        ],
        "LeadingPower",
        Missing["NotSpecified"]
      ],
      "RawVertexBranches" -> assignments,
      "RawCutEdgeMarks" -> marks,
      "RawCutParticles" -> particles,
      "DiagramCombinatorialFactor" -> forwardData["CombinatorialFactor"],
      "Provenance" -> <|
        "ForwardGraphEnumerationID" -> forwardData["EnumerationID"]
      |>
    |>
  ]
];

calculationCutCandidatesForPartition[
  problem_CompiledMatrixElementProblem,
  forwardGraph_ForwardGraphIR,
  cutScheme_CutScheme,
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
  problem_CompiledMatrixElementProblem,
  forwardGraph_ForwardGraphIR,
  cutScheme_CutScheme
] := Module[
  {rules, cuttableEdgeIDs, anchors, anchorBranches, requireConnectedBranches,
   partitions},
  rules = calculationCutSelectedRules[problem, cutScheme];
  If[FailureQ[rules], Return[rules]];
  cuttableEdgeIDs = calculationCuttableEdgeIDs[forwardGraph, rules];
  anchors = calculationCutBranchAnchors[forwardGraph];
  anchorBranches = Sort@DeleteDuplicates[
    Cases[anchors, BranchAssignment[_, branch_] :> branch]
  ];
  If[anchorBranches =!= {"AntiT", "T"},
    Return[Failure[
      "IncompleteContourBranchAnchors",
      <|"Anchors" -> anchors|>
    ]]
  ];
  requireConnectedBranches = calculationCutRequireConnectedBranches[cutScheme];
  If[! BooleanQ[requireConnectedBranches],
    Return[Failure[
      "CutSchemeBranchConnectivityRequired",
      <|"CutScheme" -> cutScheme|>
    ]]
  ];
  partitions = cutGraphEnumeratePartitions[
    forwardGraph,
    cuttableEdgeIDs,
    anchors,
    requireConnectedBranches
  ];
  If[FailureQ[partitions], Return[partitions, Module]];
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
  CutParticleIR[rawParticleID_, data_Association]
] := Module[{edgeLabel, momentumSpace},
  edgeLabel = cutGraphCanonicalLabel[edgeLabels, data["EdgeID"]];
  momentumSpace = data["MomentumPlaceholder"][[2]];
  CutParticleIR[
    {"CutParticle", edgeLabel},
    Join[
      data,
      <|
        "EdgeID" -> edgeLabel,
        "MomentumPlaceholder" -> IRMomentum[
          IRDummyMomentum[{"CutEdge", edgeLabel}],
          momentumSpace
        ],
        "StateVariable" -> CutStateVariable[
          data["StateVariable"][[1]],
          {"CutParticle", edgeLabel}
        ],
        "Provenance" -> <|
          "RawCutParticleID" -> rawParticleID,
          "RawForwardEdgeID" -> data["EdgeID"]
        |>
      |>
    ]
  ]
];

calculationCutForwardRuleIDs[vertices_List, kind_] := SortBy[
  DeleteDuplicates@Flatten[Cases[
    vertices,
    GraphVertexIR[_, data_Association] /;
      data["Kind"] === kind :> data["MemberRuleIDs"]
  ], 1],
  graphIRStableKey
];

calculationCutForwardCandidateSourceRuleIDs[vertices_List] := SortBy[
  DeleteDuplicates@Flatten[
    Cases[
      vertices,
      GraphVertexIR[_, data_Association] /;
        data["Kind"] === "Source" :> data["CandidateSourceRuleIDs"]
    ],
    1
  ],
  graphIRStableKey
];

CanonicalizeCutGraph[
  CutGraphIR[rawCutID_, data_Association]
] := Module[
  {forwardGraph, forwardData, marking, canonicalAssignments, particles,
   retainedData, tBranchLoopOrder, antiTBranchLoopOrder},
  forwardGraph = data["ForwardGraph"];
  forwardData = cutGraphForwardData[forwardGraph];
  marking = cutGraphCanonicalizeMarking[
    forwardGraph,
    data["CutSchemeID"],
    data["RawVertexBranches"],
    data["RawCutEdgeMarks"]
  ];
  If[marking === $Failed, Return[$Failed]];
  canonicalAssignments = marking["CutEdgeMarks"] /.
    CutEdgeMark[edgeID_, ruleID_] :> CutEdgeAssignment[edgeID, ruleID];
  particles = SortBy[
    calculationCanonicalCutParticle[marking["ForwardEdgeLabels"], #] & /@
      data["RawCutParticles"],
    #[[2]]["EdgeID"] &
  ];
  tBranchLoopOrder = marking["TBranchLoopOrder"];
  antiTBranchLoopOrder = marking["AntiTBranchLoopOrder"];
  retainedData = KeyDrop[
    data,
    {"RawVertexBranches", "RawCutEdgeMarks", "RawCutParticles"}
  ];
  CutGraphIR[
    rawCutID,
    Join[
      retainedData,
      <|
        "TVertexLabels" -> marking["TVertexLabels"],
        "AntiTVertexLabels" -> marking["AntiTVertexLabels"],
        "CutEdgeLabels" -> marking["CutEdgeLabels"],
        "TVirtualEdgeLabels" -> marking["TVirtualEdgeLabels"],
        "AntiTVirtualEdgeLabels" -> marking["AntiTVirtualEdgeLabels"],
        "CutEdgeAssignments" -> canonicalAssignments,
        "CutParticles" -> particles,
        "TBranchLoopOrder" -> tBranchLoopOrder,
        "AntiTBranchLoopOrder" -> antiTBranchLoopOrder,
        "ContributionMetadata" -> contributionMetadata[
          Length[particles],
          tBranchLoopOrder,
          antiTBranchLoopOrder,
          Lookup[retainedData, "ForwardGraphLoopOrder", Missing["NotSpecified"]],
          Lookup[retainedData, "PerturbativeOrder", Missing["NotSpecified"]]
        ],
        "ForwardVertexLabels" -> marking["ForwardVertexLabels"],
        "ForwardEdgeLabels" -> marking["ForwardEdgeLabels"],
        "BulkRuleIDs" -> calculationCutForwardRuleIDs[
          forwardData["Vertices"],
          "Bulk"
        ],
        "CandidateSourceRuleIDs" ->
          calculationCutForwardCandidateSourceRuleIDs[forwardData["Vertices"]],
        "CutRuleIDs" -> SortBy[
          DeleteDuplicates[canonicalAssignments[[All, 2]]],
          graphIRStableKey
        ],
        "CutOrbitMultiplicity" -> 1,
        "WeightFactors" -> <|
          "DiagramCombinatorialFactor" -> data["DiagramCombinatorialFactor"],
          "CutOrbitMultiplicity" -> 1
        |>,
        "CanonicalContent" -> marking["CanonicalContent"],
        "Provenance" -> Join[
          data["Provenance"],
          <|
            "RawCutID" -> rawCutID,
            "RawVertexBranches" -> data["RawVertexBranches"],
            "RawCutEdgeMarks" -> data["RawCutEdgeMarks"]
          |>
        ]
      |>
    ]
  ]
];

CutGraphCanonicalContent[CutGraphIR[_, data_Association]] :=
  data["CanonicalContent"];

calculationCutSetOrbitMultiplicity[
  CutGraphIR[cutGraphID_, data_Association],
  multiplicity_Integer
] := CutGraphIR[
  cutGraphID,
  Join[
    data,
    <|
      "CutOrbitMultiplicity" -> multiplicity,
      "WeightFactors" -> Join[
        data["WeightFactors"],
        <|"CutOrbitMultiplicity" -> multiplicity|>
      ]
    |>
  ]
];

BuildCutGraphRecords[
  problem_CompiledMatrixElementProblem,
  forwardGraph_ForwardGraphIR,
  cutScheme_CutScheme
] := Module[{rawCuts, canonicalCuts, orbits},
  rawCuts = EnumeratePhysicalCuts[problem, forwardGraph, cutScheme];
  If[FailureQ[rawCuts], Return[rawCuts]];
  canonicalCuts = CanonicalizeCutGraph /@ rawCuts;
  If[! FreeQ[canonicalCuts, $Failed | _Failure], Return[$Failed]];
  orbits = GatherBy[canonicalCuts, CutGraphCanonicalContent];
  calculationCutSetOrbitMultiplicity[First[#], Length[#]] & /@ orbits
];
