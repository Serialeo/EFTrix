(* Human-readable per-diagram/cut Bare contribution records.

   These records are diagnostic/reporting data, separate from the compact final
   BareMatrixElementIR. They are built only from objects already produced by the
   current calculation and never rerun an evaluator.

   The public representation is intentionally a List of Associations so native
   Wolfram Dataset, Select, Cases, GroupBy and KeyTake work directly. *)

ClearAll[
  bareContributionRecordFailure,
  bareContributionStableKey,
  bareContributionIndexKey,
  bareContributionTaskRegionData,
  bareContributionTaskEntry,
  bareContributionParticleDescriptor,
  bareContributionSortedParticleDescriptors,
  bareContributionBornParticleDescriptors,
  bareContributionMultisetDifference,
  bareContributionGraphTopology,
  bareContributionCutTopology,
  bareContributionLoopBasisLineDescriptors,
  bareContributionTaskIntegralView,
  bareContributionEvaluationEntry,
  bareContributionRecordsFromValidatedData,
  BuildBareContributionRecords,
  SumBareContributionResults
];

bareContributionRecordFailure[tag_,data_:<||>] := Failure[tag,data];

bareContributionStableKey[value_] :=
  ToString[Unevaluated[value],InputForm];

(* Associations are used only as transient lookup tables.  HoldComplete keeps
   structured task/cut/contribution identities as exact keys without turning
   them into a second serialized identity scheme. *)
bareContributionIndexKey[value_] := HoldComplete[value];

bareContributionTaskRegionData[
  task_IntegralTaskIR
] := Module[{metadata,regionData,region,regionID},
  metadata=task[[2,"ContributionIdentity","ContributionMetadata"]];
  regionData=Lookup[task[[2]],"RegionExpansion",None];
  region=If[AssociationQ[regionData],Lookup[regionData,"Region",None],None];
  regionID=Replace[
    region,
    ScalingRegion[id_,_Association]:>id,
    {0}
  ];
  <|
    "SubtractionRegion"->Lookup[metadata,"SubtractionRegion","None"],
    "RegionID"->If[MatchQ[regionID,_ScalingRegion|None],None,regionID],
    "SubtractionTargets"->If[
      AssociationQ[regionData],
      Lookup[regionData,"SubtractionTargets",{}],
      {}
    ]
  |>
];

bareContributionTaskEntry[
  task_IntegralTaskIR
] := Module[{provenance,diagram,cutID,region,key},
  provenance=Lookup[task[[2]],"Provenance",<||>];
  diagram=Lookup[provenance,"QGRAFDiagramNumber",Missing["NotSpecified"]];
  cutID=Lookup[provenance,"CutGraphID",Missing["NotSpecified"]];
  region=bareContributionTaskRegionData[task];
  If[
    MissingQ[diagram] || MissingQ[cutID],
    Return[
      bareContributionRecordFailure[
        "DiagramAndCutProvenanceRequired",
        <|"Task"->HoldForm[task]|>
      ],
      Module
    ]
  ];
  key={
    diagram,
    cutID,
    region["SubtractionRegion"],
    region["RegionID"],
    region["SubtractionTargets"]
  };
  <|
    "Task"->task,
    "ContributionKey"->key,
    "RegionData"->region
  |>
];

bareContributionParticleDescriptor[
  CutParticleIR[_,data_Association]
] := <|
  "Field"->Lookup[data,"Field",Missing["NotSpecified"]],
  "Mode"->Lookup[data,"Mode",Missing["NotSpecified"]],
  "Sector"->Lookup[data,"Sector",Missing["NotSpecified"]]
|>;
bareContributionParticleDescriptor[_] :=
  Missing["InvalidCutParticle"];

bareContributionSortedParticleDescriptors[
  cut_CutGraphIR
] := SortBy[
  bareContributionParticleDescriptor /@ Lookup[cut[[2]],"CutParticles",{}],
  bareContributionStableKey
];

bareContributionBornParticleDescriptors[None] :=
  Missing["BornReferenceNotProvided"];

bareContributionBornParticleDescriptors[bornCuts_List] := Module[
  {signatures},
  If[
    bornCuts==={} || !AllTrue[bornCuts,MatchQ[#,_CutGraphIR]&],
    Return[
      bareContributionRecordFailure["ExplicitBornCutReferenceRequired"],
      Module
    ]
  ];
  signatures=DeleteDuplicates[
    bareContributionSortedParticleDescriptors /@ bornCuts
  ];
  If[
    Length[signatures]=!=1,
    bareContributionRecordFailure[
      "AmbiguousBornParticleContent",
      <|"BornParticleSignatures"->signatures|>
    ],
    First[signatures]
  ]
];

bareContributionMultisetDifference[
  current_List,
  reference_List
] := Module[{remaining=current,position},
  Do[
    position=FirstPosition[remaining,item,Missing["NotFound"]];
    If[
      MissingQ[position],
      Return[
        bareContributionRecordFailure[
          "BornParticleContentMismatch",
          <|
            "CurrentParticles"->current,
            "BornParticles"->reference,
            "MissingBornParticle"->item
          |>
        ],
        Module
      ]
    ];
    remaining=Delete[remaining,position],
    {item,reference}
  ];
  remaining
];

bareContributionGraphTopology[
  cut_CutGraphIR
] := Module[{forward,data,vertices,edges},
  forward=cut[[2,"ForwardGraph"]];
  If[
    !MatchQ[forward,_ForwardGraphIR],
    Return[bareContributionRecordFailure["ForwardGraphRequired"],Module]
  ];
  data=forward[[2]];
  vertices=Replace[
    Lookup[data,"Vertices",{}],
    GraphVertexIR[id_,vertexData_Association]:>
      <|
        "VertexNumber"->id,
        "Kind"->Lookup[vertexData,"Kind",Missing["NotSpecified"]],
        "ContourBranch"->Lookup[
          vertexData,
          "ContourBranch",
          Missing["NotSpecified"]
        ],
        "Fields"->Lookup[vertexData,"Fields",{}],
        "PerturbativeOrder"->Lookup[
          vertexData,
          "PerturbativeOrder",
          Missing["NotSpecified"]
        ]
      |>,
    {1}
  ];
  edges=Replace[
    Lookup[data,"Edges",{}],
    GraphEdgeIR[id_,edgeData_Association]:>
      <|
        "EdgeNumber"->id,
        "SourceVertex"->Lookup[
          edgeData,
          "Source",
          Missing["NotSpecified"]
        ],
        "TargetVertex"->Lookup[
          edgeData,
          "Target",
          Missing["NotSpecified"]
        ],
        "Field"->Lookup[edgeData,"Field",Missing["NotSpecified"]],
        "Sector"->Lookup[edgeData,"Sector",Missing["NotSpecified"]]
      |>,
    {1}
  ];
  <|
    "LoopOrder"->Lookup[data,"LoopOrder",Missing["NotSpecified"]],
    "PerturbativeOrder"->Lookup[
      data,
      "PerturbativeOrder",
      Missing["NotSpecified"]
    ],
    "CombinatorialFactor"->Lookup[
      data,
      "CombinatorialFactor",
      Missing["NotSpecified"]
    ],
    "QGRAFRawSign"->Lookup[
      data,
      "QGRAFRawSign",
      Missing["NotSpecified"]
    ],
    "ConnectedComponentCount"->Lookup[
      data,
      "ConnectedComponentCount",
      Missing["NotSpecified"]
    ],
    "Vertices"->vertices,
    "Edges"->edges
  |>
];

bareContributionCutTopology[
  cut_CutGraphIR
] := Module[
  {
    data=cut[[2]],provenance,branches,marks,branchRules,
    vertexBranches,cutEdges,cutEdgeNumbers,forward,edges,
    virtualEdgeRecord,virtualEdges,tVirtual,antiTVirtual
  },
  provenance=Lookup[data,"Provenance",<||>];
  branches=Lookup[provenance,"RawVertexBranches",{}];
  marks=Lookup[provenance,"RawCutEdgeMarks",{}];

  If[
    !MatchQ[branches,{___BranchAssignment}] ||
      !MatchQ[marks,{___CutEdgeMark}],
    Return[
      bareContributionRecordFailure[
        "ReadableCutTopologyProvenanceRequired"
      ],
      Module
    ]
  ];

  branchRules=Cases[
    branches,
    BranchAssignment[vertex_,branch_]:>(vertex->branch)
  ];
  vertexBranches=Cases[
    branches,
    BranchAssignment[vertex_,branch_]:>
      <|"VertexNumber"->vertex,"Branch"->branch|>
  ];
  cutEdges=Cases[
    marks,
    CutEdgeMark[edge_,rule_]:>
      <|"EdgeNumber"->edge,"CutRuleID"->rule|>
  ];
  cutEdgeNumbers=Lookup[cutEdges,"EdgeNumber",{}];

  forward=data["ForwardGraph"];
  If[
    !MatchQ[forward,_ForwardGraphIR],
    Return[bareContributionRecordFailure["ForwardGraphRequired"],Module]
  ];
  edges=Lookup[forward[[2]],"Edges",{}];

  virtualEdgeRecord[
    GraphEdgeIR[id_,edgeData_Association]
  ] := <|
    "EdgeNumber"->id,
    "SourceVertex"->Lookup[
      edgeData,
      "Source",
      Missing["NotSpecified"]
    ],
    "TargetVertex"->Lookup[
      edgeData,
      "Target",
      Missing["NotSpecified"]
    ],
    "Field"->Lookup[edgeData,"Field",Missing["NotSpecified"]],
    "Sector"->Lookup[edgeData,"Sector",Missing["NotSpecified"]]
  |>;

  virtualEdges=Select[
    edges,
    MatchQ[#,_GraphEdgeIR] && !MemberQ[cutEdgeNumbers,First[#]]&
  ];

  tVirtual=Select[
    virtualEdges,
    Function[edge,
      With[
        {
          source=Lookup[edge[[2]],"Source",Missing["NotSpecified"]],
          target=Lookup[edge[[2]],"Target",Missing["NotSpecified"]]
        },
        Replace[source,branchRules,{0}]==="T" &&
          Replace[target,branchRules,{0}]==="T"
      ]
    ]
  ];

  antiTVirtual=Select[
    virtualEdges,
    Function[edge,
      With[
        {
          source=Lookup[edge[[2]],"Source",Missing["NotSpecified"]],
          target=Lookup[edge[[2]],"Target",Missing["NotSpecified"]]
        },
        Replace[source,branchRules,{0}]==="AntiT" &&
          Replace[target,branchRules,{0}]==="AntiT"
      ]
    ]
  ];

  If[
    Length[tVirtual]+Length[antiTVirtual]=!=Length[virtualEdges],
    Return[
      bareContributionRecordFailure[
        "UnclassifiedVirtualGraphEdge",
        <|
          "VirtualEdges"->virtualEdges,
          "TBranchVirtualEdges"->tVirtual,
          "AntiTBranchVirtualEdges"->antiTVirtual
        |>
      ],
      Module
    ]
  ];

  <|
    "VertexBranches"->vertexBranches,
    "CutEdges"->cutEdges,
    "TVirtualEdges"->(virtualEdgeRecord/@tVirtual),
    "AntiTVirtualEdges"->(virtualEdgeRecord/@antiTVirtual)
  |>
];

bareContributionLoopBasisLineDescriptors[
  task_IntegralTaskIR,
  cut_CutGraphIR
] := Module[
  {
    bases,labels,forward,edges,labelPairs,labelIndex,edgeIDs,edgeIndex,
    describe,describeBranch,tLines,antiTLines
  },
  bases=task[[2,"Cut","MomentumBases"]];
  labels=Lookup[cut[[2]],"ForwardEdgeLabels",{}];
  forward=cut[[2,"ForwardGraph"]];
  If[
    !AssociationQ[bases] ||
      !MatchQ[forward,_ForwardGraphIR] ||
      !ListQ[labels],
    Return[
      bareContributionRecordFailure[
        "VirtualLoopBasisTopologyRequired"
      ],
      Module
    ]
  ];
  edges=Lookup[forward[[2]],"Edges",{}];
  labelPairs=Cases[
    labels,
    CanonicalGraphLabel[rawID_,label_]:>
      (bareContributionIndexKey[label]->rawID)
  ];
  edgeIDs=Cases[
    edges,
    GraphEdgeIR[id_,_Association]:>id
  ];
  If[
    Length[labelPairs]=!=Length[labels] ||
      !DuplicateFreeQ[First/@labelPairs] ||
      Length[edgeIDs]=!=Length[edges] ||
      !DuplicateFreeQ[edgeIDs],
    Return[
      bareContributionRecordFailure[
        "DistinctVirtualLoopTopologyIndexRequired"
      ],
      Module
    ]
  ];
  labelIndex=Association[labelPairs];
  edgeIndex=AssociationThread[
    bareContributionIndexKey/@edgeIDs,
    edges
  ];

  describe[
    MomentumBasisElement[edgeLabel_,_],
    branch_String
  ] := Module[{rawID,edge},
    rawID=Lookup[
      labelIndex,
      bareContributionIndexKey[edgeLabel],
      Missing["NotFound"]
    ];
    If[MissingQ[rawID],
      Return[
        bareContributionRecordFailure[
          "VirtualLoopBasisEdgeMappingFailed",
          <|"Branch"->branch|>
        ],
        Module
      ]
    ];
    edge=Lookup[
      edgeIndex,
      bareContributionIndexKey[rawID],
      Missing["NotFound"]
    ];
    If[
      MissingQ[edge],
      bareContributionRecordFailure[
        "VirtualLoopBasisGraphEdgeNotFound",
        <|"Branch"->branch,"EdgeNumber"->rawID|>
      ],
      <|
        "EdgeNumber"->rawID,
        "Branch"->branch,
        "Field"->Lookup[
          edge[[2]],
          "Field",
          Missing["NotSpecified"]
        ],
        "Sector"->Lookup[
          edge[[2]],
          "Sector",
          Missing["NotSpecified"]
        ]
      |>
    ]
  ];
  describe[_,branch_String] :=
    bareContributionRecordFailure[
      "VirtualLoopMomentumBasisElementRequired",
      <|"Branch"->branch|>
    ];

  describeBranch[key_,branch_] := Module[{basis,records,failure},
    basis=Lookup[bases,key,Missing["NotSpecified"]];
    If[
      !ListQ[basis],
      Return[
        bareContributionRecordFailure[
          "VirtualLoopMomentumBasisRequired",
          <|"Branch"->branch|>
        ],
        Module
      ]
    ];
    records=describe[#,branch]&/@basis;
    failure=SelectFirst[records,FailureQ,None];
    If[FailureQ[failure],failure,records]
  ];

  tLines=describeBranch["T","T"];
  If[FailureQ[tLines],Return[tLines,Module]];
  antiTLines=describeBranch["AntiT","AntiT"];
  If[FailureQ[antiTLines],Return[antiTLines,Module]];

  Join[tLines,antiTLines]
];

bareContributionTaskIntegralView[
  task_IntegralTaskIR,
  index_Integer
] := Module[{data=task[[2]],integration,regulators,transforms},
  integration=data["Integration"];
  regulators=data["Regulators"];
  transforms=data["Transforms"];
  <|
    "TaskIndexWithinContribution"->index,
    "Integrand"->data["Expression"],
    "IntegrationVariables"->integration["Variables"],
    "Dimension"->integration["Dimension"],
    "Measure"->integration["Measure"],
    "SupportFactors"->integration["SupportFactors"],
    "DeclaredSubintegrals"->integration["DeclaredSubintegrals"],
    "PolePrescriptions"->data["Poles"],
    "RegulatorFactors"->regulators["Factors"],
    "MeasurementFactors"->transforms["MeasurementFactors"]
  |>
];

bareContributionEvaluationEntry[
  evaluation_BareIntegralEvaluationIR,
  sources_List,
  taskKeyByID_Association
] := Module[{sourceIDs,indexKeys,keys},
  sourceIDs=Lookup[sources,"ID"];
  indexKeys=bareContributionIndexKey/@sourceIDs;
  If[
    !AllTrue[indexKeys,KeyExistsQ[taskKeyByID,#]&],
    Return[
      bareContributionRecordFailure[
        "EvaluationSourceTaskNotFound",
        <|"SourceTaskIDs"->sourceIDs|>
      ],
      Module
    ]
  ];

  keys=DeleteDuplicates[Lookup[taskKeyByID,indexKeys]];
  If[
    Length[keys]=!=1,
    bareContributionRecordFailure[
      "EvaluationCrossesGraphContributionBoundary",
      <|
        "EvaluationKind"->Lookup[
          evaluation[[2]],
          "EvaluationKind",
          Missing["NotSpecified"]
        ],
        "ContributionKeys"->keys
      |>
    ],
    <|
      "ContributionKey"->First[keys],
      "Evaluation"->evaluation
    |>
  ]
];

bareContributionRecordsFromValidatedData[
  sourceData_Association,
  evaluationData_Association,
  cuts_List,
  bornCuts_:None
] := Module[
  {
    tasks,evaluations,sourceLists,taskEntries,taskKeys,taskGroups,
    taskIndexKeys,taskKeyByID,evaluationEntries,evaluationIndex,
    evaluationFailure,classifications,classificationIDs,classificationByCutID,
    bornParticles,cutIDs,cutIndexData,cutByID,cutsByDiagram,
    diagramCutIndexByCutID,recordForGroup,records,failure
  },

  tasks=sourceData["Tasks"];
  evaluations=evaluationData["Evaluations"];
  sourceLists=evaluationData["SourceBindings"];

  If[
    !AllTrue[cuts,MatchQ[#,_CutGraphIR]&],
    Return[
      bareContributionRecordFailure[
        "IntegralTasksEvaluationsAndCutsRequired"
      ],
      Module
    ]
  ];

  taskEntries=bareContributionTaskEntry/@tasks;
  failure=SelectFirst[taskEntries,FailureQ,None];
  If[FailureQ[failure],Return[failure,Module]];
  taskKeys=Lookup[taskEntries,"ContributionKey"];
  taskGroups=Values@GroupBy[
    taskEntries,
    bareContributionIndexKey[Lookup[#,"ContributionKey"]]&
  ];

  taskIndexKeys=bareContributionIndexKey/@sourceData["InputIDs"];
  taskKeyByID=AssociationThread[taskIndexKeys,taskKeys];

  evaluationEntries=MapThread[
    bareContributionEvaluationEntry[
      #1,
      #2,
      taskKeyByID
    ]&,
    {evaluations,sourceLists}
  ];
  evaluationFailure=SelectFirst[evaluationEntries,FailureQ,None];
  If[FailureQ[evaluationFailure],Return[evaluationFailure,Module]];
  evaluationIndex=Map[
    Lookup[#,"Evaluation"]&,
    GroupBy[
      evaluationEntries,
      bareContributionIndexKey[Lookup[#,"ContributionKey"]]&
    ]
  ];

  classifications=If[
    bornCuts===None,
    {},
    ClassifyCutContributions[cuts,bornCuts]
  ];
  If[FailureQ[classifications],Return[classifications,Module]];

  classificationByCutID=If[
    classifications==={},
    <||>,
    classificationIDs=Lookup[
      classifications,
      "CutGraphID",
      Missing["NotSpecified"]
    ];
    If[
      AnyTrue[classificationIDs,MissingQ] ||
        !DuplicateFreeQ[classificationIDs],
      Return[
        bareContributionRecordFailure[
          "DistinctContributionClassificationCutIDsRequired"
        ],
        Module
      ]
    ];
    AssociationThread[
      bareContributionIndexKey/@classificationIDs,
      classifications
    ]
  ];

  bornParticles=bareContributionBornParticleDescriptors[bornCuts];
  If[FailureQ[bornParticles],Return[bornParticles,Module]];

  cutIDs=First/@cuts;
  If[
    !DuplicateFreeQ[cutIDs],
    Return[
      bareContributionRecordFailure["DistinctCutGraphIDsRequired"],
      Module
    ]
  ];
  cutIndexData=MapIndexed[
    Function[{cut,index},
      Module[{forward,diagram},
        forward=cut[[2,"ForwardGraph"]];
        diagram=If[
          MatchQ[forward,_ForwardGraphIR],
          Lookup[
            forward[[2,"Provenance"]],
            "QGRAFDiagramNumber",
            Missing["NotSpecified"]
          ],
          Missing["NotSpecified"]
        ];
        <|
          "Cut"->cut,
          "CutIndex"->First[index],
          "DiagramNumber"->diagram
        |>
      ]
    ],
    cuts
  ];
  cutByID=AssociationThread[
    bareContributionIndexKey/@cutIDs,
    cutIndexData
  ];
  cutsByDiagram=GroupBy[
    cutIndexData,
    bareContributionIndexKey[Lookup[#,"DiagramNumber"]]&
  ];
  diagramCutIndexByCutID=Association@Flatten[
    Map[
      Function[group,
        MapIndexed[
          Function[{entry,index},
            bareContributionIndexKey[entry["Cut"][[1]]] -> First[index]
          ],
          group
        ]
      ],
      Values[cutsByDiagram]
    ]
  ];

  recordForGroup[group_List] := Module[
    {
      groupTasks,key,diagram,cutID,regionData,cutEntry,cut,metadata,
      classification,cutParticles,additionalParticles,
      taskViews,evaluationGroup,result,topology,cutTopology,
      tVirtualLines,antiTVirtualLines,virtualLines,
      loopBasisLines,tLoopBasisLines,antiTLoopBasisLines,
      tags,diagramCutIndex,regionID
    },

    groupTasks=Lookup[group,"Task"];
    key=Lookup[First[group],"ContributionKey"];
    {diagram,cutID}=Take[key,2];
    regionData=Lookup[First[group],"RegionData"];
    regionID=regionData["RegionID"];

    cutEntry=Lookup[
      cutByID,
      bareContributionIndexKey[cutID],
      Missing["NotFound"]
    ];
    If[
      MissingQ[cutEntry],
      Return[
        bareContributionRecordFailure[
          "CutGraphForIntegralTaskNotFound",
          <|"DiagramNumber"->diagram|>
        ],
        Module
      ]
    ];
    cut=cutEntry["Cut"];

    metadata=First[groupTasks][[
      2,
      "ContributionIdentity",
      "ContributionMetadata"
    ]];

    If[
      !AllTrue[
        groupTasks,
        SameQ[
          #[[2,"ContributionIdentity","ContributionMetadata"]],
          metadata
        ]&
      ],
      Return[
        bareContributionRecordFailure[
          "ContributionMetadataMismatchWithinGraphRecord",
          <|"DiagramNumber"->diagram|>
        ],
        Module
      ]
    ];

    classification=If[
      classificationByCutID===<||>,
      Missing["BornReferenceNotProvided"],
      Lookup[
        classificationByCutID,
        bareContributionIndexKey[cutID],
        Missing["NotFound"]
      ]
    ];
    If[MissingQ[classification] && classificationByCutID =!= <||>,
      Return[
        bareContributionRecordFailure[
          "ContributionClassificationNotFound",
          <|"DiagramNumber"->diagram|>
        ],
        Module
      ]
    ];

    cutParticles=bareContributionSortedParticleDescriptors[cut];
    additionalParticles=If[
      MissingQ[bornParticles],
      bornParticles,
      bareContributionMultisetDifference[cutParticles,bornParticles]
    ];
    If[FailureQ[additionalParticles],Return[additionalParticles,Module]];
    If[
      AssociationQ[classification] &&
        ListQ[additionalParticles] &&
        Length[additionalParticles]=!=
          classification["AdditionalFinalStateMultiplicity"],
      Return[
        bareContributionRecordFailure[
          "BornParticleMultiplicityMismatch",
          <|
            "DiagramNumber"->diagram,
            "ClassifiedAdditionalMultiplicity"->
              classification["AdditionalFinalStateMultiplicity"],
            "ParticleDifference"->additionalParticles
          |>
        ],
        Module
      ]
    ];

    taskViews=MapIndexed[
      bareContributionTaskIntegralView[#1,First[#2]]&,
      groupTasks
    ];

    evaluationGroup=Lookup[
      evaluationIndex,
      bareContributionIndexKey[key],
      {}
    ];
    If[
      evaluationGroup==={},
      Return[
        bareContributionRecordFailure[
          "IntegratedResultForGraphContributionNotFound",
          <|"DiagramNumber"->diagram|>
        ],
        Module
      ]
    ];

    result=canonicalizeIR[
      IRSum[(#[[2,"Expression"]]&) /@ evaluationGroup]
    ];
    topology=bareContributionGraphTopology[cut];
    If[FailureQ[topology],Return[topology,Module]];
    cutTopology=bareContributionCutTopology[cut];
    If[FailureQ[cutTopology],Return[cutTopology,Module]];

    tVirtualLines=(
      Append[#,"Branch"->"T"]&
    )/@cutTopology["TVirtualEdges"];
    antiTVirtualLines=(
      Append[#,"Branch"->"AntiT"]&
    )/@cutTopology["AntiTVirtualEdges"];
    virtualLines=Join[tVirtualLines,antiTVirtualLines];

    If[
      !SameQ@@(#[[2,"Cut","MomentumBases"]]&/@groupTasks),
      Return[
        bareContributionRecordFailure[
          "VirtualLoopBasisMismatchWithinContribution",
          <|"DiagramNumber"->diagram|>
        ],
        Module
      ]
    ];
    loopBasisLines=bareContributionLoopBasisLineDescriptors[
      First[groupTasks],
      cut
    ];
    If[FailureQ[loopBasisLines],Return[loopBasisLines,Module]];

    tLoopBasisLines=Select[
      loopBasisLines,
      Lookup[#,"Branch",None]==="T"&
    ];
    antiTLoopBasisLines=Select[
      loopBasisLines,
      Lookup[#,"Branch",None]==="AntiT"&
    ];

    If[
      AssociationQ[classification] &&
        Length[loopBasisLines]=!=
          classification["VirtualCorrectionLoopOrder"],
      Return[
        bareContributionRecordFailure[
          "VirtualLoopBasisOrderMismatch",
          <|
            "DiagramNumber"->diagram,
            "VirtualCorrectionLoopOrder"->
              classification["VirtualCorrectionLoopOrder"],
            "VirtualLoopBasisLines"->loopBasisLines
          |>
        ],
        Module
      ]
    ];

    If[
      AssociationQ[Lookup[metadata,"BranchLoopOrders",None]] &&
        (
          Length[tLoopBasisLines]=!=
            Lookup[metadata["BranchLoopOrders"],"T",Missing["NotSpecified"]] ||
          Length[antiTLoopBasisLines]=!=
            Lookup[
              metadata["BranchLoopOrders"],
              "AntiT",
              Missing["NotSpecified"]
            ]
        ),
      Return[
        bareContributionRecordFailure[
          "VirtualLoopBasisBranchOrderMismatch",
          <|
            "DiagramNumber"->diagram,
            "BranchLoopOrders"->metadata["BranchLoopOrders"],
            "VirtualLoopBasisLines"->loopBasisLines
          |>
        ],
        Module
      ]
    ];

    diagramCutIndex=Lookup[
      diagramCutIndexByCutID,
      bareContributionIndexKey[cutID],
      Missing["NotFound"]
    ];
    If[
      MissingQ[diagramCutIndex],
      Return[
        bareContributionRecordFailure[
          "DiagramCutIndexNotFound",
          <|"DiagramNumber"->diagram,"CutGraphID"->cutID|>
        ],
        Module
      ]
    ];

    tags=DeleteDuplicates@Join[
      If[
        AssociationQ[classification],
        {classification["WholeContributionClass"]},
        {}
      ],
      Lookup[metadata,"Tags",{}],
      If[
        regionData["SubtractionRegion"]==="None",
        {},
        {regionData["SubtractionRegion"]}
      ]
    ];

    <|
      "DiagramNumber"->diagram,
      "CutIndex"->cutEntry["CutIndex"],
      "DiagramCutIndex"->diagramCutIndex,
      "LoopOrder"->Lookup[
        metadata,
        "ForwardGraphLoopOrder",
        Missing["NotSpecified"]
      ],
      "ContributionClass"->If[
        AssociationQ[classification],
        classification["WholeContributionClass"],
        Missing["BornReferenceNotProvided"]
      ],
      "CorrectionOrder"->If[
        AssociationQ[classification],
        classification["CorrectionOrder"],
        Missing["BornReferenceNotProvided"]
      ],
      "VirtualCorrectionLoopOrder"->If[
        AssociationQ[classification],
        classification["VirtualCorrectionLoopOrder"],
        Missing["BornReferenceNotProvided"]
      ],
      "BranchLoopOrders"->Lookup[
        metadata,
        "BranchLoopOrders",
        Missing["NotSpecified"]
      ],
      "AdditionalFinalStateMultiplicity"->If[
        AssociationQ[classification],
        classification["AdditionalFinalStateMultiplicity"],
        Missing["BornReferenceNotProvided"]
      ],
      "PerturbativeOrder"->Lookup[
        metadata,
        "PerturbativeOrder",
        Missing["NotSpecified"]
      ],
      "SubtractionRegion"->regionData["SubtractionRegion"],
      "RegionID"->regionID,
      "Tags"->tags,
      "CutParticles"->cutParticles,
      "AdditionalRealEmissions"->additionalParticles,
      "UncutLines"->virtualLines,
      "VirtualLoopBasisLines"->loopBasisLines,
      "FeynmanGraph"->topology,
      "CutTopology"->cutTopology,
      "TaskIntegrals"->taskViews,
      "IntegralResult"->result
    |>
  ];

  records=recordForGroup/@taskGroups;
  failure=SelectFirst[records,FailureQ,None];
  If[FailureQ[failure],
    failure,
    SortBy[
      records,
      {
        Lookup[#,"DiagramNumber",Infinity]&,
        Lookup[#,"DiagramCutIndex",Infinity]&,
        bareContributionStableKey[
          Lookup[#,"SubtractionRegion","None"]
        ]&,
        bareContributionStableKey[
          Lookup[#,"RegionID",None]
        ]&
      }
    ]
  ]
];

BuildBareContributionRecords[
  tasks_List,
  evaluations_List,
  cuts_List,
  bornCuts_:None
] := Module[{sourceData,evaluationData,coverageCheck},
  sourceData=bareTaskCollectionValidationData[tasks];
  If[FailureQ[sourceData],Return[sourceData,Module]];

  evaluationData=bareEvaluationValidationData[evaluations];
  If[FailureQ[evaluationData],Return[evaluationData,Module]];

  coverageCheck=bareCheckEvaluationSourceCoverage[
    sourceData,
    evaluationData
  ];
  If[FailureQ[coverageCheck],Return[coverageCheck,Module]];

  bareContributionRecordsFromValidatedData[
    sourceData,
    evaluationData,
    cuts,
    bornCuts
  ]
];

BuildBareContributionRecords[___] :=
  bareContributionRecordFailure[
    "IntegralTasksEvaluationsAndCutsRequired"
  ];

SumBareContributionResults[records_List] := Module[{results},
  If[
    !AllTrue[
      records,
      AssociationQ[#] && KeyExistsQ[#,"IntegralResult"]&
    ],
    Return[
      bareContributionRecordFailure["BareContributionRecordListRequired"],
      Module
    ]
  ];
  results=Lookup[records,"IntegralResult"];
  canonicalizeIR[IRSum[results]]
];
SumBareContributionResults[_] :=
  bareContributionRecordFailure["BareContributionRecordListRequired"];
