(* Human-readable per-diagram/cut Bare contribution records.

   These records are diagnostic/reporting data, separate from the compact final
   BareMatrixElementIR. They are built only from objects already produced by the
   current calculation and never rerun an evaluator.

   The ledger contains per-cut contribution records for inspecting the
   physical inputs. The integrated total is carried by BareMatrixElementIR. *)

ClearAll[
  bareContributionRecordFailure,
  bareContributionStableKey,
  bareContributionIndexKey,
  bareContributionTaskRegionData,
  bareContributionTaskEntry,
  bareContributionSortedParticleDescriptors,
  bareContributionGraphTopology,
  bareContributionCutTopology,
  bareContributionLoopBasisLineDescriptors,
  bareContributionTaskIntegralView,
  bareContributionLedgerFromValidatedData,
  BuildBareContributionLedger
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
  task_IntegralTaskIR,
  cutBySignature_Association
] := Module[{diagram,cutID,cutSignature,cutEntry,region,key},
  cutSignature=Lookup[task[[2,"ContributionIdentity"]],"CutGraphSignature",Missing["NotSpecified"]];
  cutEntry=Lookup[cutBySignature,bareContributionIndexKey[cutSignature],Missing["NotFound"]];
  cutID=If[MissingQ[cutEntry],Missing["NotSpecified"],cutEntry["Cut"][[1]]];
  If[MissingQ[cutEntry],Return[bareContributionRecordFailure["SourceCutGraphRequired"],Module]];
  diagram=cutEntry["DiagramNumber"];
  region=bareContributionTaskRegionData[task];
  If[
    MissingQ[diagram] || MissingQ[cutID],
    Return[
      bareContributionRecordFailure[
        "DiagramAndCutReferenceRequired",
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

bareContributionSortedParticleDescriptors[cut_CutGraphIR] :=
  contributionParticleContent[cut[[2,"CutParticles"]]];

bareContributionGraphTopology[
  cut_CutGraphIR
] := bareContributionGraphTopology[cut[[2,"ForwardGraph"]]];
bareContributionGraphTopology[
  forward_
] := Module[
  {
    data, rawVertices, rawEdges, vertices, vertexFields, endpoints,
    legPositions = <||>, assignmentFailures, edges
  },
  If[
    !MatchQ[forward,_ForwardGraphIR],
    Return[bareContributionRecordFailure["ForwardGraphRequired"],Module]
  ];
  data=forward[[2]];
  rawVertices=Lookup[data,"Vertices",{}];
  rawEdges=Lookup[data,"Edges",{}];
  If[
    !MatchQ[rawVertices,{___GraphVertexIR}] ||
      !MatchQ[rawEdges,{___GraphEdgeIR}],
    Return[bareContributionRecordFailure["ForwardGraphIncidenceDataRequired"],Module]
  ];
  vertices=Map[Function[vertex,
    vertex /. GraphVertexIR[id_,vertexData_Association]:>Module[
      {declaredFields,fields},
      declaredFields=Lookup[vertexData,"Fields",Missing["NotSpecified"]];
      If[
        !MatchQ[declaredFields,{{_,("Incoming"|"Outgoing")}...}],
        Return[bareContributionRecordFailure["GraphVertexFieldsRequired"]]
      ];
      fields=First/@declaredFields;
      <|
        "VertexNumber"->id,
        "Kind"->Lookup[vertexData,"Kind",Missing["NotSpecified"]],
        "ContourBranch"->Lookup[vertexData,"ContourBranch",Missing["NotSpecified"]],
        "Fields"->fields,
        "PerturbativeOrder"->Lookup[vertexData,"PerturbativeOrder",Missing["NotSpecified"]]
      |>
    ]],rawVertices];
  If[AnyTrue[vertices,FailureQ],Return[SelectFirst[vertices,FailureQ],Module]];
  If[!DuplicateFreeQ[Lookup[vertices,"VertexNumber"]],
    Return[bareContributionRecordFailure["GraphVertexNumbersMustBeUnique"],Module]];
  vertexFields=AssociationThread[Lookup[vertices,"VertexNumber"],Lookup[vertices,"Fields"]];
  endpoints=Flatten[Map[Function[edge,
    edge /. GraphEdgeIR[id_,edgeData_Association]:>Module[
      {source,target,orientation},
      source=Lookup[edgeData,"Source",Missing["NotSpecified"]];
      target=Lookup[edgeData,"Target",Missing["NotSpecified"]];
      orientation=Lookup[edgeData,"Orientation",Missing["NotSpecified"]];
      If[
        !KeyExistsQ[vertexFields,source] || !KeyExistsQ[vertexFields,target] ||
          !AssociationQ[orientation],
        Return[{bareContributionRecordFailure["GraphEdgeIncidenceDataRequired"]}]
      ];
      {
        <|"Key"->bareContributionIndexKey[{id,"Source"}],
          "Vertex"->source,"Field"->Lookup[orientation,"SourceField",Missing[]]|>,
        <|"Key"->bareContributionIndexKey[{id,"Target"}],
          "Vertex"->target,"Field"->Lookup[orientation,"TargetField",Missing[]]|>
      }
    ]],rawEdges],1];
  If[AnyTrue[endpoints,FailureQ],Return[SelectFirst[endpoints,FailureQ],Module]];
  assignmentFailures=Map[Function[vertex,Module[
    {id=vertex["VertexNumber"],fields=vertex["Fields"],incident,remaining,position},
    incident=Select[endpoints,SameQ[#1["Vertex"],id]&];
    If[Length[incident]=!=Length[fields],
      Return[bareContributionRecordFailure["GraphVertexIncidenceCardinalityMismatch",
        <|"VertexNumber"->id|>]]
    ];
    remaining=Range[Length[fields]];
    Do[
      position=SelectFirst[remaining,SameQ[fields[[#1]],endpoint["Field"]]&,Missing[]];
      If[MissingQ[position],
        Return[bareContributionRecordFailure["GraphEdgeEndpointFieldMismatch",
          <|"VertexNumber"->id,"Field"->endpoint["Field"]|>]]
      ];
      AssociateTo[legPositions,endpoint["Key"]->position];
      remaining=DeleteCases[remaining,position,{1},1],
      {endpoint,incident}
    ];
    None
  ]],vertices];
  If[AnyTrue[assignmentFailures,FailureQ],
    Return[SelectFirst[assignmentFailures,FailureQ],Module]];
  edges=Map[Function[edge,
    edge /. GraphEdgeIR[id_,edgeData_Association]:>Module[
      {source,target,sourceLeg,targetLeg},
      source=Lookup[edgeData,"Source",Missing["NotSpecified"]];
      target=Lookup[edgeData,"Target",Missing["NotSpecified"]];
      sourceLeg=Lookup[legPositions,
        bareContributionIndexKey[{id,"Source"}],Missing["NotSpecified"]];
      targetLeg=Lookup[legPositions,
        bareContributionIndexKey[{id,"Target"}],Missing["NotSpecified"]];
      If[!IntegerQ[sourceLeg] || !IntegerQ[targetLeg],
        Return[bareContributionRecordFailure["GraphEdgeEndpointLegMissing"]]
      ];
      <|
        "EdgeNumber"->id,"SourceVertex"->source,"SourceLeg"->sourceLeg,
        "TargetVertex"->target,"TargetLeg"->targetLeg,
        "Field"->Lookup[edgeData,"Field",Missing["NotSpecified"]],
        "Sector"->Lookup[edgeData,"Sector",Missing["NotSpecified"]]
      |>
    ]],rawEdges];
  If[AnyTrue[edges,FailureQ],Return[SelectFirst[edges,FailureQ],Module]];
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
    data=cut[[2]],branches,marks,branchRules,
    vertexBranches,cutEdges,cutEdgeNumbers,forward,edges,
    virtualEdgeRecord,virtualEdges,tVirtual,antiTVirtual
  },
  branches=cutGraphRawVertexBranches[cut];
  marks=cutGraphRawCutEdgeMarks[cut];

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

bareContributionLedgerFromValidatedData[
  sourceData_Association,
  graphs_GraphGenerationResult
] := Module[
  {
    cuts,graphClassification,tasks,taskEntries,taskGroups,
    classifications,classificationSignatures,classificationByCutSignature,
    bornParticles,cutIDs,cutSignatures,cutIndexData,cutByID,cutBySignature,cutsByDiagram,
    diagramCutIndexByCutID,recordForGroup,records,failure
  },

  cuts=graphGenerationResolveCuts[graphs];
  If[AnyTrue[cuts,FailureQ],Return[First@Select[cuts,FailureQ]]];
  graphClassification=graphs[[1,"Classification"]];
  tasks=sourceData["Tasks"];

  If[
    !AllTrue[cuts,MatchQ[#,_CutGraphIR]&],
    Return[
      bareContributionRecordFailure[
        "IntegralTasksEvaluationsAndGraphResultRequired"
      ],
      Module
    ]
  ];

  cutIDs=First/@cuts;
  If[
    !DuplicateFreeQ[cutIDs],
    Return[
      bareContributionRecordFailure["DistinctCutGraphIDsRequired"],
      Module
    ]
  ];
  cutSignatures=Hash[#,"SHA256"]&/@cutIDs;
  If[!DuplicateFreeQ[cutSignatures],
    Return[bareContributionRecordFailure["DistinctCutGraphSignaturesRequired"],Module]];
  cutIndexData=MapIndexed[
    Function[{cut,index},
      Module[{diagram},
        diagram=cut[[1,1,2]];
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
  cutBySignature=AssociationThread[
    bareContributionIndexKey/@cutSignatures,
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

  taskEntries=bareContributionTaskEntry[#,cutBySignature]&/@tasks;
  failure=SelectFirst[taskEntries,FailureQ,None];
  If[FailureQ[failure],Return[failure,Module]];
  taskGroups=Values@GroupBy[
    taskEntries,
    bareContributionIndexKey[Lookup[#,"ContributionKey"]]&
  ];

  taskGroups=SortBy[taskGroups,Function[group,With[{key=group[[1,"ContributionKey"]]},
    {key[[1]],diagramCutIndexByCutID[bareContributionIndexKey[key[[2]]]],
      bareContributionStableKey[Drop[key,2]]}]]];
  classifications=If[
    graphClassification===None,
    {},
    graphClassification["Contributions"]
  ];
  If[FailureQ[classifications],Return[classifications,Module]];

  classificationByCutSignature=If[
    classifications==={},
    <||>,
    classificationSignatures=Lookup[
      classifications,
      "CutGraphSignature",
      Missing["NotSpecified"]
    ];
    If[
      AnyTrue[classificationSignatures,MissingQ] ||
        !DuplicateFreeQ[classificationSignatures],
      Return[
        bareContributionRecordFailure[
          "DistinctContributionClassificationCutIDsRequired"
        ],
        Module
      ]
    ];
    AssociationThread[
      bareContributionIndexKey/@classificationSignatures,
      classifications
    ]
  ];

  bornParticles=If[graphClassification===None,Missing["BornReferenceNotProvided"],
    graphClassification["Born"]["ParticleContent"]];
  If[FailureQ[bornParticles],Return[bornParticles,Module]];


  recordForGroup[group_List,number_Integer] := Module[
    {
      groupTasks,key,diagram,cutID,regionData,cutEntry,cut,metadata,
      classification,cutParticles,additionalParticles,
      taskViews,topology,cutTopology,basisEdges,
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
      classificationByCutSignature===<||>,
      Missing["BornReferenceNotProvided"],
      Lookup[
        classificationByCutSignature,
        bareContributionIndexKey[Hash[cutID,"SHA256"]],
        Missing["NotFound"]
      ]
    ];
    If[MissingQ[classification] && classificationByCutSignature =!= <||>,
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
      contributionParticleMultisetDifference[cutParticles,bornParticles]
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

    (* Dummy momentum names may be permuted by tensor canonicalization.
       Reporting needs the actual branch/edge representatives, not those names
       or the unrelated real-cut momentum basis. *)
    basisEdges=Map[Function[task,Map[Sort,
      KeyTake[task[[2,"Cut","MomentumBases"]],{"T","AntiT"}] /.
        MomentumBasisElement[edge_,_]:>edge]],groupTasks];
    If[!SameQ@@basisEdges,Return[bareContributionRecordFailure[
      "VirtualLoopRepresentativesMismatchWithinContribution",<|"DiagramNumber"->diagram|>],Module]];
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
      "ContributionNumber"->number,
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
      "TaskIntegrals"->taskViews
    |>
  ];

  records=MapIndexed[recordForGroup[#1,First[#2]]&,taskGroups];
  failure=SelectFirst[records,FailureQ,None];
  If[FailureQ[failure],failure,
    <|"Contributions"->records|>]
];

BuildBareContributionLedger[
  tasks_List,
  evaluations_List,
  graphs_GraphGenerationResult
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

  bareContributionLedgerFromValidatedData[
    sourceData,
    graphs
  ]
];

BuildBareContributionLedger[___] :=
  bareContributionRecordFailure[
    "IntegralTasksEvaluationsAndGraphResultRequired"
  ];
