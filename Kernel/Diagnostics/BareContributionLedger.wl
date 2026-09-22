(* Human-readable per-diagram/cut Bare contribution records.

   These records are diagnostic/reporting data, separate from the compact final
   BareMatrixElementIR. They are built only from objects already produced by the
   current calculation and never rerun an evaluator.

   The ledger contains two lists of Associations: per-cut contributions and
   once-owned integrated groups. Both support Dataset/Select/GroupBy directly. *)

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
  bareContributionIntegralGroup,
  bareContributionLedgerFromValidatedData,
  BuildBareContributionLedger,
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
] := bareContributionGraphTopology[cut[[2,"ForwardGraph"]]];
bareContributionGraphTopology[
  forward_
] := Module[{data,vertices,edges},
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

(* Each actually evaluated sum has one result owner. Locations are readable
   ledger row/task numbers, never source IDs or evaluator object trees. *)
bareContributionIntegralGroup[
  evaluation_BareIntegralEvaluationIR,
  sources_List,
  taskLocations_Association
] := Module[{locations,groups,indexKeys},
  indexKeys=bareContributionIndexKey/@Lookup[sources,"ID"];
  If[!AllTrue[indexKeys,KeyExistsQ[taskLocations,#]&],
    Return[bareContributionRecordFailure["EvaluationSourceTaskNotFound"],Module]];
  locations=Lookup[taskLocations,indexKeys];
  groups=GatherBy[SortBy[locations,{First,Last}],First];
  <|"SourceContributions"->Map[Function[group,<|
      "ContributionNumber"->group[[1,1]],"TaskIndices"->(Last/@group)|>],groups],
    "IntegralResult"->evaluation[[2,"Expression"]],
    "AnalyticContext"->evaluation[[2,"AnalyticContext"]]|>
];

bareContributionLedgerFromValidatedData[
  sourceData_Association,
  evaluationData_Association,
  cuts_List,
  bornCuts_:None
] := Module[
  {
    tasks,evaluations,sourceLists,taskEntries,taskGroups,
    taskLocations,integralGroups,evaluationIndex,
    evaluationFailure,classifications,classificationIDs,classificationByCutID,
    bornParticles,cutIDs,cutSignatures,cutIndexData,cutByID,cutBySignature,cutsByDiagram,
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
  taskLocations=Association@Flatten[MapIndexed[Function[{group,number},
    MapIndexed[Function[{entry,index},
      bareContributionIndexKey[entry["Task"][[1]]] -> {First[number],First[index]}],group]],taskGroups]];
  integralGroups=MapThread[bareContributionIntegralGroup[#1,#2,taskLocations]&,
    {evaluations,sourceLists}];
  evaluationFailure=SelectFirst[integralGroups,FailureQ,None];
  If[FailureQ[evaluationFailure],Return[evaluationFailure,Module]];
  integralGroups=MapIndexed[Prepend[#1,"IntegralGroupNumber"->First[#2]]&,
    SortBy[integralGroups,Lookup[#,"SourceContributions"]&]];
  evaluationIndex=Map[Last,GroupBy[Flatten[Map[Function[group,
      (#["ContributionNumber"] -> group["IntegralGroupNumber"])& /@ group["SourceContributions"]],
      integralGroups]],First],{2}];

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


  recordForGroup[group_List,number_Integer] := Module[
    {
      groupTasks,key,diagram,cutID,regionData,cutEntry,cut,metadata,
      classification,cutParticles,additionalParticles,
      taskViews,groupNumbers,topology,cutTopology,basisEdges,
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

    groupNumbers=Lookup[evaluationIndex,number,{}];
    If[groupNumbers==={},Return[bareContributionRecordFailure[
      "IntegratedResultForGraphContributionNotFound",<|"DiagramNumber"->diagram|>],Module]];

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
      "TaskIntegrals"->taskViews,
      "IntegralGroupNumbers"->groupNumbers
    |>
  ];

  records=MapIndexed[recordForGroup[#1,First[#2]]&,taskGroups];
  failure=SelectFirst[records,FailureQ,None];
  If[FailureQ[failure],failure,
    <|"Contributions"->records,"IntegralGroups"->integralGroups|>]
];

BuildBareContributionLedger[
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

  bareContributionLedgerFromValidatedData[
    sourceData,
    evaluationData,
    cuts,
    bornCuts
  ]
];

BuildBareContributionLedger[___] :=
  bareContributionRecordFailure[
    "IntegralTasksEvaluationsAndCutsRequired"
  ];

(* Selecting a proper subset of a computed sum does not determine that
   subset's integral. Require closure under the actual integrated groups and
   count each accepted group once, regardless of its number of source rows. *)
SumBareContributionResults[ledger_Association,selection_:All] := Module[
  {records,groups,numbers,selected,chosen={},members,overlap},
  If[!ContainsAll[Keys[ledger],{"Contributions","IntegralGroups"}] ||
      !ListQ[ledger["Contributions"]] || !ListQ[ledger["IntegralGroups"]],
    Return[bareContributionRecordFailure["BareContributionLedgerRequired"]]];
  records=ledger["Contributions"];groups=ledger["IntegralGroups"];
  numbers=Lookup[records,"ContributionNumber"];
  selected=If[selection===All,numbers,selection];
  If[!ListQ[selected] || !AllTrue[selected,IntegerQ] || !DuplicateFreeQ[selected] ||
      !SubsetQ[numbers,selected],
    Return[bareContributionRecordFailure["LedgerContributionSelectionRequired"]]];
  Do[
    members=Lookup[group["SourceContributions"],"ContributionNumber"];
    overlap=Intersection[members,selected];
    If[overlap=!={},
      If[!SubsetQ[selected,members],Return[bareContributionRecordFailure[
        "ContributionSelectionSplitsIntegratedGroup",<|
          "IntegralGroupNumber"->group["IntegralGroupNumber"],
          "SelectedContributions"->overlap,
          "RequiredContributions"->Complement[members,selected]|>],Module]];
      AppendTo[chosen,group["IntegralResult"]]],
    {group,groups}];
  canonicalizeIR[IRSum[chosen]]
];
SumBareContributionResults[___] := bareContributionRecordFailure["BareContributionLedgerRequired"];
