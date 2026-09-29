(* Human-readable per-diagram/cut Bare contribution records.

   These records are diagnostic/reporting data, separate from the compact final
   BareMatrixElementIR. They are built only from objects already produced by the
   current calculation and never rerun an evaluator.

   The ledger contains per-cut contribution records for inspecting the
   physical inputs. The integrated total is carried by BareMatrixElementIR. *)

ClearAll[
  bareContributionStableKey,
  bareContributionIndexKey,
  bareContributionTaskEntry,
  bareContributionSortedParticleDescriptors,
  bareContributionGraphGeometry,
  bareContributionGraphTopology,
  bareContributionCutTopology,
  bareContributionLoopBasisLineDescriptors,
  bareContributionTaskIntegralView,
  bareContributionLedgerFromSourceData,
  BuildBareContributionLedger
];

bareContributionStableKey[value_] :=
  ToString[Unevaluated[value],InputForm];

(* Associations are used only as transient lookup tables.  HoldComplete keeps
   structured task/cut/contribution identities as exact keys without turning
   them into a second serialized identity scheme. *)
bareContributionIndexKey[value_] := HoldComplete[value];

bareContributionTaskEntry[
  task_IntegralTaskIR,
  cutBySignature_Association
] := Module[{diagram,cutID,cutSignature,cutEntry,key},
  cutSignature=task[[2,"ContributionIdentity","CutGraphSignature"]];
  cutEntry=cutBySignature[bareContributionIndexKey[cutSignature]];
  cutID=cutEntry["Cut"][[1]];
  diagram=cutEntry["DiagramNumber"];
  key={diagram,cutID};
  <|
    "Task"->task,
    "ContributionKey"->key
  |>
];

bareContributionSortedParticleDescriptors[cut_CutGraphIR] :=
  contributionParticleContent[cut[[2,"CutParticles"]]];

bareContributionGraphTopology[
  cut_CutGraphIR
] := bareContributionGraphTopology[cut[[2,"ForwardGraph"]]];
bareContributionGraphGeometry[
  forward_ForwardGraphIR
] := Module[
  {
    data, rawVertices, rawEdges, vertices, endpoints,
    legPositions = <||>, edges
  },
  data=forward[[2]];
  rawVertices=data["Vertices"];
  rawEdges=data["Edges"];
  vertices=Map[Function[vertex,
    vertex /. GraphVertexIR[id_,vertexData_Association]:>Module[
      {declaredFields,fields},
      declaredFields=vertexData["Fields"];
      fields=First/@declaredFields;
      <|
        "VertexNumber"->id,
        "Kind"->vertexData["Kind"],
        "ContourBranch"->vertexData["ContourBranch"],
        "Fields"->fields,
        "PerturbativeOrder"->vertexData["PerturbativeOrder"]
      |>
    ]],rawVertices];
  endpoints=Flatten[Map[Function[edge,
    edge /. GraphEdgeIR[id_,edgeData_Association]:>Module[
      {source,target,orientation},
      source=edgeData["Source"];
      target=edgeData["Target"];
      orientation=edgeData["Orientation"];
      {
        <|"Key"->bareContributionIndexKey[{id,"Source"}],
          "Vertex"->source,"Field"->orientation["SourceField"]|>,
        <|"Key"->bareContributionIndexKey[{id,"Target"}],
          "Vertex"->target,"Field"->orientation["TargetField"]|>
      }
    ]],rawEdges],1];
  Scan[Function[vertex,Module[
    {id=vertex["VertexNumber"],fields=vertex["Fields"],incident,remaining,position},
    incident=Select[endpoints,SameQ[#1["Vertex"],id]&];
    remaining=Range[Length[fields]];
    Do[
      position=SelectFirst[remaining,SameQ[fields[[#1]],endpoint["Field"]]&,Missing[]];
      AssociateTo[legPositions,endpoint["Key"]->position];
      remaining=DeleteCases[remaining,position,{1},1],
      {endpoint,incident}
    ];
  ]],vertices];
  edges=Map[Function[edge,
    edge /. GraphEdgeIR[id_,edgeData_Association]:>Module[
      {source,target,sourceLeg,targetLeg},
      source=edgeData["Source"];
      target=edgeData["Target"];
      sourceLeg=legPositions[bareContributionIndexKey[{id,"Source"}]];
      targetLeg=legPositions[bareContributionIndexKey[{id,"Target"}]];
      <|
        "EdgeNumber"->id,"SourceVertex"->source,"SourceLeg"->sourceLeg,
        "TargetVertex"->target,"TargetLeg"->targetLeg,
        "Field"->edgeData["Field"],
        "Sector"->edgeData["Sector"]
      |>
    ]],rawEdges];
  <|"Vertices"->vertices,"Edges"->edges|>
];
bareContributionGraphTopology[forward_ForwardGraphIR] := Join[
  KeyTake[forward[[2]],{"LoopOrder","PerturbativeOrder","CombinatorialFactor",
    "QGRAFRawSign","ConnectedComponentCount"}],
  bareContributionGraphGeometry[forward]];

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
  edges=forward[[2,"Edges"]];

  virtualEdgeRecord[
    GraphEdgeIR[id_,edgeData_Association]
  ] := <|
    "EdgeNumber"->id,
    "SourceVertex"->edgeData["Source"],
    "TargetVertex"->edgeData["Target"],
    "Field"->edgeData["Field"],
    "Sector"->edgeData["Sector"]
  |>;

  virtualEdges=Select[
    edges,
    !MemberQ[cutEdgeNumbers,First[#]]&
  ];

  tVirtual=Select[
    virtualEdges,
    Function[edge,
      With[
        {
          source=edge[[2,"Source"]],
          target=edge[[2,"Target"]]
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
          source=edge[[2,"Source"]],
          target=edge[[2,"Target"]]
        },
        Replace[source,branchRules,{0}]==="AntiT" &&
          Replace[target,branchRules,{0}]==="AntiT"
      ]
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
] := Module[{bases,labels,edges,labelIndex,edgeIndex,describe},
  bases=task[[2,"Cut","MomentumBases"]];
  labels=cut[[2,"ForwardEdgeLabels"]];
  edges=cut[[2,"ForwardGraph",2,"Edges"]];
  labelIndex=Association@Cases[
    labels,
    CanonicalGraphLabel[rawID_,label_]:>
      (bareContributionIndexKey[label]->rawID)
  ];
  edgeIndex=AssociationThread[bareContributionIndexKey/@(First/@edges),edges];
  describe[MomentumBasisElement[edgeLabel_,_],branch_] := Module[{rawID,edge},
    rawID=labelIndex[bareContributionIndexKey[edgeLabel]];
    edge=edgeIndex[bareContributionIndexKey[rawID]];
    <|
      "EdgeNumber"->rawID,
      "Branch"->branch,
      "Field"->edge[[2,"Field"]],
      "Sector"->edge[[2,"Sector"]]
    |>
  ];
  Join[
    describe[#,"T"]&/@bases["T"],
    describe[#,"AntiT"]&/@bases["AntiT"]
  ]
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

bareContributionLedgerFromSourceData[
  sourceData_Association,
  graphs_GraphGenerationResult
] := Module[
  {
    cuts,graphClassification,tasks,taskEntries,taskGroups,
    classifications,classificationSignatures,classificationByCutSignature,
    bornParticles,cutIDs,cutSignatures,cutIndexData,cutByID,cutBySignature,cutsByDiagram,
    diagramCutIndexByCutID,recordForGroup,records
  },

  cuts=graphGenerationResolveCuts[graphs];
  graphClassification=graphs[[1,"Classification"]];
  tasks=sourceData["Tasks"];

  cutIDs=First/@cuts;
  cutSignatures=Hash[#,"SHA256"]&/@cutIDs;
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

  classificationByCutSignature=If[
    classifications==={},
    <||>,
    classificationSignatures=Lookup[classifications,"CutGraphSignature"];
    AssociationThread[
      bareContributionIndexKey/@classificationSignatures,
      classifications
    ]
  ];

  bornParticles=If[graphClassification===None,Missing["BornReferenceNotProvided"],
    graphClassification["Born"]["ParticleContent"]];


  recordForGroup[group_List,number_Integer] := Module[
    {
      groupTasks,key,diagram,cutID,cutEntry,cut,metadata,
      classification,cutParticles,additionalParticles,
      taskViews,topology,cutTopology,
      tVirtualLines,antiTVirtualLines,virtualLines,
      loopBasisLines,
      tags,diagramCutIndex
    },

    groupTasks=Lookup[group,"Task"];
    key=Lookup[First[group],"ContributionKey"];
    {diagram,cutID}=Take[key,2];
    cutEntry=cutByID[bareContributionIndexKey[cutID]];
    cut=cutEntry["Cut"];

    metadata=First[groupTasks][[
      2,
      "ContributionIdentity",
      "ContributionMetadata"
    ]];

    classification=If[
      classificationByCutSignature===<||>,
      Missing["BornReferenceNotProvided"],
      classificationByCutSignature[bareContributionIndexKey[Hash[cutID,"SHA256"]]]
    ];

    cutParticles=bareContributionSortedParticleDescriptors[cut];
    additionalParticles=If[
      MissingQ[bornParticles],
      bornParticles,
      contributionParticleMultisetDifference[cutParticles,bornParticles]
    ];

    taskViews=MapIndexed[
      bareContributionTaskIntegralView[#1,First[#2]]&,
      groupTasks
    ];

    topology=bareContributionGraphTopology[cut];
    cutTopology=bareContributionCutTopology[cut];

    tVirtualLines=(
      Append[#,"Branch"->"T"]&
    )/@cutTopology["TVirtualEdges"];
    antiTVirtualLines=(
      Append[#,"Branch"->"AntiT"]&
    )/@cutTopology["AntiTVirtualEdges"];
    virtualLines=Join[tVirtualLines,antiTVirtualLines];

    loopBasisLines=bareContributionLoopBasisLineDescriptors[
      First[groupTasks],
      cut
    ];
    diagramCutIndex=diagramCutIndexByCutID[bareContributionIndexKey[cutID]];

    tags=DeleteDuplicates@Join[
      If[
        AssociationQ[classification],
        {classification["WholeContributionClass"]},
        {}
      ],
      metadata["Tags"]
    ];

    <|
      "ContributionNumber"->number,
      "DiagramNumber"->diagram,
      "CutIndex"->cutEntry["CutIndex"],
      "DiagramCutIndex"->diagramCutIndex,
      "LoopOrder"->metadata["ForwardGraphLoopOrder"],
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
      "BranchLoopOrders"->metadata["BranchLoopOrders"],
      "AdditionalFinalStateMultiplicity"->If[
        AssociationQ[classification],
        classification["AdditionalFinalStateMultiplicity"],
        Missing["BornReferenceNotProvided"]
      ],
      "PerturbativeOrder"->metadata["PerturbativeOrder"],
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
  <|"Contributions"->records|>
];

BuildBareContributionLedger[
  tasks_List,
  graphs_GraphGenerationResult
] := bareContributionLedgerFromSourceData[
  bareSourceCollectionData[tasks, True],
  graphs
];

BuildBareContributionLedger[___] :=
  Failure["IntegralTasksAndGraphResultRequired",<||>];
