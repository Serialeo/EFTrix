(* Classification of the IBP projections of one shared collection. The
   inventory keeps one
   full representative problem per exact permutation class and compact cores
   for family members. Componentwise source coefficients remain available for reconstruction;
   family classification never replaces their individual coefficients. *)

ClearAll[
  ibpFamilyInventoryInputID,
  ibpFamilyInventoryFailureRecord,
  ibpFamilyInventoryFailureClasses,
  ibpFamilyInventoryProjection,
  ibpFamilyInventoryIdentityMap,
  ibpFamilyInventoryMemberRecord,
  ibpFamilyInventoryMergedProblem,
  ibpFamilyInventoryFinalizeClasses,
  ibpFamilyInventoryFinalizeData,
  ibpFamilyInventoryAccumulateItems,
  ibpFamilyInventoryEmptyData,
  BuildIBPFamilyInventory
];

ibpFamilyInventoryInputID[IBPFamilyProjectionIR[id_, _Association]] := id;
ibpFamilyInventoryInputID[_] := None;

ibpFamilyInventoryFailureRecord[index_Integer, item_, stage_String, failure_Failure] := <|
  "InputIndex" -> index,
  "InputID" -> ibpFamilyInventoryInputID[item],
  "Stage" -> stage,
  "FailureTag" -> failure[[1]],
  "Failure" -> failure
|>;

ibpFamilyInventoryFailureClasses[records_List] := Module[{groups},
  groups = GatherBy[
    records,
    {Lookup[#, "Stage", None], Lookup[#, "FailureTag", None]} &
  ];
  SortBy[
    Map[
      Function[group,
        <|
          "Stage" -> group[[1, "Stage"]],
          "FailureTag" -> group[[1, "FailureTag"]],
          "Count" -> Length[group]
        |>
      ],
      groups
    ],
    ibpFamilyCanonicalString[{#["Stage"], #["FailureTag"]}] &
  ]
];

ibpFamilyInventoryProjection[item_IBPFamilyProjectionIR] :=
  <|"Stage" -> "Projection", "Projection" -> ibpProjectionCollectComponents[item]|>;

ibpFamilyInventoryProjection[item_Failure] := <|
  "Stage" -> "Input",
  "Failure" -> item
|>;


ibpFamilyInventoryIdentityMap[
  core_Association,
  canonical_Association
] := Module[{mapping},
  mapping = ibpFamilyDirectionMap[core, core, canonical, canonical];
  mapping
];

ibpFamilyInventoryMemberRecord[
  inputIndex_Integer,
  inputID_,
  problemIndex_Integer,
  problem_IBPReductionProblemIR,
  core_Association,
  canonical_Association,
  mapping_Association
] := <|
  "InputIndex" -> inputIndex,
  "InputID" -> inputID,
  "ProjectionProblemIndex" -> problemIndex,
  "ProblemID" -> problem[[1]],
  "Core" -> core,
  "CanonicalData" -> canonical,
  "MappingToRepresentative" -> mapping
|>;

ibpFamilyInventoryMergedProblem[class_Association] := Module[
  {representative, data, members, targets, preferred, merged, validated},
  representative = class["RepresentativeProblem"];
  data = representative[[2]];
  members = class["Members"];
  targets = SortBy[
    DeleteDuplicates@Flatten[
      Lookup[Lookup[members, "MappingToRepresentative"], "MappedTargets"], 1
    ],
    ibpFamilyCanonicalString
  ];
  preferred = SortBy[
    DeleteDuplicates@Flatten[
      Lookup[Lookup[members, "MappingToRepresentative"], "MappedPreferredIntegrals"], 1
    ],
    ibpFamilyCanonicalString
  ];
  merged = IBPReductionProblemIR[
    {representative[[1]], "InventoryRepresentative"},
    Join[
      data,
      <|
        "Targets" -> targets,
        "PreferredIntegrals" -> preferred
      |>
    ]
  ];
  merged
];

ibpFamilyInventoryFinalizeClasses[classes_List] := MapIndexed[
  Function[{class, index},
    Module[{merged},
      merged = ibpFamilyInventoryMergedProblem[class];
      If[
        FailureQ[merged],
        merged,
        Join[
          class,
          <|
            "ClassIndex" -> First[index],
            "MergedProblem" -> merged,
            "MemberCount" -> Length[class["Members"]],
            "MergedTargetCount" -> Length[merged[[2, "Targets"]]]
          |>
        ]
      ]
    ]
  ],
  classes
];

ibpFamilyInventoryAccumulateItems[baseData_Association, items_List] := Module[
  {
    inputOffset, classes, failures, unclassified, sources,
    projectionCount, problemCount,
    keyToClass, inputIndex, item, projected, projection, problems, inputID,
    problem, core, canonical, key, classIndex, representativeCore,
    representativeCanonical, compared,
    mapping, member, identity, problemIndex, canonicalCache=<||>, coreKey, externalKinematics, externalIdentities
  },
  inputOffset = baseData["InputOffset"] + baseData["InputCount"];
  classes = baseData["Classes"];
  failures = baseData["FailureRecords"];
  unclassified = baseData["UnclassifiedProblems"];
  sources = baseData["SourceRecords"];
  projectionCount = baseData["ProjectionCount"];
  problemCount = baseData["ProblemCount"];
  keyToClass = baseData["KeyToClass"];
  (* Reuse already constructed cores when appending within this invocation.
     The table is transient, not part of the inventory or a cross-run cache. *)
  Do[AssociateTo[canonicalCache,{ibpFamilyCanonicalCoreKey[member["Core"]],member["CanonicalData"]["ExternalIdentities"]}->member["CanonicalData"]],
    {class,classes},{member,class["Members"]}];
  Do[
    inputIndex = inputOffset + itemPosition;
    item = items[[itemPosition]];
    inputID = ibpFamilyInventoryInputID[item];
    projected = ibpFamilyInventoryProjection[item];
    If[KeyExistsQ[projected, "Failure"],
      AppendTo[
        failures,
        ibpFamilyInventoryFailureRecord[
          inputIndex, item, projected["Stage"], projected["Failure"]
        ]
      ];
      Continue[]
    ];
    projection = projected["Projection"];
    externalKinematics=Association[projection[[2,"ExternalKinematics"]]];
    projectionCount++;
    problems = IBPFamilyProjectionProblems[projection];
    AppendTo[sources, <|
      "InputIndex" -> inputIndex,
      "InputID" -> inputID,
      "Components" -> projection[[2,"Components"]],
      "FamilyMeasure" -> projection[[2,"FamilyMeasure"]]
    |>];
    projected=.; projection=.;
    Do[
      problem = problems[[problemIndex]];
      problemCount++;
      core = ibpFamilyReductionCoreData[problem[[2]]];
      externalIdentities=Lookup[externalKinematics,#,#]& /@ core["ExternalMomenta"];
      coreKey={ibpFamilyCanonicalCoreKey[core],externalIdentities};
      If[!KeyExistsQ[canonicalCache,coreKey],
        AssociateTo[canonicalCache,coreKey->ibpFamilyCanonicalDataFromCore[core,externalIdentities]]];
      canonical=canonicalCache[coreKey];
      If[FailureQ[canonical],
        AppendTo[unclassified, <|
          "InputIndex" -> inputIndex,
          "InputID" -> inputID,
          "ProjectionProblemIndex" -> problemIndex,
          "ProblemID" -> problem[[1]],
          "FailureTag" -> canonical[[1]],
          "Failure" -> canonical
        |>];
        Continue[]
      ];
      (* CanonicalString already orders the computed permutation indices
         and decides exact equivalence. Reuse it directly for class lookup. *)
      key = canonical["CanonicalString"];
      If[! KeyExistsQ[keyToClass, key],
        identity = ibpFamilyInventoryIdentityMap[core, canonical];
        If[FailureQ[identity], Return[identity, Module]];
        member = ibpFamilyInventoryMemberRecord[
          inputIndex, inputID, problemIndex, problem, core, canonical,
          identity
        ];
        AppendTo[classes, <|
          "RepresentativeProblem" -> problem,
          "RepresentativeCore" -> core,
          "RepresentativeCanonical" -> canonical,
          "Members" -> {member}
        |>];
        AssociateTo[keyToClass, key -> Length[classes]],
        classIndex = keyToClass[key];
        representativeCore = classes[[classIndex, "RepresentativeCore"]];
        representativeCanonical = classes[[classIndex, "RepresentativeCanonical"]];
        compared = ibpFamilyCompareCanonicalData[
          core,
          representativeCore,
          canonical,
          representativeCanonical
        ];
        If[FailureQ[compared], Return[compared, Module]];
        mapping = compared;
        member = ibpFamilyInventoryMemberRecord[
          inputIndex, inputID, problemIndex, problem, core, canonical,
          mapping
        ];
        classes[[classIndex, "Members"]] = Append[
          classes[[classIndex, "Members"]],
          member
        ]
      ],
      {problemIndex, Length[problems]}
    ];
    item=.;problems=.,
    {itemPosition, Length[items]}
  ];
  <|
    "InputOffset" -> baseData["InputOffset"],
    "InputCount" -> baseData["InputCount"] + Length[items],
    "ProjectionCount" -> projectionCount,
    "ProblemCount" -> problemCount,
    "FailureRecords" -> failures,
    "UnclassifiedProblems" -> unclassified,
    "SourceRecords" -> sources,
    "Classes" -> classes,
    "KeyToClass" -> keyToClass
  |>
];

ibpFamilyInventoryEmptyData[inputOffset_Integer] := <|
  "InputOffset" -> inputOffset,
  "InputCount" -> 0,
  "ProjectionCount" -> 0,
  "ProblemCount" -> 0,
  "FailureRecords" -> {},
  "UnclassifiedProblems" -> {},
  "SourceRecords" -> {},
  "Classes" -> {},
  "KeyToClass" -> <||>
|>;

(* Construction computes each canonical map once. Finalization builds the
   target union and checks source accounting without repeating classification. *)
ibpFamilyInventoryFinalizeData[data_Association] := Module[
  {finalizedClasses,resultData},
  finalizedClasses = ibpFamilyInventoryFinalizeClasses[data["Classes"]];
  If[AnyTrue[finalizedClasses, FailureQ],
    Return[SelectFirst[finalizedClasses, FailureQ], Module]
  ];
  resultData = <|
    "InputOffset" -> data["InputOffset"],
    "InputCount" -> data["InputCount"],
    "ProjectionCount" -> data["ProjectionCount"],
    "ProblemCount" -> data["ProblemCount"],
    "FailureRecords" -> data["FailureRecords"],
    "FailureClasses" -> ibpFamilyInventoryFailureClasses[data["FailureRecords"]],
    "UnclassifiedProblems" -> data["UnclassifiedProblems"],
    "SourceRecords" -> data["SourceRecords"],
    "Classes" -> finalizedClasses
  |>;
  IBPFamilyInventoryIR[
    {
      "IBPFamilyInventory",
      resultData["InputOffset"],
      resultData["InputCount"]
    },
    resultData
  ]
];

BuildIBPFamilyInventory[items_List,inputOffset_Integer:0] /; inputOffset >= 0 := Module[{data},
  data=ibpFamilyInventoryAccumulateItems[ibpFamilyInventoryEmptyData[inputOffset],items];
  If[FailureQ[data],data,ibpFamilyInventoryFinalizeData[data]]
];

BuildIBPFamilyInventory[items_, args___] := ibpFamilyInventoryFailure[
  "InvalidIBPFamilyInventoryInput",
  <|"Items" -> HoldForm[items]|>
];
