(* Batch classification of current IBP projections.  The inventory keeps one
   full representative problem per exact permutation class and compact cores
   for members. Complete source projections remain as reconstruction evidence;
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
  ibpFamilyInventoryAccumulateItems,
  ibpFamilyInventoryValidateBuilderData,
  ibpFamilyInventoryValidateClasses,
  BeginIBPFamilyInventory,
  AppendIBPFamilyInventory,
  FinalizeIBPFamilyInventory,
  ibpFamilyInventoryMergeClass,
  ibpFamilyInventoryMergeValidated,
  MergeIBPFamilyInventories,
  BuildIBPFamilyInventory
];

ibpFamilyInventoryInputID[IntegralTaskIR[id_, _Association]] := id;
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

ibpFamilyInventoryProjection[item_IntegralTaskIR] := Module[{validated, projection},
  validated = ValidateIntegralTaskIR[item];
  If[FailureQ[validated], Return[<|"Stage" -> "Input", "Failure" -> validated|>, Module]];
  projection = BuildIBPFamilyProjection[item];
  If[
    FailureQ[projection],
    <|"Stage" -> "Projection", "Failure" -> projection|>,
    <|"Stage" -> "Projection", "Projection" -> projection|>
  ]
];

ibpFamilyInventoryProjection[item_IBPFamilyProjectionIR] := Module[{validated},
  validated = ValidateIBPFamilyProjectionIR[item];
  If[
    FailureQ[validated],
    <|"Stage" -> "Input", "Failure" -> validated|>,
    <|"Stage" -> "Projection", "Projection" -> validated|>
  ]
];

ibpFamilyInventoryProjection[item_Failure] := <|
  "Stage" -> "Input",
  "Failure" -> item
|>;

ibpFamilyInventoryProjection[item_] := <|
  "Stage" -> "Input",
  "Failure" -> ibpFamilyInventoryFailure[
    "InvalidIBPFamilyInventoryItem",
    <|"Item" -> HoldForm[item]|>
  ]
|>;

ibpFamilyInventoryIdentityMap[
  core_Association,
  canonical_Association
] := Module[{mapping},
  If[
    ! ibpFamilyCanonicalDataQ[core, canonical],
    Return[ibpFamilyInventoryFailure[
      "IBPFamilyInventoryIdentityProofFailed"
    ], Module]
  ];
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
  mapping_Association,
  status_String
] := <|
  "InputIndex" -> inputIndex,
  "InputID" -> inputID,
  "ProjectionProblemIndex" -> problemIndex,
  "ProblemID" -> problem[[1]],
  "Status" -> status,
  "Core" -> core,
  "CanonicalData" -> canonical,
  "MappingToRepresentative" -> mapping,
  "MappedTargets" -> mapping["MappedTargets"],
  "MappedPreferredIntegrals" -> mapping["MappedPreferredIntegrals"]
|>;

ibpFamilyInventoryMergedProblem[class_Association] := Module[
  {representative, data, members, targets, preferred, provenance, merged, validated},
  representative = class["RepresentativeProblem"];
  data = representative[[2]];
  members = class["Members"];
  targets = SortBy[
    DeleteDuplicates@Flatten[Lookup[members, "MappedTargets"], 1],
    ibpFamilyCanonicalString
  ];
  preferred = SortBy[
    DeleteDuplicates@Flatten[Lookup[members, "MappedPreferredIntegrals"], 1],
    ibpFamilyCanonicalString
  ];
  provenance = Join[
    data["Provenance"],
    <|
      "InventoryMemberCount" -> Length[members],
      "InventoryTargetsUnioned" -> True
    |>
  ];
  merged = IBPReductionProblemIR[
    {representative[[1]], "InventoryRepresentative"},
    Join[
      data,
      <|
        "Targets" -> targets,
        "PreferredIntegrals" -> preferred,
        "Provenance" -> provenance
      |>
    ]
  ];
  validated = ValidateIBPReductionProblemIR[merged];
  If[FailureQ[validated], validated, merged]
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
    inputOffset, classes, failures, unclassified, sources, projectionCount, problemCount,
    keyToClass, inputIndex, item, projected, projection, problems, inputID,
    problem, core, canonical, key, classIndex, representativeCore,
    representativeCanonical, compared,
    mapping, member, identity, problemIndex
  },
  inputOffset = baseData["InputOffset"] + baseData["InputCount"];
  classes = baseData["Classes"];
  failures = baseData["FailureRecords"];
  unclassified = baseData["UnclassifiedProblems"];
  sources = baseData["SourceRecords"];
  projectionCount = baseData["ProjectionCount"];
  problemCount = baseData["ProblemCount"];
  keyToClass = baseData["KeyToClass"];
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
    projectionCount++;
    problems = IBPFamilyProjectionProblems[projection];
    If[FailureQ[problems],
      AppendTo[
        failures,
        ibpFamilyInventoryFailureRecord[inputIndex, item, "ProblemExtraction", problems]
      ];
      Continue[]
    ];
    AppendTo[sources, <|
      "InputIndex" -> inputIndex,
      "InputID" -> inputID,
      "Projection" -> projection
    |>];
    Do[
      problem = problems[[problemIndex]];
      problemCount++;
      core = ibpFamilyReductionCoreData[problem[[2]]];
      If[! ibpFamilyReductionCoreQ[core],
        AppendTo[unclassified, <|
          "InputIndex" -> inputIndex,
          "InputID" -> inputID,
          "ProjectionProblemIndex" -> problemIndex,
          "ProblemID" -> problem[[1]],
          "FailureTag" -> "InvalidIBPReductionFamilyCore",
          "Failure" -> ibpFamilyEquivalenceFailure[
            "InvalidIBPReductionFamilyCore", <|"Core" -> core|>
          ]
        |>];
        Continue[]
      ];
      canonical = ibpFamilyCanonicalDataFromCore[core];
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
      (* CanonicalString already orders the complete permutation witnesses
         and decides exact equivalence. Reuse it directly for class lookup. *)
      key = canonical["CanonicalString"];
      If[! KeyExistsQ[keyToClass, key],
        identity = ibpFamilyInventoryIdentityMap[core, canonical];
        If[FailureQ[identity], Return[identity, Module]];
        member = ibpFamilyInventoryMemberRecord[
          inputIndex, inputID, problemIndex, problem, core, canonical,
          identity, "Representative"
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
        If[compared["Status"] =!= "ProvenEquivalent",
          Return[ibpFamilyInventoryFailure[
            "IBPFamilyInventoryClassEquivalenceMismatch",
            <|"ClassIndex" -> classIndex, "Comparison" -> compared|>
          ], Module]
        ];
        mapping = compared["Data"]["LeftToRight"];
        member = ibpFamilyInventoryMemberRecord[
          inputIndex, inputID, problemIndex, problem, core, canonical,
          mapping, "ProvenEquivalent"
        ];
        classes[[classIndex, "Members"]] = Append[
          classes[[classIndex, "Members"]],
          member
        ]
      ],
      {problemIndex, Length[problems]}
    ],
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
    "KeyToClass" -> keyToClass,
    "Diagnostics" -> baseData["Diagnostics"]
  |>
];

ibpFamilyInventoryValidateBuilderData[data_Association] := Module[
  {required, missing, unknown, classes, keys},
  required = {
    "InputOffset", "InputCount", "ProjectionCount", "ProblemCount", "FailureRecords",
    "UnclassifiedProblems", "SourceRecords", "Classes", "KeyToClass", "Diagnostics"
  };
  missing = Select[required, ! KeyExistsQ[data, #] &];
  unknown = Complement[Keys[data], required];
  If[missing =!= {} || unknown =!= {},
    Return[ibpFamilyInventoryFailure[
      "InvalidIBPFamilyInventoryBuilderFields",
      <|"MissingKeys" -> missing, "UnknownKeys" -> unknown|>
    ], Module]
  ];
  If[
    ! IntegerQ[data["InputOffset"]] || data["InputOffset"] < 0 ||
      ! IntegerQ[data["InputCount"]] || data["InputCount"] < 0 ||
      ! IntegerQ[data["ProjectionCount"]] || data["ProjectionCount"] < 0 ||
      ! IntegerQ[data["ProblemCount"]] || data["ProblemCount"] < 0 ||
      data["ProjectionCount"] > data["InputCount"] ||
      ! ListQ[data["FailureRecords"]] ||
      ! ListQ[data["UnclassifiedProblems"]] ||
      ! ListQ[data["SourceRecords"]] ||
      ! ListQ[data["Classes"]] || ! AssociationQ[data["KeyToClass"]] ||
      ! ListQ[data["Diagnostics"]],
    Return[ibpFamilyInventoryFailure[
      "InvalidIBPFamilyInventoryBuilderData",
      <|"Data" -> HoldForm[data]|>
    ], Module]
  ];
  classes = data["Classes"];
  If[
    ! AllTrue[
      classes,
      AssociationQ[#] && Sort[Keys[#]] === Sort[{
        "RepresentativeProblem", "RepresentativeCore",
        "RepresentativeCanonical", "Members"
      }] &&
        MatchQ[#["RepresentativeProblem"], _IBPReductionProblemIR] &&
        AssociationQ[#["RepresentativeCore"]] &&
        AssociationQ[#["RepresentativeCanonical"]] &&
        StringQ[Lookup[#["RepresentativeCanonical"], "CanonicalString", None]] &&
        ListQ[#["Members"]] && #["Members"] =!= {} &
    ],
    Return[ibpFamilyInventoryFailure[
      "InvalidIBPFamilyInventoryBuilderClasses"
    ], Module]
  ];
  keys = #["RepresentativeCanonical"]["CanonicalString"] & /@ classes;
  If[! DuplicateFreeQ[keys],
    Return[ibpFamilyInventoryFailure[
      "IBPFamilyInventoryBuilderDuplicateCanonicalClass",
      <|"Keys" -> keys|>
    ], Module]
  ];
  If[Length[data["KeyToClass"]] =!= Length[classes] ||
      ! And @@ MapIndexed[
        SameQ[Lookup[data["KeyToClass"], #1, Missing["Absent"]], First[#2]] &,
        keys
      ],
    Return[ibpFamilyInventoryFailure[
      "IBPFamilyInventoryBuilderClassIndexMismatch",
      <|
        "ClassKeys" -> keys,
        "ActualKeyToClass" -> data["KeyToClass"]
      |>
    ], Module]
  ];
  data
];

ibpFamilyInventoryValidateBuilderData[data_] := ibpFamilyInventoryFailure[
  "InvalidIBPFamilyInventoryBuilderData",
  <|"Data" -> HoldForm[data]|>
];

ibpFamilyInventoryValidateClasses[classes_List] := Module[
  {
    keys, class, representative, representativeCore, representativeCanonical,
    members, member, memberCanonical, compared, merged, mergedCore,
    mergedCanonical,
    expectedTargets, expectedPreferred, validated
  },
  Do[
    class = classes[[classIndex]];
    If[
      Sort[Keys[class]] =!= Sort[{
        "RepresentativeProblem", "RepresentativeCore",
        "RepresentativeCanonical", "Members", "ClassIndex", "MergedProblem",
        "MemberCount", "MergedTargetCount"
      }] || ! ListQ[class["Members"]] || class["Members"] === {} ||
        ! AllTrue[class["Members"], AssociationQ],
      Return[ibpFamilyInventoryFailure[
        "InvalidIBPFamilyInventoryClass",
        <|"ClassIndex" -> classIndex|>
      ], Module]
    ];
    representative = class["RepresentativeProblem"];
    validated = ValidateIBPReductionProblemIR[representative];
    If[FailureQ[validated], Return[validated, Module]];
    representativeCore = ibpFamilyReductionCoreData[representative[[2]]];
    If[
      ! ibpFamilyReductionCoreQ[representativeCore] ||
        ! SameQ[representativeCore, class["RepresentativeCore"]],
      Return[ibpFamilyInventoryFailure[
        "IBPFamilyInventoryRepresentativeCoreMismatch",
        <|"ClassIndex" -> classIndex|>
      ], Module]
    ];
    representativeCanonical = ibpFamilyValidateCanonicalDataForCore[
      representativeCore,
      class["RepresentativeCanonical"]
    ];
    If[FailureQ[representativeCanonical], Return[representativeCanonical, Module]];
    members = class["Members"];
    Do[
      member = members[[memberIndex]];
      If[
        ! And @@ (KeyExistsQ[member, #] & /@ {
          "InputIndex", "InputID", "ProjectionProblemIndex", "ProblemID", "Status",
          "Core", "CanonicalData", "MappingToRepresentative", "MappedTargets",
          "MappedPreferredIntegrals"
        }) || ! MemberQ[{"Representative", "ProvenEquivalent"}, member["Status"]] ||
          ! AssociationQ[member["Core"]] || ! AssociationQ[member["CanonicalData"]] ||
          ! AssociationQ[member["MappingToRepresentative"]],
        Return[ibpFamilyInventoryFailure[
          "InvalidIBPFamilyInventoryMember",
          <|"ClassIndex" -> classIndex, "MemberIndex" -> memberIndex|>
        ], Module]
      ];
      memberCanonical = ibpFamilyValidateCanonicalDataForCore[
        member["Core"],
        member["CanonicalData"]
      ];
      If[FailureQ[memberCanonical], Return[memberCanonical, Module]];
      compared = ibpFamilyCompareCanonicalData[
        member["Core"],
        representativeCore,
        memberCanonical,
        representativeCanonical
      ];
      If[FailureQ[compared], Return[compared, Module]];
      If[
        compared["Status"] =!= "ProvenEquivalent" ||
          ! SameQ[compared["Data"]["LeftToRight"], member["MappingToRepresentative"]] ||
          ! SameQ[compared["Data"]["LeftToRight"]["MappedTargets"], member["MappedTargets"]] ||
          ! SameQ[
            compared["Data"]["LeftToRight"]["MappedPreferredIntegrals"],
            member["MappedPreferredIntegrals"]
          ],
        Return[ibpFamilyInventoryFailure[
          "IBPFamilyInventoryMemberEquivalenceMismatch",
          <|"ClassIndex" -> classIndex, "MemberIndex" -> memberIndex|>
        ], Module]
      ],
      {memberIndex, Length[members]}
    ];
    merged = class["MergedProblem"];
    validated = ValidateIBPReductionProblemIR[merged];
    If[FailureQ[validated], Return[validated, Module]];
    mergedCore = ibpFamilyReductionCoreData[merged[[2]]];
    If[! ibpFamilyReductionCoreQ[mergedCore],
      Return[ibpFamilyInventoryFailure[
        "IBPFamilyInventoryMergedProblemCoreInvalid",
        <|"ClassIndex" -> classIndex|>
      ], Module]
    ];
    mergedCanonical = ibpFamilyValidateCanonicalDataForCore[
      mergedCore,
      representativeCanonical
    ];
    If[FailureQ[mergedCanonical], Return[mergedCanonical, Module]];
    expectedTargets = SortBy[
      DeleteDuplicates@Flatten[Lookup[members, "MappedTargets"], 1],
      ibpFamilyCanonicalString
    ];
    expectedPreferred = SortBy[
      DeleteDuplicates@Flatten[Lookup[members, "MappedPreferredIntegrals"], 1],
      ibpFamilyCanonicalString
    ];
    If[
      ! SameQ[merged[[2, "Targets"]], expectedTargets] ||
        ! SameQ[merged[[2, "PreferredIntegrals"]], expectedPreferred] ||
        class["MemberCount"] =!= Length[members] ||
        class["MergedTargetCount"] =!= Length[expectedTargets] ||
        class["ClassIndex"] =!= classIndex,
      Return[ibpFamilyInventoryFailure[
        "IBPFamilyInventoryMergedTargetMismatch",
        <|"ClassIndex" -> classIndex|>
      ], Module]
    ],
    {classIndex, Length[classes]}
  ];
  keys = #["RepresentativeCanonical"]["CanonicalString"] & /@ classes;
  If[! DuplicateFreeQ[keys],
    Return[ibpFamilyInventoryFailure[
      "IBPFamilyInventoryDuplicateCanonicalClass",
      <|"Keys" -> keys|>
    ], Module]
  ];
  True
];

ibpFamilyInventoryValidateClasses[_] := ibpFamilyInventoryFailure[
  "InvalidIBPFamilyInventoryClasses"
];

BeginIBPFamilyInventory[inputOffset_Integer : 0] /; inputOffset >= 0 :=
 IBPFamilyInventoryBuilder[<|
  "InputOffset" -> inputOffset,
  "InputCount" -> 0,
  "ProjectionCount" -> 0,
  "ProblemCount" -> 0,
  "FailureRecords" -> {},
  "UnclassifiedProblems" -> {},
  "SourceRecords" -> {},
  "Classes" -> {},
  "KeyToClass" -> <||>,
  "Diagnostics" -> {}
|>];

BeginIBPFamilyInventory[args___] := ibpFamilyInventoryFailure[
  "InvalidIBPFamilyInventoryInputOffset", <|"Arguments" -> HoldForm[{args}]|>
];

AppendIBPFamilyInventory[
  builder : IBPFamilyInventoryBuilder[data_Association],
  items_List
] := Module[{validated, updated},
  validated = ibpFamilyInventoryValidateBuilderData[data];
  If[FailureQ[validated], Return[validated, Module]];
  updated = ibpFamilyInventoryAccumulateItems[data, items];
  If[FailureQ[updated], Return[updated, Module]];
  validated = ibpFamilyInventoryValidateBuilderData[updated];
  If[FailureQ[validated], validated, IBPFamilyInventoryBuilder[updated]]
];

AppendIBPFamilyInventory[builder_, items_] := ibpFamilyInventoryFailure[
  "InvalidIBPFamilyInventoryAppendInput",
  <|"Builder" -> HoldForm[builder], "Items" -> HoldForm[items]|>
];

FinalizeIBPFamilyInventory[
  builder : IBPFamilyInventoryBuilder[data_Association]
] := Module[{validated, finalizedClasses, resultData, result, resultValidation},
  validated = ibpFamilyInventoryValidateBuilderData[data];
  If[FailureQ[validated], Return[validated, Module]];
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
    "Classes" -> finalizedClasses,
    "Verification" -> <|
      "AllSuccessfulProblemsAccountedFor" -> True,
      "RecordedFamilyEquivalencesVerified" -> True,
      "UndeterminedNeverMerged" -> True,
      "RepresentativeTargetsUnioned" -> True
    |>,
    "Diagnostics" -> data["Diagnostics"]
  |>;
  result = IBPFamilyInventoryIR[
    {
      "IBPFamilyInventory",
      resultData["InputOffset"],
      resultData["InputCount"]
    },
    resultData
  ];
  resultValidation = ValidateIBPFamilyInventoryIR[result];
  If[FailureQ[resultValidation], resultValidation, result]
];

FinalizeIBPFamilyInventory[builder_] := ibpFamilyInventoryFailure[
  "InvalidIBPFamilyInventoryFinalizeInput",
  <|"Builder" -> HoldForm[builder]|>
];

BuildIBPFamilyInventory[items_List, inputOffset_Integer : 0] := Module[{builder},
  builder = BeginIBPFamilyInventory[inputOffset];
  If[FailureQ[builder], Return[builder, Module]];
  builder = AppendIBPFamilyInventory[builder, items];
  If[FailureQ[builder], builder, FinalizeIBPFamilyInventory[builder]]
];

BuildIBPFamilyInventory[items_, args___] := ibpFamilyInventoryFailure[
  "InvalidIBPFamilyInventoryInput",
  <|"Items" -> HoldForm[items]|>
];

ibpFamilyInventoryMergeClass[
  builderData_Association,
  class_Association
] := Module[
  {
    classes, keyToClass, key, sourceMembers, classIndex, representativeCore,
    representativeCanonical, member, compared, mapping, mergedMember,
    sourceRepresentative, sourceRepresentativeCore, sourceRepresentativeCanonical
  },
  classes = builderData["Classes"];
  keyToClass = builderData["KeyToClass"];
  sourceRepresentative = class["RepresentativeProblem"];
  sourceRepresentativeCore = class["RepresentativeCore"];
  sourceRepresentativeCanonical = class["RepresentativeCanonical"];
  key = sourceRepresentativeCanonical["CanonicalString"];
  sourceMembers = class["Members"];
  If[! KeyExistsQ[keyToClass, key],
    AssociateTo[keyToClass, key -> Length[classes] + 1];
    Return[Join[
      builderData,
      <|
        "Classes" -> Append[classes, <|
          "RepresentativeProblem" -> sourceRepresentative,
          "RepresentativeCore" -> sourceRepresentativeCore,
          "RepresentativeCanonical" -> sourceRepresentativeCanonical,
          "Members" -> sourceMembers
        |>],
        "KeyToClass" -> keyToClass
      |>
    ], Module]
  ];
  classIndex = keyToClass[key];
  representativeCore = classes[[classIndex, "RepresentativeCore"]];
  representativeCanonical = classes[[classIndex, "RepresentativeCanonical"]];
  Do[
    member = sourceMembers[[memberIndex]];
    compared = ibpFamilyCompareCanonicalData[
      member["Core"],
      representativeCore,
      member["CanonicalData"],
      representativeCanonical
    ];
    If[FailureQ[compared], Return[compared, Module]];
    If[compared["Status"] =!= "ProvenEquivalent",
      Return[ibpFamilyInventoryFailure[
        "IBPFamilyInventoryMergeClassEquivalenceMismatch",
        <|"ClassIndex" -> classIndex, "Comparison" -> compared|>
      ], Module]
    ];
    mapping = compared["Data"]["LeftToRight"];
    mergedMember = Join[
      member,
      <|
        "Status" -> "ProvenEquivalent",
        "MappingToRepresentative" -> mapping,
        "MappedTargets" -> mapping["MappedTargets"],
        "MappedPreferredIntegrals" -> mapping["MappedPreferredIntegrals"]
      |>
    ];
    classes[[classIndex, "Members"]] = Append[
      classes[[classIndex, "Members"]],
      mergedMember
    ],
    {memberIndex, Length[sourceMembers]}
  ];
  Join[builderData, <|"Classes" -> classes, "KeyToClass" -> keyToClass|>]
];

(* Chunks carry absolute source intervals. Sorting by those intervals makes
   worker completion order irrelevant. An explicit expected total detects a
   missing final chunk, which pairwise non-overlap alone cannot detect. *)
MergeIBPFamilyInventories[inventories_List, expectedInputCount_Integer] /;
    expectedInputCount >= 0 := Module[{validated},
  Do[
    validated = ValidateIBPFamilyInventoryIR[inventory];
    If[FailureQ[validated], Return[validated, Module]],
    {inventory, inventories}
  ];
  ibpFamilyInventoryMergeValidated[inventories, expectedInputCount]
];

(* The public entry validates every supplied chunk. The bounded executor may
   call this implementation only with the unchanged inventories accepted by
   ibpExecutionValidateResponse during its current invocation. No persisted
   validation flag or caller-provided evidence bypasses the public boundary. *)
ibpFamilyInventoryMergeValidated[inventories_List, expectedInputCount_Integer] /;
    expectedInputCount >= 0 := Module[
  {builderData, ordered, nextOffset = 0, inventory, data, validated, class,
   merged, builder, result},
  ordered = SortBy[inventories, #[[2, "InputOffset"]] &];
  Do[
    data = inventory[[2]];
    If[data["InputCount"] === 0 || data["InputOffset"] =!= nextOffset,
      Return[ibpFamilyInventoryFailure[
        "IBPFamilyInventoryChunkCoverageMismatch",
        <|"ExpectedOffset" -> nextOffset, "ActualOffset" -> data["InputOffset"],
          "InputCount" -> data["InputCount"]|>
      ], Module]
    ];
    nextOffset += data["InputCount"],
    {inventory, ordered}
  ];
  If[nextOffset =!= expectedInputCount,
    Return[ibpFamilyInventoryFailure[
      "IBPFamilyInventoryExpectedInputCountMismatch",
      <|"ExpectedInputCount" -> expectedInputCount, "ActualInputCount" -> nextOffset|>
    ], Module]
  ];
  builderData = BeginIBPFamilyInventory[][[1]];
  Do[
    inventory = ordered[[inventoryIndex]];
    data = inventory[[2]];
    builderData = Join[
      builderData,
      <|
        "InputCount" -> builderData["InputCount"] + data["InputCount"],
        "ProjectionCount" -> builderData["ProjectionCount"] + data["ProjectionCount"],
        "ProblemCount" -> builderData["ProblemCount"] + data["ProblemCount"],
        "FailureRecords" -> Join[
          builderData["FailureRecords"],
          data["FailureRecords"]
        ],
        "UnclassifiedProblems" -> Join[
          builderData["UnclassifiedProblems"],
          data["UnclassifiedProblems"]
        ],
        "SourceRecords" -> Join[builderData["SourceRecords"], data["SourceRecords"]],
        "Diagnostics" -> Join[
          builderData["Diagnostics"],
          data["Diagnostics"]
        ]
      |>
    ];
    Do[
      class = data["Classes"][[classIndex]];
      merged = ibpFamilyInventoryMergeClass[builderData, class];
      If[FailureQ[merged], Return[merged, Module]];
      builderData = merged,
      {classIndex, Length[data["Classes"]]}
    ];
    validated = ibpFamilyInventoryValidateBuilderData[builderData];
    If[FailureQ[validated], Return[validated, Module]],
    {inventoryIndex, Length[ordered]}
  ];
  builder = IBPFamilyInventoryBuilder[builderData];
  result = FinalizeIBPFamilyInventory[builder];
  result
];

MergeIBPFamilyInventories[args___] := ibpFamilyInventoryFailure[
  "InvalidIBPFamilyInventoryMergeInput",
  <|"Arguments" -> HoldForm[{args}]|>
];
