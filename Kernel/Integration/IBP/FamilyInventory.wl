(* Batch routing and classification of current integral tasks and IBP
   projections. Exact zero and pure-Outer tasks retain their ordinary reduction
   outcomes. The inventory keeps one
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
  ibpFamilyInventoryValidateBuilderData,
  ibpFamilyInventoryMappingShapeQ,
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

ibpFamilyInventoryProjection[item_IntegralTaskIR] := Module[
  {validated, input, variables, roles, outcome, projection},
  validated = ValidateIntegralTaskIR[item];
  If[FailureQ[validated],
    Return[<|"Stage" -> "Input", "Failure" -> validated|>, Module]
  ];
  input = integralTaskMathematicalInput[item, bareEvaluationSourceBinding[item]];
  variables = input["Integration"]["Variables"];
  roles = Lookup[variables, "Role", None];
  If[input["Expression"] === IRScalar[0] ||
      (variables =!= {} && AllTrue[roles, SameQ[#, "Outer"] &]),
    outcome = integralEvaluateMethod[input, IntegralReductionOutcome, <||>];
    If[FailureQ[outcome],
      Return[<|"Stage" -> "Reduction", "Failure" -> outcome|>, Module]
    ];
    validated = integralReductionOutcomeCheck[outcome];
    Return[
      If[FailureQ[validated],
        <|"Stage" -> "Reduction", "Failure" -> validated|>,
        <|"Stage" -> "NonIBP", "Outcome" -> outcome|>
      ],
      Module
    ]
  ];
  projection = ibpFamilyProjection[input];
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
    <|"Stage" -> "Projection", "Projection" -> ibpProjectionCollectComponents[validated]|>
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
      "IBPFamilyInventoryIdentityMapFailed"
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

ibpFamilyInventoryAccumulateItems[baseData_Association, items_List,
  progress_Function:Function[{event,index},Null]] := Module[
  {
    inputOffset, classes, failures, unclassified, sources, nonIBPOutcomes,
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
  nonIBPOutcomes = baseData["NonIBPOutcomes"];
  projectionCount = baseData["ProjectionCount"];
  problemCount = baseData["ProblemCount"];
  keyToClass = baseData["KeyToClass"];
  (* Reuse already constructed cores when appending within this invocation.
     The table is transient, not part of the inventory or a cross-run cache. *)
  Do[AssociateTo[canonicalCache,{ibpFamilyCanonicalCoreKey[member["Core"]],member["CanonicalData"]["ExternalIdentities"]}->member["CanonicalData"]],
    {class,classes},{member,class["Members"]}];
  Do[
    inputIndex = inputOffset + itemPosition;
    progress["Attempt",inputIndex];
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
      progress["Processed",inputIndex];
      Continue[]
    ];
    If[KeyExistsQ[projected, "Outcome"],
      AppendTo[nonIBPOutcomes, <|
        "InputIndex" -> inputIndex,
        "InputID" -> inputID,
        "Outcome" -> projected["Outcome"]
      |>];
      progress["Processed",inputIndex];
      Continue[]
    ];
    projection = projected["Projection"];
    externalKinematics=Association[projection[[2,"ExternalKinematics"]]];
    projectionCount++;
    problems = IBPFamilyProjectionProblems[projection];
    If[FailureQ[problems],
      AppendTo[
        failures,
        ibpFamilyInventoryFailureRecord[inputIndex, item, "ProblemExtraction", problems]
      ];
      progress["Processed",inputIndex];
      Continue[]
    ];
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
    item=.;problems=.;
    progress["Processed",inputIndex],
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
    "NonIBPOutcomes" -> nonIBPOutcomes,
    "Classes" -> classes,
    "KeyToClass" -> keyToClass
  |>
];

ibpFamilyInventoryValidateBuilderData[data_Association] := Module[
  {required, missing, unknown, classes, keys},
  required = {
    "InputOffset", "InputCount", "ProjectionCount", "ProblemCount", "FailureRecords",
    "UnclassifiedProblems", "SourceRecords", "NonIBPOutcomes", "Classes", "KeyToClass"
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
      ! ListQ[data["NonIBPOutcomes"]] ||
      ! ListQ[data["Classes"]] || ! AssociationQ[data["KeyToClass"]],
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

(* Check only the data needed to apply a mapping. The canonical search runs
   when the family is constructed and is not replayed by the validator. *)
ibpFamilyInventoryMappingShapeQ[
  source_Association, target_Association, mapping_Association
] := Module[{loopRules, externalRules, indexMap, mappedTargets, mappedPreferred, n},
  If[Sort[Keys[mapping]] =!= Sort[{
      "LoopMomentumRules", "ExternalMomentumRules", "PropagatorIndexMap",
      "MappedTargets", "MappedPreferredIntegrals"
    }], Return[False, Module]];
  loopRules = mapping["LoopMomentumRules"];
  externalRules = mapping["ExternalMomentumRules"];
  indexMap = mapping["PropagatorIndexMap"];
  mappedTargets = mapping["MappedTargets"];
  mappedPreferred = mapping["MappedPreferredIntegrals"];
  n = Length[target["Propagators"]];
  ListQ[loopRules] && ListQ[externalRules] && ListQ[indexMap] &&
    AllTrue[Join[loopRules, externalRules], MatchQ[#, _Rule] &] &&
    Sort[First /@ loopRules] === Sort[source["LoopMomenta"]] &&
    AllTrue[Last /@ loopRules,MatchQ[#,_Symbol|Times[-1,_Symbol]]&] &&
    Sort[ibpFamilySignedMomentumSymbol /@ (Last /@ loopRules)] === Sort[target["LoopMomenta"]] &&
    Sort[First /@ externalRules] === Sort[source["ExternalMomenta"]] &&
    Sort[Last /@ externalRules] === Sort[target["ExternalMomenta"]] &&
    Sort[indexMap] === Range[n] &&
    ListQ[mappedTargets] && ListQ[mappedPreferred] &&
    Length[mappedTargets] === Length[source["Targets"]] &&
    Length[mappedPreferred] === Length[source["PreferredIntegrals"]] &&
    AllTrue[Join[mappedTargets, mappedPreferred],
      MatchQ[#, IBPIntegralIR[target["Family"], powers_List] /;
        Length[powers] === n && AllTrue[powers, IntegerQ]] &]
];

ibpFamilyInventoryValidateClasses[classes_List] := Module[
  {keys, class, representative, merged, representativeCore, canonical,
   members, member, mapping, expectedTargets, expectedPreferred, validated},
  Do[
    class = classes[[classIndex]];
    If[Sort[Keys[class]] =!= Sort[{
        "RepresentativeProblem", "RepresentativeCore", "RepresentativeCanonical",
        "Members", "ClassIndex", "MergedProblem", "MemberCount",
        "MergedTargetCount"
      }] || ! ListQ[class["Members"]] || class["Members"] === {} ||
        ! AllTrue[class["Members"], AssociationQ],
      Return[ibpFamilyInventoryFailure[
        "InvalidIBPFamilyInventoryClass", <|"ClassIndex" -> classIndex|>
      ], Module]
    ];
    representative = class["RepresentativeProblem"];
    validated = ValidateIBPReductionProblemIR[representative];
    If[FailureQ[validated], Return[validated, Module]];
    representativeCore = class["RepresentativeCore"];
    canonical = class["RepresentativeCanonical"];
    If[! ibpFamilyReductionCoreQ[representativeCore] ||
        ! SameQ[representativeCore, ibpFamilyReductionCoreData[representative[[2]]]] ||
        ! ibpFamilyCanonicalDataQ[representativeCore, canonical],
      Return[ibpFamilyInventoryFailure[
        "InvalidIBPFamilyInventoryRepresentativeData",
        <|"ClassIndex" -> classIndex|>
      ], Module]
    ];
    members = class["Members"];
    Do[
      member = members[[memberIndex]];
      If[Sort[Keys[member]] =!= Sort[{
          "InputIndex", "InputID", "ProjectionProblemIndex", "ProblemID",
          "Core", "CanonicalData", "MappingToRepresentative"
        }] || ! ibpFamilyReductionCoreQ[member["Core"]] ||
          ! ibpFamilyCanonicalDataQ[member["Core"], member["CanonicalData"]] ||
          ! AssociationQ[member["MappingToRepresentative"]],
        Return[ibpFamilyInventoryFailure[
          "InvalidIBPFamilyInventoryMember",
          <|"ClassIndex" -> classIndex, "MemberIndex" -> memberIndex|>
        ], Module]
      ];
      mapping = member["MappingToRepresentative"];
      If[! ibpFamilyInventoryMappingShapeQ[
          member["Core"], representativeCore, mapping
        ],
        Return[ibpFamilyInventoryFailure[
          "InvalidIBPFamilyInventoryMemberMap",
          <|"ClassIndex" -> classIndex, "MemberIndex" -> memberIndex|>
        ], Module]
      ],
      {memberIndex, Length[members]}
    ];
    merged = class["MergedProblem"];
    validated = ValidateIBPReductionProblemIR[merged];
    If[FailureQ[validated], Return[validated, Module]];
    expectedTargets = SortBy[
      DeleteDuplicates@Flatten[
        Lookup[Lookup[members, "MappingToRepresentative"], "MappedTargets"], 1
      ],
      ibpFamilyCanonicalString
    ];
    expectedPreferred = SortBy[
      DeleteDuplicates@Flatten[
        Lookup[Lookup[members, "MappingToRepresentative"], "MappedPreferredIntegrals"], 1
      ],
      ibpFamilyCanonicalString
    ];
    If[! SameQ[KeyDrop[merged[[2]], {"Targets", "PreferredIntegrals"}],
          KeyDrop[representative[[2]], {"Targets", "PreferredIntegrals"}]] ||
        ! SameQ[merged[[2, "Targets"]], expectedTargets] ||
        ! SameQ[merged[[2, "PreferredIntegrals"]], expectedPreferred] ||
        class["MemberCount"] =!= Length[members] ||
        class["MergedTargetCount"] =!= Length[expectedTargets] ||
        class["ClassIndex"] =!= classIndex,
      Return[ibpFamilyInventoryFailure[
        "IBPFamilyInventoryMergedTargetMismatch", <|"ClassIndex" -> classIndex|>
      ], Module]
    ],
    {classIndex, Length[classes]}
  ];
  keys = #["RepresentativeCanonical"]["CanonicalString"] & /@ classes;
  If[! DuplicateFreeQ[keys],
    Return[ibpFamilyInventoryFailure[
      "IBPFamilyInventoryDuplicateCanonicalClass", <|"Keys" -> keys|>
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
  "NonIBPOutcomes" -> {},
  "Classes" -> {},
  "KeyToClass" -> <||>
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
  IBPFamilyInventoryBuilder[updated]
];

AppendIBPFamilyInventory[builder_, items_] := ibpFamilyInventoryFailure[
  "InvalidIBPFamilyInventoryAppendInput",
  <|"Builder" -> HoldForm[builder], "Items" -> HoldForm[items]|>
];

(* Construction computes each canonical map once. Finalization builds the
   target union and checks source accounting without repeating classification. *)
ibpFamilyInventoryFinalizeData[data_Association] := Module[
  {finalizedClasses,resultData,result,resultValidation},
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
    "NonIBPOutcomes" -> data["NonIBPOutcomes"],
    "Classes" -> finalizedClasses
  |>;
  result = IBPFamilyInventoryIR[
    {
      "IBPFamilyInventory",
      resultData["InputOffset"],
      resultData["InputCount"]
    },
    resultData
  ];
  resultValidation=ibpFamilyInventoryValidateAccounting[resultData];
  If[FailureQ[resultValidation],Return[resultValidation,Module]];
  resultValidation=ibpFamilyInventoryValidateSources[resultData];
  If[FailureQ[resultValidation],Return[resultValidation,Module]];
  resultValidation=ibpFamilyInventoryValidateNonIBPOutcomes[resultData];
  If[FailureQ[resultValidation],resultValidation,result]
];

FinalizeIBPFamilyInventory[IBPFamilyInventoryBuilder[data_Association]] := Module[
  {validated,result},
  validated=ibpFamilyInventoryValidateBuilderData[data];If[FailureQ[validated],Return[validated]];
  result=ibpFamilyInventoryFinalizeData[data];If[FailureQ[result],Return[result]];
  validated=ibpFamilyInventoryValidateClasses[result[[2,"Classes"]]];
  If[FailureQ[validated],validated,result]
];

FinalizeIBPFamilyInventory[builder_] := ibpFamilyInventoryFailure[
  "InvalidIBPFamilyInventoryFinalizeInput",
  <|"Builder" -> HoldForm[builder]|>
];

BuildIBPFamilyInventory[items_List,inputOffset_Integer:0] := Module[{builder,data},
  builder=BeginIBPFamilyInventory[inputOffset];If[FailureQ[builder],Return[builder]];
  data=ibpFamilyInventoryAccumulateItems[builder[[1]],items];
  If[FailureQ[data],data,ibpFamilyInventoryFinalizeData[data]]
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
    mapping = compared;
    mergedMember = Join[
      member,
      <|
        "MappingToRepresentative" -> mapping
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
   ibpInventoryConstructionValidateResponse during its current invocation. No persisted
   validation flag or caller-provided metadata bypasses the public boundary. *)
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
        "NonIBPOutcomes" -> Join[
          builderData["NonIBPOutcomes"], data["NonIBPOutcomes"]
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
    Null,
    {inventoryIndex, Length[ordered]}
  ];
  ibpFamilyInventoryFinalizeData[builderData]
];

MergeIBPFamilyInventories[args___] := ibpFamilyInventoryFailure[
  "InvalidIBPFamilyInventoryMergeInput",
  <|"Arguments" -> HoldForm[{args}]|>
];
