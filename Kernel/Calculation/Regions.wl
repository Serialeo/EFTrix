(* Calculation-level region application. Physics declares region/overlap data;
   Mathematics/Expansions.wl performs homogeneous expansion. This file only
   binds declared mathematical regions to the current cut/phase-space object
   and builds unsigned subtraction limits. Inclusion-exclusion coefficients
   are assigned in Calculation/RegionSubtractions.wl. *)

ClearAll[
  regionApplicationData,
  regionApplicationProblemData,
  regionApplicationParticleData,
  regionApplicationScalingRules,
  regionApplicationOverlapRegionSpecification,
  regionApplicationMaterializeOverlapRegion,
  regionApplicationExpandValue,
  regionApplicationDomainRules,
  regionApplicationApplyDomains,
  regionApplicationParameterizationRecord,
  regionApplicationParameterization,
  regionApplicationApplyConstraintRulesToParameterization,
  regionApplicationMergedConstraintStatus,
  regionApplicationEdgeMomentum,
  regionApplicationParameterizationForMomentum,
  regionApplicationLightConeBindings,
  regionApplicationComponentBindings,
  regionApplicationOverlapByID,
  regionApplicationZeroBinTargets,
  regionApplicationTargetKey,
  regionApplicationTargetProvenance,
  regionApplicationMergeRules,
  regionApplicationSubtractionTargetSubsets,
  regionApplicationMaterializeOverlapIntersection,
  regionApplicationBuildOverlapContribution,
  InstantiateScalingRegion,
  ExpandPhaseSpaceRegion,
  BuildZeroBinContributions
];

regionApplicationData[ScalingRegion[_, data_Association]] := data;
regionApplicationData[_] := $Failed;

regionApplicationProblemData[_[_, data_Association]] := data;
regionApplicationProblemData[_] := $Failed;

regionApplicationParticleData[CutParticleIR[_, data_Association]] := data;
regionApplicationParticleData[_] := $Failed;

regionApplicationScalingRules[
  specification_Association,
  componentBindings_Association
] := Module[{scaling, expectedKeys, keys, rules},
  scaling = Lookup[
    specification,
    "MomentumScaling",
    Missing["NotSpecified"]
  ];
  If[! AssociationQ[scaling], Return[$Failed]];
  expectedKeys = Keys[scaling];
  keys = Keys[componentBindings];
  If[
    SortBy[keys, ToString[Unevaluated[#], InputForm] &] =!=
      SortBy[expectedKeys, ToString[Unevaluated[#], InputForm] &],
    Return[$Failed]
  ];
  If[
    ! FreeQ[Values[componentBindings], _Missing | _Failure | $Failed],
    Return[$Failed]
  ];
  rules = KeyValueMap[
    Function[{component, expression}, expression -> scaling[component]],
    componentBindings
  ];
  If[
    AnyTrue[
      GatherBy[rules, First],
      Length[DeleteDuplicates[Last /@ #]] =!= 1 &
    ],
    Return[$Failed]
  ];
  DeleteDuplicates[rules]
];

regionApplicationScalingRules[
  specification_Association,
  componentBindings_List
] := Module[{rules},
  If[
    componentBindings === {} || ! AllTrue[componentBindings, AssociationQ],
    Return[$Failed]
  ];
  rules = regionApplicationScalingRules[specification, #] & /@
    componentBindings;
  If[MemberQ[rules, $Failed], Return[$Failed]];
  rules = Flatten[rules, 1];
  If[
    AnyTrue[
      GatherBy[rules, First],
      Length[DeleteDuplicates[Last /@ #]] =!= 1 &
    ],
    Return[$Failed]
  ];
  DeleteDuplicates[rules]
];

InstantiateScalingRegion[
  specification_Association,
  componentBindings : (_Association | {_Association ..})
] := Module[{regionID, rules, inherited},
  regionID = Lookup[specification, "RegionID", Missing["NotSpecified"]];
  rules = regionApplicationScalingRules[specification, componentBindings];
  If[MissingQ[regionID] || rules === $Failed,
    Return[Failure[
      "InvalidRegionInstantiation",
      <|
        "Specification" -> specification,
        "ComponentBindings" -> componentBindings
      |>
    ]]
  ];
  inherited = KeyTake[
    specification,
    {"BindingKind", "ExpansionParameter", "Assumptions", "LeadingRules",
      "VariableDomains"}
  ];
  ScalingRegion[
    regionID,
    Join[
      inherited,
      <|
        "ScalingRules" -> rules,
        "SourceSpecification" -> specification
      |>
    ]
  ]
];

regionApplicationOverlapRegionSpecification[
  overlap_Association,
  regionSpecifications_Association
] := Module[{regionID, specification, limitMode},
  regionID = Lookup[overlap, "RegionID", Missing["NotSpecified"]];
  If[MissingQ[regionID] || ! KeyExistsQ[regionSpecifications, regionID],
    Return[Failure[
      "OverlapRegionSpecificationMissing",
      <|
        "OverlapSpecification" -> overlap,
        "RegionSpecifications" -> Keys[regionSpecifications]
      |>
    ]]
  ];
  specification = regionSpecifications[regionID];
  limitMode = Lookup[overlap, "LimitMode", Missing["NotSpecified"]];
  If[
    ! AssociationQ[specification] ||
      ! SameQ[Lookup[specification, "RegionID", Missing[]], regionID] ||
      MissingQ[limitMode] ||
      ! SameQ[Lookup[specification, "Mode", Missing[]], limitMode],
    Return[Failure[
      "InvalidOverlapRegionSpecification",
      <|
        "OverlapSpecification" -> overlap,
        "RegionSpecification" -> specification
      |>
    ]]
  ];
  specification
];

regionApplicationMaterializeOverlapRegion[
  overlap_Association,
  regionSpecifications_Association,
  componentBindings : (_Association | {_Association ..})
] := Module[{specification, region, data},
  specification = regionApplicationOverlapRegionSpecification[
    overlap,
    regionSpecifications
  ];
  If[FailureQ[specification], Return[specification]];
  region = InstantiateScalingRegion[specification, componentBindings];
  If[FailureQ[region], Return[region]];
  data = region[[2]];
  ScalingRegion[
    region[[1]],
    Join[
      data,
      <|
        "OverlapSpecification" -> overlap,
        "OverlapID" -> Lookup[overlap, "OverlapID", Missing["NotSpecified"]],
        "ParentMode" -> Lookup[overlap, "ParentMode", Missing["NotSpecified"]],
        "LimitMode" -> Lookup[overlap, "LimitMode", Missing["NotSpecified"]],
        "SubtractionKind" -> Lookup[
          overlap,
          "SubtractionKind",
          Missing["NotSpecified"]
        ]
      |>
    ]
  ]
];

regionApplicationExpandValue[{}, _ScalingRegion] := <|
  "Status" -> "Accepted",
  "Power" -> {},
  "Coefficient" -> {}
|>;

regionApplicationExpandValue[value_List, region_ScalingRegion] := Module[
  {expanded},
  expanded = regionApplicationExpandValue[#, region] & /@ value;
  If[
    AnyTrue[expanded, Lookup[#, "Status", "Rejected"] =!= "Accepted" &],
    <|"Status" -> "Rejected", "Elements" -> expanded|>,
    <|
      "Status" -> "Accepted",
      "Power" -> Lookup[expanded, "Power"],
      "Coefficient" -> Lookup[expanded, "Coefficient"]
    |>
  ]
];

regionApplicationExpandValue[value_, region_ScalingRegion] := Replace[
  ExpandRegion[value, region],
  RegionExpansionIR[_, data_Association] :> data
];

regionApplicationDomainRules[region_ScalingRegion] :=
  Lookup[regionApplicationData[region], "VariableDomains", {}];

regionApplicationApplyDomains[records_List, rules_List] := Map[
  Function[record,
    Module[{variable, domain},
      If[! AssociationQ[record] || ! KeyExistsQ[record, "Variable"],
        Return[record]
      ];
      variable = record["Variable"];
      domain = Replace[variable, rules, {0}];
      If[
        SameQ[domain, variable],
        record,
        Join[record, <|"Domain" -> domain|>]
      ]
    ]
  ],
  records
];

regionApplicationParameterizationRecord[
  record_Association,
  region_ScalingRegion
] := Module[{updated = record, result, rule, key},
  Do[
    If[KeyExistsQ[record, key],
      result = regionApplicationExpandValue[record[key], region];
      If[
        Lookup[result, "Status", "Rejected"] =!= "Accepted",
        Return[Failure[
          "RegionParameterizationExpansionFailed",
          <|"Field" -> key, "Record" -> record, "Expansion" -> result|>
        ]]
      ];
      AssociateTo[updated, key -> result["Coefficient"]]
    ],
    {key, {"PlusSolution", "TransverseSolution", "JacobianFactor"}}
  ];
  If[KeyExistsQ[record, "MomentumRule"],
    rule = record["MomentumRule"];
    If[
      ! MatchQ[rule, _Rule],
      Return[Failure[
        "InvalidRegionMomentumRule",
        <|"Record" -> record, "MomentumRule" -> rule|>
      ]]
    ];
    result = regionApplicationExpandValue[Last[rule], region];
    If[
      Lookup[result, "Status", "Rejected"] =!= "Accepted",
      Return[Failure[
        "RegionParameterizationExpansionFailed",
        <|"Field" -> "MomentumRule", "Record" -> record,
          "Expansion" -> result|>
      ]]
    ];
    AssociateTo[
      updated,
      "MomentumRule" -> (First[rule] -> result["Coefficient"])
    ]
  ];
  updated
];

regionApplicationParameterization[
  records_List,
  region_ScalingRegion
] := Module[{updated},
  updated = regionApplicationParameterizationRecord[#, region] & /@ records;
  If[
    AnyTrue[updated, FailureQ],
    Failure[
      "RegionParameterizationFailed",
      <|"Records" -> updated, "Region" -> region|>
    ],
    updated
  ]
];

regionApplicationApplyConstraintRulesToParameterization[
  records_List,
  constraintData_Association
] := Module[{rules, plusEliminated, transverseEliminated},
  rules = Lookup[constraintData, "CoordinateRules", {}];
  plusEliminated = Cases[
    Lookup[constraintData, "EliminatedPlusCoordinates", {}],
    item_Association :> Lookup[item, "Variable", Nothing]
  ];
  transverseEliminated = Cases[
    Lookup[constraintData, "EliminatedTransverseCoordinates", {}],
    item_Association :> Lookup[item, "Variable", Nothing]
  ];
  Map[
    Function[record,
      Module[{updated = record, key, rule},
        If[! AssociationQ[record], Return[record]];
        Do[
          If[KeyExistsQ[updated, key],
            AssociateTo[updated, key -> (updated[key] /. rules)]
          ],
          {key, {"PlusSolution", "TransverseSolution", "JacobianFactor"}}
        ];
        If[KeyExistsQ[updated, "MomentumRule"],
          rule = updated["MomentumRule"];
          If[MatchQ[rule, _Rule],
            AssociateTo[
              updated,
              "MomentumRule" -> (First[rule] -> (Last[rule] /. rules))
            ]
          ]
        ];
        If[KeyExistsQ[record, "PlusVariable"],
          AssociateTo[
            updated,
            "PlusEliminatedQ" -> MemberQ[
              plusEliminated,
              record["PlusVariable"]
            ]
          ]
        ];
        If[KeyExistsQ[record, "TransverseVariable"],
          AssociateTo[
            updated,
            "TransverseEliminatedQ" -> MemberQ[
              transverseEliminated,
              record["TransverseVariable"]
            ]
          ]
        ];
        updated
      ]
    ],
    records
  ]
];

regionApplicationMergedConstraintStatus[sourceStatus_, postStatus_] := Which[
  MemberQ[{sourceStatus, postStatus}, "Unreduced"], "Unreduced",
  MemberQ[{sourceStatus, postStatus}, "Accepted"], "Accepted",
  SameQ[sourceStatus, "NotRequired"] && SameQ[postStatus, "NotRequired"],
    "NotRequired",
  True, "Invalid"
];

ExpandPhaseSpaceRegion[
  source : OnShellPhaseSpaceIR[id_, data_Association],
  region_ScalingRegion
] := Module[
  {
    regionData,
    fields,
    expanded,
    rejected,
    newData,
    workingData,
    domains,
    constraintData,
    constraintStatus,
    postConstraintData,
    postConstraintStatus,
    sourceConstraintReduction,
    sourceConstraintStatus,
    finalConstraintStatus,
    parameterization,
    coordinateExpression
  },
  regionData = regionApplicationData[region];
  If[regionData === $Failed,
    Return[Failure["InvalidScalingRegion", <|"Region" -> region|>]]
  ];
  If[
    MemberQ[
      {"Rejected", "Failed", "Incomplete"},
      Lookup[data, "Status", "Normalized"]
    ],
    Return[Failure[
      "InvalidRegionSource",
      <|"Source" -> source, "Status" -> Lookup[data, "Status", Missing[]]|>
    ]]
  ];
  sourceConstraintReduction = Lookup[data, "ConstraintReduction", <||>];
  sourceConstraintStatus = Lookup[
    sourceConstraintReduction,
    "Status",
    "NotRequired"
  ];
  If[sourceConstraintStatus === "Unreduced",
    Return[Failure[
      "RegionConstraintReductionUnresolved",
      <|"Source" -> source, "ConstraintReduction" -> sourceConstraintReduction|>
    ]]
  ];
  constraintData = ResolvePhaseSpaceConstraints[data];
  If[! AssociationQ[constraintData],
    Return[Failure[
      "RegionConstraintReductionFailed",
      <|"Source" -> source, "ConstraintReduction" -> constraintData|>
    ]]
  ];
  constraintStatus = Lookup[constraintData, "Status", Missing["NotSpecified"]];
  If[constraintStatus === "Unreduced",
    Return[Failure[
      "RegionConstraintReductionUnresolved",
      <|"Source" -> source, "ConstraintReduction" -> constraintData|>
    ]]
  ];
  If[! MemberQ[{"Accepted", "NotRequired"}, constraintStatus],
    Return[Failure[
      "InvalidRegionConstraintStatus",
      <|"Source" -> source, "ConstraintReduction" -> constraintData|>
    ]]
  ];
  coordinateExpression = constraintData["EffectiveExpression"] /.
    PhaseSpacePlusProjectionRules[data] /.
    Lookup[data, "KinematicRules", {}];
  coordinateExpression = ReduceLorentzAlgebraIR[coordinateExpression];
  coordinateExpression = phaseSpacePositionNormalize[
    coordinateExpression
  ];
  workingData = Join[
    data,
    <|
      "Expression" -> coordinateExpression,
      "MeasurementFactors" ->
        constraintData["EffectiveMeasurementFactors"],
      "RapidityFactors" -> constraintData["EffectiveRapidityFactors"],
      "SupportFactors" -> constraintData["ResidualSupportFactors"],
      "PhaseSpaceVariables" ->
        constraintData["EffectivePhaseSpaceVariables"]
    |>
  ];
  fields = Select[
    {
      "Expression",
      "Measure",
      "MeasurementFactors",
      "RapidityFactors",
      "SupportFactors"
    },
    KeyExistsQ[workingData, #] &
  ];
  expanded = AssociationMap[
    regionApplicationExpandValue[workingData[#], region] &,
    fields
  ];
  rejected = Select[
    Normal[expanded],
    Lookup[Last[#], "Status", "Rejected"] =!= "Accepted" &
  ];
  If[rejected =!= {},
    Return[Failure[
      "PhaseSpaceRegionExpansionFailed",
      <|
        "Region" -> region,
        "RejectedFields" -> Association[rejected],
        "Source" -> source
      |>
    ]]
  ];
  newData = workingData;
  Scan[
    Function[
      field,
      AssociateTo[newData, field -> expanded[field]["Coefficient"]]
    ],
    fields
  ];
  domains = regionApplicationDomainRules[region];
  If[
    MatchQ[domains, {(_Rule | _RuleDelayed)...}] &&
      KeyExistsQ[newData, "PhaseSpaceVariables"],
    AssociateTo[
      newData,
      "PhaseSpaceVariables" -> regionApplicationApplyDomains[
        newData["PhaseSpaceVariables"],
        domains
      ]
    ]
  ];
  parameterization = Lookup[newData, "OnShellParameterization", {}];
  If[ListQ[parameterization],
    parameterization = regionApplicationParameterization[
      parameterization,
      region
    ];
    If[FailureQ[parameterization], Return[parameterization]];
    AssociateTo[newData, "OnShellParameterization" -> parameterization]
  ];
  postConstraintData = ResolvePhaseSpaceConstraints[newData];
  If[! AssociationQ[postConstraintData],
    Return[Failure[
      "PostRegionConstraintReductionFailed",
      <|"Region" -> region, "ConstraintReduction" -> postConstraintData|>
    ]]
  ];
  postConstraintStatus = Lookup[
    postConstraintData,
    "Status",
    Missing["NotSpecified"]
  ];
  If[postConstraintStatus === "Unreduced",
    Return[Failure[
      "PostRegionConstraintReductionUnresolved",
      <|"Region" -> region, "ConstraintReduction" -> postConstraintData|>
    ]]
  ];
  If[! MemberQ[{"Accepted", "NotRequired"}, postConstraintStatus],
    Return[Failure[
      "InvalidPostRegionConstraintStatus",
      <|"Region" -> region, "ConstraintReduction" -> postConstraintData|>
    ]]
  ];
  AssociateTo[
    newData,
    <|
      "Expression" -> postConstraintData["EffectiveExpression"],
      "MeasurementFactors" -> postConstraintData["EffectiveMeasurementFactors"],
      "RapidityFactors" -> postConstraintData["EffectiveRapidityFactors"],
      "SupportFactors" -> postConstraintData["ResidualSupportFactors"],
      "PhaseSpaceVariables" -> postConstraintData["EffectivePhaseSpaceVariables"]
    |>
  ];
  If[KeyExistsQ[newData, "OnShellParameterization"],
    AssociateTo[
      newData,
      "OnShellParameterization" ->
        regionApplicationApplyConstraintRulesToParameterization[
          newData["OnShellParameterization"],
          postConstraintData
        ]
    ]
  ];
  finalConstraintStatus = regionApplicationMergedConstraintStatus[
    sourceConstraintStatus,
    postConstraintStatus
  ];
  If[finalConstraintStatus === "Invalid",
    Return[Failure[
      "InvalidMergedConstraintStatus",
      <|
        "SourceStatus" -> sourceConstraintStatus,
        "PostRegionStatus" -> postConstraintStatus
      |>
    ]]
  ];
  AssociateTo[
    newData,
    "ConstraintReduction" -> Join[
      If[AssociationQ[sourceConstraintReduction], sourceConstraintReduction, <||>],
      <|
        "Status" -> finalConstraintStatus,
        "RegionSupportReduction" -> <|
          "BeforeExpansion" -> constraintData,
          "AfterExpansion" -> postConstraintData
        |>,
        "Diagnostics" -> Join[
          Lookup[sourceConstraintReduction, "Diagnostics", {}],
          Lookup[constraintData, "Diagnostics", {}],
          Lookup[postConstraintData, "Diagnostics", {}]
        ]
      |>
    ]
  ];
  AssociateTo[
    newData,
    "RegionExpansion" -> <|
      "Status" -> "Accepted",
      "Region" -> region,
      "FieldPowers" -> AssociationMap[
        Lookup[expanded[#], "Power"] &,
        fields
      ],
      "ConstraintReduction" -> <|
        "BeforeExpansion" -> constraintData,
        "AfterExpansion" -> postConstraintData
      |>,
      "Source" -> source
    |>
  ];
  OnShellPhaseSpaceIR[
    {id, "RegionExpansion", region},
    newData
  ]
];

regionApplicationEdgeMomentum[data_Association, edgeID_] := Module[{matches},
  matches = Cases[
    Lookup[data, "EdgeMomentumMap", {}],
    EdgeMomentumAssignment[edgeID, assignment_Association] :>
      Lookup[assignment, "Momentum", Missing["NotSpecified"]]
  ];
  If[
    Length[matches] =!= 1 || MissingQ[First[matches]],
    Failure[
      "ZeroBinEdgeMomentumUnresolved",
      <|"EdgeID" -> edgeID, "Matches" -> matches|>
    ],
    First[matches]
  ]
];

regionApplicationParameterizationForMomentum[
  data_Association,
  momentum_
] := Module[{matches},
  matches = Select[
    Lookup[data, "OnShellParameterization", {}],
    AssociationQ[#] &&
      SameQ[Lookup[#, "OriginalMomentum", Missing[]], momentum] &
  ];
  If[
    Length[matches] =!= 1,
    Failure[
      "ZeroBinParameterizationUnresolved",
      <|"Momentum" -> momentum, "Matches" -> matches|>
    ],
    First[matches]
  ]
];

regionApplicationLightConeBindings[
  specification_Association,
  parameterization_Association,
  sourceData_Association
] := Module[
  {
    scaling,
    basis,
    basisData,
    sourceBasis,
    sourceBasisData,
    momentumRule,
    momentumExpression,
    transverseVariables,
    nDot,
    nBarDot,
    transverse,
    components,
    keys
  },
  scaling = Lookup[specification, "MomentumScaling", Missing["NotSpecified"]];
  basis = Lookup[specification, "LightConeBasis", Missing["NotSpecified"]];
  basisData = If[
    AssociationQ[basis],
    phaseSpaceLightConeBasisData[basis],
    Failure["InvalidLightConeBasis", <|"Basis" -> basis|>]
  ];
  If[
    ! AssociationQ[scaling] || FailureQ[basisData],
    Return[Failure[
      "InvalidLightConeRegionSpecification",
      <|"Specification" -> specification|>
    ]]
  ];
  sourceBasis = Lookup[sourceData, "LightConeBasis", Missing["NotSpecified"]];
  sourceBasisData = If[
    AssociationQ[sourceBasis],
    phaseSpaceLightConeBasisData[sourceBasis],
    Failure["InvalidLightConeBasis", <|"Basis" -> sourceBasis|>]
  ];
  If[
    FailureQ[sourceBasisData] || ! SameQ[sourceBasisData, basisData],
    Return[Failure[
      "ZeroBinLightConeBasisMismatch",
      <|
        "RegionBasis" -> basisData,
        "SourceBasis" -> sourceBasis
      |>
    ]]
  ];
  momentumRule = Lookup[
    parameterization,
    "MomentumRule",
    Missing["NotSpecified"]
  ];
  If[! MatchQ[momentumRule, _Rule],
    Return[Failure[
      "ZeroBinMomentumRuleRequired",
      <|"Parameterization" -> parameterization|>
    ]]
  ];
  momentumExpression = Last[momentumRule];
  transverseVariables = DeleteCases[
    Lookup[
      Select[
        Lookup[sourceData, "OnShellParameterization", {}],
        AssociationQ
      ],
      "TransverseVariable",
      Missing["NotSpecified"]
    ],
    _Missing
  ];
  nDot = phaseSpaceLightConeProjection[
    basisData["ProjectionDirection"],
    momentumExpression,
    transverseVariables,
    basisData
  ];
  nBarDot = phaseSpaceLightConeProjection[
    basisData["ConjugateDirection"],
    momentumExpression,
    transverseVariables,
    basisData
  ];
  transverse = Lookup[
    parameterization,
    "TransverseSolution",
    Missing["NotSpecified"]
  ];
  components = <|
    "NDot" -> nDot,
    "NBarDot" -> nBarDot,
    "Transverse" -> transverse
  |>;
  keys = Keys[scaling];
  If[
    Complement[keys, Keys[components]] =!= {} ||
      ! FreeQ[Lookup[components, keys], _Missing | _Failure | $Failed],
    Return[Failure[
      "ZeroBinMomentumComponentsUnresolved",
      <|
        "Specification" -> specification,
        "Parameterization" -> parameterization,
        "Components" -> components
      |>
    ]]
  ];
  KeyTake[components, keys]
];

regionApplicationComponentBindings[
  specification_Association,
  parameterization_Association,
  sourceData_Association
] := Switch[
  Lookup[specification, "BindingKind", Missing["NotSpecified"]],
  "LightConeOnShell",
    regionApplicationLightConeBindings[
      specification,
      parameterization,
      sourceData
    ],
  kind_,
    Failure[
      "UnsupportedRegionBindingKind",
      <|"BindingKind" -> kind, "Specification" -> specification|>
    ]
];

regionApplicationOverlapByID[overlaps_List, overlapID_] := Module[{matches},
  matches = Select[
    overlaps,
    AssociationQ[#] && SameQ[Lookup[#, "OverlapID", Missing[]], overlapID] &
  ];
  If[
    Length[matches] =!= 1,
    Failure[
      "ZeroBinOverlapUnresolved",
      <|"OverlapID" -> overlapID, "Matches" -> matches|>
    ],
    First[matches]
  ]
];

regionApplicationZeroBinTargets[
  problemData_Association,
  sourceData_Association
] := Module[
  {
    regionSpecifications,
    overlaps,
    particles,
    targets,
    result,
    particleID,
    particleData,
    overlapIDs,
    overlap,
    overlapID,
    parentMode,
    regionID,
    specification,
    momentum,
    parameterization,
    bindings
  },
  regionSpecifications = Lookup[
    problemData,
    "RegionSpecifications",
    Missing["NotSpecified"]
  ];
  overlaps = Lookup[problemData, "OverlapRegions", Missing["NotSpecified"]];
  particles = Lookup[sourceData, "CutParticles", Missing["NotSpecified"]];
  If[
    ! AssociationQ[regionSpecifications] || ! ListQ[overlaps] ||
      ! ListQ[particles],
    Return[Failure[
      "ZeroBinCalculationDataRequired",
      <|
        "RegionSpecifications" -> regionSpecifications,
        "OverlapRegions" -> overlaps,
        "CutParticles" -> particles
      |>
    ]]
  ];
  targets = Reap[
    Do[
      particleID = particle[[1]];
      particleData = regionApplicationParticleData[particle];
      If[particleData === $Failed,
        Sow[Failure[
          "InvalidZeroBinCutParticle",
          <|"Particle" -> particle|>
        ]];
        Continue[]
      ];
      overlapIDs = Lookup[particleData, "OverlapRegions", {}];
      If[! ListQ[overlapIDs],
        Sow[Failure[
          "InvalidCutParticleOverlapRegions",
          <|"ParticleID" -> particleID, "OverlapRegions" -> overlapIDs|>
        ]];
        Continue[]
      ];
      Do[
        overlap = regionApplicationOverlapByID[overlaps, overlapID];
        If[FailureQ[overlap], Sow[overlap]; Continue[]];
        If[
          ! SameQ[Lookup[overlap, "SubtractionKind", Missing[]], "ZeroBin"],
          Continue[]
        ];
        parentMode = Lookup[overlap, "ParentMode", Missing["NotSpecified"]];
        If[
          MissingQ[parentMode] ||
            ! SameQ[parentMode, Lookup[particleData, "Mode", Missing[]]],
          Sow[Failure[
            "ZeroBinParentModeMismatch",
            <|
              "ParticleID" -> particleID,
              "ParticleMode" -> Lookup[particleData, "Mode", Missing[]],
              "OverlapSpecification" -> overlap
            |>
          ]];
          Continue[]
        ];
        regionID = Lookup[overlap, "RegionID", Missing["NotSpecified"]];
        If[MissingQ[regionID] || ! KeyExistsQ[regionSpecifications, regionID],
          Sow[Failure[
            "ZeroBinRegionSpecificationMissing",
            <|"ParticleID" -> particleID, "OverlapSpecification" -> overlap|>
          ]];
          Continue[]
        ];
        specification = regionApplicationOverlapRegionSpecification[
          overlap,
          regionSpecifications
        ];
        If[FailureQ[specification], Sow[specification]; Continue[]];
        momentum = regionApplicationEdgeMomentum[
          sourceData,
          Lookup[particleData, "EdgeID", Missing["NotSpecified"]]
        ];
        If[FailureQ[momentum], Sow[momentum]; Continue[]];
        parameterization = regionApplicationParameterizationForMomentum[
          sourceData,
          momentum
        ];
        If[FailureQ[parameterization], Sow[parameterization]; Continue[]];
        bindings = regionApplicationComponentBindings[
          specification,
          parameterization,
          sourceData
        ];
        If[FailureQ[bindings], Sow[bindings]; Continue[]];
        Sow[<|
          "ParticleID" -> particleID,
          "EdgeID" -> Lookup[particleData, "EdgeID", Missing["NotSpecified"]],
          "ParentMode" -> parentMode,
          "LimitMode" -> Lookup[overlap, "LimitMode", Missing["NotSpecified"]],
          "OverlapID" -> overlapID,
          "RegionID" -> regionID,
          "OverlapSpecification" -> overlap,
          "RegionSpecification" -> specification,
          "RoutedMomentum" -> momentum,
          "ComponentBindings" -> bindings
        |>],
        {overlapID, overlapIDs}
      ],
      {particle, particles}
    ]
  ];
  result = If[Last[targets] === {}, {}, First[Last[targets]]];
  If[AnyTrue[result, FailureQ],
    Return[Failure[
      "ZeroBinTargetResolutionFailed",
      <|"Targets" -> result|>
    ]]
  ];
  DeleteDuplicatesBy[
    result,
    {Lookup[#, "ParticleID"], Lookup[#, "OverlapID"]} &
  ]
];

regionApplicationTargetKey[target_Association] := {
  Lookup[target, "OverlapID", Missing["NotSpecified"]],
  Lookup[target, "ParticleID", Missing["NotSpecified"]]
};

regionApplicationTargetProvenance[target_Association] := KeyTake[
  target,
  {
    "ParticleID",
    "EdgeID",
    "ParentMode",
    "LimitMode",
    "OverlapID",
    "RegionID",
    "RoutedMomentum",
    "ComponentBindings"
  }
];

regionApplicationMergeRules[
  ruleLists_List,
  field_String
] := Module[{rules, groups, conflicts},
  rules = Flatten[ruleLists, 1];
  If[rules === {}, Return[{}]];
  If[! MatchQ[rules, {(_Rule | _RuleDelayed)...}],
    Return[Failure[
      "InvalidOverlapIntersectionRules",
      <|"Field" -> field, "Rules" -> rules|>
    ]]
  ];
  groups = GatherBy[rules, First];
  conflicts = Select[
    groups,
    Length[DeleteDuplicates[Last /@ #, SameQ]] =!= 1 &
  ];
  If[conflicts =!= {},
    Return[Failure[
      "ConflictingOverlapIntersectionRules",
      <|"Field" -> field, "Conflicts" -> conflicts|>
    ]]
  ];
  First /@ groups
];

regionApplicationSubtractionTargetSubsets[targets_List] := Module[
  {ordered},
  ordered = SortBy[
    targets,
    ToString[regionApplicationTargetKey[#], InputForm] &
  ];
  Flatten[
    Subsets[ordered, {#}] & /@ Range[Length[ordered]],
    1
  ]
];

regionApplicationMaterializeOverlapIntersection[
  targets : {_Association ..},
  regionSpecifications_Association
] := Module[
  {
    orderedTargets,
    regions,
    regionData,
    parameters,
    scalingRules,
    leadingRules,
    variableDomains,
    assumptions,
    intersectionID
  },
  orderedTargets = SortBy[
    targets,
    ToString[regionApplicationTargetKey[#], InputForm] &
  ];
  regions = Map[
    regionApplicationMaterializeOverlapRegion[
      #["OverlapSpecification"],
      regionSpecifications,
      #["ComponentBindings"]
    ] &,
    orderedTargets
  ];
  If[AnyTrue[regions, FailureQ],
    Return[Failure[
      "OverlapIntersectionRegionConstructionFailed",
      <|"Targets" -> orderedTargets, "Regions" -> regions|>
    ]]
  ];
  regionData = regionApplicationData /@ regions;
  If[MemberQ[regionData, $Failed],
    Return[Failure[
      "InvalidOverlapIntersectionRegion",
      <|"Targets" -> orderedTargets, "Regions" -> regions|>
    ]]
  ];
  parameters = DeleteDuplicates[
    Lookup[regionData, "ExpansionParameter", Missing["NotSpecified"]],
    SameQ
  ];
  If[Length[parameters] =!= 1 || MissingQ[First[parameters]],
    Return[Failure[
      "IncompatibleOverlapExpansionParameters",
      <|"Targets" -> orderedTargets, "ExpansionParameters" -> parameters|>
    ]]
  ];
  scalingRules = regionApplicationMergeRules[
    Lookup[regionData, "ScalingRules", {}],
    "ScalingRules"
  ];
  If[FailureQ[scalingRules], Return[scalingRules]];
  leadingRules = regionApplicationMergeRules[
    Lookup[regionData, "LeadingRules", {}],
    "LeadingRules"
  ];
  If[FailureQ[leadingRules], Return[leadingRules]];
  variableDomains = regionApplicationMergeRules[
    Lookup[regionData, "VariableDomains", {}],
    "VariableDomains"
  ];
  If[FailureQ[variableDomains], Return[variableDomains]];
  assumptions = And @@ Lookup[regionData, "Assumptions", True];
  intersectionID = {
    "OverlapIntersection",
    regionApplicationTargetKey /@ orderedTargets
  };
  ScalingRegion[
    intersectionID,
    <|
      "ExpansionParameter" -> First[parameters],
      "ScalingRules" -> scalingRules,
      "Assumptions" -> assumptions,
      "LeadingRules" -> leadingRules,
      "VariableDomains" -> variableDomains,
      "SourceRegions" -> regions,
      "IntersectionTargets" ->
        (regionApplicationTargetProvenance /@ orderedTargets)
    |>
  ]
];

regionApplicationBuildOverlapContribution[
  source : OnShellPhaseSpaceIR[sourceID_, _Association],
  targets : {_Association ..},
  regionSpecifications_Association
] := Module[
  {
    orderedTargets,
    region,
    expanded,
    data,
    tagged,
    annotated,
    contributionID,
    targetProvenance,
    subtractionOrder,
    regionKind
  },
  orderedTargets = SortBy[
    targets,
    ToString[regionApplicationTargetKey[#], InputForm] &
  ];
  region = regionApplicationMaterializeOverlapIntersection[
    orderedTargets,
    regionSpecifications
  ];
  If[FailureQ[region], Return[region]];
  expanded = ExpandPhaseSpaceRegion[source, region];
  If[FailureQ[expanded], Return[expanded]];
  If[! MatchQ[expanded, OnShellPhaseSpaceIR[_, _Association]],
    Return[Failure[
      "OverlapRegionExpansionInvalid",
      <|"Targets" -> orderedTargets, "Expanded" -> expanded|>
    ]]
  ];
  data = expanded[[2]];
  targetProvenance = regionApplicationTargetProvenance /@ orderedTargets;
  subtractionOrder = Length[orderedTargets];
  regionKind = If[subtractionOrder === 1, "ZeroBin", "Overlap"];
  contributionID = {
    sourceID,
    regionKind,
    regionApplicationTargetKey /@ orderedTargets
  };
  tagged = OnShellPhaseSpaceIR[
    contributionID,
    Join[
      data,
      <|
        "RegionExpansion" -> Join[
          data["RegionExpansion"],
          <|
            "Kind" -> regionKind,
            "SubtractionTargets" -> targetProvenance,
            "SubtractionOrder" -> subtractionOrder
          |>
        ],
        "SubtractionRegion" -> regionKind,
        "SubtractionTargets" -> targetProvenance,
        "SubtractionOrder" -> subtractionOrder
      |>
    ]
  ];
  annotated = AnnotateContributionRegion[tagged, regionKind];
  If[
    annotated === $Failed,
    Failure[
      "RegionSubtractionContributionMetadataRequired",
      <|"Targets" -> orderedTargets, "Contribution" -> tagged|>
    ],
    annotated
  ]
];

BuildZeroBinContributions[
  problem_,
  source : OnShellPhaseSpaceIR[_, sourceData_Association]
] := Module[
  {problemData, targets, targetSubsets, regionSpecifications, contributions},
  problemData = regionApplicationProblemData[problem];
  If[problemData === $Failed,
    Return[Failure[
      "ZeroBinProblemDataRequired",
      <|"Problem" -> problem|>
    ]]
  ];
  targets = regionApplicationZeroBinTargets[problemData, sourceData];
  If[FailureQ[targets], Return[targets]];
  targetSubsets = regionApplicationSubtractionTargetSubsets[targets];
  regionSpecifications = problemData["RegionSpecifications"];
  contributions = regionApplicationBuildOverlapContribution[
      source,
      #,
      regionSpecifications
    ] & /@ targetSubsets;
  If[AnyTrue[contributions, FailureQ],
    Failure[
      "ZeroBinConstructionFailed",
      <|
        "Contributions" -> contributions,
        "Targets" -> targets,
        "TargetSubsets" -> targetSubsets
      |>
    ],
    contributions
  ]
];
