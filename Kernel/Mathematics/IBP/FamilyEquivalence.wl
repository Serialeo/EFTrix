(* Exact reduction-family equivalence under dummy loop/external relabeling and
   propagator reordering.  This layer deliberately does not prove equality of
   source IntegralTaskIR objects and does not assume general loop shifts or
   GL(L) changes of basis.  Lack of a canonical match is therefore
   Undetermined, not ProvenDifferent. *)

ClearAll[
  ibpFamilyEquivalenceFailure,
  ibpFamilyCanonicalLoop,
  ibpFamilyCanonicalExternal,
  ibpFamilyCanonicalString,
  ibpFamilyCanonicalExpression,
  ibpFamilyCanonicalRuleList,
  ibpFamilyReductionCoreRequiredKeys,
  ibpFamilyReductionCoreQ,
  ibpFamilyReductionCoreData,
  ibpFamilyReductionCore,
  ibpFamilyCanonicalCandidate,
  ibpFamilyNextPermutation,
  ibpFamilyCanonicalDataFromCore,
  ibpFamilyCanonicalDataQ,
  ibpFamilyValidateCanonicalDataForCore,
  ibpFamilyCanonicalIndexMap,
  ibpFamilyMapPowers,
  ibpFamilyMapIntegrals,
  ibpFamilyDirectionMap,
  ibpFamilyCompareCanonicalData,
  ibpFamilyCompareCoreData,
  CompareIBPReductionFamilies,
  MapIBPIntegralThroughFamilyEquivalence
];

ibpFamilyEquivalenceFailure[tag_, data_Association : <||>] := Failure[tag, data];

ibpFamilyCanonicalString[value_] := ToString[FullForm[Unevaluated[value]], InputForm];

ibpFamilyCanonicalExpression[expression_] := Quiet@Check[
  Expand[Cancel[Together[expression]]],
  $Failed
];

ibpFamilyCanonicalRuleList[rules_List, variableRules_List] := Module[
  {pairs},
  pairs = Map[
    Function[rule,
      {
        ibpFamilyCanonicalExpression[First[rule] /. variableRules],
        ibpFamilyCanonicalExpression[Last[rule] /. variableRules]
      }
    ],
    rules
  ];
  If[! FreeQ[pairs, $Failed], Return[$Failed, Module]];
  SortBy[pairs, ibpFamilyCanonicalString]
];

ibpFamilyReductionCoreRequiredKeys = {
  "Family", "Dimension", "Propagators", "LoopMomenta", "ExternalMomenta",
  "MomentumConservation", "ScalarProducts", "TopSector", "NumericRules",
  "Cut", "Prescription", "Targets", "PreferredIntegrals", "Parameters",
  "IBPBoundaryTerms", "KinematicInvariantDimensions"
};

ibpFamilyReductionCoreQ[core_Association] := Module[
  {n, family, loops, external, parameters, boundary},
  If[Sort[Keys[core]] =!= Sort[ibpFamilyReductionCoreRequiredKeys], Return[False]];
  family = core["Family"];
  loops = core["LoopMomenta"];
  external = core["ExternalMomenta"];
  parameters = core["Parameters"];
  boundary = core["IBPBoundaryTerms"];
  n = Length[core["Propagators"]];
  StringQ[family] && StringTrim[family] =!= "" &&
    ListQ[loops] && loops =!= {} && ListQ[external] && ListQ[parameters] &&
    AllTrue[Join[loops, external, parameters], MatchQ[#, _Symbol] &] &&
    DuplicateFreeQ[Join[loops, external, parameters]] &&
    ListQ[core["Propagators"]] && n > 0 &&
    ListQ[core["MomentumConservation"]] &&
    AllTrue[core["MomentumConservation"], MatchQ[#, _Rule] &] &&
    ListQ[core["ScalarProducts"]] &&
    AllTrue[core["ScalarProducts"], MatchQ[#, _Rule] &] &&
    ListQ[core["NumericRules"]] &&
    AllTrue[core["NumericRules"], MatchQ[#, _Rule] &] &&
    ListQ[core["TopSector"]] && Length[core["TopSector"]] === n &&
    AllTrue[core["TopSector"], MemberQ[{0, 1}, #] &] &&
    ListQ[core["Cut"]] && Length[core["Cut"]] === n &&
    AllTrue[core["Cut"], MemberQ[{0, 1}, #] &] &&
    ListQ[core["Prescription"]] && Length[core["Prescription"]] === n &&
    AllTrue[core["Prescription"], MemberQ[{-1, 0, 1}, #] &] &&
    ListQ[core["Targets"]] && core["Targets"] =!= {} &&
    ListQ[core["PreferredIntegrals"]] &&
    AllTrue[Join[core["Targets"], core["PreferredIntegrals"]],
      MatchQ[#, IBPIntegralIR[family, powers_List] /;
        Length[powers] === n && AllTrue[powers, IntegerQ]] &] &&
    AssociationQ[boundary] &&
    And @@ (KeyExistsQ[boundary, #] & /@ {"Status", "Assumptions"}) &&
    MemberQ[{"ProvenAbsent", "AccountedFor", "Unproven"}, boundary["Status"]] &&
    ListQ[boundary["Assumptions"]] &&
    AssociationQ[core["KinematicInvariantDimensions"]] &&
    ContainsAll[parameters, Keys[core["KinematicInvariantDimensions"]]] &&
    AllTrue[Values[core["KinematicInvariantDimensions"]], IntegerQ]
];

ibpFamilyReductionCoreQ[_] := False;

ibpFamilyReductionCoreData[data_Association] := <|
  "Family" -> data["Family"],
  "Dimension" -> data["Dimension"],
  "Propagators" -> data["Propagators"],
  "LoopMomenta" -> data["LoopMomenta"],
  "ExternalMomenta" -> data["ExternalMomenta"],
  "MomentumConservation" -> data["MomentumConservation"],
  "ScalarProducts" -> data["ScalarProducts"],
  "TopSector" -> data["TopSector"],
  "NumericRules" -> data["NumericRules"],
  "Cut" -> data["Cut"],
  "Prescription" -> data["Prescription"],
  "Targets" -> data["Targets"],
  "PreferredIntegrals" -> data["PreferredIntegrals"],
  "Parameters" -> data["Parameters"],
  "IBPBoundaryTerms" -> KeyTake[data["IBPBoundaryTerms"], {"Status", "Assumptions"}],
  "KinematicInvariantDimensions" -> Lookup[
    data, "KinematicInvariantDimensions", <||>
  ]
|>;

ibpFamilyReductionCore[
  problem : IBPReductionProblemIR[_, data_Association]
] := Module[{validated},
  validated = ValidateIBPReductionProblemIR[problem];
  If[FailureQ[validated], Return[validated, Module]];
  ibpFamilyReductionCoreData[data]
];

ibpFamilyCanonicalCandidate[
  core_Association,
  loopPermutation_List,
  externalPermutation_List
] := Module[
  {
    loops, external, loopCanonical, externalCanonical, variableRules,
    dimension, propagators, momentumConservation, scalarProducts, numericRules,
    parameters, parameterDimensions, boundary, records, recordKeys, order,
    sortedRecords, loopSourceToCanonical, externalSourceToCanonical,
    propagatorSourceToCanonical, signature, signatureString
  },
  loops = core["LoopMomenta"];
  external = core["ExternalMomenta"];
  loopCanonical = Table[ibpFamilyCanonicalLoop[i], {i, Length[loops]}];
  externalCanonical = Table[ibpFamilyCanonicalExternal[i], {i, Length[external]}];
  variableRules = Join[
    Thread[loops[[loopPermutation]] -> loopCanonical],
    Thread[external[[externalPermutation]] -> externalCanonical]
  ];
  dimension = ibpFamilyCanonicalExpression[core["Dimension"] /. variableRules];
  propagators = ibpFamilyCanonicalExpression[# /. variableRules] & /@
    core["Propagators"];
  momentumConservation = ibpFamilyCanonicalRuleList[
    core["MomentumConservation"], variableRules
  ];
  scalarProducts = ibpFamilyCanonicalRuleList[
    core["ScalarProducts"], variableRules
  ];
  numericRules = ibpFamilyCanonicalRuleList[
    core["NumericRules"], variableRules
  ];
  If[
    MemberQ[{dimension, momentumConservation, scalarProducts, numericRules}, $Failed] ||
      ! FreeQ[propagators, $Failed],
    Return[ibpFamilyEquivalenceFailure[
      "IBPFamilyCanonicalAlgebraFailed"
    ], Module]
  ];
  parameters = SortBy[core["Parameters"], ibpFamilyCanonicalString];
  parameterDimensions = SortBy[
    Normal[core["KinematicInvariantDimensions"]],
    ibpFamilyCanonicalString[First[#]] &
  ];
  boundary = <|
    "Status" -> core["IBPBoundaryTerms"]["Status"],
    "Assumptions" -> SortBy[
      core["IBPBoundaryTerms"]["Assumptions"] /. variableRules,
      ibpFamilyCanonicalString
    ]
  |>;
  records = MapIndexed[
    <|
      "SourceIndex" -> First[#2],
      "Polynomial" -> #1,
      "Prescription" -> core["Prescription"][[First[#2]]],
      "TopSector" -> core["TopSector"][[First[#2]]],
      "Cut" -> core["Cut"][[First[#2]]]
    |> &,
    propagators
  ];
  recordKeys = ibpFamilyCanonicalString[KeyDrop[#, "SourceIndex"]] & /@ records;
  order = Ordering[recordKeys];
  sortedRecords = KeyDrop[#, "SourceIndex"] & /@ records[[order]];
  loopSourceToCanonical = Table[
    First@FirstPosition[loopPermutation, i],
    {i, Length[loops]}
  ];
  externalSourceToCanonical = Table[
    First@FirstPosition[externalPermutation, i],
    {i, Length[external]}
  ];
  propagatorSourceToCanonical = Table[
    First@FirstPosition[order, i],
    {i, Length[records]}
  ];
  signature = <|
    "LoopCount" -> Length[loops],
    "ExternalMomentumCount" -> Length[external],
    "Dimension" -> dimension,
    "Parameters" -> parameters,
    "KinematicInvariantDimensions" -> parameterDimensions,
    "MomentumConservation" -> momentumConservation,
    "ScalarProducts" -> scalarProducts,
    "NumericRules" -> numericRules,
    "PropagatorRecords" -> sortedRecords,
    "Boundary" -> boundary
  |>;
  signatureString = ibpFamilyCanonicalString[signature];
  <|
    "Signature" -> signature,
    "CanonicalString" -> signatureString,
    "LoopSourceToCanonical" -> loopSourceToCanonical,
    "ExternalSourceToCanonical" -> externalSourceToCanonical,
    "PropagatorSourceToCanonical" -> propagatorSourceToCanonical
  |>
];

(* Lexicographic successor of a permutation of consecutive integers.
   Empty and singleton permutations both have no successor. *)
ibpFamilyNextPermutation[permutation_List] := Module[{next, pivot, successor},
  next = permutation;
  pivot = Length[next] - 1;
  While[pivot >= 1 && next[[pivot]] >= next[[pivot + 1]], pivot--];
  If[pivot < 1, Return[None, Module]];
  successor = Length[next];
  While[next[[successor]] <= next[[pivot]], successor--];
  next[[{pivot, successor}]] = next[[{successor, pivot}]];
  Join[Take[next, pivot], Reverse[Drop[next, pivot]]]
];

ibpFamilyCanonicalDataFromCore[core_Association] := Module[
  {loopPermutation, externalPermutation, candidate, best = None},
  If[! ibpFamilyReductionCoreQ[core],
    Return[ibpFamilyEquivalenceFailure[
      "InvalidIBPReductionFamilyCore",
      <|"Core" -> HoldForm[core]|>
    ], Module]
  ];
  (* Search the same complete permutation space, retaining only the current
     candidate and minimum rather than factorial-size candidate tables. *)
  loopPermutation = Range[Length[core["LoopMomenta"]]];
  While[loopPermutation =!= None,
    externalPermutation = Range[Length[core["ExternalMomenta"]]];
    While[externalPermutation =!= None,
      candidate = ibpFamilyCanonicalCandidate[core, loopPermutation, externalPermutation];
      If[FailureQ[candidate], Return[candidate, Module]];
      best = If[best === None, candidate,
        First@MinimalBy[{best, candidate}, #CanonicalString &]];
      externalPermutation = ibpFamilyNextPermutation[externalPermutation]
    ];
    loopPermutation = ibpFamilyNextPermutation[loopPermutation]
  ];
  best
];

ibpFamilyCanonicalDataQ[core_Association, canonical_Association] := Module[
  {required, loopMap, externalMap, propagatorMap},
  required = {
    "Signature", "CanonicalString",
    "LoopSourceToCanonical", "ExternalSourceToCanonical",
    "PropagatorSourceToCanonical"
  };
  If[
    Sort[Keys[canonical]] =!= Sort[required],
    False,
    loopMap = canonical["LoopSourceToCanonical"];
    externalMap = canonical["ExternalSourceToCanonical"];
    propagatorMap = canonical["PropagatorSourceToCanonical"];
    AssociationQ[canonical["Signature"]] &&
      StringQ[canonical["CanonicalString"]] &&
      ListQ[loopMap] && ListQ[externalMap] && ListQ[propagatorMap] &&
      Sort[loopMap] === Range[Length[core["LoopMomenta"]]] &&
      Sort[externalMap] === Range[Length[core["ExternalMomenta"]]] &&
      Sort[propagatorMap] === Range[Length[core["Propagators"]]]
  ]
];

ibpFamilyCanonicalDataQ[_, _] := False;

ibpFamilyValidateCanonicalDataForCore[
  core_Association,
  canonical_Association
] := Module[{loopPermutation, externalPermutation, rebuilt},
  If[
    ! ibpFamilyReductionCoreQ[core] ||
      ! ibpFamilyCanonicalDataQ[core, canonical],
    Return[ibpFamilyEquivalenceFailure[
      "InvalidIBPFamilyCanonicalWitness",
      <|"Core" -> HoldForm[core], "Canonical" -> HoldForm[canonical]|>
    ], Module]
  ];
  loopPermutation = Ordering[canonical["LoopSourceToCanonical"]];
  externalPermutation = Ordering[canonical["ExternalSourceToCanonical"]];
  rebuilt = ibpFamilyCanonicalCandidate[
    core,
    loopPermutation,
    externalPermutation
  ];
  If[
    FailureQ[rebuilt],
    rebuilt,
    If[
      SameQ[rebuilt, canonical],
      canonical,
      ibpFamilyEquivalenceFailure[
        "IBPFamilyCanonicalWitnessReconstructionMismatch",
        <|"Recorded" -> HoldForm[canonical], "Rebuilt" -> HoldForm[rebuilt]|>
      ]
    ]
  ]
];

ibpFamilyValidateCanonicalDataForCore[core_, canonical_] :=
  ibpFamilyEquivalenceFailure["InvalidIBPFamilyCanonicalWitness", <|
    "Core" -> HoldForm[core], "Canonical" -> HoldForm[canonical]|>];

ibpFamilyCanonicalIndexMap[left_List, right_List] := Table[
  First@FirstPosition[right, left[[i]]],
  {i, Length[left]}
];

ibpFamilyMapPowers[powers_List, indexMap_List] := Module[{mapped},
  If[
    Length[powers] =!= Length[indexMap] ||
      Sort[indexMap] =!= Range[Length[indexMap]],
    Return[$Failed, Module]
  ];
  mapped = ConstantArray[0, Length[powers]];
  Do[mapped[[indexMap[[i]]]] = powers[[i]], {i, Length[powers]}];
  mapped
];

ibpFamilyMapIntegrals[
  integrals_List,
  sourceFamily_String,
  targetFamily_String,
  indexMap_List
] := Module[{mapped},
  If[
    ! AllTrue[integrals,
      MatchQ[#, IBPIntegralIR[sourceFamily, powers_List] /;
        Length[powers] === Length[indexMap] && AllTrue[powers, IntegerQ]] &],
    Return[$Failed, Module]
  ];
  mapped = integrals /. IBPIntegralIR[sourceFamily, powers_List] :>
    IBPIntegralIR[targetFamily, ibpFamilyMapPowers[powers, indexMap]];
  If[! FreeQ[mapped, $Failed], $Failed, mapped]
];

ibpFamilyDirectionMap[
  sourceCore_Association,
  targetCore_Association,
  sourceCanonical_Association,
  targetCanonical_Association
] := Module[
  {loopIndexMap, externalIndexMap, propagatorIndexMap, mappedTargets, mappedPreferred},
  loopIndexMap = ibpFamilyCanonicalIndexMap[
    sourceCanonical["LoopSourceToCanonical"],
    targetCanonical["LoopSourceToCanonical"]
  ];
  externalIndexMap = ibpFamilyCanonicalIndexMap[
    sourceCanonical["ExternalSourceToCanonical"],
    targetCanonical["ExternalSourceToCanonical"]
  ];
  propagatorIndexMap = ibpFamilyCanonicalIndexMap[
    sourceCanonical["PropagatorSourceToCanonical"],
    targetCanonical["PropagatorSourceToCanonical"]
  ];
  mappedTargets = ibpFamilyMapIntegrals[
    sourceCore["Targets"],
    sourceCore["Family"],
    targetCore["Family"],
    propagatorIndexMap
  ];
  mappedPreferred = ibpFamilyMapIntegrals[
    sourceCore["PreferredIntegrals"],
    sourceCore["Family"],
    targetCore["Family"],
    propagatorIndexMap
  ];
  If[MemberQ[{mappedTargets, mappedPreferred}, $Failed],
    Return[ibpFamilyEquivalenceFailure[
      "IBPFamilyIntegralMapFailed"
    ], Module]
  ];
  <|
    "LoopMomentumRules" -> Thread[
      sourceCore["LoopMomenta"] -> targetCore["LoopMomenta"][[loopIndexMap]]
    ],
    "ExternalMomentumRules" -> Thread[
      sourceCore["ExternalMomenta"] -> targetCore["ExternalMomenta"][[externalIndexMap]]
    ],
    "PropagatorIndexMap" -> propagatorIndexMap,
    "MappedTargets" -> mappedTargets,
    "MappedPreferredIntegrals" -> mappedPreferred
  |>
];

ibpFamilyCompareCanonicalData[
  leftCore_Association,
  rightCore_Association,
  leftCanonical_Association,
  rightCanonical_Association
] := Module[
  {leftToRight, rightToLeft, equivalent},
  If[
    ! ibpFamilyReductionCoreQ[leftCore] ||
      ! ibpFamilyReductionCoreQ[rightCore] ||
      ! ibpFamilyCanonicalDataQ[leftCore, leftCanonical] ||
      ! ibpFamilyCanonicalDataQ[rightCore, rightCanonical],
    Return[ibpFamilyEquivalenceFailure[
      "InvalidIBPReductionFamilyCanonicalPair"
    ], Module]
  ];
  equivalent = SameQ[
    leftCanonical["CanonicalString"],
    rightCanonical["CanonicalString"]
  ];
  If[equivalent,
    leftToRight = ibpFamilyDirectionMap[
      leftCore, rightCore, leftCanonical, rightCanonical
    ];
    If[FailureQ[leftToRight], Return[leftToRight, Module]];
    rightToLeft = ibpFamilyDirectionMap[
      rightCore, leftCore, rightCanonical, leftCanonical
    ];
    If[FailureQ[rightToLeft], Return[rightToLeft, Module]];
    <|
      "Status" -> "ProvenEquivalent",
      "Data" -> <|
        "LeftCore" -> leftCore,
        "RightCore" -> rightCore,
        "LeftCanonical" -> leftCanonical,
        "RightCanonical" -> rightCanonical,
        "Reason" -> "ExactDummyPermutationAndPropagatorReordering",
        "LeftToRight" -> leftToRight,
        "RightToLeft" -> rightToLeft,
        "Verification" -> <|
          "ExactCanonicalSignatureMatch" -> True,
          "LoopMomentumRelabelingOnly" -> True,
          "ExternalMomentumRelabelingOnly" -> True,
          "PropagatorReorderingOnly" -> True,
          "SourceTaskEquivalenceNotAsserted" -> True,
          "PhysicalContributionEqualityNotAsserted" -> True
        |>,
        "Diagnostics" -> {}
      |>
    |>,
    <|
      "Status" -> "Undetermined",
      "Data" -> <|
        "LeftCore" -> leftCore,
        "RightCore" -> rightCore,
        "LeftCanonical" -> leftCanonical,
        "RightCanonical" -> rightCanonical,
        "Reason" -> "NoExactPermutationCanonicalMatch",
        "LeftToRight" -> None,
        "RightToLeft" -> None,
        "Verification" -> <|
          "ExactCanonicalSignatureMatch" -> False,
          "GeneralLoopBasisTransformNotTested" -> True,
          "SourceTaskEquivalenceNotAsserted" -> True,
          "PhysicalContributionEqualityNotAsserted" -> True
        |>,
        "Diagnostics" -> {}
      |>
    |>
  ]
];

ibpFamilyCompareCoreData[leftCore_Association, rightCore_Association] := Module[
  {leftCanonical, rightCanonical},
  If[
    ! ibpFamilyReductionCoreQ[leftCore] || ! ibpFamilyReductionCoreQ[rightCore],
    Return[ibpFamilyEquivalenceFailure[
      "InvalidIBPReductionFamilyCorePair"
    ], Module]
  ];
  leftCanonical = ibpFamilyCanonicalDataFromCore[leftCore];
  If[FailureQ[leftCanonical], Return[leftCanonical, Module]];
  rightCanonical = ibpFamilyCanonicalDataFromCore[rightCore];
  If[FailureQ[rightCanonical], Return[rightCanonical, Module]];
  ibpFamilyCompareCanonicalData[
    leftCore,
    rightCore,
    leftCanonical,
    rightCanonical
  ]
];

ibpFamilyCompareCoreData[left_, right_] := ibpFamilyEquivalenceFailure[
  "InvalidIBPReductionFamilyCorePair",
  <|"LeftCore" -> HoldForm[left], "RightCore" -> HoldForm[right]|>
];

CompareIBPReductionFamilies[
  left_IBPReductionProblemIR,
  right_IBPReductionProblemIR
] := Module[{leftCore, rightCore, compared, result},
  leftCore = ibpFamilyReductionCore[left];
  If[FailureQ[leftCore], Return[leftCore, Module]];
  rightCore = ibpFamilyReductionCore[right];
  If[FailureQ[rightCore], Return[rightCore, Module]];
  compared = ibpFamilyCompareCoreData[leftCore, rightCore];
  If[FailureQ[compared], Return[compared, Module]];
  result = IBPFamilyEquivalenceResult[compared["Status"], compared["Data"]];
  result
];

CompareIBPReductionFamilies[left_, right_] := ibpFamilyEquivalenceFailure[
  "InvalidIBPReductionFamilyComparisonInput",
  <|"Left" -> HoldForm[left], "Right" -> HoldForm[right]|>
];

MapIBPIntegralThroughFamilyEquivalence[
  equivalence : IBPFamilyEquivalenceResult["ProvenEquivalent", data_Association],
  integral_IBPIntegralIR,
  direction_String : "LeftToRight"
] := Module[{validated, mapping, sourceCore, targetCore, mapped},
  (* This is a mathematical transformation, not a getter.  Validate the
     explicit witnesses even for caller-built objects; this checks one
     recorded candidate on each side and never repeats permutation search. *)
  validated = ValidateIBPFamilyEquivalenceResult[equivalence];
  If[FailureQ[validated], Return[validated, Module]];
  If[
    ! ContainsAll[
      Keys[data],
      {"LeftCore", "RightCore", "LeftToRight", "RightToLeft"}
    ],
    Return[ibpFamilyEquivalenceFailure[
      "InvalidIBPFamilyEquivalenceMapData"
    ], Module]
  ];
  Switch[direction,
    "LeftToRight",
      mapping = data["LeftToRight"];
      sourceCore = data["LeftCore"];
      targetCore = data["RightCore"],
    "RightToLeft",
      mapping = data["RightToLeft"];
      sourceCore = data["RightCore"];
      targetCore = data["LeftCore"],
    _,
      Return[ibpFamilyEquivalenceFailure[
        "InvalidIBPFamilyEquivalenceMapDirection",
        <|"Direction" -> direction|>
      ], Module]
  ];
  mapped = ibpFamilyMapIntegrals[
    {integral},
    sourceCore["Family"],
    targetCore["Family"],
    mapping["PropagatorIndexMap"]
  ];
  If[
    mapped === $Failed,
    ibpFamilyEquivalenceFailure[
      "IBPFamilyEquivalenceIntegralFamilyMismatch",
      <|"Integral" -> HoldForm[integral], "Direction" -> direction|>
    ],
    First[mapped]
  ]
];

MapIBPIntegralThroughFamilyEquivalence[equivalence_, integral_, direction___] :=
  ibpFamilyEquivalenceFailure[
    "InvalidIBPFamilyEquivalenceIntegralMapInput",
    <|
      "Equivalence" -> HoldForm[equivalence],
      "Integral" -> HoldForm[integral],
      "Direction" -> HoldForm[direction]
    |>
  ];
