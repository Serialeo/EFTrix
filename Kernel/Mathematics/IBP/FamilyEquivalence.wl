(* Exact reduction-family coordinate mapping under dummy loop/external
   relabeling and propagator reordering. *)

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
  ibpFamilyCanonicalIndexMap,
  ibpFamilyMapPowers,
  ibpFamilyMapIntegrals,
  ibpFamilyDirectionMap,
  ibpFamilyCompareCanonicalData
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
  "Cut", "Prescription", "SymbolicIBP", "Targets", "PreferredIntegrals", "Parameters",
  "BranchConditions", "KinematicInvariantDimensions", "CutEnergyMomenta"
};

ibpFamilyReductionCoreQ[core_Association] := Module[
  {n, family, loops, external, parameters},
  If[Sort[Keys[core]] =!= Sort[ibpFamilyReductionCoreRequiredKeys], Return[False]];
  family = core["Family"];
  loops = core["LoopMomenta"];
  external = core["ExternalMomenta"];
  parameters = core["Parameters"];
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
    ListQ[core["CutEnergyMomenta"]] &&
    Length[core["CutEnergyMomenta"]] === n &&
    ListQ[core["Prescription"]] && Length[core["Prescription"]] === n &&
    AllTrue[core["Prescription"], MemberQ[{-1, 0, 1}, #] &] &&
    AssociationQ[core["SymbolicIBP"]] &&
    AllTrue[Keys[core["SymbolicIBP"]], IntegerQ[#] && 1 <= # <= n &] &&
    ListQ[core["Targets"]] && core["Targets"] =!= {} &&
    ListQ[core["PreferredIntegrals"]] &&
    AllTrue[Join[core["Targets"], core["PreferredIntegrals"]],
      MatchQ[#, IBPIntegralIR[family, powers_List] /;
        Length[powers] === n && AllTrue[powers, IntegerQ]] &] &&
    ListQ[core["BranchConditions"]] &&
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
  "CutEnergyMomenta" -> Lookup[data, "CutEnergyMomenta",
    ConstantArray[0, Length[data["Cut"]]]],
  "Prescription" -> data["Prescription"],
  "SymbolicIBP" -> data["SymbolicIBP"],
  "Targets" -> data["Targets"],
  "PreferredIntegrals" -> data["PreferredIntegrals"],
  "Parameters" -> data["Parameters"],
  "BranchConditions" -> Lookup[data, "BranchConditions", {}],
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
    dimension, propagators, cutEnergyMomenta, momentumConservation,
    scalarProducts, numericRules,
    parameters, parameterDimensions, branchConditions, records, recordKeys, order,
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
  cutEnergyMomenta = ibpFamilyCanonicalExpression[# /. variableRules] & /@
    core["CutEnergyMomenta"];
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
      ! FreeQ[{propagators, cutEnergyMomenta}, $Failed],
    Return[ibpFamilyEquivalenceFailure[
      "IBPFamilyCanonicalAlgebraFailed"
    ], Module]
  ];
  parameters = SortBy[core["Parameters"], ibpFamilyCanonicalString];
  parameterDimensions = SortBy[
    Normal[core["KinematicInvariantDimensions"]],
    ibpFamilyCanonicalString[First[#]] &
  ];
  branchConditions = SortBy[
    core["BranchConditions"] /. variableRules,
    ibpFamilyCanonicalString
  ];
  records = MapIndexed[
    <|
      "SourceIndex" -> First[#2],
      "Polynomial" -> #1,
      "Prescription" -> core["Prescription"][[First[#2]]],
      "TopSector" -> core["TopSector"][[First[#2]]],
      "Cut" -> core["Cut"][[First[#2]]],
      "SymbolicBase" -> Lookup[core["SymbolicIBP"], First[#2], 0],
      "CutEnergyMomentum" -> cutEnergyMomenta[[First[#2]]]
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
    "BranchConditions" -> branchConditions
  |>;
  signatureString = ibpFamilyCanonicalString[signature];
  <|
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
    "CanonicalString",
    "LoopSourceToCanonical", "ExternalSourceToCanonical",
    "PropagatorSourceToCanonical"
  };
  If[
    Sort[Keys[canonical]] =!= Sort[required],
    False,
    loopMap = canonical["LoopSourceToCanonical"];
    externalMap = canonical["ExternalSourceToCanonical"];
    propagatorMap = canonical["PropagatorSourceToCanonical"];
    StringQ[canonical["CanonicalString"]] &&
      ListQ[loopMap] && ListQ[externalMap] && ListQ[propagatorMap] &&
      Sort[loopMap] === Range[Length[core["LoopMomenta"]]] &&
      Sort[externalMap] === Range[Length[core["ExternalMomenta"]]] &&
      Sort[propagatorMap] === Range[Length[core["Propagators"]]]
  ]
];

ibpFamilyCanonicalDataQ[_, _] := False;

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
] := Module[{},
  If[
    ! ibpFamilyReductionCoreQ[leftCore] ||
      ! ibpFamilyReductionCoreQ[rightCore] ||
      ! ibpFamilyCanonicalDataQ[leftCore, leftCanonical] ||
      ! ibpFamilyCanonicalDataQ[rightCore, rightCanonical],
    Return[ibpFamilyEquivalenceFailure[
      "InvalidIBPReductionFamilyCanonicalPair"
    ], Module]
  ];
  If[leftCanonical["CanonicalString"] =!= rightCanonical["CanonicalString"],
    Return[ibpFamilyEquivalenceFailure[
      "NoExactPermutationCanonicalMatch"
    ], Module]
  ];
  ibpFamilyDirectionMap[leftCore, rightCore, leftCanonical, rightCanonical]
];
