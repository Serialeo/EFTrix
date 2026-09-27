(* Reconstruct every source after one reduction per equivalent family class.
   Only the integral basis and the representative's reduction coefficients are
   relabelled. A source keeps its own combination, external factor, measure
   convention. This is reduction-level
   reconstruction, not analytic master evaluation or physical completion. *)

ClearAll[
  ibpFamilySourceBackMap,
  ibpFamilySourceReconstruction,
  ReconstructIBPFamilySources
];

(* The recorded source->representative signed permutation is bijective. Its inverse
   acts on propagator powers and momentum labels, not on source coefficients.
   Only the recorded unit-Jacobian signed permutation is inverted; no shift, scale or prescription change is inferred. *)
ibpFamilySourceBackMap[expression_, member_Association, class_Association] := Module[
  {integrals, mapped, sourceCore, representativeCore, mapping, inverseRules},
  sourceCore = member["Core"];
  representativeCore = class["RepresentativeCore"];
  mapping = member["MappingToRepresentative"];
  integrals = DeleteDuplicates@Cases[expression, _IBPIntegralIR, {0, Infinity}];
  mapped = ibpFamilyMapIntegrals[
    integrals, representativeCore["Family"], sourceCore["Family"],
    Ordering[mapping["PropagatorIndexMap"]]
  ];
  If[mapped === $Failed,
    Return[ibpFamilyInventoryFailure["IBPFamilySourceReductionMapFailed",
      <|"InputIndex" -> member["InputIndex"], "ProblemID" -> member["ProblemID"]|>
    ], Module]
  ];
  inverseRules = ibpFamilyInverseMomentumRules@Join[
    mapping["LoopMomentumRules"], mapping["ExternalMomentumRules"]
  ];
  (* Integral labels contain only family names and integer powers, so their
     mapped RHS cannot expose a momentum relabelling. Apply both independent
     maps in one tree traversal. *)
  expression /. Join[Thread[integrals -> mapped], inverseRules]
];

(* The inventory, source projections and class mappings were completed
   upstream and are trusted across the explicit stage boundary. The public
   entrypoint checks only the newly supplied representative reductions. *)
ibpFamilySourceReconstruction[
  source_Association, indexedMembers_Association,
  classes_List, reductionRecords_List
] := Module[
  {data, members, records, rules, masters, remaining, components,
   reducedCombinations, sourceExpression, failure,
   normalization, class, member, reduction, representativeTargets,
   selectedRules, uncoveredTargets, mappedRules, mappedMasters},
  data = source;
  normalization = data["FamilyMeasure"];
  If[normalization =!= "MinkowskiDMeasure",
    Return[ibpFamilyInventoryFailure["UnsupportedIBPFamilySourceNormalization",
      <|"InputIndex" -> source["InputIndex"], "Normalization" -> normalization|>
    ], Module]
  ];
  members = SortBy[Lookup[indexedMembers, source["InputIndex"], {}],
    #["Member"]["ProjectionProblemIndex"] &];
  records = {};
  Do[
    member = entry["Member"];
    class = classes[[entry["ClassIndex"]]];
    reduction = reductionRecords[[entry["ClassIndex"]]];
    (* A representative reduction covers the union of every equivalent
       member's targets. Select this member's targets before back-mapping so
       unrelated, potentially large coefficient trees are never traversed. *)
    representativeTargets = DeleteDuplicates[
      member["MappingToRepresentative", "MappedTargets"]
    ];
    selectedRules = Select[
      reduction["ResultRules"],
      MemberQ[representativeTargets, First[#]] &
    ];
    (* A target that is already a declared master needs no explicit identity
       rule. This is the shared reduction-result contract even though Kira's
       adapter materializes such identities for its native output. *)
    uncoveredTargets = Complement[
      representativeTargets,
      Join[First /@ selectedRules, reduction["Masters"]]
    ];
    If[uncoveredTargets =!= {},
      Return[ibpFamilyInventoryFailure[
        "IBPFamilySourceReductionTargetSelectionFailed",
        <|"InputIndex" -> member["InputIndex"],
          "ProblemID" -> member["ProblemID"],
          "UncoveredTargets" -> uncoveredTargets|>
      ], Module]
    ];
    mappedRules = ibpFamilySourceBackMap[selectedRules, member, class];
    If[FailureQ[mappedRules], Return[mappedRules, Module]];
    mappedMasters = ibpFamilySourceBackMap[reduction["Masters"], member, class];
    If[FailureQ[mappedMasters], Return[mappedMasters, Module]];
    AppendTo[records, <|
      "SourceReductionRules" -> mappedRules,
      "SourceMasters" -> mappedMasters
    |>],
    {entry, members}
  ];
  rules = Flatten[(#["SourceReductionRules"] &) /@ records, 1];
  masters = DeleteDuplicates@Flatten[(#["SourceMasters"] &) /@ records, 1];
  If[! DuplicateFreeQ[First /@ rules],
    Return[ibpFamilyInventoryFailure["IBPFamilySourceDuplicateReductionTarget",
      <|"InputIndex" -> source["InputIndex"]|>], Module]
  ];
  components = data["Components"];
  reducedCombinations = (#["IntegralCombination"] /. rules) & /@ components;
  remaining = DeleteDuplicates@Cases[
    reducedCombinations, _IBPIntegralIR, {0, Infinity}
  ];
  If[Complement[remaining, masters] =!= {},
    Return[ibpFamilyInventoryFailure["IBPFamilySourceUnreducedTargets",
      <|"InputIndex" -> source["InputIndex"],
        "UnreducedTargets" -> Complement[remaining, masters]|>], Module]
  ];
  sourceExpression = loopScalarSum@MapThread[
    ibpSourceComponentExpression[#1, #2] &,
    {components, reducedCombinations}
  ];
  failure = FirstCase[sourceExpression, item_Failure :> item, None, Infinity];
  If[FailureQ[failure], Return[failure, Module]];
  sourceExpression = CanonicalizeAlgebraIR[sourceExpression];
  If[FailureQ[sourceExpression], Return[sourceExpression, Module]];
  <|
    "InputIndex" -> source["InputIndex"],
    "InputID" -> source["InputID"],
    "FamilyMeasure" -> normalization,
    "RemainingMasters" -> remaining,
    "SourceReducedExpression" -> sourceExpression
  |>
];

ReconstructIBPFamilySources[
  inventory : IBPFamilyInventoryIR[_, data_Association], reductions_List
] := Module[
  {validated, classes, problems, problemIDs, reductionIDs, ordered, records,
   indexedMembers, reconstructed, combined, failure},
  If[data["FailureRecords"] =!= {} || data["UnclassifiedProblems"] =!= {},
    Return[ibpFamilyInventoryFailure["IBPFamilySourceReconstructionIncompleteInventory",
      <|"FailureRecords" -> data["FailureRecords"],
        "UnclassifiedProblems" -> data["UnclassifiedProblems"]|>], Module]
  ];
  classes = data["Classes"];
  problems = (#["MergedProblem"] &) /@ classes;
  problemIDs = (#[[1]] &) /@ problems;
  If[Length[reductions] =!= Length[problems],
    Return[ibpFamilyInventoryFailure["IBPFamilyReductionCoverageMismatch",
      <|"ExpectedProblemIDs" -> problemIDs, "ReductionCount" -> Length[reductions]|>
    ], Module]
  ];
  Do[
    validated = ValidateIBPReductionResultIR[reduction];
    If[FailureQ[validated], Return[validated, Module]];
    If[! FreeQ[reduction[[2, "Results"]],
          _Failure | $Failed | _Missing | _Real | Indeterminate | _DirectedInfinity],
      Return[ibpFamilyInventoryFailure["IBPFamilySourceInvalidReductionResult",
        <|"ReductionID" -> reduction[[1]]|>], Module]
    ],
    {reduction, reductions}
  ];
  reductionIDs = (#[[2, "ProblemID"]] &) /@ reductions;
  If[! DuplicateFreeQ[problemIDs] || ! DuplicateFreeQ[reductionIDs] ||
      Sort[problemIDs] =!= Sort[reductionIDs],
    Return[ibpFamilyInventoryFailure["IBPFamilyReductionCoverageMismatch",
      <|"ExpectedProblemIDs" -> problemIDs, "ActualProblemIDs" -> reductionIDs|>
    ], Module]
  ];
  ordered = Map[Function[id,
    SelectFirst[reductions, SameQ[#[[2, "ProblemID"]], id] &]], problemIDs];
  (* Match the signature of the complete qualified problem and its exact target/master closure.
     A reduction of an earlier, smaller target union cannot silently complete
     this inventory, even when its problem ID and local family name agree. *)
  records = MapThread[ibpSourceEvaluationReductionRecord, {problems, ordered}];
  failure = SelectFirst[records, FailureQ, None];
  If[FailureQ[failure], Return[failure, Module]];
  indexedMembers = GroupBy[
    Flatten[MapIndexed[Function[{class, index},
      (<|"ClassIndex" -> First[index], "Member" -> #|> &) /@ class["Members"]
    ], classes], 1],
    #["Member"]["InputIndex"] &
  ];
  reconstructed = Map[
    ibpFamilySourceReconstruction[#, indexedMembers, classes, records] &,
    data["SourceRecords"]
  ];
  failure = SelectFirst[reconstructed, FailureQ, None];
  If[FailureQ[failure], Return[failure, Module]];
  combined = SortBy[Join[reconstructed, data["NonIBPOutcomes"]],
    #["InputIndex"] &];
  If[(#["InputIndex"] &) /@ combined =!=
      Range[data["InputOffset"] + 1, data["InputOffset"] + data["InputCount"]],
    Return[ibpFamilyInventoryFailure["IBPFamilySourceReconstructionCoverageMismatch"], Module]
  ];
  combined
];

ReconstructIBPFamilySources[args___] := ibpFamilyInventoryFailure[
  "InvalidIBPFamilySourceReconstructionInput", <|"Arguments" -> HoldForm[{args}]|>
];
