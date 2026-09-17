(* Reconstruct every source after one reduction per proven family class.
   Only the integral basis and the representative's reduction coefficients are
   relabelled. A source keeps its own combination, external factor, measure
   accounting and complete projection evidence. This is reduction-level
   reconstruction, not analytic master evaluation or physical completion. *)

ClearAll[
  ibpFamilySourceBackMap,
  ibpFamilySourceReconstruction,
  ReconstructIBPFamilySources
];

(* The recorded source->representative permutation is bijective. Its inverse
   acts on propagator powers and momentum labels, not on source coefficients.
   No loop shift, rescaling, Jacobian or change of prescription is inferred. *)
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
  inverseRules = Reverse /@ Join[
    mapping["LoopMomentumRules"], mapping["ExternalMomentumRules"]
  ];
  (expression /. Thread[integrals -> mapped]) /. inverseRules
];

(* Called only after the inventory, source projections, class witnesses and
   representative reductions have been checked by the public entrypoint. *)
ibpFamilySourceReconstruction[
  source_Association, indexedMembers_Association,
  classes_List, reductionRecords_List
] := Module[
  {projection, data, members, records, rules, masters, remaining, reduced,
   normalization, class, member, reduction, mappedRules, mappedMasters},
  projection = source["Projection"];
  data = projection[[2]];
  normalization = data["IntegralNormalization"];
  If[normalization["FamilyMeasure"] =!= "MinkowskiDMeasure" ||
      normalization["NormalizationAccounting"] =!= "ExactProjectionFactorization" ||
      ! TrueQ[normalization["SourceNormalizationNotReapplied"]],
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
    mappedRules = ibpFamilySourceBackMap[reduction["ResultRules"], member, class];
    If[FailureQ[mappedRules], Return[mappedRules, Module]];
    mappedMasters = ibpFamilySourceBackMap[reduction["Masters"], member, class];
    If[FailureQ[mappedMasters], Return[mappedMasters, Module]];
    AppendTo[records, <|
      "ProjectionProblemIndex" -> member["ProjectionProblemIndex"],
      "ProblemID" -> member["ProblemID"],
      "RepresentativeProblem" -> class["MergedProblem"],
      "ReductionResult" -> reduction["ReductionResult"],
      "MappingToRepresentative" -> member["MappingToRepresentative"],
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
  reduced = data["IntegralCombination"] /. rules;
  remaining = DeleteDuplicates@Cases[reduced, _IBPIntegralIR, {0, Infinity}];
  If[Complement[remaining, masters] =!= {},
    Return[ibpFamilyInventoryFailure["IBPFamilySourceUnreducedTargets",
      <|"InputIndex" -> source["InputIndex"],
        "UnreducedTargets" -> Complement[remaining, masters]|>], Module]
  ];
  <|
    "InputIndex" -> source["InputIndex"],
    "InputID" -> source["InputID"],
    "SourceProjection" -> projection,
    "IntegralCombination" -> data["IntegralCombination"],
    "ExternalFactor" -> data["ExternalFactor"],
    "IntegralNormalization" -> normalization,
    "TransformEvidence" -> data["TransformEvidence"],
    "FamilyReductions" -> records,
    "ReducedIntegralCombination" -> reduced,
    "RemainingMasters" -> remaining,
    "SourceReducedExpression" -> If[data["ExternalFactor"] === IRScalar[1],
      IRScalar[reduced], IRProduct[{data["ExternalFactor"], IRScalar[reduced]}]],
    "Verification" -> <|
      "AllSourceProblemsMatched" -> True,
      "RepresentativeTargetsCovered" -> True,
      "ClosedOnDeclaredMasters" -> True,
      "SourceCoefficientsPreserved" -> True,
      "SourceNormalizationNotReapplied" -> True,
      "PhysicalCompletionAsserted" -> False
    |>
  |>
];

ReconstructIBPFamilySources[
  inventory : IBPFamilyInventoryIR[_, data_Association], reductions_List
] := Module[
  {validated, classes, problems, problemIDs, reductionIDs, ordered, records,
   qualification, indexedMembers, reconstructed, failure},
  validated = ValidateIBPFamilyInventoryIR[inventory];
  If[FailureQ[validated], Return[validated, Module]];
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
    qualification = reduction[[2, "Qualification"]][[2]];
    If[qualification["Status"] =!= "Eligible" ||
        (KeyExistsQ[qualification, "ProblemID"] &&
          qualification["ProblemID"] =!= reduction[[2, "ProblemID"]]) ||
        ! FreeQ[reduction[[2, "Results"]],
          _Failure | $Failed | _Missing | _Real | Indeterminate | _DirectedInfinity],
      Return[ibpFamilyInventoryFailure["IBPFamilySourceInvalidReductionEvidence",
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
  (* Match the complete qualified problem and its exact target/master closure.
     A reduction of an earlier, smaller target union cannot silently complete
     this inventory, even when its problem ID and local family name agree. *)
  records = MapThread[masterEvaluationReductionRecord, {problems, ordered}];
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
  If[(#["InputIndex"] &) /@ reconstructed =!=
      Range[data["InputOffset"] + 1, data["InputOffset"] + data["InputCount"]],
    Return[ibpFamilyInventoryFailure["IBPFamilySourceReconstructionCoverageMismatch"], Module]
  ];
  reconstructed
];

ReconstructIBPFamilySources[args___] := ibpFamilyInventoryFailure[
  "InvalidIBPFamilySourceReconstructionInput", <|"Arguments" -> HoldForm[{args}]|>
];
