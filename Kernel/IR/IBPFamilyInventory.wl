(* Compact contracts for exact IBP reduction-family equivalence and batch
   inventory. Source projections retain complete reconstruction evidence;
   classification still does not assert IntegralTask equivalence or equality
   of physical source contributions. *)

ClearAll[
  ibpFamilyInventoryFailure,
  ibpFamilyInventoryValidateAccounting,
  ibpFamilyInventoryValidateSources,
  ValidateIBPFamilyEquivalenceResult,
  ValidateIBPFamilyInventoryIR,
  IBPFamilyInventoryRepresentatives,
  IBPFamilyInventoryFailures
];

ibpFamilyInventoryFailure[tag_, data_Association : <||>] := Failure[tag, data];

ValidateIBPFamilyEquivalenceResult[
  result : IBPFamilyEquivalenceResult[status_String, data_Association]
] := Module[{leftCanonical, rightCanonical, expected},
  If[! MemberQ[{"ProvenEquivalent", "Undetermined"}, status],
    Return[ibpFamilyInventoryFailure[
      "InvalidIBPFamilyEquivalenceStatus",
      <|"Status" -> status|>
    ], Module]
  ];
  If[
    Sort[Keys[data]] =!= Sort[{
      "LeftCore", "RightCore", "LeftCanonical", "RightCanonical",
      "Reason", "LeftToRight", "RightToLeft", "Verification", "Diagnostics"
    }] || ! AssociationQ[data["LeftCore"]] || ! AssociationQ[data["RightCore"]] ||
      ! AssociationQ[data["Verification"]] || ! ListQ[data["Diagnostics"]],
    Return[ibpFamilyInventoryFailure[
      "InvalidIBPFamilyEquivalenceResultData",
      <|"Status" -> status, "Data" -> HoldForm[data]|>
    ], Module]
  ];
  leftCanonical = ibpFamilyValidateCanonicalDataForCore[
    data["LeftCore"],
    data["LeftCanonical"]
  ];
  If[FailureQ[leftCanonical], Return[leftCanonical, Module]];
  rightCanonical = ibpFamilyValidateCanonicalDataForCore[
    data["RightCore"],
    data["RightCanonical"]
  ];
  If[FailureQ[rightCanonical], Return[rightCanonical, Module]];
  expected = ibpFamilyCompareCanonicalData[
    data["LeftCore"],
    data["RightCore"],
    leftCanonical,
    rightCanonical
  ];
  If[FailureQ[expected], Return[expected, Module]];
  If[
    ! SameQ[
      result,
      IBPFamilyEquivalenceResult[expected["Status"], expected["Data"]]
    ],
    Return[ibpFamilyInventoryFailure[
      "IBPFamilyEquivalenceReconstructionMismatch",
      <|"Result" -> HoldForm[result]|>
    ], Module]
  ];
  result
];

ValidateIBPFamilyEquivalenceResult[result_] := ibpFamilyInventoryFailure[
  "InvalidIBPFamilyEquivalenceResult",
  <|"Result" -> HoldForm[result]|>
];

(* Every supplied input is represented either by all of its indexed problems
   or by its original Failure. Counts alone cannot establish coverage. *)
ibpFamilyInventoryValidateAccounting[data_Association] := Module[
  {members, problems, failures, problemKeys, successfulInputs, failedInputs},
  members = Flatten[(#["Members"] &) /@ data["Classes"], 1];
  problems = Join[members, data["UnclassifiedProblems"]];
  failures = data["FailureRecords"];
  If[! AllTrue[Join[problems, failures], AssociationQ],
    Return[ibpFamilyInventoryFailure["InvalidIBPFamilyInventoryAccountingRecords"], Module]];
  problemKeys = ({Lookup[#, "InputIndex", None],
      Lookup[#, "ProjectionProblemIndex", None]} &) /@ problems;
  failedInputs = Lookup[#, "InputIndex", None] & /@ failures;
  If[! AllTrue[Flatten[problemKeys], IntegerQ[#] && # > 0 &] ||
      ! AllTrue[failedInputs, IntegerQ[#] && # > 0 &] ||
      ! DuplicateFreeQ[problemKeys] || ! DuplicateFreeQ[failedInputs],
    Return[ibpFamilyInventoryFailure["IBPFamilyInventoryDuplicateOrInvalidSourceIndex"], Module]];
  (* A proven zero projection has a source record but no reduction problem.
     Source validation below reconstructs its zero proof, not a trusted flag. *)
  successfulInputs = Lookup[#, "InputIndex", None] & /@ data["SourceRecords"];
  If[! AllTrue[successfulInputs, IntegerQ[#] && # > 0 &] ||
      ! DuplicateFreeQ[successfulInputs] ||
      Complement[First /@ problemKeys, successfulInputs] =!= {},
    Return[ibpFamilyInventoryFailure["InvalidIBPFamilyInventorySourceAccounting"], Module]];
  If[Sort[Join[successfulInputs, failedInputs]] =!=
      Range[data["InputOffset"] + 1, data["InputOffset"] + data["InputCount"]] ||
      data["ProjectionCount"] =!= Length[successfulInputs] +
        Count[failures, r_Association /; Lookup[r, "Stage", None] === "ProblemExtraction"] ||
      ! AllTrue[GatherBy[problemKeys, First], Sort[Last /@ #] === Range[Length[#]] &],
    Return[ibpFamilyInventoryFailure["IBPFamilyInventoryInputCoverageMismatch", <|
      "InputCount" -> data["InputCount"], "SuccessfulInputs" -> successfulInputs,
      "FailedInputs" -> failedInputs|>], Module]];
  If[! AllTrue[Join[failures, data["UnclassifiedProblems"]],
      FailureQ[Lookup[#, "Failure", None]] &&
        SameQ[Lookup[#, "FailureTag", None], #["Failure"][[1]]] &] ||
      ! AllTrue[failures, MemberQ[{"Input", "Projection", "ProblemExtraction"},
        Lookup[#, "Stage", None]] &],
    Return[ibpFamilyInventoryFailure["IBPFamilyInventoryFailureCauseMissing"], Module]];
  True
];

(* Retain a reconstructible source, not a trusted flag or a hash of one.
   Projection validation rederives coefficients, external factors, measure
   accounting, prescriptions and transformation evidence from its source. *)
ibpFamilyInventoryValidateSources[data_Association] := Module[
  {sources, problemsByInput, sourceIndices, source, projection, validated,
   problems, records, inputID},
  sources = data["SourceRecords"];
  If[! AllTrue[sources, AssociationQ[#] &&
      Sort[Keys[#]] === Sort[{"InputIndex", "InputID", "Projection"}] &],
    Return[ibpFamilyInventoryFailure["InvalidIBPFamilyInventorySourceRecords"], Module]
  ];
  problemsByInput = GroupBy[
    Join[Flatten[(#["Members"] &) /@ data["Classes"], 1], data["UnclassifiedProblems"]],
    #["InputIndex"] &
  ];
  sourceIndices = (#["InputIndex"] &) /@ sources;
  If[! DuplicateFreeQ[sourceIndices] || sourceIndices =!= Sort[sourceIndices] ||
      Complement[Keys[problemsByInput], sourceIndices] =!= {},
    Return[ibpFamilyInventoryFailure["IBPFamilyInventorySourceCoverageMismatch",
      <|"SourceIndices" -> sourceIndices, "ExpectedIndices" -> Sort[Keys[problemsByInput]]|>
    ], Module]
  ];
  Do[
    projection = source["Projection"];
    validated = ValidateIBPFamilyProjectionIR[projection];
    If[FailureQ[validated], Return[validated, Module]];
    inputID = source["InputID"];
    If[! AnyTrue[{projection[[1]], projection[[2, "SourceTask"]][[1]]},
        SameQ[#, inputID] &],
      Return[ibpFamilyInventoryFailure["IBPFamilyInventorySourceIdentityMismatch",
        <|"InputIndex" -> source["InputIndex"]|>], Module]
    ];
    problems = projection[[2, "Problems"]];
    records = SortBy[Lookup[problemsByInput, source["InputIndex"], {}],
      #["ProjectionProblemIndex"] &];
    If[Length[records] =!= Length[problems] ||
        ! And @@ MapThread[Function[{record, problem},
          SameQ[record["InputID"], inputID] &&
          SameQ[record["ProblemID"], problem[[1]]] &&
          (! KeyExistsQ[record, "Core"] ||
            SameQ[record["Core"], ibpFamilyReductionCoreData[problem[[2]]]])
        ], {records, problems}],
      Return[ibpFamilyInventoryFailure["IBPFamilyInventorySourceProblemMismatch",
        <|"InputIndex" -> source["InputIndex"]|>], Module]
    ],
    {source, sources}
  ];
  True
];

ValidateIBPFamilyInventoryIR[
  inventory : IBPFamilyInventoryIR[id_, data_Association]
] := Module[
  {
    required, missing, unknown, classes, failures, unclassified,
    accounting, classValidation, sourceValidation, memberCount,
    expectedFailureClasses, verification
  },
  required = {
    "InputOffset", "InputCount", "ProjectionCount", "ProblemCount", "FailureRecords",
    "FailureClasses", "UnclassifiedProblems", "Classes", "Verification",
    "SourceRecords", "Diagnostics"
  };
  missing = Select[required, ! KeyExistsQ[data, #] &];
  unknown = Complement[Keys[data], required];
  If[missing =!= {} || unknown =!= {},
    Return[ibpFamilyInventoryFailure[
      "InvalidIBPFamilyInventoryFields",
      <|"ID" -> id, "MissingKeys" -> missing, "UnknownKeys" -> unknown|>
    ], Module]
  ];
  If[
    ! IntegerQ[data["InputOffset"]] || data["InputOffset"] < 0 ||
      ! IntegerQ[data["InputCount"]] || data["InputCount"] < 0 ||
      ! IntegerQ[data["ProjectionCount"]] || data["ProjectionCount"] < 0 ||
      ! IntegerQ[data["ProblemCount"]] || data["ProblemCount"] < 0 ||
      ! ListQ[data["FailureRecords"]] || ! ListQ[data["FailureClasses"]] ||
      ! ListQ[data["UnclassifiedProblems"]] || ! ListQ[data["Classes"]] ||
      ! AllTrue[data["Classes"], AssociationQ] || ! ListQ[data["SourceRecords"]] ||
      ! AssociationQ[data["Verification"]] || ! ListQ[data["Diagnostics"]],
    Return[ibpFamilyInventoryFailure[
      "InvalidIBPFamilyInventoryData",
      <|"ID" -> id, "Data" -> HoldForm[data]|>
    ], Module]
  ];
  classes = data["Classes"];
  failures = data["FailureRecords"];
  unclassified = data["UnclassifiedProblems"];
  classValidation = ibpFamilyInventoryValidateClasses[classes];
  If[FailureQ[classValidation], Return[classValidation, Module]];
  accounting = ibpFamilyInventoryValidateAccounting[data];
  If[FailureQ[accounting], Return[accounting, Module]];
  sourceValidation = ibpFamilyInventoryValidateSources[data];
  If[FailureQ[sourceValidation], Return[sourceValidation, Module]];
  memberCount = Total[Length[Lookup[#, "Members", {}]] & /@ classes];
  If[memberCount + Length[unclassified] =!= data["ProblemCount"],
    Return[ibpFamilyInventoryFailure[
      "IBPFamilyInventoryProblemAccountingMismatch",
      <|
        "ProblemCount" -> data["ProblemCount"],
        "ClassifiedProblemCount" -> memberCount,
        "UnclassifiedProblemCount" -> Length[unclassified]
      |>
    ], Module]
  ];
  If[data["ProjectionCount"] > data["InputCount"],
    Return[ibpFamilyInventoryFailure[
      "IBPFamilyInventoryProjectionCountInvalid",
      <|"InputCount" -> data["InputCount"], "ProjectionCount" -> data["ProjectionCount"]|>
    ], Module]
  ];
  expectedFailureClasses = ibpFamilyInventoryFailureClasses[failures];
  If[! SameQ[data["FailureClasses"], expectedFailureClasses],
    Return[ibpFamilyInventoryFailure[
      "IBPFamilyInventoryFailureClassMismatch",
      <|"Expected" -> expectedFailureClasses, "Actual" -> data["FailureClasses"]|>
    ], Module]
  ];
  verification = data["Verification"];
  If[
    ! And @@ (TrueQ[Lookup[verification, #, False]] & /@ {
      "AllSuccessfulProblemsAccountedFor",
      "RecordedFamilyEquivalencesVerified",
      "UndeterminedNeverMerged",
      "RepresentativeTargetsUnioned"
    }),
    Return[ibpFamilyInventoryFailure[
      "IBPFamilyInventoryVerificationIncomplete",
      <|"Verification" -> verification|>
    ], Module]
  ];
  inventory
];

ValidateIBPFamilyInventoryIR[inventory_] := ibpFamilyInventoryFailure[
  "InvalidIBPFamilyInventoryIR",
  <|"Inventory" -> HoldForm[inventory]|>
];

IBPFamilyInventoryRepresentatives[
  inventory : IBPFamilyInventoryIR[_, data_Association]
] := Module[{classes, representatives},
  classes = Lookup[data, "Classes", Missing["NotSpecified"]];
  If[! ListQ[classes] || ! AllTrue[classes, AssociationQ],
    Return[ibpFamilyInventoryFailure[
      "InvalidIBPFamilyInventoryClasses",
      <|"Inventory" -> HoldForm[inventory]|>
    ], Module]
  ];
  representatives = Lookup[#, "MergedProblem", Missing["NotSpecified"]] & /@ classes;
  If[
    AllTrue[representatives, MatchQ[#, _IBPReductionProblemIR] &],
    representatives,
    ibpFamilyInventoryFailure[
      "InvalidIBPFamilyInventoryRepresentatives",
      <|"Inventory" -> HoldForm[inventory]|>
    ]
  ]
];

IBPFamilyInventoryRepresentatives[inventory_] := ibpFamilyInventoryFailure[
  "InvalidIBPFamilyInventoryIR",
  <|"Inventory" -> HoldForm[inventory]|>
];

IBPFamilyInventoryFailures[
  inventory : IBPFamilyInventoryIR[_, data_Association]
] := Module[{failures},
  failures = Lookup[data, "FailureClasses", Missing["NotSpecified"]];
  If[
    ListQ[failures] && AllTrue[failures, AssociationQ],
    failures,
    ibpFamilyInventoryFailure[
      "InvalidIBPFamilyInventoryFailures",
      <|"Inventory" -> HoldForm[inventory]|>
    ]
  ]
];

IBPFamilyInventoryFailures[inventory_] := ibpFamilyInventoryFailure[
  "InvalidIBPFamilyInventoryIR",
  <|"Inventory" -> HoldForm[inventory]|>
];
