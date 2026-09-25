(* Compact contracts for exact IBP reduction-family equivalence and batch
   inventory. Source records retain only componentwise reconstruction coefficients;
   classification still does not assert IntegralTask equivalence or equality
   of physical source contributions. *)

ClearAll[
  ibpFamilyInventoryFailure,
  ibpFamilyInventoryValidateAccounting,
  ibpFamilyInventoryValidateSources,
  ibpFamilyInventoryValidateNonIBPOutcomes,
  ValidateIBPFamilyInventoryIR,
  IBPFamilyInventoryRepresentatives,
  IBPFamilyInventoryFailures
];

ibpFamilyInventoryFailure[tag_, data_Association : <||>] := Failure[tag, data];

(* Every supplied input is represented by one projected source, one non-IBP
   outcome, or its original Failure. Counts alone cannot establish coverage. *)
ibpFamilyInventoryValidateAccounting[data_Association] := Module[
  {members, problems, failures, nonIBP, problemKeys, successfulInputs,
   nonIBPInputs, failedInputs},
  members = Flatten[(#["Members"] &) /@ data["Classes"], 1];
  problems = Join[members, data["UnclassifiedProblems"]];
  failures = data["FailureRecords"];
  nonIBP = data["NonIBPOutcomes"];
  If[! AllTrue[Join[problems, failures, nonIBP], AssociationQ],
    Return[ibpFamilyInventoryFailure["InvalidIBPFamilyInventoryAccountingRecords"], Module]];
  problemKeys = ({Lookup[#, "InputIndex", None],
      Lookup[#, "ProjectionProblemIndex", None]} &) /@ problems;
  failedInputs = Lookup[#, "InputIndex", None] & /@ failures;
  nonIBPInputs = Lookup[#, "InputIndex", None] & /@ nonIBP;
  If[! AllTrue[Flatten[problemKeys], IntegerQ[#] && # > 0 &] ||
      ! AllTrue[failedInputs, IntegerQ[#] && # > 0 &] ||
      ! AllTrue[nonIBPInputs, IntegerQ[#] && # > 0 &] ||
      ! DuplicateFreeQ[problemKeys] || ! DuplicateFreeQ[failedInputs] ||
      ! DuplicateFreeQ[nonIBPInputs],
    Return[ibpFamilyInventoryFailure["IBPFamilyInventoryDuplicateOrInvalidSourceIndex"], Module]];
  (* An established zero projection has a source record but no reduction problem.
     Source validation below requires the exact zero combination. *)
  successfulInputs = Lookup[#, "InputIndex", None] & /@ data["SourceRecords"];
  If[! AllTrue[successfulInputs, IntegerQ[#] && # > 0 &] ||
      ! DuplicateFreeQ[successfulInputs] ||
      ! DuplicateFreeQ[Join[successfulInputs, nonIBPInputs, failedInputs]] ||
      Complement[First /@ problemKeys, successfulInputs] =!= {},
    Return[ibpFamilyInventoryFailure["InvalidIBPFamilyInventorySourceAccounting"], Module]];
  If[Sort[Join[successfulInputs, nonIBPInputs, failedInputs]] =!=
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
      ! AllTrue[failures, MemberQ[{"Input", "Reduction", "Projection", "ProblemExtraction"},
        Lookup[#, "Stage", None]] &],
    Return[ibpFamilyInventoryFailure["IBPFamilyInventoryFailureCauseMissing"], Module]];
  True
];

(* Source records contain only the coefficients needed for reconstruction.
   Exact projection checks happen at construction, before its source is released.
   Inventory validation checks its own accounting and target contract. *)
ibpFamilyInventoryValidateSources[data_Association] := Module[
  {sources, problemsByInput, sourceIndices, records, combinations, integrals, targets},
  sources = data["SourceRecords"];
  If[! AllTrue[sources, AssociationQ[#] &&
      Sort[Keys[#]] === Sort[{"InputIndex", "InputID", "Components",
        "FamilyMeasure"}] &&
      #["FamilyMeasure"] === "MinkowskiDMeasure" &&
      ListQ[#["Components"]] && AllTrue[#["Components"],
        AssociationQ[#] &&
          Sort[Keys[#]] === Sort[{
            "ExternalFactor", "IntegralCombination", "ParameterIntegral"
          }] &&
          ibpReductionExplicitQ[Values[#]] &&
          ibpFamilyIntegralPolynomialQ[#["IntegralCombination"]] &&
          ibpFamilyParameterIntegralQ[#["ParameterIntegral"]] &] &&
      ibpReductionExplicitQ[#["InputID"]] &],
    Return[ibpFamilyInventoryFailure["InvalidIBPFamilyInventorySourceRecords"], Module]];
  problemsByInput = GroupBy[
    Join[Flatten[(#["Members"] &) /@ data["Classes"], 1], data["UnclassifiedProblems"]],
    #["InputIndex"] &];
  sourceIndices = (#["InputIndex"] &) /@ sources;
  If[! DuplicateFreeQ[sourceIndices] || sourceIndices =!= Sort[sourceIndices] ||
      Complement[Keys[problemsByInput], sourceIndices] =!= {},
    Return[ibpFamilyInventoryFailure["IBPFamilyInventorySourceCoverageMismatch"], Module]];
  Do[
    records = SortBy[Lookup[problemsByInput, source["InputIndex"], {}],
      #["ProjectionProblemIndex"] &];
    If[! AllTrue[records, SameQ[#["InputID"], source["InputID"]] &],
      Return[ibpFamilyInventoryFailure["IBPFamilyInventorySourceIdentityMismatch"], Module]];
    combinations = Lookup[source["Components"], "IntegralCombination", {}];
    integrals = DeleteDuplicates@Cases[combinations, _IBPIntegralIR, {0,Infinity}];
    If[records === {} && ! AllTrue[combinations, SameQ[#, 0] &],
      Return[ibpFamilyInventoryFailure["IBPFamilyInventorySourceProblemMismatch"], Module]];
    If[AllTrue[records, KeyExistsQ[#, "Core"] &],
      targets = DeleteDuplicates@Flatten[(#["Core"]["Targets"] &) /@ records, 1];
      If[Sort[integrals] =!= Sort[targets],
        Return[ibpFamilyInventoryFailure["IBPFamilyInventorySourceTargetMismatch"], Module]]],
    {source, sources}];
  True
];

ibpFamilyInventoryValidateNonIBPOutcomes[data_Association] := Module[
  {records, checked, sources},
  records = data["NonIBPOutcomes"];
  If[! AllTrue[records,
      AssociationQ[#] &&
        Sort[Keys[#]] === Sort[{"InputIndex", "InputID", "Outcome"}] &&
        IntegerQ[#["InputIndex"]] && #["InputIndex"] > 0 &&
        ibpReductionExplicitQ[#["InputID"]] &],
    Return[ibpFamilyInventoryFailure[
      "InvalidIBPFamilyInventoryNonIBPOutcomes"
    ], Module]
  ];
  Do[
    checked = integralReductionOutcomeCheck[record["Outcome"]];
    If[FailureQ[checked], Return[checked, Module]];
    sources = record["Outcome"][[2, "Sources"]];
    If[Lookup[sources, "ID", {}] =!= {record["InputID"]},
      Return[ibpFamilyInventoryFailure[
        "IBPFamilyInventoryNonIBPSourceIdentityMismatch",
        <|"InputIndex" -> record["InputIndex"]|>
      ], Module]
    ],
    {record, records}
  ];
  True
];

ValidateIBPFamilyInventoryIR[
  inventory : IBPFamilyInventoryIR[id_, data_Association]
] := Module[
  {
    required, missing, unknown, classes, failures, unclassified,
    accounting, classValidation, sourceValidation, nonIBPValidation, memberCount,
    expectedFailureClasses
  },
  required = {
    "InputOffset", "InputCount", "ProjectionCount", "ProblemCount", "FailureRecords",
    "FailureClasses", "UnclassifiedProblems", "Classes",
    "SourceRecords", "NonIBPOutcomes"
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
      ! ListQ[data["NonIBPOutcomes"]],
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
  nonIBPValidation = ibpFamilyInventoryValidateNonIBPOutcomes[data];
  If[FailureQ[nonIBPValidation], Return[nonIBPValidation, Module]];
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
