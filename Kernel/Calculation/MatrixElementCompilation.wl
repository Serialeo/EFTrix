ClearAll[
  bulkRuleData,
  compileBranchConjugationMap,
  compileModelDataQ,
  compileEFTPowerQ,
  compileRuleEFTPower,
  compileLeadingBulkRules,
  compileLeadingSourceEmissionRules,
  compileIndexKey,
  compileBulkRuleIndex,
  compileBulkBranchOverrideIndex,
  compileRapidityPrescriptionIndex,
  compileRuleDatabaseFromContext,
  compileValidateSourceContract,
  compileValidatePresentation,
  compileSourceEmissionRules,
  compileSourceRapidityResolution,
  compileRapidityContext,
  compileValidateRapidityRegulatorDeclaration,
  compileResolvedModelData,
  compileMatrixElementProblemWithContext,
  bulkRuleRecords,
  bulkPropagatorRuleRecords,
  bulkVertexRuleRecords,
  bulkRuleRecord,
  branchOverrideKernel,
  rapidityPrescriptionRecords,
  rapidityPrescriptionRecord,
  bulkRuleDataForBranch
];

bulkRuleData[
  BulkPropagatorRule[_, data_Association]
] := data;

bulkRuleData[
  BulkVertexRule[_, data_Association]
] := data;

compileBranchConjugationMap[
  BranchConjugationMap[mapID_, data_Association]
] := IRConjugationMap[mapID, data];

compileModelDataQ[data_Association] := Module[{required},
  required = {
    "Fields",
    "BulkPropagatorRules",
    "BulkVertexRules",
    "CutRules",
    "SourceEmissionRules",
    "BranchConjugation",
    "BulkBranchOverrides",
    "AlgebraSpaces",
    "PowerCounting",
    "PerturbativeOrderNames"
  };
  AllTrue[required, KeyExistsQ[data, #] &] &&
    MatchQ[data["BulkPropagatorRules"], {BulkPropagatorRule[_, _Association] ...}] &&
    MatchQ[data["BulkVertexRules"], {BulkVertexRule[_, _Association] ...}] &&
    ListQ[data["SourceEmissionRules"]]
];

compileEFTPowerQ[value_] := NumberQ[value];

compileRuleEFTPower[
  rule : (BulkPropagatorRule | BulkVertexRule)[_, data_Association]
] := Lookup[data, "EFTPower", Missing["NotSpecified"]];

compileLeadingBulkRules[rules_List, leadingPower_] := Module[
  {missingPower, nonLeading},
  missingPower = Select[
    rules,
    ! compileEFTPowerQ[compileRuleEFTPower[#]] &
  ];
  If[
    missingPower =!= {},
    Return[Failure[
      "BulkRuleEFTPowerRequired",
      <|"RuleIDs" -> (#[[1]] & /@ missingPower)|>
    ]]
  ];
  nonLeading = Select[
    rules,
    ! SameQ[compileRuleEFTPower[#], leadingPower] &
  ];
  If[
    nonLeading =!= {},
    Return[Failure[
      "NonLeadingBulkRuleUnsupported",
      <|
        "LeadingEFTPower" -> leadingPower,
        "Rules" -> Map[
          <|"RuleID" -> #[[1]], "EFTPower" -> compileRuleEFTPower[#]|> &,
          nonLeading
        ]
      |>
    ]]
  ];
  rules
];

compileLeadingSourceEmissionRules[rules_List] := Module[
  {invalid, nonLeading},
  invalid = Select[
    rules,
    ! MatchQ[#, SourceEmissionRule[_, _Association]] ||
      ! compileEFTPowerQ[Lookup[#[[2]], "EFTPowerShift", Missing[]]] &
  ];
  If[
    invalid =!= {},
    Return[Failure[
      "SourceEmissionRuleEFTPowerRequired",
      <|
        "RuleIDs" -> Cases[
          invalid,
          SourceEmissionRule[ruleID_, _Association] :> ruleID
        ]
      |>
    ]]
  ];
  nonLeading = Select[
    rules,
    ! SameQ[Lookup[#[[2]], "EFTPowerShift"], 0] &
  ];
  If[
    nonLeading =!= {},
    Return[Failure[
      "NonLeadingSourceEmissionRuleUnsupported",
      <|
        "Rules" -> Map[
          <|
            "RuleID" -> #[[1]],
            "EFTPowerShift" -> Lookup[#[[2]], "EFTPowerShift"]
          |> &,
          nonLeading
        ]
      |>
    ]]
  ];
  rules
];

compileIndexKey[expr_] := HoldComplete[expr];

compileBulkRuleIndex[propagatorRules_List, vertexRules_List] := Module[
  {rules, ids},
  rules = Join[propagatorRules, vertexRules];
  ids = First /@ rules;
  If[! DuplicateFreeQ[ids],
    Return[Failure[
      "DuplicateCompiledBulkRuleID",
      <|
        "RuleIDs" -> ids,
        "MessageTemplate" ->
          "The compiled bulk-rule set contains duplicate rule IDs. Every compiled bulk rule must have a unique ID.",
        "MessageParameters" -> {}
      |>
    ]]
  ];
  Association@Map[
    Function[rule, compileIndexKey[rule[[1]]] -> rule],
    rules
  ]
];

compileBulkBranchOverrideIndex[
  overrides_,
  bulkRuleIDs_List
] := Module[{invalid, keys, duplicateKeys, unknownRuleIDs},
  If[! ListQ[overrides],
    Return[Failure[
      "InvalidBulkBranchOverrides",
      <|"BulkBranchOverrides" -> overrides|>
    ]]
  ];
  invalid = Select[
    overrides,
    ! MatchQ[#, BulkBranchOverride[_, "AntiT", _]] &
  ];
  If[invalid =!= {},
    Return[Failure[
      "InvalidBulkBranchOverrides",
      <|"BulkBranchOverrides" -> invalid|>
    ]]
  ];
  keys = Cases[
    overrides,
    BulkBranchOverride[ruleID_, branch_, _] :> {ruleID, branch}
  ];
  duplicateKeys = Select[
    DeleteDuplicates[keys],
    Count[keys, #] > 1 &
  ];
  If[duplicateKeys =!= {},
    Return[Failure[
      "DuplicateBulkBranchOverride",
      <|
        "Keys" -> duplicateKeys,
        "MessageTemplate" ->
          "More than one AntiT override is declared for the same bulk rule. Each rule/branch pair may have at most one override.",
        "MessageParameters" -> {}
      |>
    ]]
  ];
  unknownRuleIDs = DeleteDuplicates@Select[
    First /@ keys,
    ! MemberQ[bulkRuleIDs, #] &
  ];
  If[unknownRuleIDs =!= {},
    Return[Failure[
      "BulkBranchOverrideRuleMissing",
      <|
        "RuleIDs" -> unknownRuleIDs,
        "MessageTemplate" ->
          "A bulk branch override refers to rule IDs `1` that are not present in the compiled bulk-rule set.",
        "MessageParameters" -> {unknownRuleIDs}
      |>
    ]]
  ];
  Association@Map[
    Function[override,
      override /. BulkBranchOverride[ruleID_, branch_, kernel_] :>
        (compileIndexKey[{ruleID, branch}] -> kernel)
    ],
    overrides
  ]
];

compileRapidityPrescriptionIndex[prescriptions_] := Module[
  {invalid, ids, duplicateIDs},
  If[! ListQ[prescriptions],
    Return[Failure[
      "InvalidRapidityRegulatorPrescriptions",
      <|"Prescriptions" -> prescriptions|>
    ]]
  ];
  invalid = Select[
    prescriptions,
    ! MatchQ[#, RapidityRegulatorPrescription[_, _Association]] &
  ];
  If[invalid =!= {},
    Return[Failure[
      "InvalidRapidityRegulatorPrescriptions",
      <|"Prescriptions" -> invalid|>
    ]]
  ];
  ids = Cases[
    prescriptions,
    RapidityRegulatorPrescription[prescriptionID_, _Association] :>
      prescriptionID
  ];
  duplicateIDs = Select[
    DeleteDuplicates[ids],
    Count[ids, #] > 1 &
  ];
  If[duplicateIDs =!= {},
    Return[Failure[
      "DuplicateRapidityPrescriptionID",
      <|
        "PrescriptionIDs" -> duplicateIDs,
        "MessageTemplate" ->
          "Rapidity prescription IDs `1` are duplicated. Prescription IDs must be unique before a binding can be resolved.",
        "MessageParameters" -> {duplicateIDs}
      |>
    ]]
  ];
  Association@Map[
    Function[prescription,
      compileIndexKey[prescription[[1]]] -> prescription
    ],
    prescriptions
  ]
];

compileRuleDatabaseFromContext[
  model : _[modelID_, data_Association],
  context_Association
] := Module[
  {
    resolvedPowerCounting,
    leadingPower,
    perturbativeOrder,
    propagatorRules,
    vertexRules,
    familyRules,
    sourceEmissionRules,
    sourceRuleIDs,
    bulkRuleIndex,
    bulkRuleIDs,
    branchOverrideIndex,
    rapidityPrescriptionIndex
  },
  resolvedPowerCounting = context["ResolvedPowerCounting"];
  leadingPower = context["LeadingPower"];
  perturbativeOrder = context["PerturbativeOrder"];
  propagatorRules = compileLeadingBulkRules[
    data["BulkPropagatorRules"],
    leadingPower
  ];
  If[FailureQ[propagatorRules], Return[propagatorRules]];
  vertexRules = compileLeadingBulkRules[
    data["BulkVertexRules"],
    leadingPower
  ];
  If[FailureQ[vertexRules], Return[vertexRules]];
  familyRules = compileBulkVertexFamilies[
    Lookup[data, "BulkVertexFamilies", {}],
    perturbativeOrder
  ];
  If[FailureQ[familyRules], Return[familyRules]];
  familyRules = compileLeadingBulkRules[familyRules, leadingPower];
  If[FailureQ[familyRules], Return[familyRules]];
  vertexRules = Join[vertexRules, familyRules];
  bulkRuleIndex = compileBulkRuleIndex[propagatorRules, vertexRules];
  If[FailureQ[bulkRuleIndex], Return[bulkRuleIndex]];
  bulkRuleIDs = First /@ Values[bulkRuleIndex];
  branchOverrideIndex = compileBulkBranchOverrideIndex[
    data["BulkBranchOverrides"],
    bulkRuleIDs
  ];
  If[FailureQ[branchOverrideIndex], Return[branchOverrideIndex]];
  sourceEmissionRules = compileLeadingSourceEmissionRules[
    data["SourceEmissionRules"]
  ];
  If[FailureQ[sourceEmissionRules], Return[sourceEmissionRules]];
  sourceRuleIDs = First /@ sourceEmissionRules;
  If[! DuplicateFreeQ[sourceRuleIDs],
    Return[Failure[
      "DuplicateCompiledSourceEmissionRuleID",
      <|"RuleIDs" -> sourceRuleIDs|>
    ]]
  ];
  rapidityPrescriptionIndex = compileRapidityPrescriptionIndex[
    Lookup[data, "RapidityRegulatorPrescriptions", {}]
  ];
  If[FailureQ[rapidityPrescriptionIndex], Return[rapidityPrescriptionIndex]];
  RuleDatabase[
    modelID,
    <|
      "Fields" -> data["Fields"],
      "Parameters" -> Lookup[data, "Parameters", <||>],
      "BulkRuleIndex" -> bulkRuleIndex,
      "CutRules" -> data["CutRules"],
      "BranchConjugation" -> compileBranchConjugationMap[
        data["BranchConjugation"]
      ],
      "BulkBranchOverrideIndex" -> branchOverrideIndex,
      "AlgebraSpaces" -> data["AlgebraSpaces"],
      "OperatorIndexFlows" -> Lookup[data, "OperatorIndexFlows", <||>],
      "ResolvedPowerCounting" -> resolvedPowerCounting,
      "EFTPower" -> leadingPower,
      "RegionSpecifications" -> Lookup[data, "RegionSpecifications", <||>],
      "OverlapRegions" -> Lookup[data, "OverlapRegions", {}],
      "RapidityPrescriptionIndex" -> rapidityPrescriptionIndex,
      "PerturbativeOrderNames" -> data["PerturbativeOrderNames"]
    |>
  ]
];

CompileRuleDatabase[
  model : _[_, data_Association],
  request_CalculationRequest
] /; compileModelDataQ[data] := Module[{context},
  context = resolveCalculationContext[model, request];
  If[
    FailureQ[context],
    context,
    compileRuleDatabaseFromContext[model, context]
  ]
];

CompileRuleDatabase[model_, request_] := Failure[
  "InvalidRuleDatabaseCompilationInput",
  <|
    "ModelHead" -> Head[Unevaluated[model]],
    "CalculationRequestHead" -> Head[Unevaluated[request]],
    "MessageTemplate" ->
      "CompileRuleDatabase expects a model declaration and a CalculationRequest.",
    "MessageParameters" -> {}
  |>
];

compileValidateSourceContract[
  SourceContract[contractID_, contractData_Association]
] := Module[
  {
    required,
    missing,
    tInsertion,
    antiTInsertion,
    sourceMomentumMode,
    statisticsConvention,
    statisticsData,
    statisticsRequired
  },
  required = {
    "TInsertion",
    "AntiTInsertion",
    "SourceMomentumMode",
    "StatisticsConvention"
  };
  missing = Select[required, ! KeyExistsQ[contractData, #] &];
  If[missing =!= {},
    Return[Failure[
      "IncompleteSourceContract",
      <|"ContractID" -> contractID, "MissingKeys" -> missing|>
    ]]
  ];
  tInsertion = contractData["TInsertion"];
  antiTInsertion = contractData["AntiTInsertion"];
  If[
    ! MatchQ[tInsertion, OperatorInsertion[_, _Association]] ||
      ! MatchQ[antiTInsertion, OperatorInsertion[_, _Association]] ||
      ! SameQ[Lookup[tInsertion[[2]], "Branch", Missing[]], "T"] ||
      ! SameQ[Lookup[antiTInsertion[[2]], "Branch", Missing[]], "AntiT"],
    Return[Failure[
      "InvalidSourceContractInsertions",
      <|
        "ContractID" -> contractID,
        "TInsertion" -> tInsertion,
        "AntiTInsertion" -> antiTInsertion
      |>
    ]]
  ];
  sourceMomentumMode = contractData["SourceMomentumMode"];
  If[
    ! MatchQ[
      sourceMomentumMode,
      SourceMomentumMode["PositionSpace", _Association] |
        SourceMomentumMode[
          "FixedTransfer",
          KeyValuePattern[{"Momentum" -> _}]
        ]
    ],
    Return[Failure[
      "InvalidSourceMomentumMode",
      <|"ContractID" -> contractID, "SourceMomentumMode" -> sourceMomentumMode|>
    ]]
  ];
  statisticsConvention = contractData["StatisticsConvention"];
  If[! MatchQ[statisticsConvention, StatisticsConvention[_, _Association]],
    Return[Failure[
      "InvalidStatisticsConvention",
      <|"ContractID" -> contractID, "StatisticsConvention" -> statisticsConvention|>
    ]]
  ];
  statisticsData = statisticsConvention[[2]];
  statisticsRequired = {
    "BranchOrder",
    "ExternalSourceOrder",
    "PairingCrossingFactor"
  };
  missing = Select[statisticsRequired, ! KeyExistsQ[statisticsData, #] &];
  If[Complement[Keys[statisticsData],statisticsRequired]=!={},
    Return[Failure["UnknownStatisticsConventionKeys",
      <|"Keys"->Complement[Keys[statisticsData],statisticsRequired]|>]]];
  If[
    missing =!= {} ||
      ! MatchQ[statisticsData["BranchOrder"], {___String}] ||
      ! SameQ[Sort[statisticsData["BranchOrder"]],Sort[{"T","AntiT"}]] ||
      ! MatchQ[statisticsData["ExternalSourceOrder"], {___String}] ||
      ! DuplicateFreeQ[statisticsData["ExternalSourceOrder"]] ||
      Sort[statisticsData["ExternalSourceOrder"]] =!= Sort[{"T", "AntiT"}],
    Return[Failure[
      "IncompleteStatisticsConvention",
      <|
        "ContractID" -> contractID,
        "MissingKeys" -> missing,
        "StatisticsConvention" -> statisticsConvention
      |>
    ]]
  ];
  True
];

compileValidateSourceContract[contract_] := Failure[
  "InvalidSourceContract",
  <|"SourceContract" -> contract|>
];

(* Presentation is user-declared input. Validate it once before any stage
   result carries it to the report renderer. *)
compileValidatePresentation[modelData_Association,contractData_Association,specification_] := Module[
  {titleQ,notationQ,modelPresentation,sourcePresentation,fields,spaces,parameters,
   invalidField,invalidSpace,invalidParameter},
  titleQ[p_] := irPresentationQ[p] &&
    StringQ[Lookup[p,"Name",None]] && StringTrim[p["Name"]]=!="";
  notationQ[p_] := irPresentationQ[p] &&
    (p===<||> || ContainsAll[Keys[p],{"TeX","Name"}]);
  modelPresentation=Lookup[modelData,"Presentation",<||>];
  sourcePresentation=Lookup[contractData,"Presentation",<||>];
  If[!titleQ[modelPresentation],
    Return[Failure["InvalidDeclaredPresentation",<|"Declaration"->"Model"|>]]];
  If[!titleQ[sourcePresentation],
    Return[Failure["InvalidDeclaredPresentation",<|"Declaration"->"SourceContract"|>]]];
  fields=modelData["Fields"];
  If[!ListQ[fields],
    Return[Failure["InvalidDeclaredPresentation",<|"Declaration"->"Fields"|>]]];
  invalidField=SelectFirst[fields,
    !MatchQ[#,EFTField[_,_Association]] ||
      !irPresentationQ[Lookup[#[[2]],"Presentation",<||>]]&,Missing["NotFound"]];
  If[!MissingQ[invalidField],
    Return[Failure["InvalidDeclaredPresentation",<|"Declaration"->"Field",
      "Object"->HoldForm[invalidField]|>]]];
  spaces=modelData["AlgebraSpaces"];
  If[!ListQ[spaces],
    Return[Failure["InvalidDeclaredPresentation",<|"Declaration"->"AlgebraSpaces"|>]]];
  invalidSpace=SelectFirst[spaces,
    !MatchQ[#,IRAlgebraSpace[_,_Association]] ||
      !irPresentationQ[Lookup[#[[2]],"Presentation",<||>]]&,Missing["NotFound"]];
  If[!MissingQ[invalidSpace],
    Return[Failure["InvalidDeclaredPresentation",<|"Declaration"->"AlgebraSpace",
      "Object"->HoldForm[invalidSpace]|>]]];
  parameters=Cases[
    {Lookup[modelData,"Parameters",<||>],Lookup[specification[[2]],"Parameters",{}],
     Lookup[specification[[2]],"Regulators",{}],contractData},
    _IRScalarParameter|_IRExternalVector,Infinity];
  invalidParameter=SelectFirst[parameters,
    !notationQ[Lookup[Last[#],"Presentation",<||>]]&,Missing["NotFound"]];
  If[!MissingQ[invalidParameter],
    Return[Failure["InvalidDeclaredPresentation",<|"Declaration"->"ParameterOrVector",
      "Object"->HoldForm[invalidParameter]|>]]];
  True
];

compileSourceEmissionRules[
  modelData_Association,
  SourceContract[contractID_, contractData_Association]
] := Module[
  {
    modelRules,
    contractRules,
    modelRuleIDs,
    contractRuleIDs,
    duplicateIDs
  },
  modelRules = Lookup[
    modelData,
    "SourceEmissionRules",
    Missing["NotSpecified"]
  ];
  contractRules = Lookup[contractData, "SourceEmissionRules", {}];
  If[
    ! ListQ[modelRules] ||
      ! AllTrue[modelRules, MatchQ[#, SourceEmissionRule[_, _Association]] &],
    Return[Failure[
      "InvalidModelSourceEmissionRules",
      <|"SourceEmissionRules" -> modelRules|>
    ]]
  ];
  If[
    ! ListQ[contractRules] ||
      ! AllTrue[contractRules, MatchQ[#, SourceEmissionRule[_, _Association]] &],
    Return[Failure[
      "InvalidSourceContractEmissionRules",
      <|"ContractID" -> contractID, "SourceEmissionRules" -> contractRules|>
    ]]
  ];
  modelRuleIDs = #[[1]] & /@ modelRules;
  contractRuleIDs = #[[1]] & /@ contractRules;
  If[! DuplicateFreeQ[modelRuleIDs],
    Return[Failure[
      "DuplicateModelSourceEmissionRuleIDs",
      <|"RuleIDs" -> modelRuleIDs|>
    ]]
  ];
  If[! DuplicateFreeQ[contractRuleIDs],
    Return[Failure[
      "DuplicateSourceContractEmissionRuleIDs",
      <|"ContractID" -> contractID, "RuleIDs" -> contractRuleIDs|>
    ]]
  ];
  duplicateIDs = Intersection[modelRuleIDs, contractRuleIDs];
  If[duplicateIDs =!= {},
    Return[Failure[
      "SourceEmissionRuleConflict",
      <|"ContractID" -> contractID, "RuleIDs" -> duplicateIDs|>
    ]]
  ];
  Join[modelRules, contractRules]
];

compileSourceRapidityResolution[
  EFTModel[modelID_, modelData_Association],
  SourceContract[contractID_, contractData_Association]
] := If[
  KeyExistsQ[contractData, "RapidityRegulatorBinding"],
  <|
    "Binding" -> contractData["RapidityRegulatorBinding"],
    "Source" -> {"SourceContractOverride", contractID}
  |>,
  <|
    "Binding" -> Lookup[
      modelData,
      "DefaultRapidityRegulatorBinding",
      None
    ],
    "Source" -> {"ModelDefault", modelID}
  |>
];

rapidityPrescriptionRecords[
  RuleDatabase[_, data_Association]
] := Module[{index},
  index = Lookup[data, "RapidityPrescriptionIndex", Missing["NotSpecified"]];
  If[
    AssociationQ[index],
    If[AllTrue[
      KeyValueMap[
        Function[{key, record},
          MatchQ[record, RapidityRegulatorPrescription[_, _Association]] &&
            SameQ[key, compileIndexKey[record[[1]]]]
        ],
        index
      ],
      TrueQ
    ],
      Values[index],
      Failure["InvalidRapidityPrescriptionIndex", <|"RapidityPrescriptionIndex" -> index|>]
    ],
    Failure[
      "RapidityPrescriptionIndexRequired",
      <|"RapidityPrescriptionIndex" -> index|>
    ]
  ]
];

rapidityPrescriptionRecord[
  RuleDatabase[_, data_Association],
  prescriptionID_
] := Module[{index},
  index = Lookup[data, "RapidityPrescriptionIndex", Missing["NotSpecified"]];
  If[! AssociationQ[index],
    Return[Failure[
      "RapidityPrescriptionIndexRequired",
      <|"RapidityPrescriptionIndex" -> index|>
    ]]
  ];
  Lookup[
    index,
    compileIndexKey[prescriptionID],
    Failure[
      "RapidityPrescriptionMissing",
      <|
        "PrescriptionID" -> prescriptionID,
        "MessageTemplate" ->
          "Rapidity prescription `1` is required by the active binding but is not declared in the compiled model.",
        "MessageParameters" -> {prescriptionID}
      |>
    ]
  ]
];

Clear[RapidityPrescriptionIDs, RapidityPrescriptionFor];

RapidityPrescriptionIDs[database : RuleDatabase[_, _Association]] := Module[{records},
  records = rapidityPrescriptionRecords[database];
  If[
    FailureQ[records],
    records,
    Cases[
      records,
      RapidityRegulatorPrescription[prescriptionID_, _Association] :>
        prescriptionID
    ]
  ]
];

RapidityPrescriptionIDs[database_] := Failure[
  "InvalidRapidityPrescriptionDatabase",
  <|"RuleDatabase" -> HoldForm[database]|>
];

RapidityPrescriptionFor[
  database : RuleDatabase[_, _Association],
  prescriptionID_
] := Module[{record},
  record = rapidityPrescriptionRecord[database, prescriptionID];
  If[FailureQ[record], Return[record]];
  If[MatchQ[record, RapidityRegulatorPrescription[_, _Association]] &&
      SameQ[record[[1]], prescriptionID],
    record,
    Failure["InvalidRapidityPrescriptionIndex", <|"PrescriptionID" -> prescriptionID|>]
  ]
];

RapidityPrescriptionFor[database_, prescriptionID_] := Failure[
  "InvalidRapidityPrescriptionDatabase",
  <|
    "RuleDatabase" -> HoldForm[database],
    "PrescriptionID" -> prescriptionID
  |>
];

compileRapidityContext[
  _RuleDatabase,
  resolution : KeyValuePattern[{"Binding" -> None}]
] := <|
  "Binding" -> None,
  "BindingSource" -> Lookup[
    resolution,
    "Source",
    Missing["NotSpecified"]
  ]
|>;

compileRapidityContext[
  database_RuleDatabase,
  resolution_Association
] := Module[
  {
    binding,
    bindingSource,
    bindingID,
    bindingData,
    requiredBindingKeys,
    missingBindingKeys,
    prescriptionID,
    prescription,
    prescriptionData,
    phaseSpaceKernel,
    materializedKernel
  },
  binding = Lookup[resolution, "Binding", Missing["NotSpecified"]];
  bindingSource = Lookup[resolution, "Source", Missing["NotSpecified"]];
  If[
    ! MatchQ[binding, RapidityRegulatorBinding[_, _Association]],
    Return[Failure[
      "InvalidRapidityRegulatorBinding",
      <|"Binding" -> binding|>
    ]]
  ];
  If[MissingQ[bindingSource],
    Return[Failure[
      "RapidityRegulatorBindingSourceRequired",
      <|"Resolution" -> resolution|>
    ]]
  ];
  bindingID = binding[[1]];
  bindingData = binding[[2]];
  requiredBindingKeys = {"PrescriptionID", "Scale", "Exponent"};
  missingBindingKeys = Select[
    requiredBindingKeys,
    ! KeyExistsQ[bindingData, #] || MissingQ[bindingData[#]] &
  ];
  If[missingBindingKeys =!= {},
    Return[Failure[
      "IncompleteRapidityRegulatorBinding",
      <|
        "BindingID" -> bindingID,
        "MissingKeys" -> missingBindingKeys,
        "MessageTemplate" ->
          "Rapidity binding `1` is missing required fields `2`. A binding must provide PrescriptionID, Scale, and Exponent.",
        "MessageParameters" -> {bindingID, missingBindingKeys}
      |>
    ]]
  ];
  If[
    ! FreeQ[
      Lookup[bindingData, {"Scale", "Exponent"}],
      _Failure | _Missing | $Failed | Indeterminate | _DirectedInfinity
    ],
    Return[Failure[
      "InvalidRapidityRegulatorBindingValues",
      <|"Binding" -> binding|>
    ]]
  ];
  prescriptionID = bindingData["PrescriptionID"];
  prescription = rapidityPrescriptionRecord[database, prescriptionID];
  If[FailureQ[prescription], Return[prescription]];
  prescriptionData = prescription[[2]];
  phaseSpaceKernel = Lookup[
    prescriptionData,
    "PhaseSpaceKernel",
    Missing["NotSpecified"]
  ];
  If[! FreeQ[phaseSpaceKernel, _Failure | _Missing | $Failed | Indeterminate | _DirectedInfinity] ||
      FreeQ[phaseSpaceKernel, IRCutMomentum],
    Return[Failure[
      "InvalidRapidityPhaseSpaceKernel",
      <|
        "PrescriptionID" -> prescriptionID,
        "PhaseSpaceKernel" -> phaseSpaceKernel
      |>
    ]]
  ];
  materializedKernel = phaseSpaceKernel /. {
    IRRapidityScale -> bindingData["Scale"],
    IRRapidityExponent -> bindingData["Exponent"]
  };
  If[
    ! FreeQ[materializedKernel, IRRapidityScale | IRRapidityExponent],
    Return[Failure[
      "UnresolvedRapidityBindingSymbols",
      <|
        "PrescriptionID" -> prescriptionID,
        "PhaseSpaceKernel" -> materializedKernel
      |>
    ]]
  ];
  <|
    "Binding" -> binding,
    "BindingSource" -> bindingSource,
    "PrescriptionID" -> prescriptionID,
    "PhaseSpaceKernel" -> materializedKernel
  |>
];

compileValidateRapidityRegulatorDeclaration[
  context_Association,
  rapidityContext_Association
] := Module[
  {binding, bindingData, requestContract, regulators, exponent, matches},
  binding = Lookup[rapidityContext, "Binding", None];
  If[binding === None, Return[True]];
  If[! MatchQ[binding, RapidityRegulatorBinding[_, _Association]],
    Return[Failure[
      "InvalidCompiledRapidityBinding",
      <|"Binding" -> binding|>
    ]]
  ];
  requestContract = Lookup[
    context,
    "RequestContract",
    Missing["NotSpecified"]
  ];
  If[! AssociationQ[requestContract],
    Return[Failure[
      "CalculationRequestContractRequired",
      <|"RequestContract" -> requestContract|>
    ]]
  ];
  regulators = Lookup[
    requestContract,
    "Regulators",
    Missing["NotSpecified"]
  ];
  If[! ListQ[regulators],
    Return[Failure[
      "CalculationRegulatorsRequired",
      <|"Regulators" -> regulators|>
    ]]
  ];
  bindingData = binding[[2]];
  exponent = bindingData["Exponent"];
  matches = Select[
    regulators,
    SameQ[
      coefficientDomainToOrdinary[IRScalarParameterExpression[#]],
      exponent
    ] &
  ];
  If[Length[matches] =!= 1,
    Return[Failure[
      "RapidityExponentRegulatorDeclarationRequired",
      <|
        "Exponent" -> exponent,
        "DeclaredRegulators" -> regulators,
        "MessageTemplate" ->
          "The active rapidity binding exponent must be declared exactly once in CalculationRequest Regulators.",
        "MessageParameters" -> {}
      |>
    ]]
  ];
  If[
    matches[[1, 2, "MassDimension"]] =!= 0 ||
      matches[[1, 2, "Domain"]] =!= Reals,
    Return[Failure[
      "DimensionlessRealRapidityExponentRegulatorRequired",
      <|"Regulator" -> First[matches]|>
    ]]
  ];
  True
];

compileResolvedModelData[
  modelData_Association,
  database_RuleDatabase
] := Module[{propagatorRules},
  propagatorRules = bulkPropagatorRuleRecords[database];
  If[
    FailureQ[propagatorRules],
    propagatorRules,
    Join[
      modelData,
      <|
        "BulkPropagatorRules" -> propagatorRules
      |>
    ]
  ]
];

compileMatrixElementProblemWithContext[
  model : EFTModel[modelID_, modelData_Association],
  contract : SourceContract[contractID_, _Association],
  request_CalculationRequest
] /; compileModelDataQ[modelData] := Module[
  {
    context,
    specification,
    specificationID,
    sourceContractValidation,
    presentationValidation,
    sourceEmissionRules,
    candidateModelData,
    candidateModel,
    ruleDatabase,
    databaseData,
    leadingPower,
    targetPerturbativeOrder,
    resolvedModelData,
    resolvedModel,
    rapidityResolution,
    rapidityContext,
    rapidityRegulatorValidation,
    sourceVertexCatalog
  },
  context = resolveCalculationContext[model, request];
  If[FailureQ[context], Return[context]];
  specification = context["Specification"];
  specificationID = context["SpecificationID"];
  sourceContractValidation = compileValidateSourceContract[contract];
  If[FailureQ[sourceContractValidation], Return[sourceContractValidation]];
  presentationValidation = compileValidatePresentation[modelData,contract[[2]],specification];
  If[FailureQ[presentationValidation], Return[presentationValidation]];
  sourceEmissionRules = compileSourceEmissionRules[modelData, contract];
  If[FailureQ[sourceEmissionRules], Return[sourceEmissionRules]];
  candidateModelData = Join[
    modelData,
    <|"SourceEmissionRules" -> sourceEmissionRules|>
  ];
  candidateModel = EFTModel[modelID, candidateModelData];
  ruleDatabase = compileRuleDatabaseFromContext[candidateModel, context];
  If[FailureQ[ruleDatabase], Return[ruleDatabase]];
  databaseData = ruleDatabase[[2]];
  leadingPower = context["LeadingPower"];
  targetPerturbativeOrder = context["PerturbativeOrder"];
  resolvedModelData = compileResolvedModelData[
    candidateModelData,
    ruleDatabase
  ];
  If[FailureQ[resolvedModelData], Return[resolvedModelData]];
  resolvedModel = EFTModel[modelID, resolvedModelData];
  rapidityResolution = compileSourceRapidityResolution[
    resolvedModel,
    contract
  ];
  rapidityContext = compileRapidityContext[
    ruleDatabase,
    rapidityResolution
  ];
  If[FailureQ[rapidityContext], Return[rapidityContext]];
  rapidityRegulatorValidation = compileValidateRapidityRegulatorDeclaration[
    context,
    rapidityContext
  ];
  If[FailureQ[rapidityRegulatorValidation],
    Return[rapidityRegulatorValidation]
  ];
  sourceVertexCatalog = materializeSourceVertexCatalog[
    resolvedModel,
    contract,
    targetPerturbativeOrder,
    leadingPower,
    specificationID
  ];
  If[FailureQ[sourceVertexCatalog], Return[sourceVertexCatalog]];
  <|"RequestContract" -> context["RequestContract"],
    "Problem" -> CompiledMatrixElementProblem[
    {modelID, contractID, specificationID},
    <|
      "Model" -> resolvedModel,
      "RuleDatabase" -> ruleDatabase,
      "CalculationSpecification" -> specification,
      "RegionSpecifications" -> databaseData["RegionSpecifications"],
      "OverlapRegions" -> databaseData["OverlapRegions"],
      "SourceContract" -> contract,
      "RapidityRegulatorContext" -> rapidityContext,
      "SourceVertexCatalog" -> sourceVertexCatalog
    |>
  ]|>
];

CompileMatrixElementProblem[
  model : EFTModel[_, modelData_Association],
  sourceContract : SourceContract[_, _Association],
  request_CalculationRequest
] /; compileModelDataQ[modelData] := Module[{compiled},
  compiled = compileMatrixElementProblemWithContext[model, sourceContract, request];
  If[FailureQ[compiled], compiled, compiled["Problem"]]
];

CompileMatrixElementProblem[model_, sourceContract_, request_] := Failure[
  "InvalidMatrixElementProblemCompilationInput",
  <|
    "ModelHead" -> Head[Unevaluated[model]],
    "SourceContractHead" -> Head[Unevaluated[sourceContract]],
    "CalculationRequestHead" -> Head[Unevaluated[request]],
    "MessageTemplate" ->
      "CompileMatrixElementProblem expects an EFTModel, a SourceContract, and a CalculationRequest.",
    "MessageParameters" -> {}
  |>
];

bulkRuleRecords[RuleDatabase[_, data_Association]] := Module[{index},
  index = Lookup[data, "BulkRuleIndex", Missing["NotSpecified"]];
  If[
    AssociationQ[index],
    Values[index],
    Failure[
      "BulkRuleIndexRequired",
      <|"BulkRuleIndex" -> index|>
    ]
  ]
];

bulkPropagatorRuleRecords[database_RuleDatabase] := Module[{records},
  records = bulkRuleRecords[database];
  If[
    FailureQ[records],
    records,
    Cases[records, rule_BulkPropagatorRule :> rule]
  ]
];

bulkVertexRuleRecords[database_RuleDatabase] := Module[{records},
  records = bulkRuleRecords[database];
  If[
    FailureQ[records],
    records,
    Cases[records, rule_BulkVertexRule :> rule]
  ]
];

bulkRuleRecord[
  RuleDatabase[_, data_Association],
  ruleID_
] := Module[{index},
  index = Lookup[data, "BulkRuleIndex", Missing["NotSpecified"]];
  If[! AssociationQ[index],
    Return[Failure[
      "BulkRuleIndexRequired",
      <|"BulkRuleIndex" -> index|>
    ]]
  ];
  Lookup[
    index,
    compileIndexKey[ruleID],
    Failure[
      "BulkRuleResolutionFailed",
      <|"RuleID" -> ruleID|>
    ]
  ]
];

branchOverrideKernel[
  RuleDatabase[_, data_Association],
  ruleID_,
  branch_
] := Module[{index},
  index = Lookup[
    data,
    "BulkBranchOverrideIndex",
    Missing["NotSpecified"]
  ];
  If[! AssociationQ[index],
    Return[Failure[
      "BulkBranchOverrideIndexRequired",
      <|"BulkBranchOverrideIndex" -> index|>
    ]]
  ];
  Lookup[
    index,
    compileIndexKey[{ruleID, branch}],
    Missing["NotFound"]
  ]
];

bulkRuleDataForBranch[database_RuleDatabase, ruleID_, "T"] := Module[{rule},
  rule = bulkRuleRecord[database, ruleID];
  If[FailureQ[rule], rule, bulkRuleData[rule]]
];

bulkRuleDataForBranch[
  database : RuleDatabase[_, data_Association], ruleID_, "AntiT"
] := Module[{ruleData, overrideKernel, conjugated, count, updates, wickOrder},
  ruleData = bulkRuleDataForBranch[database, ruleID, "T"];
  If[FailureQ[ruleData], Return[ruleData]];
  overrideKernel = branchOverrideKernel[database, ruleID, "AntiT"];
  If[FailureQ[overrideKernel], Return[overrideKernel]];
  If[! MissingQ[overrideKernel],
    Return[Join[ruleData, <|"Kernel" -> overrideKernel|>]]
  ];
  conjugated = ConjugateAlgebraIR[
    IRBoundExpression[{ruleData["Kernel"], ruleData["Slots"]},
      ruleData["IndexBindings"]], data["BranchConjugation"]];
  If[FailureQ[conjugated],
    Return[Failure["BulkBranchConjugationFailed",
      <|"RuleID" -> ruleID, "Branch" -> "AntiT", "Cause" -> conjugated|>]]];
  If[! MatchQ[conjugated, IRBoundExpression[{_, _List}, _List]],
    Return[Failure["InvalidConjugatedBulkRule",
      <|"RuleID" -> ruleID, "ConjugatedRule" -> conjugated|>]]];
  (* A Hermitian adjoint reverses the order of the field operators as well
     as conjugating their fields/indices. Reordering only the matrix tensor
     leaves a wrong Grassmann sequence at an AntiT bulk vertex. Slot IDs keep
     the kernel/ray association intact under this simultaneous permutation. *)
  count=Length[conjugated[[1,2]]];
  updates=<|"Kernel" -> conjugated[[1,1]], "Slots" -> Reverse[conjugated[[1,2]]],
    "IndexBindings" -> conjugated[[2]],
    "SlotSymmetry" -> ((count+1-Reverse[#]) & /@ ruleData["SlotSymmetry"])|>;
  wickOrder=Lookup[ruleData,"WickContractionOrder",None];
  If[wickOrder=!=None,
    If[Sort[wickOrder]=!=Range[count],Return[Failure["InvalidBulkWickContractionOrder",<|"RuleID"->ruleID|>]]];
    AssociateTo[updates,"WickContractionOrder"->(count+1-Reverse[wickOrder])]];
  Join[ruleData,updates]
];

bulkRuleDataForBranch[_RuleDatabase, ruleID_, branch_] := Failure[
  "UnsupportedBulkBranch", <|"RuleID" -> ruleID, "Branch" -> branch|>
];

BulkKernelForBranch[database_RuleDatabase, ruleID_, branch_] := Module[{data},
  data = bulkRuleDataForBranch[database, ruleID, branch];
  If[FailureQ[data], data, data["Kernel"]]
];

compileMatrixElementProblemWithContext[___] := Failure["InvalidMatrixElementProblemCompilationInput", <||>];
