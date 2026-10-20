ClearAll[
  calculationIndexKey,
  bulkRuleData,
  compileBranchConjugationMap,
  compileModelDataQ,
  compileRuleEFTPower,
  validateBulkRulePowers,
  compileBulkRuleIndex,
  compileBulkBranchOverrideIndex,
  compileRapidityPrescriptionIndex,
  compileRuleDatabaseFromContext,
  compileValidateSourceContract,
  compileValidatePresentation,
  compileParameterDeclarations,compileValidateCutRules,
  compileSourceEmissionRules,
  compileSourceRapidityBinding,
  compileRapidityContext,
  compileValidateRapidityRegulatorDeclaration,
  bulkRuleRecords,
  bulkPropagatorRuleRecords,
  bulkVertexRuleRecords,
  bulkRuleRecord,
  branchOverrideKernel,
  rapidityPrescriptionRecord,
  bulkRuleDataForBranch
];

(* Evaluate an ID or composite key before retaining its exact expression. *)
calculationIndexKey[value_] := HoldComplete[value];

bulkRuleData[
  (KeyValuePattern[{"RuleID" -> _, "Propagator" -> data_Association}]?(RecordQ["BulkPropagatorRule"]))
] := data;

bulkRuleData[
  (KeyValuePattern[{"RuleID" -> _, "Interaction" -> data_Association}]?(RecordQ["BulkVertexRule"]))
] := data;

compileBranchConjugationMap[
  (KeyValuePattern[{"MapID" -> mapID_, "Adjoint" -> data_Association}]?(RecordQ["BranchConjugationMap"]))
] := <|"MapID" -> mapID, "Conjugation" -> data|>;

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
    MatchQ[data["BulkPropagatorRules"], {(KeyValuePattern[{"RuleID" -> _, "Propagator" -> _Association}]?(RecordQ["BulkPropagatorRule"])) ...}] &&
    MatchQ[data["BulkVertexRules"], {(KeyValuePattern[{"RuleID" -> _, "Interaction" -> _Association}]?(RecordQ["BulkVertexRule"])) ...}] &&
    ListQ[data["SourceEmissionRules"]]
];

compileRuleEFTPower[
  rule : ((KeyValuePattern[{"RuleID" -> _, "Propagator" -> data_Association}]?(RecordQ["BulkPropagatorRule"])) |
    (KeyValuePattern[{"RuleID" -> _, "Interaction" -> data_Association}]?(RecordQ["BulkVertexRule"])))
] := Lookup[data, "EFTPower", Missing["NotSpecified"]];

validateBulkRulePowers[rules_List] := Module[
  {missingPower},
  missingPower = Select[
    rules,
    ! NumberQ[compileRuleEFTPower[#]] &
  ];
  If[
    missingPower =!= {},
    Return[Failure[
      "BulkRuleEFTPowerRequired",
      <|"RuleIDs" -> (ObjectPart[#, 1] & /@ missingPower)|>
    ]]
  ];
  rules
];

compileBulkRuleIndex[propagatorRules_List, vertexRules_List] := Module[
  {rules, ids},
  rules = Join[propagatorRules, vertexRules];
  ids = FirstArgument /@ rules;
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
    Function[rule, calculationIndexKey[ObjectPart[rule, 1]] -> rule],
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
  (* External overrides use BulkBranchOverride records with RuleID, Branch,
     and Kernel fields; only AntiT overrides are accepted here. *)
  invalid = Select[
    overrides,
    ! RecordQ["BulkBranchOverride"][#] || #["Branch"] =!= "AntiT" &
  ];
  If[invalid =!= {},
    Return[Failure[
      "InvalidBulkBranchOverrides",
      <|"BulkBranchOverrides" -> invalid|>
    ]]
  ];
  keys = ({#["RuleID"], #["Branch"]} &) /@ overrides;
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
    FirstArgument /@ keys,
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
      calculationIndexKey[{override["RuleID"], override["Branch"]}] -> override["Kernel"]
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
    ! MatchQ[#, (KeyValuePattern[{"PrescriptionID" -> _, "Regulator" -> _Association}]?(RecordQ["RapidityRegulatorPrescription"]))] &
  ];
  If[invalid =!= {},
    Return[Failure[
      "InvalidRapidityRegulatorPrescriptions",
      <|"Prescriptions" -> invalid|>
    ]]
  ];
  ids = Cases[
    prescriptions,
    (KeyValuePattern[{"PrescriptionID" -> prescriptionID_, "Regulator" -> _Association}]?(RecordQ["RapidityRegulatorPrescription"])) :>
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
      calculationIndexKey[ObjectPart[prescription, 1]] -> prescription
    ],
    prescriptions
  ]
];

compileRuleDatabaseFromContext[
  model : (KeyValuePattern[{"ModelID" -> modelID_, "Definition" -> data_Association}]?(RecordQ["Model"])),
  context_Association,
  expansionBounds_Association
] := Module[
  {
    perturbativeOrder,
    propagatorRules,
    vertexRules,
    familyRules,
    bulkRuleIndex,
    bulkRuleIDs,
    branchOverrideIndex,
    rapidityPrescriptionIndex,cutValidation
  },
  perturbativeOrder = context["PerturbativeOrder"];
  propagatorRules = validateBulkRulePowers[
    data["BulkPropagatorRules"]
  ];
  If[FailureQ[propagatorRules], Return[propagatorRules]];
  vertexRules = validateBulkRulePowers[
    data["BulkVertexRules"]
  ];
  If[FailureQ[vertexRules], Return[vertexRules]];
  familyRules = compileBulkVertexFamilies[
    Lookup[data, "BulkVertexFamilies", {}],
    perturbativeOrder,
    expansionBounds["Families"]
  ];
  If[FailureQ[familyRules], Return[familyRules]];
  vertexRules = Join[vertexRules, familyRules];
  bulkRuleIndex = compileBulkRuleIndex[propagatorRules, vertexRules];
  If[FailureQ[bulkRuleIndex], Return[bulkRuleIndex]];
  bulkRuleIDs = FirstArgument /@ Values[bulkRuleIndex];
  branchOverrideIndex = compileBulkBranchOverrideIndex[
    data["BulkBranchOverrides"],
    bulkRuleIDs
  ];
  If[FailureQ[branchOverrideIndex], Return[branchOverrideIndex]];
  rapidityPrescriptionIndex = compileRapidityPrescriptionIndex[
    Lookup[data, "RapidityRegulatorPrescriptions", {}]
  ];
  If[FailureQ[rapidityPrescriptionIndex], Return[rapidityPrescriptionIndex]];
  cutValidation=compileValidateCutRules[data["CutRules"]];
  If[FailureQ[cutValidation],Return[cutValidation]];
  <|"ModelID" -> modelID, "Rules" -> <|
      "Fields" -> data["Fields"],
      "BulkRuleIndex" -> bulkRuleIndex,
      "CutRules" -> data["CutRules"],
      "BranchConjugation" -> compileBranchConjugationMap[
        data["BranchConjugation"]
      ],
      "BulkBranchOverrideIndex" -> branchOverrideIndex,
      "RapidityPrescriptionIndex" -> rapidityPrescriptionIndex,
      "PerturbativeOrderNames" -> data["PerturbativeOrderNames"]
    |>|>
];

compileValidateSourceContract[
  (KeyValuePattern[{"ContractID" -> contractID_, "Insertions" -> contractData_Association}]?(RecordQ["SourceContract"]))
] := Module[
  {
    required,
    missing,
    tInsertion,
    antiTInsertion,
    sourceMomentumMode,modeData,momentumSpace,spaceData,compatibleQ,
    statisticsConvention,
    statisticsData,
    statisticsRequired
  },
  required = {
    "TInsertion",
    "AntiTInsertion",
    "SourceMomentumMode",
    "SourceContraction",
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
    ! MatchQ[tInsertion, (KeyValuePattern[{"InsertionID" -> _, "Insertion" -> _Association}]?(RecordQ["OperatorInsertion"]))] ||
      ! MatchQ[antiTInsertion, (KeyValuePattern[{"InsertionID" -> _, "Insertion" -> _Association}]?(RecordQ["OperatorInsertion"]))] ||
      ! SameQ[Lookup[ObjectPart[tInsertion, 2], "Branch", Missing[]], "T"] ||
      ! SameQ[Lookup[ObjectPart[antiTInsertion, 2], "Branch", Missing[]], "AntiT"],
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
      (KeyValuePattern[{"RoutingID" -> "PositionSpace", "Convention" -> _Association}]?(RecordQ["SourceMomentumMode"])) |
        (KeyValuePattern[{"RoutingID" -> "FixedTransfer", "Convention" -> KeyValuePattern[{"Momentum" -> _}]}]?(RecordQ["SourceMomentumMode"]))
    ],
    Return[Failure[
      "InvalidSourceMomentumMode",
      <|"ContractID" -> contractID, "SourceMomentumMode" -> sourceMomentumMode|>
    ]]
  ];
  modeData=ObjectPart[sourceMomentumMode, 2];
  momentumSpace=Lookup[modeData,"MomentumSpace",None];
  If[!MatchQ[momentumSpace,(KeyValuePattern[{"SpaceName" -> _String}]?(RecordQ["AlgebraSpace"]))],
    Return[Failure["InvalidSourceMomentumMode",<|"ContractID"->contractID|>]]];
  spaceData=Catch[algebraSpaceData[momentumSpace],algebraFailureTag];
  If[FailureQ[spaceData] || Lookup[spaceData,"AlgebraKind",None]=!="Bilinear" ||
      (ObjectPart[sourceMomentumMode, 1]==="PositionSpace" &&
        !MemberQ[{-1,1},Lookup[modeData,"FourierSign",None]]),
    Return[Failure["InvalidSourceMomentumMode",<|"ContractID"->contractID|>]]];
  compatibleQ[v_] := v===0 ||
    (lorentzVectorQ[v] && lorentzVectorCompatibleQ[v,momentumSpace]);
  If[ObjectPart[sourceMomentumMode, 1]==="FixedTransfer" && !compatibleQ[modeData["Momentum"]],
    Return[Failure["InvalidSourceMomentumMode",<|"ContractID"->contractID|>]]];
  If[AnyTrue[{tInsertion,antiTInsertion},
      !KeyExistsQ[ObjectPart[#, 2],"Position"] || !compatibleQ[ObjectPart[#, 2, "Position"]]&],
    Return[Failure["InvalidSourceInsertionPosition",<|"ContractID"->contractID|>]]];
  statisticsConvention = contractData["StatisticsConvention"];
  If[! MatchQ[statisticsConvention, (KeyValuePattern[{"ConventionID" -> _, "Signs" -> _Association}]?(RecordQ["StatisticsConvention"]))],
    Return[Failure[
      "InvalidStatisticsConvention",
      <|"ContractID" -> contractID, "StatisticsConvention" -> statisticsConvention|>
    ]]
  ];
  statisticsData = ObjectPart[statisticsConvention, 2];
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

compileParameterDeclarations[modelData_Association,contractData_Association,known_List] := Module[
  {parameters=Lookup[modelData,"Parameters",<||>],declarations,agreement},
  If[!AssociationQ[parameters] || !AllTrue[Values[parameters],MatchQ[#,(_?(RecordQ["ScalarParameter"]))|(_?(RecordQ["ExternalVector"]))]&],
    Return[Failure["ModelParameterDeclarationsRequired",<||>]]];
  declarations=irValidateParameterDeclarations[{modelData,contractData},known];
  If[FailureQ[declarations],Return[declarations]];
  declarations=DeleteDuplicates@Join[known,declarations];
  agreement=irParameterDeclarationsAgree[declarations];
  If[FailureQ[agreement],agreement,DeleteDuplicatesBy[declarations,irParameterDeclarationKey]]
];

compileValidateCutRules[rules_] := Module[{data,kernel,factors,required},
  If[!MatchQ[rules,{(KeyValuePattern[{"RuleID" -> _, "CutKernel" -> _Association}]?(RecordQ["CutRule"]))...}],Return[Failure["CutRuleDeclarationsRequired",<||>]]];
  If[!DuplicateFreeQ[FirstArgument/@rules],
    Return[Failure["DuplicateCutRuleIDs",<|"CutRuleIDs"->(FirstArgument/@rules)|>]]];
  required={"Mode","StateKernel","StateDomain","StateVariable","ParticleField",
    "Orientation","CutIndexSignature","OnShellKernel","IntegrationMeasure"};
  Do[
    data=ObjectPart[rule, 2];
    If[!ContainsAll[Keys[data],required],Return[Failure["IncompleteCutRuleDeclaration",<|"CutRuleID"->ObjectPart[rule, 1]|>],Module]];
    kernel=data["StateKernel"];
    If[!MatchQ[kernel,(KeyValuePattern[{"StateSum" -> _}]?(RecordQ["SummedStateKernel"]))|(KeyValuePattern[{"StateKernel" -> _}]?(RecordQ["StateKernel"]))] ||
        (ExpressionForm[kernel]==="StateKernel" &&
          (!ListQ[data["StateDomain"]] || !irExplicitValueQ[data["StateDomain"]])),
      Return[Failure["InvalidCutStateDeclaration",<|"CutRuleID"->ObjectPart[rule, 1]|>],Module]];
    factors=Lookup[data,"PhaseSpaceFactors",{}];
    If[!MatchQ[factors,{(KeyValuePattern[{"PrescriptionID" -> _, "Factor" -> CutMomentum}]?(RecordQ["CutPhaseSpaceFactor"]))...}] || !DuplicateFreeQ[factors],
      Return[Failure["InvalidCutPhaseSpaceFactors",<|"CutRuleID"->ObjectPart[rule, 1]|>],Module]],{rule,rules}];
  True
];

compileValidateSourceContract[contract_] := Failure[
  "InvalidSourceContract",
  <|"SourceContract" -> contract|>
];

(* Presentation is user-declared input. Validate it once before any stage
   result carries it to the report renderer. *)
compileValidatePresentation[modelData_Association,contractData_Association] := Module[
  {titleQ,modelPresentation,sourcePresentation,fields,spaces,invalidField,invalidSpace},
  titleQ[p_] := irPresentationQ[p] &&
    StringQ[Lookup[p,"Name",None]] && StringTrim[p["Name"]]=!="";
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
    !MatchQ[#,(KeyValuePattern[{"FieldID" -> _, "Definition" -> _Association}]?(RecordQ["Field"]))] ||
      !irPresentationQ[Lookup[ObjectPart[#, 2],"Presentation",<||>]]&,Missing["NotFound"]];
  If[!MissingQ[invalidField],
    Return[Failure["InvalidDeclaredPresentation",<|"Declaration"->"Field",
      "Object"->HoldForm[invalidField]|>]]];
  spaces=modelData["AlgebraSpaces"];
  If[!ListQ[spaces],
    Return[Failure["InvalidDeclaredPresentation",<|"Declaration"->"AlgebraSpaces"|>]]];
  invalidSpace=SelectFirst[spaces,
    !MatchQ[#,(KeyValuePattern[{"SpaceName" -> _String}]?(RecordQ["AlgebraSpace"]))] ||
      !irPresentationQ[Lookup[algebraSpaceData[#],"Presentation",<||>]]&,Missing["NotFound"]];
  If[!MissingQ[invalidSpace],
    Return[Failure["InvalidDeclaredPresentation",<|"Declaration"->"AlgebraSpace",
      "Object"->HoldForm[invalidSpace]|>]]];
  True
];

compileSourceEmissionRules[
  modelData_Association,
  (KeyValuePattern[{"ContractID" -> contractID_, "Insertions" -> contractData_Association}]?(RecordQ["SourceContract"])),
  targetPerturbativeOrder_Association
] := Module[
  {modelRules, contractRules, rules, validation, ids},
  modelRules = Lookup[
    modelData,
    "SourceEmissionRules",
    Missing["NotSpecified"]
  ];
  contractRules = Lookup[contractData, "SourceEmissionRules", {}];
  If[
    ! ListQ[modelRules] ||
      ! AllTrue[modelRules, MatchQ[#, (KeyValuePattern[{"RuleID" -> _, "Emission" -> _Association}]?(RecordQ["SourceEmissionRule"]))] &],
    Return[Failure[
      "InvalidModelSourceEmissionRules",
      <|"SourceEmissionRules" -> modelRules|>
    ]]
  ];
  If[
    ! ListQ[contractRules] ||
      ! AllTrue[contractRules, MatchQ[#, (KeyValuePattern[{"RuleID" -> _, "Emission" -> _Association}]?(RecordQ["SourceEmissionRule"]))] &],
    Return[Failure[
      "InvalidSourceContractEmissionRules",
      <|"ContractID" -> contractID, "SourceEmissionRules" -> contractRules|>
    ]]
  ];
  rules = Join[modelRules, contractRules];
  ids = FirstArgument /@ rules;
  If[! DuplicateFreeQ[ids],
    Return[Failure["DuplicateCompiledSourceEmissionRuleID", <|"RuleIDs" -> ids|>]]];
  validation = validateSourceEmissionRule[#, targetPerturbativeOrder] & /@ rules;
  If[AnyTrue[validation, FailureQ], SelectFirst[validation, FailureQ], rules]
];

compileSourceRapidityBinding[
  (KeyValuePattern[{"ModelID" -> _, "Definition" -> modelData_Association}]?(RecordQ["Model"])),
  (KeyValuePattern[{"ContractID" -> _, "Insertions" -> contractData_Association}]?(RecordQ["SourceContract"]))
] := If[
  KeyExistsQ[contractData, "RapidityRegulatorBinding"],
  contractData["RapidityRegulatorBinding"],
  Lookup[modelData, "DefaultRapidityRegulatorBinding", None]
];

rapidityPrescriptionRecord[
  (KeyValuePattern[{"ModelID" -> _, "Rules" -> data_Association}]?(RecordQ["Rules"])),
  prescriptionID_
] := Module[{index},
  index = data["RapidityPrescriptionIndex"];
  Lookup[
    index,
    calculationIndexKey[prescriptionID],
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

RapidityPrescriptionFor[
  database : (KeyValuePattern[{"ModelID" -> _, "Rules" -> _Association}]?(RecordQ["Rules"])),
  prescriptionID_
] := rapidityPrescriptionRecord[database, prescriptionID];

RapidityPrescriptionFor[database_, prescriptionID_] := Failure[
  "InvalidRapidityPrescriptionDatabase",
  <|
    "RuleDatabase" -> HoldForm[database],
    "PrescriptionID" -> prescriptionID
  |>
];

compileRapidityContext[(_?(RecordQ["Rules"])), None] := <|"Binding" -> None|>;

compileRapidityContext[
  database_?(RecordQ["Rules"]),
  binding_
] := Module[
  {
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
  If[
    ! MatchQ[binding, (KeyValuePattern[{"BindingID" -> _, "Binding" -> _Association}]?(RecordQ["RapidityRegulatorBinding"]))],
    Return[Failure[
      "InvalidRapidityRegulatorBinding",
      <|"Binding" -> binding|>
    ]]
  ];
  bindingID = ObjectPart[binding, 1];
  bindingData = ObjectPart[binding, 2];
  requiredBindingKeys = {"PrescriptionID", "Scale", "ScaleDomain", "ScaleAssumptions", "Exponent"};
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
          "Rapidity binding `1` is missing required fields `2`.",
        "MessageParameters" -> {bindingID, missingBindingKeys}
      |>
    ]]
  ];
  If[
    !irExplicitValueQ[bindingData["ScaleDomain"]] ||
    !ListQ[bindingData["ScaleAssumptions"]] ||
    !irExplicitValueQ[bindingData["ScaleAssumptions"]] ||
    ! FreeQ[
      Lookup[bindingData, {"Scale", "Exponent"}],
      _Failure | _Missing | $Failed | Indeterminate | _DirectedInfinity |
        RegulatorScale | RegulatorExponent
    ],
    Return[Failure[
      "InvalidRapidityRegulatorBindingValues",
      <|"Binding" -> binding|>
    ]]
  ];
  prescriptionID = bindingData["PrescriptionID"];
  prescription = rapidityPrescriptionRecord[database, prescriptionID];
  If[FailureQ[prescription], Return[prescription]];
  prescriptionData = ObjectPart[prescription, 2];
  phaseSpaceKernel = Lookup[
    prescriptionData,
    "PhaseSpaceKernel",
    Missing["NotSpecified"]
  ];
  If[! FreeQ[phaseSpaceKernel, _Failure | _Missing | $Failed | Indeterminate | _DirectedInfinity] ||
      FreeQ[phaseSpaceKernel, CutMomentum],
    Return[Failure[
      "InvalidRapidityPhaseSpaceKernel",
      <|
        "PrescriptionID" -> prescriptionID,
        "PhaseSpaceKernel" -> phaseSpaceKernel
      |>
    ]]
  ];
  materializedKernel = phaseSpaceKernel /. {
    RegulatorScale -> bindingData["Scale"],
    RegulatorExponent -> bindingData["Exponent"]
  };
  <|
    "Binding" -> binding,
    "PrescriptionID" -> prescriptionID,
    "PhaseSpaceKernel" -> materializedKernel
  |>
];

compileValidateRapidityRegulatorDeclaration[
  context_Association,
  rapidityContext_Association
] := Module[
  {binding, bindingData, requestContract, regulators, exponent, matches},
  binding = rapidityContext["Binding"];
  If[binding === None, Return[True]];
  requestContract = context["RequestContract"];
  regulators = requestContract["Regulators"];
  bindingData = ObjectPart[binding, 2];
  exponent = bindingData["Exponent"];
  matches = Select[
    regulators,
    SameQ[
      coefficientDomainToOrdinary[ScalarParameterExpression[#]],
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
    ObjectPart[matches, 1, 2, "MassDimension"] =!= 0 ||
      ObjectPart[matches, 1, 2, "Domain"] =!= Reals,
    Return[Failure[
      "DimensionlessRealRapidityExponentRegulatorRequired",
      <|"Regulator" -> FirstArgument[matches]|>
    ]]
  ];
  True
];

CompileMatrixElementProblem[
  model : (KeyValuePattern[{"ModelID" -> modelID_, "Definition" -> modelData_Association}]?(RecordQ["Model"])),
  contract : (KeyValuePattern[{"ContractID" -> contractID_, "Insertions" -> _Association}]?(RecordQ["SourceContract"])),
  request_?(RecordQ["CalculationRequest"])
] /; compileModelDataQ[model["Definition"]] := Module[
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
    rapidityBinding,
    rapidityContext,
    rapidityRegulatorValidation,
    sourceVertexCatalog,
    lightConeBasis,parameterDeclarations,scaleSymbols,declaredSymbols,expansionBounds
  },
  lightConeBasis = Lookup[modelData, "LightConeBasis", None];
  If[lightConeBasis =!= None,
    lightConeBasis = phaseSpaceLightConeBasisData[lightConeBasis];
    If[FailureQ[lightConeBasis], Return[lightConeBasis]]];
  context = resolveCalculationContext[model, request];
  If[FailureQ[context], Return[context]];
  specification = context["Specification"];
  specificationID = context["SpecificationID"];
  sourceContractValidation = compileValidateSourceContract[contract];
  If[FailureQ[sourceContractValidation], Return[sourceContractValidation]];
  parameterDeclarations=compileParameterDeclarations[modelData,ObjectPart[contract, 2],
    Join[context["RequestContract"]["Parameters"],context["RequestContract"]["Regulators"]]];
  If[FailureQ[parameterDeclarations],Return[parameterDeclarations]];
  presentationValidation = compileValidatePresentation[modelData,ObjectPart[contract, 2]];
  If[FailureQ[presentationValidation], Return[presentationValidation]];
  sourceEmissionRules = compileSourceEmissionRules[modelData, contract, context["PerturbativeOrder"]];
  If[FailureQ[sourceEmissionRules], Return[sourceEmissionRules]];
  candidateModelData = Join[
    modelData,
    <|"SourceEmissionRules" -> sourceEmissionRules|>
  ];
  candidateModel = <|"ModelID" -> modelID, "Definition" -> candidateModelData|>;
  expansionBounds = compileRuleExpansionBounds[candidateModel, contract, context];
  If[FailureQ[expansionBounds], Return[expansionBounds]];
  ruleDatabase = compileRuleDatabaseFromContext[candidateModel, context, expansionBounds];
  If[FailureQ[ruleDatabase], Return[ruleDatabase]];
  rapidityBinding = compileSourceRapidityBinding[
    candidateModel,
    contract
  ];
  rapidityContext = compileRapidityContext[
    ruleDatabase,
    rapidityBinding
  ];
  If[FailureQ[rapidityContext], Return[rapidityContext]];
  If[rapidityBinding=!=None,
    scaleSymbols=analyticExpressionScalarSymbols[coefficientDomainToOrdinary[ObjectPart[rapidityBinding, 2, "Scale"]]];
    declaredSymbols=Cases[parameterDeclarations,(KeyValuePattern[{"ParameterID" -> _, "Declaration" -> d_Association}]?(RecordQ["ScalarParameter"])):>d["Expression"]];
    If[!SubsetQ[declaredSymbols,scaleSymbols],
      Return[Failure["RapidityScaleParameterDeclarationRequired",<|"Symbols"->Complement[scaleSymbols,declaredSymbols]|>]]]];
  rapidityRegulatorValidation = compileValidateRapidityRegulatorDeclaration[
    context,
    rapidityContext
  ];
  If[FailureQ[rapidityRegulatorValidation],
    Return[rapidityRegulatorValidation]
  ];
  sourceVertexCatalog = materializeSourceVertexCatalog[
    candidateModel,
    contract,
    expansionBounds,
    specificationID
  ];
  If[FailureQ[sourceVertexCatalog], Return[sourceVertexCatalog]];
  <|"CalculationID" -> {modelID, contractID, specificationID}, "Declarations" -> <|
      "Model" -> candidateModel,
      "LightConeBasis" -> lightConeBasis,
      "RuleDatabase" -> ruleDatabase,
      "CalculationSpecification" -> specification,
      "SourceContract" -> contract,
      "RapidityRegulatorContext" -> rapidityContext,
      "SourceVertexCatalog" -> sourceVertexCatalog,
      "ParameterDeclarations"->parameterDeclarations
    |>|>
];

CompileMatrixElementProblem[model_, sourceContract_, request_] := Failure[
  "InvalidMatrixElementProblemCompilationInput",
  <|
    "ModelHead" -> Head[Unevaluated[model]],
    "SourceContractHead" -> Head[Unevaluated[sourceContract]],
    "CalculationRequestHead" -> Head[Unevaluated[request]],
    "MessageTemplate" ->
      "CompileMatrixElementProblem expects a model declaration, a source contract, and a calculation request.",
    "MessageParameters" -> {}
  |>
];

bulkRuleRecords[(KeyValuePattern[{"ModelID" -> _, "Rules" -> data_Association}]?(RecordQ["Rules"]))] := Values[data["BulkRuleIndex"]];

bulkPropagatorRuleRecords[database_?(RecordQ["Rules"])] :=
  Cases[bulkRuleRecords[database], (_?(RecordQ["BulkPropagatorRule"]))];

bulkVertexRuleRecords[database_?(RecordQ["Rules"])] :=
  Cases[bulkRuleRecords[database], (_?(RecordQ["BulkVertexRule"]))];

bulkRuleRecord[(KeyValuePattern[{"ModelID" -> _, "Rules" -> data_Association}]?(RecordQ["Rules"])), ruleID_] :=
  data["BulkRuleIndex"][calculationIndexKey[ruleID]];

branchOverrideKernel[(KeyValuePattern[{"ModelID" -> _, "Rules" -> data_Association}]?(RecordQ["Rules"])), ruleID_, branch_] :=
  Lookup[data["BulkBranchOverrideIndex"], calculationIndexKey[{ruleID, branch}], Missing["NotFound"]];

bulkRuleDataForBranch[database_?(RecordQ["Rules"]), ruleID_, "T"] :=
  bulkRuleData[bulkRuleRecord[database, ruleID]];

bulkRuleDataForBranch[
  database : (KeyValuePattern[{"ModelID" -> _, "Rules" -> data_Association}]?(RecordQ["Rules"])), ruleID_, "AntiT"
] := Module[{ruleData, overrideKernel, conjugated, count, updates, wickOrder},
  ruleData = bulkRuleDataForBranch[database, ruleID, "T"];
  overrideKernel = branchOverrideKernel[database, ruleID, "AntiT"];
  If[FailureQ[overrideKernel], Return[overrideKernel]];
  If[! MissingQ[overrideKernel],
    Return[Join[ruleData, <|"Kernel" -> overrideKernel|>]]
  ];
  conjugated = ConjugateAlgebraIR[
    <|"Expression" -> {ruleData["Kernel"], ruleData["Slots"]}, "Bindings" -> ruleData["IndexBindings"]|>, data["BranchConjugation"]];
  If[FailureQ[conjugated],
    Return[Failure["BulkBranchConjugationFailed",
      <|"RuleID" -> ruleID, "Branch" -> "AntiT", "Cause" -> conjugated|>]]];
  (* A Hermitian adjoint reverses the order of the field operators as well
     as conjugating their fields/indices. Reordering only the matrix tensor
     leaves a wrong Grassmann sequence at an AntiT bulk vertex. Slot IDs keep
     the kernel/ray association intact under this simultaneous permutation. *)
  count=Length[ObjectPart[conjugated, 1, 2]];
  updates=<|"Kernel" -> ObjectPart[conjugated, 1, 1], "Slots" -> Reverse[ObjectPart[conjugated, 1, 2]],
    "IndexBindings" -> ObjectPart[conjugated, 2],
    "SlotSymmetry" -> ((count+1-Reverse[#]) & /@ ruleData["SlotSymmetry"])|>;
  wickOrder=Lookup[ruleData,"WickContractionOrder",None];
  If[wickOrder=!=None,
    If[Sort[wickOrder]=!=Range[count],Return[Failure["InvalidBulkWickContractionOrder",<|"RuleID"->ruleID|>]]];
    AssociateTo[updates,"WickContractionOrder"->(count+1-Reverse[wickOrder])]];
  Join[ruleData,updates]
];
