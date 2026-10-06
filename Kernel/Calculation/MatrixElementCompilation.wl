ClearAll[
  bulkRuleData,
  compileBranchConjugationMap,
  compileModelDataQ,
  compileEFTPowerQ,
  compileRuleEFTPower,
  validateBulkRulePowers,
  compileIndexKey,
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

validateBulkRulePowers[rules_List] := Module[
  {missingPower},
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
    perturbativeOrder
  ];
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
  rapidityPrescriptionIndex = compileRapidityPrescriptionIndex[
    Lookup[data, "RapidityRegulatorPrescriptions", {}]
  ];
  If[FailureQ[rapidityPrescriptionIndex], Return[rapidityPrescriptionIndex]];
  cutValidation=compileValidateCutRules[data["CutRules"]];
  If[FailureQ[cutValidation],Return[cutValidation]];
  RuleDatabase[
    modelID,
    <|
      "Fields" -> data["Fields"],
      "BulkRuleIndex" -> bulkRuleIndex,
      "CutRules" -> data["CutRules"],
      "BranchConjugation" -> compileBranchConjugationMap[
        data["BranchConjugation"]
      ],
      "BulkBranchOverrideIndex" -> branchOverrideIndex,
      "RapidityPrescriptionIndex" -> rapidityPrescriptionIndex,
      "PerturbativeOrderNames" -> data["PerturbativeOrderNames"]
    |>
  ]
];

compileValidateSourceContract[
  SourceContract[contractID_, contractData_Association]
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
  modeData=sourceMomentumMode[[2]];
  momentumSpace=Lookup[modeData,"MomentumSpace",None];
  If[!MatchQ[momentumSpace,IRAlgebraSpace[_String]],
    Return[Failure["InvalidSourceMomentumMode",<|"ContractID"->contractID|>]]];
  spaceData=Catch[algebraSpaceData[momentumSpace],algebraFailureTag];
  If[FailureQ[spaceData] || Lookup[spaceData,"AlgebraKind",None]=!="Bilinear" ||
      (sourceMomentumMode[[1]]==="PositionSpace" &&
        !MemberQ[{-1,1},Lookup[modeData,"FourierSign",None]]),
    Return[Failure["InvalidSourceMomentumMode",<|"ContractID"->contractID|>]]];
  compatibleQ[v_] := MemberQ[{0,IRScalar[0]},v] ||
    (lorentzVectorQ[v] && lorentzVectorCompatibleQ[v,momentumSpace]);
  If[sourceMomentumMode[[1]]==="FixedTransfer" && !compatibleQ[modeData["Momentum"]],
    Return[Failure["InvalidSourceMomentumMode",<|"ContractID"->contractID|>]]];
  If[AnyTrue[{tInsertion,antiTInsertion},
      !KeyExistsQ[#[[2]],"Position"] || !compatibleQ[#[[2,"Position"]]]&],
    Return[Failure["InvalidSourceInsertionPosition",<|"ContractID"->contractID|>]]];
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

compileParameterDeclarations[modelData_Association,contractData_Association,known_List] := Module[
  {parameters=Lookup[modelData,"Parameters",<||>],declarations,agreement},
  If[!AssociationQ[parameters] || !AllTrue[Values[parameters],MatchQ[#,_IRScalarParameter|_IRExternalVector]&],
    Return[Failure["ModelParameterDeclarationsRequired",<||>]]];
  declarations=irValidateParameterDeclarations[{modelData,contractData},known];
  If[FailureQ[declarations],Return[declarations]];
  declarations=DeleteDuplicates@Join[known,declarations];
  agreement=irParameterDeclarationsAgree[declarations];
  If[FailureQ[agreement],agreement,DeleteDuplicatesBy[declarations,irParameterDeclarationKey]]
];

compileValidateCutRules[rules_] := Module[{data,kernel,factors,required},
  If[!MatchQ[rules,{CutRule[_,_Association]...}],Return[Failure["CutRuleDeclarationsRequired",<||>]]];
  If[!DuplicateFreeQ[First/@rules],
    Return[Failure["DuplicateCutRuleIDs",<|"CutRuleIDs"->(First/@rules)|>]]];
  required={"Mode","StateKernel","StateDomain","StateVariable","ParticleField",
    "Orientation","CutIndexSignature","OnShellKernel","IntegrationMeasure"};
  Do[
    data=rule[[2]];
    If[!ContainsAll[Keys[data],required],Return[Failure["IncompleteCutRuleDeclaration",<|"CutRuleID"->rule[[1]]|>],Module]];
    kernel=data["StateKernel"];
    If[!MatchQ[kernel,SummedStateKernel[_]|ResolvedStateKernel[_]] ||
        (Head[kernel]===ResolvedStateKernel &&
          (!ListQ[data["StateDomain"]] || !irExplicitValueQ[data["StateDomain"]])),
      Return[Failure["InvalidCutStateDeclaration",<|"CutRuleID"->rule[[1]]|>],Module]];
    factors=Lookup[data,"PhaseSpaceFactors",{}];
    If[!MatchQ[factors,{IRCutPhaseSpaceFactor[_,IRCutMomentum]...}] || !DuplicateFreeQ[factors],
      Return[Failure["InvalidCutPhaseSpaceFactors",<|"CutRuleID"->rule[[1]]|>],Module]],{rule,rules}];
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
    !MatchQ[#,EFTField[_,_Association]] ||
      !irPresentationQ[Lookup[#[[2]],"Presentation",<||>]]&,Missing["NotFound"]];
  If[!MissingQ[invalidField],
    Return[Failure["InvalidDeclaredPresentation",<|"Declaration"->"Field",
      "Object"->HoldForm[invalidField]|>]]];
  spaces=modelData["AlgebraSpaces"];
  If[!ListQ[spaces],
    Return[Failure["InvalidDeclaredPresentation",<|"Declaration"->"AlgebraSpaces"|>]]];
  invalidSpace=SelectFirst[spaces,
    !MatchQ[#,IRAlgebraSpace[_String]] ||
      !irPresentationQ[Lookup[algebraSpaceData[#],"Presentation",<||>]]&,Missing["NotFound"]];
  If[!MissingQ[invalidSpace],
    Return[Failure["InvalidDeclaredPresentation",<|"Declaration"->"AlgebraSpace",
      "Object"->HoldForm[invalidSpace]|>]]];
  True
];

compileSourceEmissionRules[
  modelData_Association,
  SourceContract[contractID_, contractData_Association],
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
  rules = Join[modelRules, contractRules];
  ids = First /@ rules;
  If[! DuplicateFreeQ[ids],
    Return[Failure["DuplicateCompiledSourceEmissionRuleID", <|"RuleIDs" -> ids|>]]];
  validation = validateSourceEmissionRule[#, targetPerturbativeOrder] & /@ rules;
  If[AnyTrue[validation, FailureQ], SelectFirst[validation, FailureQ], rules]
];

compileSourceRapidityBinding[
  EFTModel[_, modelData_Association],
  SourceContract[_, contractData_Association]
] := If[
  KeyExistsQ[contractData, "RapidityRegulatorBinding"],
  contractData["RapidityRegulatorBinding"],
  Lookup[modelData, "DefaultRapidityRegulatorBinding", None]
];

rapidityPrescriptionRecord[
  RuleDatabase[_, data_Association],
  prescriptionID_
] := Module[{index},
  index = data["RapidityPrescriptionIndex"];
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

RapidityPrescriptionFor[
  database : RuleDatabase[_, _Association],
  prescriptionID_
] := rapidityPrescriptionRecord[database, prescriptionID];

RapidityPrescriptionFor[database_, prescriptionID_] := Failure[
  "InvalidRapidityPrescriptionDatabase",
  <|
    "RuleDatabase" -> HoldForm[database],
    "PrescriptionID" -> prescriptionID
  |>
];

compileRapidityContext[_RuleDatabase, None] := <|"Binding" -> None|>;

compileRapidityContext[
  database_RuleDatabase,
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
    ! MatchQ[binding, RapidityRegulatorBinding[_, _Association]],
    Return[Failure[
      "InvalidRapidityRegulatorBinding",
      <|"Binding" -> binding|>
    ]]
  ];
  bindingID = binding[[1]];
  bindingData = binding[[2]];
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
        IRRapidityScale | IRRapidityExponent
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

CompileMatrixElementProblem[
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
    targetPerturbativeOrder,
    rapidityBinding,
    rapidityContext,
    rapidityRegulatorValidation,
    sourceVertexCatalog,
    lightConeBasis,parameterDeclarations,scaleSymbols,declaredSymbols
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
  parameterDeclarations=compileParameterDeclarations[modelData,contract[[2]],
    Join[context["RequestContract"]["Parameters"],context["RequestContract"]["Regulators"]]];
  If[FailureQ[parameterDeclarations],Return[parameterDeclarations]];
  presentationValidation = compileValidatePresentation[modelData,contract[[2]]];
  If[FailureQ[presentationValidation], Return[presentationValidation]];
  sourceEmissionRules = compileSourceEmissionRules[modelData, contract, context["PerturbativeOrder"]];
  If[FailureQ[sourceEmissionRules], Return[sourceEmissionRules]];
  candidateModelData = Join[
    modelData,
    <|"SourceEmissionRules" -> sourceEmissionRules|>
  ];
  candidateModel = EFTModel[modelID, candidateModelData];
  ruleDatabase = compileRuleDatabaseFromContext[candidateModel, context];
  If[FailureQ[ruleDatabase], Return[ruleDatabase]];
  targetPerturbativeOrder = context["PerturbativeOrder"];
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
    scaleSymbols=analyticExpressionScalarSymbols[coefficientDomainToOrdinary[rapidityBinding[[2,"Scale"]]]];
    declaredSymbols=Cases[parameterDeclarations,IRScalarParameter[_,d_Association]:>d["Expression"][[1]]];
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
    targetPerturbativeOrder,
    specificationID
  ];
  If[FailureQ[sourceVertexCatalog], Return[sourceVertexCatalog]];
  CompiledMatrixElementProblem[
    {modelID, contractID, specificationID},
    <|
      "Model" -> candidateModel,
      "LightConeBasis" -> lightConeBasis,
      "RuleDatabase" -> ruleDatabase,
      "CalculationSpecification" -> specification,
      "SourceContract" -> contract,
      "RapidityRegulatorContext" -> rapidityContext,
      "SourceVertexCatalog" -> sourceVertexCatalog,
      "ParameterDeclarations"->parameterDeclarations
    |>
  ]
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

bulkRuleRecords[RuleDatabase[_, data_Association]] := Values[data["BulkRuleIndex"]];

bulkPropagatorRuleRecords[database_RuleDatabase] :=
  Cases[bulkRuleRecords[database], _BulkPropagatorRule];

bulkVertexRuleRecords[database_RuleDatabase] :=
  Cases[bulkRuleRecords[database], _BulkVertexRule];

bulkRuleRecord[RuleDatabase[_, data_Association], ruleID_] :=
  data["BulkRuleIndex"][compileIndexKey[ruleID]];

branchOverrideKernel[RuleDatabase[_, data_Association], ruleID_, branch_] :=
  Lookup[data["BulkBranchOverrideIndex"], compileIndexKey[{ruleID, branch}], Missing["NotFound"]];

bulkRuleDataForBranch[database_RuleDatabase, ruleID_, "T"] :=
  bulkRuleData[bulkRuleRecord[database, ruleID]];

bulkRuleDataForBranch[
  database : RuleDatabase[_, data_Association], ruleID_, "AntiT"
] := Module[{ruleData, overrideKernel, conjugated, count, updates, wickOrder},
  ruleData = bulkRuleDataForBranch[database, ruleID, "T"];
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
