(* Generic calculation-request resolution. Physics declares EFT Power counting
   and the model's perturbative Order/loop bookkeeping. The request declares
   the mathematical target, the scalar parameters/regulators needed to define
   it. Regulator dependence remains exact throughout the calculation.
   Internal PerturbativeOrder is derived from LoopOrder. Power refers to the EFT
   expansion (for SCET, lambda); Order refers to perturbative/loop expansion. *)

ClearAll[
  resolveCalculationRequiredRequestKeys,
  resolveCalculationExplicitValueQ,
  resolveCalculationMissingKeys,
  resolveCalculationUnknownKeys,
  resolveCalculationNonNegativeIntegerQ,
  resolveCalculationParameterValidation,
  resolveCalculationParameterList,
  resolveCalculationRegulatorList,
  resolveCalculationParameterDeclarationConsistency,
  resolveCalculationRequestContract,
  resolveCalculationPerturbativeDefinition,
  resolveCalculationPerturbativeOrder,
  resolveCalculationModeScalingQ,
  resolveCalculationFieldModesAcceptedQ,
  resolveCalculationPowerCounting,
  resolvedCalculationData,
  resolveCalculationContext,
  CalculationParameter
];

resolveCalculationRequiredRequestKeys[] := {
  "LoopOrder",
  "Parameters",
  "Regulators"
};

resolveCalculationExplicitValueQ[value_] := FreeQ[
  HoldComplete[value],
  _Missing | _Failure | $Failed | Indeterminate | _DirectedInfinity
];

resolveCalculationNonNegativeIntegerQ[value_] :=
  IntegerQ[value] && TrueQ[value >= 0];

resolveCalculationMissingKeys[data_Association, required_List] := Select[
  required,
  ! KeyExistsQ[data, #] || MissingQ[data[#]] &
];

resolveCalculationUnknownKeys[data_Association] := Complement[
  Keys[data],
  Append[resolveCalculationRequiredRequestKeys[], "Goal"]
];

resolveCalculationParameterValidation[
  requestID_,
  role_,
  parameter_
] := Module[{validated, parameterID, parameterData},
  validated = ValidateIRScalarParameter[parameter];
  If[FailureQ[validated],
    Return[Failure[
      "InvalidCalculationParameter",
      <|
        "RequestID" -> requestID,
        "Role" -> role,
        "Parameter" -> HoldForm[parameter],
        "Cause" -> validated
      |>
    ]]
  ];
  parameterID = validated[[1]];
  parameterData = validated[[2]];
  If[! StringQ[parameterID] || StringLength[StringTrim[parameterID]] == 0,
    Return[Failure[
      "CalculationParameterIDRequired",
      <|
        "RequestID" -> requestID,
        "Role" -> role,
        "ParameterID" -> parameterID
      |>
    ]]
  ];
  If[! resolveCalculationExplicitValueQ[parameterData["Domain"]],
    Return[Failure[
      "CalculationParameterDomainRequired",
      <|
        "RequestID" -> requestID,
        "Role" -> role,
        "ParameterID" -> parameterID,
        "Domain" -> parameterData["Domain"]
      |>
    ]]
  ];
  If[! resolveCalculationExplicitValueQ[parameterData["Assumptions"]],
    Return[Failure[
      "CalculationParameterAssumptionsRequired",
      <|
        "RequestID" -> requestID,
        "Role" -> role,
        "ParameterID" -> parameterID,
        "Assumptions" -> parameterData["Assumptions"]
      |>
    ]]
  ];
  If[! resolveCalculationExplicitValueQ[parameterData["MassDimension"]],
    Return[Failure[
      "CalculationParameterMassDimensionRequired",
      <|
        "RequestID" -> requestID,
        "Role" -> role,
        "ParameterID" -> parameterID,
        "MassDimension" -> parameterData["MassDimension"]
      |>
    ]]
  ];
  validated
];

resolveCalculationParameterList[requestID_, parameters_] := Module[
  {validated, failure, ids},
  If[! ListQ[parameters],
    Return[Failure[
      "CalculationParametersListRequired",
      <|"RequestID" -> requestID, "Parameters" -> parameters|>
    ]]
  ];
  validated = Map[
    resolveCalculationParameterValidation[requestID, "Parameter", #] &,
    parameters
  ];
  failure = SelectFirst[validated, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure]];
  ids = First /@ validated;
  If[! DuplicateFreeQ[ids],
    Return[Failure[
      "DuplicateCalculationParameterIDs",
      <|"RequestID" -> requestID, "ParameterIDs" -> ids|>
    ]]
  ];
  validated
];

resolveCalculationRegulatorList[requestID_, regulators_] := Module[
  {validated, failure, ids, expressions},
  If[! ListQ[regulators],
    Return[Failure[
      "CalculationRegulatorsListRequired",
      <|"RequestID" -> requestID, "Regulators" -> regulators|>
    ]]
  ];
  validated = Map[
    resolveCalculationParameterValidation[requestID, "Regulator", #] &,
    regulators
  ];
  failure = SelectFirst[validated, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure]];
  If[! AllTrue[validated,
      Sort[DeleteCases[Keys[#[[2]]],"Presentation"]] ===
        Sort[{"Expression", "Domain", "Assumptions", "MassDimension"}] &],
    Return[Failure["RegulatorDefinitionFieldsRequired", <|"RequestID" -> requestID|>]]
  ];
  ids = First /@ validated;
  If[! DuplicateFreeQ[ids],
    Return[Failure[
      "DuplicateCalculationRegulatorIDs",
      <|"RequestID" -> requestID, "RegulatorIDs" -> ids|>
    ]]
  ];
  expressions = IRScalarParameterExpression /@ validated;
  If[! AllTrue[expressions, MatchQ[#, IRScalar[_Symbol]] && ! NumericQ[#[[1]]] &] ||
      ! DuplicateFreeQ[expressions],
    Return[Failure["IndependentSymbolicRegulatorsRequired",
      <|"RequestID" -> requestID, "Expressions" -> expressions|>]]
  ];
  (* A declaration set has no operation ordering. *)
  SortBy[validated, First]
];


resolveCalculationParameterDeclarationConsistency[
  requestID_,
  parameters_List,
  regulators_List
] := Module[{declarations, groups, conflicting},
  declarations = Join[parameters, regulators];
  groups = GatherBy[declarations, First];
  conflicting = Select[
    groups,
    Length[DeleteDuplicates[#]] > 1 &
  ];
  If[
    conflicting === {},
    True,
    Failure[
      "ConflictingCalculationParameterDeclarations",
      <|
        "RequestID" -> requestID,
        "ParameterIDs" -> ((#[[1, 1]]) & /@ conflicting),
        "Declarations" -> conflicting
      |>
    ]
  ]
];

resolveCalculationRequestContract[
  requestID_,
  requestData_Association
] := Module[
  {
    unknownKeys,
    missingKeys,
    loopOrder,
    parameters,
    regulators,
    consistency,
    goal
  },
  If[! StringQ[requestID] || StringLength[StringTrim[requestID]] == 0,
    Return[Failure[
      "InvalidCalculationRequestID",
      <|"RequestID" -> requestID|>
    ]]
  ];
  unknownKeys = resolveCalculationUnknownKeys[requestData];
  If[unknownKeys =!= {},
    Return[Failure[
      "UnknownCalculationRequestKeys",
      <|
        "RequestID" -> requestID,
        "Keys" -> unknownKeys,
        "MessageTemplate" ->
          "Calculation request `1` contains unknown keys `2`.",
        "MessageParameters" -> {requestID, unknownKeys}
      |>
    ]]
  ];
  missingKeys = resolveCalculationMissingKeys[
    requestData,
    resolveCalculationRequiredRequestKeys[]
  ];
  If[missingKeys =!= {},
    Return[Failure[
      "IncompleteCalculationRequest",
      <|
        "RequestID" -> requestID,
        "MissingKeys" -> missingKeys,
        "MessageTemplate" ->
          "Calculation request `1` is incomplete; required fields are missing: `2`.",
        "MessageParameters" -> {requestID, missingKeys}
      |>
    ]]
  ];
  loopOrder = requestData["LoopOrder"];
  goal = Lookup[requestData, "Goal", "AnalyticValue"];
  If[!MemberQ[{"AnalyticValue", "IBPMasterCombination"}, goal],
    Return[Failure["InvalidCalculationGoal", <|"RequestID" -> requestID, "Goal" -> goal|>]]];
  If[! resolveCalculationNonNegativeIntegerQ[loopOrder],
    Return[Failure[
      "InvalidLoopOrder",
      <|
        "RequestID" -> requestID,
        "LoopOrder" -> loopOrder,
        "MessageTemplate" ->
          "Calculation request `1` has LoopOrder `2`. LoopOrder must be a non-negative integer.",
        "MessageParameters" -> {requestID, loopOrder}
      |>
    ]]
  ];
  parameters = resolveCalculationParameterList[
    requestID,
    requestData["Parameters"]
  ];
  If[FailureQ[parameters], Return[parameters]];
  regulators = resolveCalculationRegulatorList[
    requestID,
    requestData["Regulators"]
  ];
  If[FailureQ[regulators], Return[regulators]];
  consistency = resolveCalculationParameterDeclarationConsistency[
    requestID,
    parameters,
    regulators
  ];
  If[FailureQ[consistency], Return[consistency]];
  <|
    "LoopOrder" -> loopOrder,
    "Goal" -> goal,
    "Parameters" -> parameters,
    "Regulators" -> regulators
  |>
];

resolveCalculationRequestContract[requestID_, requestData_] := Failure[
  "InvalidCalculationRequestData",
  <|"RequestID" -> requestID, "RequestData" -> HoldForm[requestData]|>
];

resolveCalculationPerturbativeDefinition[
  modelID_,
  modelData_Association
] := Module[{names, perLoop},
  names = Lookup[
    modelData,
    "PerturbativeOrderNames",
    Missing["NotSpecified"]
  ];
  perLoop = Lookup[
    modelData,
    "PerturbativeOrderPerLoop",
    Missing["NotSpecified"]
  ];
  If[
    ! MatchQ[names, {___String}] || ! DuplicateFreeQ[names] ||
      ! AssociationQ[perLoop] ||
      Sort[Keys[perLoop]] =!= Sort[names] ||
      ! AllTrue[Values[perLoop], resolveCalculationNonNegativeIntegerQ],
    Return[Failure[
      "InvalidPerturbativeLoopDefinition",
      <|
        "ModelID" -> modelID,
        "PerturbativeOrderNames" -> names,
        "PerturbativeOrderPerLoop" -> perLoop
      |>
    ]]
  ];
  <|
    "Names" -> names,
    "PerLoop" -> KeySort[perLoop]
  |>
];

resolveCalculationPerturbativeOrder[
  loopOrder_Integer,
  definition_Association
] := KeySort@Map[
  loopOrder # &,
  definition["PerLoop"]
];

resolveCalculationFieldModesAcceptedQ[
  fieldScalings_Association,
  modeScalings_Association
] := fieldScalings =!= <||> && AllTrue[
  Values[fieldScalings],
  Function[fieldData,
    AssociationQ[fieldData] &&
      KeyExistsQ[fieldData, "Mode"] &&
      KeyExistsQ[modeScalings, fieldData["Mode"]] &&
      Xor[KeyExistsQ[fieldData, "Power"], KeyExistsQ[fieldData, "Components"]] &&
      If[KeyExistsQ[fieldData, "Power"],
        MatchQ[fieldData["Power"], _Integer | _Rational],
        AssociationQ[fieldData["Components"]] &&
          Sort[Keys[fieldData["Components"]]] ===
            Sort[Keys[modeScalings[fieldData["Mode"]]["Momentum"]]] &&
          AllTrue[Values[fieldData["Components"]],
            MatchQ[#, _Integer | _Rational] &]]
  ]
];

resolveCalculationModeScalingQ[data_Association] :=
  ContainsAll[Keys[data], {"Momentum", "Derivative"}] &&
  AssociationQ[data["Momentum"]] && data["Momentum"] =!= <||> &&
  AssociationQ[data["Derivative"]] &&
  Sort[Keys[data["Momentum"]]] === Sort[Keys[data["Derivative"]]] &&
  AllTrue[Join[Values[data["Momentum"]], Values[data["Derivative"]]],
    MatchQ[#, _Integer | _Rational] &];
resolveCalculationModeScalingQ[_] := False;

resolveCalculationPowerCounting[
  modelID_,
  modelData_Association
] := Module[
  {
    powerCounting,
    missing,
    modeScalings,
    fieldScalings,
    leadingPower,
    convention
  },
  powerCounting = Lookup[
    modelData,
    "PowerCounting",
    Missing["NotSpecified"]
  ];
  If[! AssociationQ[powerCounting],
    Return[Failure[
      "PowerCountingRequired",
      <|"ModelID" -> modelID, "PowerCounting" -> powerCounting|>
    ]]
  ];
  missing = Select[
    {
      "ExpansionParameter",
      "ModeScalings",
      "FieldScalings",
      "PowerConvention",
      "LeadingPower"
    },
    ! KeyExistsQ[powerCounting, #] &
  ];
  If[missing =!= {},
    Return[Failure[
      "IncompletePowerCountingDefinition",
      <|"ModelID" -> modelID, "MissingKeys" -> missing|>
    ]]
  ];
  modeScalings = powerCounting["ModeScalings"];
  fieldScalings = powerCounting["FieldScalings"];
  leadingPower = powerCounting["LeadingPower"];
  convention = powerCounting["PowerConvention"];
  If[
    ! AssociationQ[modeScalings] || modeScalings === <||> ||
      ! AllTrue[Values[modeScalings], resolveCalculationModeScalingQ] ||
      ! AssociationQ[fieldScalings] ||
      ! MatchQ[modelData["Fields"], {___EFTField}] ||
      Sort[Keys[fieldScalings]] =!= Sort[First /@ modelData["Fields"]] ||
      ! resolveCalculationFieldModesAcceptedQ[fieldScalings, modeScalings] ||
      Head[powerCounting["ExpansionParameter"]] =!= Symbol ||
      ! StringQ[convention] || StringTrim[convention] === "" ||
      ! MatchQ[leadingPower, _Integer | _Rational] ||
      ! MatchQ[Lookup[powerCounting, "ZeroBins", <||>], _Association?(SubsetQ[Keys[modeScalings],
        Join[Keys[#], Values[#]]] &)],
    Return[Failure[
      "InvalidPowerCountingDefinition",
      <|
        "ModelID" -> modelID,
        "ModeScalings" -> modeScalings,
        "FieldScalings" -> fieldScalings,
        "PowerConvention" -> convention,
        "LeadingPower" -> leadingPower
      |>
    ]]
  ];
  ResolvedPowerCounting[
    modelID,
    <|
      "ExpansionParameter" -> powerCounting["ExpansionParameter"],
      "PowerConvention" -> convention,
      "LeadingPower" -> leadingPower,
      "Definition" -> powerCounting
    |>
  ]
];

resolvedCalculationData[
  ResolvedCalculationSpecification[_, data_Association]
] := data;

resolveCalculationContext[
  model : _[modelID_, modelData_Association],
  CalculationRequest[requestID_, requestData_Association]
] := Module[
  {
    requestContract,
    loopOrder,
    perturbativeDefinition,
    perturbativeOrder,
    resolvedPowerCounting,
    specification
  },
  requestContract = resolveCalculationRequestContract[requestID, requestData];
  If[FailureQ[requestContract], Return[requestContract]];
  loopOrder = requestContract["LoopOrder"];
  perturbativeDefinition = resolveCalculationPerturbativeDefinition[
    modelID,
    modelData
  ];
  If[FailureQ[perturbativeDefinition], Return[perturbativeDefinition]];
  perturbativeOrder = resolveCalculationPerturbativeOrder[
    loopOrder,
    perturbativeDefinition
  ];
  resolvedPowerCounting = resolveCalculationPowerCounting[modelID, modelData];
  If[FailureQ[resolvedPowerCounting], Return[resolvedPowerCounting]];
  specification = ResolvedCalculationSpecification[
    {modelID, requestID},
    Join[
      <|
        "ModelID" -> modelID,
        "RequestID" -> requestID,
        "PowerCounting" -> resolvedPowerCounting
      |>,
      requestContract,
      <|
        "PerturbativeOrder" -> perturbativeOrder
      |>
    ]
  ];
  <|
    "SpecificationID" -> specification[[1]],
    "Specification" -> specification, "RequestContract" -> requestContract,
    "PerturbativeOrder" -> perturbativeOrder
  |>
];

resolveCalculationContext[model_, request_] := Failure[
  "InvalidCalculationResolutionInput",
  <|
    "ModelHead" -> Head[Unevaluated[model]],
    "RequestHead" -> Head[Unevaluated[request]],
    "MessageTemplate" ->
      "A model declaration and a CalculationRequest object are required.",
    "MessageParameters" -> {}
  |>
];

CalculationParameter[
  CalculationRequest[requestID_, requestData_Association], parameterID_
] := Module[{parameters, matches},
  parameters = resolveCalculationParameterList[requestID,
    Lookup[requestData, "Parameters", Missing["NotSpecified"]]];
  If[FailureQ[parameters], Return[parameters]];
  matches = Select[parameters, SameQ[#[[1]], parameterID] &];
  If[matches === {},
    Failure["CalculationParameterNotFound", <|
      "RequestID" -> requestID, "ParameterID" -> parameterID|>],
    First[matches]
  ]
];

CalculationParameter[request_, parameterID_] := Failure[
  "InvalidCalculationParameterQuery", <|"Request" -> HoldForm[request], "ParameterID" -> parameterID|>
];
