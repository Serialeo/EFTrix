(* Generic calculation-request resolution. Physics declares EFT Power counting
   and the model's perturbative Order/loop bookkeeping. The request declares
   the mathematical target, the scalar parameters/regulators needed to define
   it. Regulator dependence remains exact throughout the calculation.
   Internal PerturbativeOrder is derived from LoopOrder. Power refers to the EFT
   expansion in a small parameter; Order refers to perturbative/loop expansion. *)

ClearAll[
  resolveCalculationRequiredRequestKeys,
  resolveCalculationMissingKeys,
  resolveCalculationUnknownKeys,
  resolveCalculationNonNegativeIntegerQ,
  resolveCalculationParameterValidation,
  resolveCalculationParameterList,
  resolveCalculationRegulatorList,
  resolveCalculationOrderedLimits,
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

resolveCalculationNonNegativeIntegerQ[value_] :=
  IntegerQ[value] && TrueQ[value >= 0];

resolveCalculationMissingKeys[data_Association, required_List] := Select[
  required,
  ! KeyExistsQ[data, #] || MissingQ[data[#]] &
];

resolveCalculationUnknownKeys[data_Association] := Complement[
  Keys[data],
  Join[resolveCalculationRequiredRequestKeys[], {"Goal", "OrderedLimits"}]
];

resolveCalculationParameterValidation[
  requestID_,
  role_,
  parameter_
] := Module[{validated, parameterID},
  validated = ValidateScalarParameter[parameter];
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
  parameterID = ObjectPart[validated, 1];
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
  ids = FirstArgument /@ validated;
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
      Sort[DeleteCases[Keys[ObjectPart[#, 2]],"Presentation"]] ===
        Sort[{"Expression", "Domain", "Assumptions", "MassDimension"}] &],
    Return[Failure["RegulatorDefinitionFieldsRequired", <|"RequestID" -> requestID|>]]
  ];
  ids = FirstArgument /@ validated;
  If[! DuplicateFreeQ[ids],
    Return[Failure[
      "DuplicateCalculationRegulatorIDs",
      <|"RequestID" -> requestID, "RegulatorIDs" -> ids|>
    ]]
  ];
  expressions = ScalarParameterExpression /@ validated;
  If[! AllTrue[expressions, MatchQ[#, (_Symbol?ordinaryCoefficientQ)] && ! NumericQ[#] &] ||
      ! DuplicateFreeQ[expressions],
    Return[Failure["IndependentSymbolicRegulatorsRequired",
      <|"RequestID" -> requestID, "Expressions" -> expressions|>]]
  ];
  (* A declaration set has no operation ordering. *)
  SortBy[validated, FirstArgument]
];


resolveCalculationParameterDeclarationConsistency[
  requestID_,
  parameters_List,
  regulators_List
] := Module[{declarations, groups, conflicting},
  declarations = Join[parameters, regulators];
  groups = GatherBy[declarations, FirstArgument];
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
        "ParameterIDs" -> ((ObjectPart[#, 1, 1]) & /@ conflicting),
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
    goal,
    orderedLimits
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
  goal = Lookup[requestData, "Goal", "OuterIntegrals"];
  If[!MemberQ[{"OuterIntegrals", "IBPMasterCombination", "OrderedExpansion"}, goal],
    Return[Failure["InvalidCalculationGoal", <|"RequestID" -> requestID, "Goal" -> goal|>]]];
  If[(goal === "OrderedExpansion") =!= KeyExistsQ[requestData, "OrderedLimits"],
    Return[Failure["OrderedLimitsBelongToOrderedExpansion", <|"RequestID" -> requestID, "Goal" -> goal|>]]];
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
  orderedLimits = If[goal === "OrderedExpansion",
    resolveCalculationOrderedLimits[requestID, requestData["OrderedLimits"], Join[parameters, regulators]], {}];
  If[FailureQ[orderedLimits], Return[orderedLimits]];
  Join[<|
    "LoopOrder" -> loopOrder,
    "Goal" -> goal,
    "Parameters" -> parameters,
    "Regulators" -> regulators
  |>, If[goal === "OrderedExpansion", <|"OrderedLimits" -> orderedLimits|>, <||>]]
];

(* Ordered limits of the value, in their declared order. Each step names a
   declared parameter by ID. Laurent: Point, Order and optionally an
   expansion Coordinate (a new scalar parameter) with the Relation giving the
   parameter in it; PrincipalParts and Limit: a Point in declared parameters.
   Points and relations stay IR scalars until lowered with the request. *)
resolveCalculationOrderedLimits[requestID_, steps_, declared_List] := Module[
  {ids = FirstArgument /@ declared, symbols, resolve},
  If[!MatchQ[steps, {__Association}],
    Return[Failure["OrderedLimitsListRequired", <|"RequestID" -> requestID|>]]];
  symbols = Association[(FirstArgument[#] -> ScalarParameterExpression[#]) & /@ declared];
  resolve[step_] := Module[{keys = Sort[Keys[step]], coordinate, known},
    If[!MemberQ[ids, Lookup[step, "Parameter", None]],
      Return[Failure["OrderedLimitParameterUndeclared", <|"RequestID" -> requestID, "Step" -> step|>], Module]];
    Switch[Lookup[step, "Operation", None],
      "Laurent",
        If[!MemberQ[{Sort[{"Operation", "Parameter", "Point", "Order"}],
              Sort[{"Operation", "Parameter", "Point", "Order", "Coordinate", "Relation"}]}, keys] ||
            !IntegerQ[step["Order"]],
          Return[Failure["InvalidOrderedLimitStep", <|"RequestID" -> requestID, "Step" -> step|>], Module]];
        If[KeyExistsQ[step, "Coordinate"],
          coordinate = ValidateScalarParameter[step["Coordinate"]];
          If[FailureQ[coordinate], Return[coordinate, Module]];
          Join[step, <|"Parameter" -> symbols[step["Parameter"]], "Coordinate" -> coordinate|>],
          Append[step, "Parameter" -> symbols[step["Parameter"]]]],
      "PrincipalParts" | "Limit",
        If[keys =!= Sort[{"Operation", "Parameter", "Point"}],
          Return[Failure["InvalidOrderedLimitStep", <|"RequestID" -> requestID, "Step" -> step|>], Module]];
        Append[step, "Parameter" -> symbols[step["Parameter"]]],
      _, Failure["InvalidOrderedLimitStep", <|"RequestID" -> requestID, "Step" -> step|>]]];
  With[{resolved = resolve /@ steps}, SelectFirst[resolved, FailureQ, resolved]]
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
      Keys[fieldData] === {"Mode"}
  ]
];

resolveCalculationModeScalingQ[data_Association] :=
  Keys[data] === {"Momentum"} &&
  AssociationQ[data["Momentum"]] && data["Momentum"] =!= <||> &&
  AllTrue[Values[data["Momentum"]], MatchQ[#, _Integer | _Rational] &];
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
    leadingPower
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
      "MomentumComponentConvention",
      "ModeScalings",
      "FieldScalings",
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
  If[
    ! AssociationQ[modeScalings] || modeScalings === <||> ||
      ! AssociationQ[powerCounting["MomentumComponentConvention"]] ||
      ! AllTrue[Values[modeScalings], resolveCalculationModeScalingQ] ||
      ! AssociationQ[fieldScalings] ||
      ! MatchQ[modelData["Fields"], {(___?(RecordQ["Field"]))}] ||
      Sort[Keys[fieldScalings]] =!= Sort[FirstArgument /@ modelData["Fields"]] ||
      ! resolveCalculationFieldModesAcceptedQ[fieldScalings, modeScalings] ||
      ! MatchQ[leadingPower, _Integer | _Rational] ||
      ! MatchQ[Lookup[powerCounting, "ZeroBins", <||>], _Association?(SubsetQ[Keys[modeScalings],
        Join[Keys[#], Values[#]]] &)],
    Return[Failure[
      "InvalidPowerCountingDefinition",
      <|
        "ModelID" -> modelID,
        "ModeScalings" -> modeScalings,
        "FieldScalings" -> fieldScalings,
        "LeadingPower" -> leadingPower
      |>
    ]]
  ];
  <|"ModelID" -> modelID, "Scaling" -> <|
      "LeadingPower" -> leadingPower,
      "Definition" -> powerCounting
    |>|>
];

resolvedCalculationData[
  (KeyValuePattern[{"CalculationID" -> _, "Request" -> data_Association}]?(RecordQ["Request"]))
] := data;

resolveCalculationContext[
  model : (KeyValuePattern[{"ModelID" -> modelID_, "Definition" -> modelData_Association}]?(RecordQ["Model"])),
  (KeyValuePattern[{"RequestID" -> requestID_, "Specification" -> requestData_Association}]?(RecordQ["CalculationRequest"]))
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
  specification = <|"CalculationID" -> {modelID, requestID}, "Request" -> Join[
      <|
        "ModelID" -> modelID,
        "RequestID" -> requestID,
        "PowerCounting" -> resolvedPowerCounting
      |>,
      requestContract,
      <|
        "PerturbativeOrder" -> perturbativeOrder
      |>
    ]|>;
  <|
    "SpecificationID" -> ObjectPart[specification, 1],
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
  (KeyValuePattern[{"RequestID" -> requestID_, "Specification" -> requestData_Association}]?(RecordQ["CalculationRequest"])), parameterID_
] := Module[{parameters, matches},
  parameters = resolveCalculationParameterList[requestID,
    Lookup[requestData, "Parameters", Missing["NotSpecified"]]];
  If[FailureQ[parameters], Return[parameters]];
  matches = Select[parameters, SameQ[ObjectPart[#, 1], parameterID] &];
  If[matches === {},
    Failure["CalculationParameterNotFound", <|
      "RequestID" -> requestID, "ParameterID" -> parameterID|>],
    FirstArgument[matches]
  ]
];

CalculationParameter[request_, parameterID_] := Failure[
  "InvalidCalculationParameterQuery", <|"Request" -> HoldForm[request], "ParameterID" -> parameterID|>
];
