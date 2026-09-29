(* Generic calculation-request resolution. Physics declares EFT Power counting
   and the model's perturbative Order/loop bookkeeping. The request declares
   the mathematical target, the scalar parameters/regulators needed to define
   it, and the ordered regulator expansion that truncates every value.
   EFTrix currently calculates Leading Power EFT contributions only; internal
   PerturbativeOrder is derived from LoopOrder. Power refers to the EFT
   expansion (for SCET, lambda); Order refers to perturbative/loop expansion. *)

ClearAll[
  resolveCalculationRequiredRequestKeys,
  resolveCalculationTargetStageQ,
  resolveCalculationAnalyticTargetKindQ,
  resolveCalculationAnalyticTargetRepresentationQ,
  resolveCalculationExplicitValueQ,
  resolveCalculationMissingKeys,
  resolveCalculationUnknownKeys,
  resolveCalculationNonNegativeIntegerQ,
  resolveCalculationEFTPowerQ,
  resolveCalculationParameterValidation,
  resolveCalculationParameterList,
  resolveCalculationRegulatorList,
  resolveCalculationRegulatorExpansion,
  resolveCalculationRenormalization,
  resolveCalculationAnalyticTarget,
  resolveCalculationParameterDeclarationConsistency,
  resolveCalculationRequestContract,
  resolveCalculationPerturbativeDefinition,
  resolveCalculationPerturbativeOrder,
  resolveCalculationModeScalingQ,
  resolveCalculationFieldModesAcceptedQ,
  resolveCalculationPowerCounting,
  resolvedPowerCountingData,
  resolvedCalculationData,
  resolveCalculationContext,
  CalculationParameter,
  ResolveCalculation
];

resolveCalculationRequiredRequestKeys[] := {
  "LoopOrder",
  "TargetStage",
  "Parameters",
  "Regulators",
  "RegulatorExpansion",
  "Renormalization",
  "AnalyticTarget"
};

resolveCalculationTargetStageQ[value_] :=
  MemberQ[{"Bare", "Subtracted", "Renormalized"}, value];

resolveCalculationAnalyticTargetKindQ[value_] :=
  MemberQ[{"MatrixElement"}, value];

resolveCalculationAnalyticTargetRepresentationQ[value_] :=
  MemberQ[
    {"MomentumSpace", "ImpactParameterSpace", "PositionSpace"},
    value
  ];

resolveCalculationExplicitValueQ[value_] := FreeQ[
  HoldComplete[value],
  _Missing | _Failure | $Failed | Indeterminate | _DirectedInfinity
];

resolveCalculationNonNegativeIntegerQ[value_] :=
  IntegerQ[value] && TrueQ[value >= 0];

resolveCalculationEFTPowerQ[value_] := NumberQ[value];

resolveCalculationMissingKeys[data_Association, required_List] := Select[
  required,
  ! KeyExistsQ[data, #] || MissingQ[data[#]] &
];

resolveCalculationUnknownKeys[data_Association] := Complement[
  Keys[data],
  resolveCalculationRequiredRequestKeys[]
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


(* The expansion list is ordered: the first entry is expanded first at fixed
   later variables. Each entry names a declared regulator and either expands
   in the regulator itself about zero or in a new variable v through an
   invertible affine relation regulator == a + b v, expanded about v = 0.
   The list may be empty; its length is the model's own business. *)
resolveCalculationRegulatorExpansion[requestID_, expansion_, regulators_List] := Module[
  {byID, entries, failure, variables},
  If[! ListQ[expansion],
    Return[Failure["CalculationRegulatorExpansionListRequired",
      <|"RequestID" -> requestID, "RegulatorExpansion" -> HoldForm[expansion]|>]]];
  byID = AssociationThread[First /@ regulators, regulators];
  entries = Map[Function[entry, Module[
    {regulator, id, symbol, variable, relation, rhs, order},
    If[! AssociationQ[entry] ||
        ! SubsetQ[{"Regulator", "Variable", "Relation", "Order"}, Keys[entry]] ||
        ! SubsetQ[Keys[entry], {"Regulator", "Order"}] ||
        KeyExistsQ[entry, "Variable"] =!= KeyExistsQ[entry, "Relation"],
      Return[Failure["InvalidRegulatorExpansionEntry",
        <|"RequestID" -> requestID, "Entry" -> HoldForm[entry]|>], Module]];
    regulator = resolveCalculationParameterValidation[requestID, "Regulator", entry["Regulator"]];
    If[FailureQ[regulator], Return[regulator, Module]];
    id = First[regulator];
    If[! KeyExistsQ[byID, id] || byID[id] =!= regulator,
      Return[Failure["UndeclaredExpansionRegulator",
        <|"RequestID" -> requestID, "RegulatorID" -> id|>], Module]];
    symbol = IRScalarParameterExpression[regulator][[1]];
    order = entry["Order"];
    If[! IntegerQ[order],
      Return[Failure["IntegerRegulatorExpansionOrderRequired",
        <|"RequestID" -> requestID, "RegulatorID" -> id, "Order" -> order|>], Module]];
    If[! KeyExistsQ[entry, "Variable"],
      Return[<|"RegulatorID" -> id, "Regulator" -> symbol, "Variable" -> symbol,
        "Substitution" -> (symbol -> symbol), "Order" -> order|>, Module]];
    variable = entry["Variable"];
    relation = entry["Relation"];
    If[! MatchQ[variable, IRScalar[_Symbol]] || variable[[1]] === symbol ||
        ! MatchQ[relation, Equal[symbol, _]],
      Return[Failure["InvalidRegulatorExpansionRelation",
        <|"RequestID" -> requestID, "RegulatorID" -> id,
          "Variable" -> HoldForm[variable], "Relation" -> HoldForm[relation]|>], Module]];
    variable = variable[[1]];
    rhs = relation[[2]];
    If[! PolynomialQ[rhs, variable] || Exponent[rhs, variable] =!= 1 ||
        ! NumericQ[Coefficient[rhs, variable, 0]] ||
        ! NumericQ[Coefficient[rhs, variable, 1]] || Coefficient[rhs, variable, 1] == 0,
      Return[Failure["AffineRegulatorExpansionRelationRequired",
        <|"RequestID" -> requestID, "RegulatorID" -> id, "Relation" -> HoldForm[relation]|>], Module]];
    <|"RegulatorID" -> id, "Regulator" -> symbol, "Variable" -> variable,
      "Substitution" -> (symbol -> rhs), "Order" -> order|>]], expansion];
  failure = SelectFirst[entries, FailureQ, None];
  If[FailureQ[failure], Return[failure]];
  variables = Lookup[entries, "Variable", {}];
  If[! DuplicateFreeQ[Lookup[entries, "RegulatorID", {}]] || ! DuplicateFreeQ[variables] ||
      IntersectingQ[Complement[variables, Lookup[entries, "Regulator", {}]],
        IRScalarParameterExpression[#][[1]] & /@ regulators],
    Return[Failure["IndependentRegulatorExpansionEntriesRequired",
      <|"RequestID" -> requestID, "Variables" -> variables|>]]];
  entries
];

resolveCalculationRenormalization[
  requestID_,
  "Renormalized",
  None
] := Failure[
  "RenormalizationSpecificationRequired",
  <|
    "RequestID" -> requestID,
    "MessageTemplate" ->
      "Calculation request `1` targets a renormalized result and must declare a renormalization Scheme and Scale.",
    "MessageParameters" -> {requestID}
  |>
];

resolveCalculationRenormalization[_, _, None] := None;

resolveCalculationRenormalization[
  requestID_,
  _,
  renormalization_Association
] := Module[
  {required, missing, unknown, scheme, scale, scaleDimension},
  required = {"Scheme", "Scale"};
  missing = resolveCalculationMissingKeys[renormalization, required];
  unknown = Complement[Keys[renormalization], required];
  If[missing =!= {},
    Return[Failure[
      "IncompleteRenormalizationSpecification",
      <|"RequestID" -> requestID, "MissingKeys" -> missing|>
    ]]
  ];
  If[unknown =!= {},
    Return[Failure[
      "UnknownRenormalizationSpecificationKeys",
      <|"RequestID" -> requestID, "Keys" -> unknown|>
    ]]
  ];
  scheme = renormalization["Scheme"];
  If[! StringQ[scheme] || StringLength[StringTrim[scheme]] == 0,
    Return[Failure[
      "RenormalizationSchemeRequired",
      <|"RequestID" -> requestID, "Scheme" -> scheme|>
    ]]
  ];
  scale = resolveCalculationParameterValidation[
    requestID,
    "RenormalizationScale",
    renormalization["Scale"]
  ];
  If[FailureQ[scale], Return[scale]];
  scaleDimension = scale[[2]]["MassDimension"];
  If[! SameQ[scaleDimension, 1],
    Return[Failure[
      "RenormalizationScaleMassDimensionMismatch",
      <|
        "RequestID" -> requestID,
        "Scale" -> scale,
        "MassDimension" -> scaleDimension,
        "ExpectedMassDimension" -> 1
      |>
    ]]
  ];
  <|"Scheme" -> scheme, "Scale" -> scale|>
];

resolveCalculationRenormalization[
  requestID_,
  _,
  renormalization_
] := Failure[
  "InvalidRenormalizationSpecification",
  <|
    "RequestID" -> requestID,
    "Renormalization" -> HoldForm[renormalization]
  |>
];

resolveCalculationAnalyticTarget[
  requestID_,
  target_Association
] := Module[{required, missing, unknown, kind, representation},
  required = {"Kind", "Representation"};
  missing = resolveCalculationMissingKeys[target, required];
  unknown = Complement[Keys[target], required];
  If[missing =!= {},
    Return[Failure[
      "IncompleteAnalyticTarget",
      <|"RequestID" -> requestID, "MissingKeys" -> missing|>
    ]]
  ];
  If[unknown =!= {},
    Return[Failure[
      "UnknownAnalyticTargetKeys",
      <|"RequestID" -> requestID, "Keys" -> unknown|>
    ]]
  ];
  kind = target["Kind"];
  representation = target["Representation"];
  If[! resolveCalculationAnalyticTargetKindQ[kind],
    Return[Failure[
      "UnsupportedAnalyticTargetKind",
      <|"RequestID" -> requestID, "Kind" -> kind|>
    ]]
  ];
  If[! resolveCalculationAnalyticTargetRepresentationQ[representation],
    Return[Failure[
      "UnsupportedAnalyticTargetRepresentation",
      <|
        "RequestID" -> requestID,
        "Representation" -> representation
      |>
    ]]
  ];
  <|"Kind" -> kind, "Representation" -> representation|>
];

resolveCalculationAnalyticTarget[requestID_, target_] := Failure[
  "InvalidAnalyticTarget",
  <|"RequestID" -> requestID, "AnalyticTarget" -> HoldForm[target]|>
];

resolveCalculationParameterDeclarationConsistency[
  requestID_,
  parameters_List,
  regulators_List,
  renormalization_
] := Module[{declarations, groups, conflicting},
  declarations = Join[
    parameters,
    regulators,
    If[AssociationQ[renormalization], {renormalization["Scale"]}, {}]
  ];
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
    targetStage,
    parameters,
    regulators,
    expansion,
    renormalization,
    analyticTarget,
    consistency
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
          "Calculation request `1` contains unsupported keys `2`.",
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
  targetStage = requestData["TargetStage"];
  If[! resolveCalculationTargetStageQ[targetStage],
    Return[Failure[
      "InvalidCalculationTargetStage",
      <|
        "RequestID" -> requestID,
        "TargetStage" -> targetStage,
        "SupportedStages" -> {"Bare", "Subtracted", "Renormalized"}
      |>
    ]]
  ];
  If[targetStage === "Bare" && requestData["Renormalization"] =!= None,
    Return[Failure["BareRequestWithoutRenormalizationRequired",
      <|"RequestID" -> requestID|>]]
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
  expansion = resolveCalculationRegulatorExpansion[
    requestID,
    requestData["RegulatorExpansion"],
    regulators
  ];
  If[FailureQ[expansion], Return[expansion]];
  renormalization = resolveCalculationRenormalization[
    requestID,
    targetStage,
    requestData["Renormalization"]
  ];
  If[FailureQ[renormalization], Return[renormalization]];
  analyticTarget = resolveCalculationAnalyticTarget[
    requestID,
    requestData["AnalyticTarget"]
  ];
  If[FailureQ[analyticTarget], Return[analyticTarget]];
  consistency = resolveCalculationParameterDeclarationConsistency[
    requestID,
    parameters,
    regulators,
    renormalization
  ];
  If[FailureQ[consistency], Return[consistency]];
  <|
    "LoopOrder" -> loopOrder,
    "TargetStage" -> targetStage,
    "Parameters" -> parameters,
    "Regulators" -> regulators,
    "RegulatorExpansion" -> expansion,
    "Renormalization" -> renormalization,
    "AnalyticTarget" -> analyticTarget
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
      ! MatchQ[leadingPower, _Integer | _Rational],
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

resolvedPowerCountingData[
  ResolvedPowerCounting[_, data_Association]
] := data;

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
        "PerturbativeOrder" -> perturbativeOrder,
        "PerturbativeOrderSource" -> <|
          "Kind" -> "DerivedFromLoopOrder",
          "PerLoop" -> perturbativeDefinition["PerLoop"]
        |>
      |>
    ]
  ];
  <|
    "ModelID" -> modelID, "SpecificationID" -> specification[[1]],
    "Specification" -> specification, "RequestContract" -> requestContract,
    "LoopOrder" -> loopOrder, "PerturbativeOrder" -> perturbativeOrder,
    "ResolvedPowerCounting" -> resolvedPowerCounting,
    "LeadingPower" -> resolvedPowerCounting[[2]]["LeadingPower"]
  |>
];

resolveCalculationContext[model_, request_] := Failure[
  "InvalidCalculationResolutionInput",
  <|
    "ModelHead" -> Head[Unevaluated[model]],
    "RequestHead" -> Head[Unevaluated[request]],
    "MessageTemplate" ->
      "ResolveCalculation expects a model declaration and a CalculationRequest object.",
    "MessageParameters" -> {}
  |>
];

(* Inspection view only: compilers consume the raw request through the same resolver. *)
ResolveCalculation[model_, request_] := Module[{context},
  context = resolveCalculationContext[model, request];
  If[FailureQ[context], context, context["Specification"]]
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
