(* Complete integral-task IR contracts.  These objects describe mathematics
   that is still to be integrated; they are not evaluation results and they do
   not identify an IBP master basis. *)

ClearAll[
  declaredIntegralFailure,
  declaredIntegralExplicitQ,
  declaredIntegralValidation,
  ValidateIRDeclaredIntegral,
  integralTaskRequiredKeys,
  integralTaskFailure,
  integralTaskExplicitQ,
  integralTaskMissingKeys,
  integralTaskUnknownKeys,
  integralTaskVariableRecordQ,
  integralTaskNestedKeysQ,
  integralTaskPoleListQ,
  integralTaskValidation,
  ValidateIntegralTaskIR
];

declaredIntegralFailure[tag_, data_Association] := Failure[tag, data];

declaredIntegralExplicitQ[value_] := FreeQ[
  HoldComplete[value],
  _Missing | _Failure | $Failed | Indeterminate | _DirectedInfinity
];

declaredIntegralValidation[
  variables_List,
  domains_List,
  integrand_,
  properties_Association
] := Module[{missing, dimensions, measure},
  If[
    Length[variables] =!= Length[domains] || ! DuplicateFreeQ[variables],
    Return[declaredIntegralFailure[
      "InvalidDeclaredIntegralVariables",
      <|"Variables" -> variables, "Domains" -> domains|>
    ]]
  ];
  If[
    ! declaredIntegralExplicitQ[variables] ||
      ! declaredIntegralExplicitQ[domains] ||
      ! declaredIntegralExplicitQ[integrand],
    Return[declaredIntegralFailure[
      "IncompleteDeclaredIntegral",
      <|
        "Variables" -> variables,
        "Domains" -> domains,
        "Integrand" -> HoldForm[integrand]
      |>
    ]]
  ];
  missing = Select[
    {"VariableDimensions", "Measure"},
    ! KeyExistsQ[properties, #] &
  ];
  If[missing =!= {},
    Return[declaredIntegralFailure[
      "IncompleteDeclaredIntegralProperties",
      <|"MissingKeys" -> missing, "Properties" -> properties|>
    ]]
  ];
  dimensions = properties["VariableDimensions"];
  measure = properties["Measure"];
  If[
    ! ListQ[dimensions] || Length[dimensions] =!= Length[variables] ||
      ! declaredIntegralExplicitQ[dimensions],
    Return[declaredIntegralFailure[
      "InvalidDeclaredIntegralDimensions",
      <|
        "Variables" -> variables,
        "VariableDimensions" -> dimensions
      |>
    ]]
  ];
  If[! declaredIntegralExplicitQ[measure],
    Return[declaredIntegralFailure[
      "InvalidDeclaredIntegralMeasure",
      <|"Measure" -> measure|>
    ]]
  ];
  True
];

declaredIntegralValidation[variables_, domains_, integrand_, properties_] :=
  declaredIntegralFailure[
    "InvalidDeclaredIntegral",
    <|
      "Variables" -> HoldForm[variables],
      "Domains" -> HoldForm[domains],
      "Integrand" -> HoldForm[integrand],
      "Properties" -> HoldForm[properties]
    |>
  ];

ValidateIRDeclaredIntegral[
  integral : IRDeclaredIntegral[
    variables_List,
    domains_List,
    integrand_,
    properties_Association
  ]
] := Module[{validation},
  validation = declaredIntegralValidation[
    variables,
    domains,
    integrand,
    properties
  ];
  If[FailureQ[validation], validation, integral]
];

ValidateIRDeclaredIntegral[integral_] := declaredIntegralFailure[
  "InvalidDeclaredIntegral",
  <|"Integral" -> HoldForm[integral]|>
];

integralTaskRequiredKeys = {
  "Expression",
  "Integration",
  "Parameters",
  "Cut",
  "Poles",
  "Regulators",
  "Transforms",
  "ExpansionTargets",
  "CalculationTarget",
  "ContributionIdentity",
  "RegionExpansion",
  "Provenance",
  "Diagnostics"
};

integralTaskFailure[tag_, data_Association] := Failure[tag, data];

integralTaskExplicitQ[value_] := FreeQ[
  HoldComplete[value],
  _Missing | _Failure | $Failed | Indeterminate | _DirectedInfinity
];

integralTaskMissingKeys[data_Association, keys_List] := Select[
  keys,
  ! KeyExistsQ[data, #] &
];

integralTaskUnknownKeys[data_Association, keys_List] := Complement[
  Keys[data],
  keys
];

integralTaskVariableRecordQ[record_Association] :=
  integralTaskMissingKeys[
    record,
    {"Variable", "Dimension", "Domain", "Role"}
  ] === {} && integralTaskExplicitQ[record];

integralTaskVariableRecordQ[_] := False;

integralTaskNestedKeysQ[data_, required_List] :=
  AssociationQ[data] && integralTaskMissingKeys[data, required] === {};

integralTaskPoleListQ[value_] :=
  ListQ[value] && AllTrue[value, MatchQ[#, _IRPolePrescription] &];

integralTaskValidation[data_Association] := Module[
  {
    missing,
    unknown,
    integration,
    variables,
    subintegrals,
    subintegralFailure,
    parameters,
    cut,
    momentumBases,
    poles,
    regulators,
    transforms,
    calculationTarget,
    identity
  },
  missing = integralTaskMissingKeys[data, integralTaskRequiredKeys];
  If[missing =!= {},
    Return[integralTaskFailure[
      "IncompleteIntegralTaskIR",
      <|"MissingKeys" -> missing|>
    ]]
  ];
  unknown = integralTaskUnknownKeys[data, integralTaskRequiredKeys];
  If[unknown =!= {},
    Return[integralTaskFailure[
      "UnknownIntegralTaskIRFields",
      <|"Fields" -> unknown|>
    ]]
  ];
  If[! integralTaskExplicitQ[data["Expression"]],
    Return[integralTaskFailure[
      "InvalidIntegralTaskExpression",
      <|"Expression" -> HoldForm[data["Expression"]]|>
    ]]
  ];

  integration = data["Integration"];
  If[
    ! integralTaskNestedKeysQ[
      integration,
      {
        "Variables",
        "Measure",
        "MeasureApplication",
        "SupportFactors",
        "SupportApplication",
        "DeclaredSubintegrals",
        "Dimension"
      }
    ],
    Return[integralTaskFailure[
      "IncompleteIntegralTaskIntegrationData",
      <|"Integration" -> integration|>
    ]]
  ];
  variables = integration["Variables"];
  If[
    ! ListQ[variables] || ! AllTrue[variables, integralTaskVariableRecordQ] ||
      ! DuplicateFreeQ[Lookup[variables, "Variable", {}]],
    Return[integralTaskFailure[
      "InvalidIntegralTaskVariables",
      <|"Variables" -> variables|>
    ]]
  ];
  If[
    ! integralTaskExplicitQ[integration["Measure"]] ||
      ! SameQ[integration["MeasureApplication"], "IncludedInExpression"],
    Return[integralTaskFailure[
      "InvalidIntegralTaskMeasureSemantics",
      <|
        "Measure" -> integration["Measure"],
        "MeasureApplication" -> integration["MeasureApplication"]
      |>
    ]]
  ];
  If[
    ! ListQ[integration["SupportFactors"]] ||
      ! integralTaskExplicitQ[integration["SupportFactors"]] ||
      ! SameQ[integration["SupportApplication"], "IncludedInExpression"],
    Return[integralTaskFailure[
      "InvalidIntegralTaskSupportSemantics",
      <|
        "SupportFactors" -> integration["SupportFactors"],
        "SupportApplication" -> integration["SupportApplication"]
      |>
    ]]
  ];
  If[! integralTaskExplicitQ[integration["Dimension"]],
    Return[integralTaskFailure[
      "IntegralTaskDimensionRequired",
      <|"Dimension" -> integration["Dimension"]|>
    ]]
  ];
  subintegrals = integration["DeclaredSubintegrals"];
  If[! ListQ[subintegrals],
    Return[integralTaskFailure[
      "InvalidIntegralTaskDeclaredSubintegrals",
      <|"DeclaredSubintegrals" -> subintegrals|>
    ]]
  ];
  subintegralFailure = SelectFirst[
    ValidateIRDeclaredIntegral /@ subintegrals,
    FailureQ,
    Missing["NotFound"]
  ];
  If[FailureQ[subintegralFailure], Return[subintegralFailure]];

  parameters = data["Parameters"];
  If[
    ! integralTaskNestedKeysQ[
      parameters,
      {"Declarations", "Domains", "Assumptions"}
    ] ||
      ! AssociationQ[parameters["Declarations"]] ||
      ! ListQ[parameters["Domains"]] ||
      ! ListQ[parameters["Assumptions"]] ||
      ! integralTaskExplicitQ[parameters],
    Return[integralTaskFailure[
      "InvalidIntegralTaskParameters",
      <|"Parameters" -> parameters|>
    ]]
  ];

  cut = data["Cut"];
  If[
    ! integralTaskNestedKeysQ[
      cut,
      {"Particles", "MeasureData", "ConstraintReduction", "MomentumBases"}
    ] || ! ListQ[cut["Particles"]] || ! ListQ[cut["MeasureData"]],
    Return[integralTaskFailure[
      "InvalidIntegralTaskCutData",
      <|"Cut" -> cut|>
    ]]
  ];
  momentumBases = cut["MomentumBases"];
  If[
    ! integralTaskNestedKeysQ[
      momentumBases,
      {"Cut", "T", "AntiT"}
    ] || ! AllTrue[Values[momentumBases], ListQ],
    Return[integralTaskFailure[
      "InvalidIntegralTaskMomentumBases",
      <|"MomentumBases" -> momentumBases|>
    ]]
  ];

  poles = data["Poles"];
  If[
    ! integralTaskNestedKeysQ[poles, {"All", "T", "AntiT"}] ||
      ! AllTrue[Values[KeyTake[poles, {"All", "T", "AntiT"}]], integralTaskPoleListQ],
    Return[integralTaskFailure[
      "InvalidIntegralTaskPoleData",
      <|"Poles" -> poles|>
    ]]
  ];

  regulators = data["Regulators"];
  If[
    ! integralTaskNestedKeysQ[
      regulators,
      {
        "Factors",
        "FactorApplication",
        "Binding",
        "Prescription",
        "RequestedLimits"
      }
    ] ||
      ! ListQ[regulators["Factors"]] ||
      ! ListQ[regulators["RequestedLimits"]] ||
      ! SameQ[regulators["FactorApplication"], "IncludedInExpression"] ||
      ! integralTaskExplicitQ[regulators],
    Return[integralTaskFailure[
      "InvalidIntegralTaskRegulatorData",
      <|"Regulators" -> regulators|>
    ]]
  ];

  transforms = data["Transforms"];
  If[
    ! integralTaskNestedKeysQ[
      transforms,
      {"SourceMomentumRouting", "MeasurementFactors", "WeightApplication"}
    ] || ! ListQ[transforms["MeasurementFactors"]] ||
      ! SameQ[transforms["WeightApplication"], "IncludedInExpression"] ||
      ! integralTaskExplicitQ[transforms],
    Return[integralTaskFailure[
      "InvalidIntegralTaskTransformData",
      <|"Transforms" -> transforms|>
    ]]
  ];

  If[
    ! ListQ[data["ExpansionTargets"]] ||
      ! integralTaskExplicitQ[data["ExpansionTargets"]],
    Return[integralTaskFailure[
      "InvalidIntegralTaskExpansionTargets",
      <|"ExpansionTargets" -> data["ExpansionTargets"]|>
    ]]
  ];

  calculationTarget = data["CalculationTarget"];
  If[
    ! integralTaskNestedKeysQ[
      calculationTarget,
      {"Stage", "AnalyticTarget", "Renormalization"}
    ] || ! integralTaskExplicitQ[calculationTarget],
    Return[integralTaskFailure[
      "InvalidIntegralTaskCalculationTarget",
      <|"CalculationTarget" -> calculationTarget|>
    ]]
  ];

  identity = data["ContributionIdentity"];
  If[
    ! integralTaskNestedKeysQ[
      identity,
      {
        "OnShellPhaseSpaceID",
        "ProblemID",
        "ContributionMetadata",
        "RealizationKey"
      }
    ] || ! integralTaskExplicitQ[identity] ||
      ! contributionMetadataValidQ[identity["ContributionMetadata"]],
    Return[integralTaskFailure[
      "InvalidIntegralTaskContributionIdentity",
      <|"ContributionIdentity" -> identity|>
    ]]
  ];

  If[
    ! (data["RegionExpansion"] === None || AssociationQ[data["RegionExpansion"]]) ||
      ! AssociationQ[data["Provenance"]] ||
      ! ListQ[data["Diagnostics"]],
    Return[integralTaskFailure[
      "InvalidIntegralTaskProvenance",
      <|
        "RegionExpansion" -> data["RegionExpansion"],
        "Provenance" -> data["Provenance"],
        "Diagnostics" -> data["Diagnostics"]
      |>
    ]]
  ];
  True
];

integralTaskValidation[data_] := integralTaskFailure[
  "InvalidIntegralTaskIRData",
  <|"Data" -> HoldForm[data]|>
];

ValidateIntegralTaskIR[
  task : IntegralTaskIR[id_, data_Association]
] := Module[{validation},
  If[! integralTaskExplicitQ[id],
    Return[integralTaskFailure[
      "InvalidIntegralTaskID",
      <|"ID" -> HoldForm[id]|>
    ]]
  ];
  validation = integralTaskValidation[data];
  If[FailureQ[validation], validation, task]
];

ValidateIntegralTaskIR[task_] := integralTaskFailure[
  "InvalidIntegralTaskIR",
  <|"Task" -> HoldForm[task]|>
];
