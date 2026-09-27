(* Complete integral-task IR contracts.  These objects describe mathematics
   that is still to be integrated; they are not evaluation results and they do
   not identify an IBP master basis. *)

ClearAll[
  declaredIntegralFailure,
  declaredIntegralExplicitQ, declaredIntegralDomainQ,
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

(* Infinite bounds are endpoints, not divergent calculated values. *)
declaredIntegralDomainQ[domains_List] := AllTrue[domains,
  MatchQ[#,{_,_}] && AllTrue[#, #===Infinity || #===-Infinity || declaredIntegralExplicitQ[#]&]&];
declaredIntegralDomainQ[_] := False;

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
      ! declaredIntegralDomainQ[domains] ||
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
  "CalculationTarget",
  "ContributionIdentity",
  "RegionExpansion"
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
    regulatorDeclarations,
    scalarDeclarations,
    declarationFailure,
    regulatorExpressions,
    cut,
    momentumBases,
    virtualBasis,
    virtualVariables,
    cutBasis,
    cutVariables,
    outerVariables,
    transferMomenta,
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
        "SupportFactors",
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
      ! integralTaskExplicitQ[integration["Measure"]],
    Return[integralTaskFailure[
      "InvalidIntegralTaskMeasureSemantics",
      <|
        "Measure" -> integration["Measure"]
      |>
    ]]
  ];
  If[
      ! ListQ[integration["SupportFactors"]] ||
      ! integralTaskExplicitQ[integration["SupportFactors"]],
    Return[integralTaskFailure[
      "InvalidIntegralTaskSupportSemantics",
      <|
        "SupportFactors" -> integration["SupportFactors"]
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

  regulatorDeclarations = Lookup[parameters["Declarations"], "Regulators", None];
  If[! ListQ[regulatorDeclarations] ||
      ! AllTrue[regulatorDeclarations, MatchQ[#, _IRScalarParameter] &],
    Return[integralTaskFailure["IntegralTaskRegulatorDeclarationsRequired", <||>]]
  ];
  If[! AllTrue[regulatorDeclarations,
      Sort[DeleteCases[Keys[#[[2]]],"Presentation"]] ===
        Sort[{"Expression", "Domain", "Assumptions", "MassDimension"}] &],
    Return[integralTaskFailure["IntegralTaskRegulatorDefinitionFieldsRequired", <||>]]
  ];
  scalarDeclarations = Cases[parameters["Declarations"], p_IRScalarParameter :> p, Infinity];
  declarationFailure = SelectFirst[ValidateIRScalarParameter /@ scalarDeclarations, FailureQ, None];
  If[FailureQ[declarationFailure], Return[declarationFailure]];
  regulatorExpressions = IRScalarParameterExpression /@ regulatorDeclarations;
  If[! DuplicateFreeQ[First /@ regulatorDeclarations] ||
      ! DuplicateFreeQ[regulatorExpressions] ||
      ! AllTrue[regulatorExpressions, MatchQ[#, IRScalar[_Symbol]] && ! NumericQ[#[[1]]] &],
    Return[integralTaskFailure["IndependentIntegralTaskRegulatorsRequired", <||>]]
  ];

  cut = data["Cut"];
  If[
    ! integralTaskNestedKeysQ[
      cut,
      {"Particles", "MeasureData", "ConstraintReduction", "MomentumBases"}
    ] || ! ListQ[cut["Particles"]] || ! ListQ[cut["MeasureData"]] ||
      ! AssociationQ[cut["ConstraintReduction"]] ||
      ! ListQ[cut["ConstraintReduction"]["ResidualConstraints"]],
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

  (* Basis declarations and integration coordinates must agree even for an
     algebraically zero kernel. Zero numerators do not erase the source domain.
     This check prevents uncut vacuum graphs from becoming empty integrals. *)
  virtualBasis = Cases[Join[momentumBases["T"], momentumBases["AntiT"]],
    MomentumBasisElement[_, momentum_] :> momentum, {1}];
  virtualVariables = Lookup[Select[variables, #["Role"] === "Integration" &], "Variable", {}];
  cutBasis = Cases[momentumBases["Cut"],
    MomentumBasisElement[_, momentum_] :> momentum, {1}];
  cutVariables = Lookup[Select[variables, #["Role"] === "CutIntegration" &], "Variable", {}];
  outerVariables = Lookup[Select[variables, #["Role"] === "Outer" &], "Variable", {}];
  transferMomenta = Lookup[Lookup[cut, "Transfers", {}], "Momentum", {}];
  If[! DuplicateFreeQ[virtualBasis] || ! DuplicateFreeQ[virtualVariables] ||
      ! ContainsAll[Join[virtualVariables, Flatten[(#[[1]] &) /@ subintegrals, 1]], virtualBasis] ||
      ! ContainsAll[virtualBasis, virtualVariables] ||
      ! DuplicateFreeQ[cutBasis] || ! DuplicateFreeQ[cutVariables] ||
      ! ContainsAll[cutBasis, cutVariables] ||
      Intersection[virtualVariables, cutVariables] =!= {} ||
      ! ContainsAll[Join[cutBasis, transferMomenta], outerVariables] ||
      Intersection[outerVariables, cutVariables] =!= {},
    Return[integralTaskFailure["IntegralTaskVirtualDomainMismatch",
      <|"VirtualBasis" -> virtualBasis, "VirtualVariables" -> virtualVariables,
        "CutBasis" -> cutBasis, "CutVariables" -> cutVariables|>]]];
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
        "Binding",
        "Prescription"
      }
    ] ||
      integralTaskUnknownKeys[regulators,
        {"Factors", "Binding", "Prescription"}] =!= {} ||
      ! ListQ[regulators["Factors"]] ||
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
      {"SourceMomentumRouting", "MeasurementFactors"}
    ] || ! ListQ[transforms["MeasurementFactors"]] ||
      ! integralTaskExplicitQ[transforms],
    Return[integralTaskFailure[
      "InvalidIntegralTaskTransformData",
      <|"Transforms" -> transforms|>
    ]]
  ];

  calculationTarget = data["CalculationTarget"];
  If[
    ! integralTaskNestedKeysQ[
      calculationTarget,
      {"Stage", "AnalyticTarget", "Renormalization"}
    ] ||
      integralTaskUnknownKeys[calculationTarget,
        {"Stage", "AnalyticTarget", "Renormalization"}] =!= {} ||
      ! MemberQ[{"Bare", "Subtracted", "Renormalized"}, calculationTarget["Stage"]] ||
      ! integralTaskExplicitQ[calculationTarget],
    Return[integralTaskFailure[
      "InvalidIntegralTaskCalculationTarget",
      <|"CalculationTarget" -> calculationTarget|>
    ]]
  ];

  If[calculationTarget["Stage"] === "Bare" && calculationTarget["Renormalization"] =!= None,
    Return[integralTaskFailure["BareIntegralTaskWithoutRenormalizationRequired", <||>]]
  ];

  identity = data["ContributionIdentity"];
  If[
    ! integralTaskNestedKeysQ[
      identity,
      {
        "ProblemSignature",
        "CutGraphSignature",
        "ContributionMetadata"
      }
    ] || ! integralTaskExplicitQ[identity] ||
      ! contributionMetadataValidQ[identity["ContributionMetadata"]],
    Return[integralTaskFailure[
      "InvalidIntegralTaskContributionIdentity",
      <|"ContributionIdentity" -> identity|>
    ]]
  ];

  If[
    ! (data["RegionExpansion"] === None || AssociationQ[data["RegionExpansion"]]),
    Return[integralTaskFailure[
      "InvalidIntegralTaskRegionExpansion",
      <|"RegionExpansion" -> data["RegionExpansion"]|>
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
