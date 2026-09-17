(* Materialize a complete, still-unevaluated integral task from the current
   phase-space representation and the compiled calculation request. *)

ClearAll[
  integralTaskCalculationFailure,
  integralTaskSourceRequiredKeys,
  integralTaskRequestContract,
  integralTaskParameterizedCoordinates,
  integralTaskBaseVariableRecord,
  integralTaskPhaseVariableRecord,
  integralTaskVariableRecords,
  integralTaskParameterRecord,
  integralTaskParameterRecords,
  integralTaskParameterData,
  integralTaskDeclaredSubintegrals,
  integralTaskExpansionTargets,
  integralTaskBuildData,
  BuildIntegralTaskIR
];

integralTaskCalculationFailure[tag_, data_Association] := Failure[tag, data];

integralTaskSourceRequiredKeys[] := {
  "Expression",
  "Measure",
  "CutParticles",
  "CutMeasureData",
  "CutMomentumBasis",
  "TLoopMomentumBasis",
  "AntiTLoopMomentumBasis",
  "PolePrescriptions",
  "SourceMomentumMap",
  "ProblemID",
  "IntegrationVariables",
  "PhaseSpaceVariables",
  "OnShellParameterization",
  "SupportFactors",
  "ConstraintReduction",
  "MeasurementFactors",
  "RapidityFactors",
  "Dimension",
  "Parameters",
  "ContributionMetadata",
  "Provenance",
  "Diagnostics"
};

integralTaskRequestContract[problemID_, problemData_Association] := Module[
  {model, specification, data, request, context},
  model = Lookup[problemData, "Model", Missing["NotSpecified"]];
  specification = Lookup[problemData, "CalculationSpecification", Missing["NotSpecified"]];
  If[MissingQ[model] || ! MatchQ[specification, ResolvedCalculationSpecification[_, _Association]],
    Return[integralTaskCalculationFailure["IntegralTaskCalculationSpecificationRequired",
      <|"ProblemID" -> problemID, "CalculationSpecification" -> HoldForm[specification]|>]]];
  data = specification[[2]];
  request = CalculationRequest[Lookup[data, "RequestID", Missing["NotSpecified"]],
    KeyTake[data, resolveCalculationRequiredRequestKeys[]]];
  (* This is a separate public IR boundary, not an internal compile pass.
     Reconstruct the inspection view from the same authoritative resolver. *)
  context = resolveCalculationContext[model, request];
  If[FailureQ[context], Return[context]];
  If[! SameQ[specification, context["Specification"]],
    Return[integralTaskCalculationFailure["IntegralTaskCalculationSpecificationMismatch",
      <|"ProblemID" -> problemID|>]]];
  context["RequestContract"]
];

integralTaskParameterizedCoordinates[data_Association] := DeleteDuplicates@Cases[
  Lookup[data, "OnShellParameterization", {}],
  parameterization_Association :> DeleteMissing[{
    Lookup[parameterization, "PlusVariable", Missing["NotSpecified"]],
    Lookup[parameterization, "TransverseVariable", Missing["NotSpecified"]]
  }],
  Infinity
] // Flatten;

integralTaskBaseVariableRecord[
  IRIntegrationVariable[variable_, dimension_, domain_]
] := <|
  "Variable" -> variable,
  "Dimension" -> dimension,
  "Domain" -> domain,
  "Role" -> "Integration"
|>;

integralTaskBaseVariableRecord[variable_] := integralTaskCalculationFailure[
  "InvalidIntegralTaskIntegrationVariable",
  <|"Variable" -> HoldForm[variable]|>
];

integralTaskPhaseVariableRecord[record_Association] := Module[
  {variable, dimension, domain, role},
  variable = Lookup[record, "Variable", Missing["NotSpecified"]];
  dimension = Lookup[record, "Dimension", Missing["NotSpecified"]];
  domain = Lookup[record, "Domain", Missing["NotSpecified"]];
  role = Lookup[record, "Role", Missing["NotSpecified"]];
  If[
    AnyTrue[{variable, dimension, domain, role}, MissingQ],
    integralTaskCalculationFailure[
      "IncompleteIntegralTaskPhaseVariable",
      <|"VariableRecord" -> record|>
    ],
    Join[
      <|
        "Variable" -> variable,
        "Dimension" -> dimension,
        "Domain" -> domain,
        "Role" -> role
      |>,
      KeyTake[record, {"SourceMomentum"}]
    ]
  ]
];

integralTaskPhaseVariableRecord[record_] := integralTaskCalculationFailure[
  "InvalidIntegralTaskPhaseVariable",
  <|"VariableRecord" -> HoldForm[record]|>
];

integralTaskVariableRecords[data_Association] := Module[
  {
    integrationVariables,
    parameterizedCoordinates,
    baseRecords,
    phaseRecords,
    failure,
    records,
    variables
  },
  integrationVariables = Lookup[
    data,
    "IntegrationVariables",
    Missing["NotSpecified"]
  ];
  If[! ListQ[integrationVariables],
    Return[integralTaskCalculationFailure[
      "IntegralTaskIntegrationVariablesRequired",
      <|"IntegrationVariables" -> integrationVariables|>
    ]]
  ];
  parameterizedCoordinates = integralTaskParameterizedCoordinates[data];
  baseRecords = integralTaskBaseVariableRecord /@ Select[
    integrationVariables,
    ! MemberQ[parameterizedCoordinates, #[[1]]] &
  ];
  phaseRecords = integralTaskPhaseVariableRecord /@ Lookup[
    data,
    "PhaseSpaceVariables",
    {}
  ];
  failure = SelectFirst[
    Join[baseRecords, phaseRecords],
    FailureQ,
    Missing["NotFound"]
  ];
  If[FailureQ[failure], Return[failure]];
  records = Join[baseRecords, phaseRecords];
  variables = Lookup[records, "Variable", {}];
  If[! DuplicateFreeQ[variables],
    Return[integralTaskCalculationFailure[
      "DuplicateIntegralTaskVariable",
      <|"Variables" -> variables, "Records" -> records|>
    ]]
  ];
  records
];

integralTaskParameterRecord[
  parameter : IRScalarParameter[id_, data_Association]
] := Module[{validated},
  validated = ValidateIRScalarParameter[parameter];
  If[
    FailureQ[validated],
    validated,
    <|
      "Kind" -> "Scalar",
      "ID" -> id,
      "Declaration" -> validated,
      "Domain" -> data["Domain"],
      "Assumptions" -> data["Assumptions"]
    |>
  ]
];

integralTaskParameterRecord[
  parameter : IRExternalVector[id_, _, data_Association]
] := Module[{validated},
  validated = ValidateIRExternalVector[parameter];
  If[
    FailureQ[validated],
    validated,
    <|
      "Kind" -> "ExternalVector",
      "ID" -> id,
      "Declaration" -> validated,
      "Domain" -> data["Domain"],
      "Assumptions" -> Lookup[data, "Assumptions", {}]
    |>
  ]
];

integralTaskParameterRecords[declarations_Association] := Module[
  {objects, records, failure, groups, conflicts},
  objects = Cases[
    declarations,
    parameter : (_IRScalarParameter | _IRExternalVector) :> parameter,
    Infinity
  ];
  records = integralTaskParameterRecord /@ objects;
  failure = SelectFirst[records, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure]];
  groups = GatherBy[records, {# ["Kind"], # ["ID"]} &];
  conflicts = Select[
    groups,
    Length[DeleteDuplicates[Lookup[#, "Declaration"]]] > 1 &
  ];
  If[conflicts =!= {},
    Return[integralTaskCalculationFailure[
      "ConflictingIntegralTaskParameterDeclarations",
      <|"Conflicts" -> conflicts|>
    ]]
  ];
  First /@ groups
];

integralTaskParameterData[
  data_Association,
  requestContract_Association
] := Module[
  {
    regulatorLimits,
    renormalization,
    declarations,
    records
  },
  regulatorLimits = requestContract["RegulatorLimits"];
  renormalization = requestContract["Renormalization"];
  declarations = <|
    "Request" -> requestContract["Parameters"],
    "Regulators" -> ((# ["Parameter"]) & /@ regulatorLimits),
    "RenormalizationScale" -> If[
      AssociationQ[renormalization],
      renormalization["Scale"],
      None
    ],
    "Source" -> Lookup[data, "Parameters", <||>]
  |>;
  records = integralTaskParameterRecords[declarations];
  If[FailureQ[records], Return[records]];
  <|
    "Declarations" -> declarations,
    "Domains" -> (KeyTake[#, {"Kind", "ID", "Domain"}] & /@ records),
    "Assumptions" -> (
      KeyTake[#, {"Kind", "ID", "Assumptions"}] & /@ records
    )
  |>
];

integralTaskDeclaredSubintegrals[expression_] := Module[
  {integrals, validation, failure},
  integrals = DeleteDuplicates@Cases[
    expression,
    integral_IRDeclaredIntegral :> integral,
    Infinity
  ];
  validation = ValidateIRDeclaredIntegral /@ integrals;
  failure = SelectFirst[validation, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], failure, integrals]
];

integralTaskExpansionTargets[
  data_Association,
  requestContract_Association
] := Join[
  Map[
    Function[limit,
      <|
        "Kind" -> "RegulatorLimit",
        "Name" -> limit["Name"],
        "Parameter" -> limit["Parameter"],
        "Limit" -> limit["Limit"],
        "ExpansionOrder" -> limit["ExpansionOrder"]
      |>
    ],
    requestContract["RegulatorLimits"]
  ],
  If[
    AssociationQ[Lookup[data, "RegionExpansion", None]],
    {<|
      "Kind" -> "RegionExpansion",
      "Region" -> data["RegionExpansion"]["Region"]
    |>},
    {}
  ]
];

integralTaskBuildData[
  onShellID_,
  data_Association,
  problemID_,
  requestContract_Association
] := Module[
  {
    variables,
    subintegrals,
    parameterData,
    provenance,
    poleData,
    constraintReduction,
    missingSourceKeys
  },
  missingSourceKeys = Select[
    integralTaskSourceRequiredKeys[],
    ! KeyExistsQ[data, #] &
  ];
  If[missingSourceKeys =!= {},
    Return[integralTaskCalculationFailure[
      "IncompleteIntegralTaskSource",
      <|"MissingKeys" -> missingSourceKeys|>
    ]]
  ];
  If[
    MemberQ[
      {"Rejected", "Failed", "Incomplete"},
      Lookup[data, "Status", "Normalized"]
    ],
    Return[integralTaskCalculationFailure[
      "InvalidIntegralTaskSourceStatus",
      <|"Status" -> Lookup[data, "Status", Missing["NotSpecified"]]|>
    ]]
  ];
  If[! SameQ[data["ProblemID"], problemID],
    Return[integralTaskCalculationFailure[
      "IntegralTaskProblemMismatch",
      <|
        "SourceProblemID" -> data["ProblemID"],
        "CompiledProblemID" -> problemID
      |>
    ]]
  ];
  If[
    ! integralTaskExplicitQ[data["Expression"]] ||
      ! integralTaskExplicitQ[data["Measure"]] ||
      ! ListQ[data["SupportFactors"]],
    Return[integralTaskCalculationFailure[
      "IntegralTaskSourceMathematicsIncomplete",
      <|
        "Expression" -> HoldForm[data["Expression"]],
        "Measure" -> HoldForm[data["Measure"]],
        "SupportFactors" -> data["SupportFactors"]
      |>
    ]]
  ];
  constraintReduction = data["ConstraintReduction"];
  If[
    ! AssociationQ[constraintReduction] ||
      MissingQ[Lookup[constraintReduction, "Status", Missing["NotSpecified"]]],
    Return[integralTaskCalculationFailure[
      "IntegralTaskConstraintSemanticsRequired",
      <|"ConstraintReduction" -> constraintReduction|>
    ]]
  ];
  variables = integralTaskVariableRecords[data];
  If[FailureQ[variables], Return[variables]];
  subintegrals = integralTaskDeclaredSubintegrals[data["Expression"]];
  If[FailureQ[subintegrals], Return[subintegrals]];
  parameterData = integralTaskParameterData[data, requestContract];
  If[FailureQ[parameterData], Return[parameterData]];
  provenance = data["Provenance"];
  If[! AssociationQ[provenance],
    Return[integralTaskCalculationFailure[
      "IntegralTaskProvenanceRequired",
      <|"Provenance" -> provenance|>
    ]]
  ];
  poleData = data["PolePrescriptions"];
  If[
    ! AssociationQ[poleData] ||
      ! And @@ (KeyExistsQ[poleData, #] & /@ {"All", "T", "AntiT"}),
    Return[integralTaskCalculationFailure[
      "IntegralTaskPoleSemanticsRequired",
      <|"PolePrescriptions" -> poleData|>
    ]]
  ];
  <|
    "Expression" -> data["Expression"],
    "Integration" -> <|
      "Variables" -> variables,
      "Measure" -> data["Measure"],
      "MeasureApplication" -> "IncludedInExpression",
      "SupportFactors" -> data["SupportFactors"],
      "SupportApplication" -> "IncludedInExpression",
      "DeclaredSubintegrals" -> subintegrals,
      "OnShellParameterization" -> data["OnShellParameterization"],
      "Dimension" -> data["Dimension"]
    |>,
    "Parameters" -> parameterData,
    "Cut" -> <|
      "Particles" -> data["CutParticles"],
      "MeasureData" -> data["CutMeasureData"],
      "ConstraintReduction" -> constraintReduction,
      "MomentumBases" -> <|
        "Cut" -> data["CutMomentumBasis"],
        "T" -> data["TLoopMomentumBasis"],
        "AntiT" -> data["AntiTLoopMomentumBasis"]
      |>
    |>,
    "Poles" -> poleData,
    "Regulators" -> <|
      "Factors" -> data["RapidityFactors"],
      "FactorApplication" -> "IncludedInExpression",
      "Binding" -> Lookup[
        provenance,
        "RapidityRegulatorBinding",
        None
      ],
      "Prescription" -> Lookup[
        provenance,
        "RapidityRegulatorPrescription",
        None
      ],
      "RequestedLimits" -> requestContract["RegulatorLimits"]
    |>,
    "Transforms" -> <|
      "SourceMomentumRouting" -> data["SourceMomentumMap"],
      "MeasurementFactors" -> data["MeasurementFactors"],
      "WeightApplication" -> "IncludedInExpression"
    |>,
    "ExpansionTargets" -> integralTaskExpansionTargets[
      data,
      requestContract
    ],
    "CalculationTarget" -> <|
      "Stage" -> requestContract["TargetStage"],
      "AnalyticTarget" -> requestContract["AnalyticTarget"],
      "Renormalization" -> requestContract["Renormalization"]
    |>,
    "ContributionIdentity" -> <|
      "OnShellPhaseSpaceID" -> onShellID,
      "ProblemID" -> problemID,
      "ContributionMetadata" -> data["ContributionMetadata"],
      "RealizationKey" -> Lookup[
        provenance,
        "RealizationKey",
        Missing["NotSpecified"]
      ]
    |>,
    "RegionExpansion" -> Lookup[data, "RegionExpansion", None],
    "Provenance" -> provenance,
    "Diagnostics" -> data["Diagnostics"]
  |>
];

BuildIntegralTaskIR[
  sources : {OnShellPhaseSpaceIR[_, _Association] ...},
  problem : CompiledSCETProblem[_, _Association]
] := Module[{aggregated, tasks, failure},
  aggregated = calculationPhaseSpaceAggregateCompatible[sources];
  If[FailureQ[aggregated], Return[aggregated]];
  tasks = BuildIntegralTaskIR[#, problem] & /@ aggregated;
  failure = SelectFirst[tasks, FailureQ, Missing["NotFound"]];
  If[
    FailureQ[failure],
    integralTaskCalculationFailure[
      "IntegralTaskListConstructionFailed",
      <|"Cause" -> failure, "AggregatedSources" -> aggregated|>
    ],
    tasks
  ]
];

BuildIntegralTaskIR[
  source : OnShellPhaseSpaceIR[onShellID_, data_Association],
  CompiledSCETProblem[problemID_, problemData_Association]
] := Module[{requestContract, taskData, task, validation},
  requestContract = integralTaskRequestContract[problemID, problemData];
  If[FailureQ[requestContract], Return[requestContract]];
  If[! AssociationQ[requestContract],
    Return[integralTaskCalculationFailure[
      "IntegralTaskRequestContractRequired",
      <|"RequestContract" -> requestContract|>
    ]]
  ];
  taskData = integralTaskBuildData[
    onShellID,
    data,
    problemID,
    requestContract
  ];
  If[FailureQ[taskData], Return[taskData]];
  task = IntegralTaskIR[
    {problemID, onShellID},
    taskData
  ];
  validation = ValidateIntegralTaskIR[task];
  If[
    FailureQ[validation],
    integralTaskCalculationFailure[
      "IntegralTaskValidationFailed",
      <|"Source" -> source, "Cause" -> validation|>
    ],
    task
  ]
];

BuildIntegralTaskIR[source_, problem_] := integralTaskCalculationFailure[
  "InvalidIntegralTaskBuildInput",
  <|
    "Source" -> HoldForm[source],
    "Problem" -> HoldForm[problem]
  |>
];
