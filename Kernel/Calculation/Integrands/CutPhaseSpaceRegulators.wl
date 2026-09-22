(* Materialize a single explicitly bound cut phase-space prescription.
   Physics supplies the registered kernel and binding; no model, field, source
   sector or graph label authorizes an additional regulator factor. *)

ClearAll[
  rapidityBindingData,
  rapidityContext,
  rapidityPhaseSpaceKernel,
  rapidityPhaseSpaceFactor,
  rapidityCutPhaseSpaceFactor,
  rapidityMaterializePhaseSpaceExpression,
  rapidityMaterializeCutMeasureData,
  rapidityMaterializedCutParticles,
  rapidityMaterializeCutPhaseSpaceIntegrand,
  ApplyCutPhaseSpaceRegulator
];

rapidityBindingData[
  RapidityRegulatorBinding[_, data_Association]
] := data;

rapidityContext[problemData_Association] := Module[
  {
    context,
    database,
    registeredPrescriptionIDs,
    binding,
    bindingData,
    required,
    missing,
    prescriptionID,
    prescription,
    prescriptionData,
    expectedKernel,
    kernel
  },
  context = Lookup[
    problemData,
    "RapidityRegulatorContext",
    Missing["NotSpecified"]
  ];
  database = Lookup[problemData, "RuleDatabase", Missing["NotSpecified"]];
  If[! AssociationQ[context],
    Return[Failure[
      "InvalidCompiledRapidityContext",
      <|"RapidityRegulatorContext" -> context|>
    ]]
  ];
  If[
    ! KeyExistsQ[context, "Binding"] ||
      ! KeyExistsQ[context, "BindingSource"],
    Return[Failure[
      "IncompleteCompiledRapidityContext",
      <|"RapidityRegulatorContext" -> context|>
    ]]
  ];
  registeredPrescriptionIDs = RapidityPrescriptionIDs[database];
  If[FailureQ[registeredPrescriptionIDs], Return[registeredPrescriptionIDs]];
  binding = context["Binding"];
  If[
    binding === None,
    Return[context]
  ];
  If[! MatchQ[binding, RapidityRegulatorBinding[_, _Association]],
    Return[Failure[
      "InvalidRapidityRegulatorBinding",
      <|"Binding" -> binding|>
    ]]
  ];
  required = {
    "PrescriptionID",
    "PhaseSpaceKernel"
  };
  missing = Select[
    required,
    ! KeyExistsQ[context, #] || MissingQ[context[#]] &
  ];
  If[missing =!= {},
    Return[Failure[
      "IncompleteCompiledRapidityContext",
      <|"MissingKeys" -> missing|>
    ]]
  ];
  bindingData = rapidityBindingData[binding];
  If[! FreeQ[Lookup[bindingData, {"PrescriptionID", "Scale", "Exponent"}],
      _Missing | _Failure | $Failed | Indeterminate | _DirectedInfinity],
    Return[Failure["InvalidRapidityRegulatorBindingValues", <|"Binding" -> binding|>]]
  ];
  prescriptionID = context["PrescriptionID"];
  If[
    ! MemberQ[registeredPrescriptionIDs, prescriptionID] ||
      ! SameQ[
        Lookup[bindingData, "PrescriptionID", Missing["NotSpecified"]],
        prescriptionID
      ],
    Return[Failure[
      "RapidityContextBindingMismatch",
      <|
        "Binding" -> binding,
        "PrescriptionID" -> prescriptionID
      |>
    ]]
  ];
  prescription = RapidityPrescriptionFor[database, prescriptionID];
  If[FailureQ[prescription], Return[prescription]];
  If[
    ! MatchQ[
      prescription,
      RapidityRegulatorPrescription[prescriptionID, _Association]
    ],
    Return[Failure[
      "RapidityContextPrescriptionMismatch",
      <|"PrescriptionID" -> prescriptionID|>
    ]]
  ];
  kernel = context["PhaseSpaceKernel"];
  (* A compiled head is editable, not a certificate. Check the relation once
     at this public boundary; each cut factor then uses the same bound kernel. *)
  prescriptionData = prescription[[2]];
  expectedKernel = Lookup[prescriptionData, "PhaseSpaceKernel", Missing["NotSpecified"]] /. {
    IRRapidityScale -> bindingData["Scale"],
    IRRapidityExponent -> bindingData["Exponent"]
  };
  If[! SameQ[kernel, expectedKernel],
    Return[Failure[
      "RapidityContextPrescriptionMismatch",
      <|"PrescriptionID" -> prescriptionID,
        "MessageTemplate" -> "The compiled rapidity kernel does not match the prescription and binding. Recompile the problem instead of editing derived fields.",
        "MessageParameters" -> {}|>
    ]]
  ];
  If[
    FreeQ[kernel, IRCutMomentum] ||
      ! FreeQ[kernel, IRRapidityScale | IRRapidityExponent |
        _Failure | _Missing | $Failed | Indeterminate | _DirectedInfinity],
    Return[Failure[
      "InvalidCompiledRapidityPhaseSpaceKernel",
      <|"PhaseSpaceKernel" -> kernel|>
    ]]
  ];

  Join[
    context,
    <|
      "Prescription" -> prescription
    |>
  ]
];

rapidityPhaseSpaceKernel[context_Association] :=
  context["PhaseSpaceKernel"];

rapidityPhaseSpaceFactor[context_Association, momentum_] := Module[
  {kernel},
  kernel = rapidityPhaseSpaceKernel[context];
  If[FailureQ[kernel], Return[kernel]];
  kernel /. IRCutMomentum -> momentum
];

rapidityCutPhaseSpaceFactor[
  context_Association,
  IRCutPhaseSpaceFactor[prescriptionID_, momentum_]
] := Module[{activePrescriptionID},
  activePrescriptionID = context["PrescriptionID"];
  If[! SameQ[prescriptionID, activePrescriptionID],
    Return[Failure[
      "RapidityCutPhaseSpacePrescriptionMismatch",
      <|
        "RequestedPrescriptionID" -> prescriptionID,
        "ActivePrescriptionID" -> activePrescriptionID,
        "Momentum" -> momentum
      |>
    ]]
  ];
  rapidityPhaseSpaceFactor[context, momentum]
];

rapidityMaterializePhaseSpaceExpression[
  expression_,
  materializationRules_List
] := Module[{result},
  result = expression /. materializationRules;
  If[
    ! FreeQ[result, _Failure | _IRCutPhaseSpaceFactor],
    Failure[
      "RapidityPhaseSpaceMaterializationFailed",
      <|"Expression" -> result|>
    ],
    result
  ]
];

rapidityMaterializeCutMeasureData[
  records_List,
  materializationRules_List
] := Module[{result, failure},
  result = Map[
    Function[record,
      Module[{measure},
        If[
          ! AssociationQ[record] ||
            ! KeyExistsQ[record, "Measure"],
          Return[Failure[
            "InvalidRapidityCutMeasureRecord",
            <|"Record" -> record|>
          ]]
        ];
        measure = rapidityMaterializePhaseSpaceExpression[
          record["Measure"],
          materializationRules
        ];
        If[FailureQ[measure], Return[measure]];
        Join[record, <|"Measure" -> measure|>]
      ]
    ],
    records
  ];
  failure = SelectFirst[result, FailureQ, None];
  If[FailureQ[failure], failure, result]
];

rapidityMaterializedCutParticles[particles_List] := Replace[
  particles,
  CutParticleIR[id_, particleData_Association] :>
    CutParticleIR[id, KeyDrop[particleData, "PhaseSpaceFactors"]],
  {1}
];


rapidityMaterializeCutPhaseSpaceIntegrand[
  BareIntegrandIR[integrandID_, data_Association],
  context_Association
] := Module[
  {
    declarations,
    binding,
    prescription,
    rapidityFactors,
    materializationRules,
    expression,
    integrationDomainExpression,
    cutMeasureData,
    cutParticles,
    materializedData
  },
  declarations = CutMeasurePhaseSpaceFactors[data["CutMeasureData"]];
  If[FailureQ[declarations], Return[declarations]];

  binding = context["Binding"];
  If[binding === None,
    If[declarations =!= {},
      Return[Failure[
        "RapidityBindingRequired",
        <|"CutPhaseSpaceFactors" -> declarations|>
      ]]
    ];
    materializedData = Join[
      KeyTake[
        data,
        Join[
          cutPhaseSpaceIntegrandInheritedKeys,
          cutPhaseSpaceIntegrandOptionalKeys
        ]
      ],
      <|
        "CutParticles" -> rapidityMaterializedCutParticles[data["CutParticles"]],
        "RapidityFactors" -> {},
        "RapidityRegulatorBinding" -> None,
        "RapidityRegulatorPrescription" -> None
      |>
    ];
    Return[CutPhaseSpaceIntegrandIR[integrandID, materializedData]]
  ];

  prescription = context["Prescription"];
  rapidityFactors = rapidityCutPhaseSpaceFactor[context, #] & /@ declarations;
  If[! FreeQ[rapidityFactors, _Failure],
    Return[Failure[
      "RapidityFactorResolutionFailed",
      <|"Factors" -> rapidityFactors|>
    ]]
  ];

  materializationRules = MapThread[
    Rule,
    {declarations, rapidityFactors}
  ];
  expression = rapidityMaterializePhaseSpaceExpression[
    data["Expression"],
    materializationRules
  ];
  If[FailureQ[expression], Return[expression]];
  integrationDomainExpression = rapidityMaterializePhaseSpaceExpression[
    data["IntegrationDomainExpression"],
    materializationRules
  ];
  If[FailureQ[integrationDomainExpression], Return[integrationDomainExpression]];
  cutMeasureData = rapidityMaterializeCutMeasureData[
    data["CutMeasureData"],
    materializationRules
  ];
  If[FailureQ[cutMeasureData], Return[cutMeasureData]];

  materializedData = Join[
    KeyTake[
      data,
      Join[
        cutPhaseSpaceIntegrandInheritedKeys,
        cutPhaseSpaceIntegrandOptionalKeys
      ]
    ],
    <|
      "Expression" -> expression,
      "IntegrationDomainExpression" -> integrationDomainExpression,
      "CutMeasureData" -> cutMeasureData,
      "CutParticles" -> rapidityMaterializedCutParticles[data["CutParticles"]],
      "RapidityFactors" -> rapidityFactors,
      "RapidityRegulatorBinding" -> binding,
      "RapidityRegulatorPrescription" -> prescription
    |>
  ];
  CutPhaseSpaceIntegrandIR[integrandID, materializedData]
];
ApplyCutPhaseSpaceRegulator[
  integrand : BareIntegrandIR[_, data_Association],
  CompiledMatrixElementProblem[problemID_,problemData_Association]
] := Module[{validation, context},
  validation = ValidateBareIntegrandIR[integrand];
  If[FailureQ[validation], Return[validation]];
  If[! SameQ[data["ProblemID"], problemID],
    Return[Failure[
      "RapidityIntegrandProblemMismatch",
      <|
        "IntegrandProblemID" -> data["ProblemID"],
        "CompiledProblemID" -> problemID
      |>
    ]]
  ];
  context = rapidityContext[problemData];
  If[
    FailureQ[context],
    context,
    rapidityMaterializeCutPhaseSpaceIntegrand[integrand, context]
  ]
];

ApplyCutPhaseSpaceRegulator[integrand_, problem_] := Failure[
  "InvalidRapidityApplicationInput",
  <|"IntegrandHead" -> Head[integrand], "ProblemHead" -> Head[problem],
    "ExpectedInput" -> "BareIntegrandIR and CompiledMatrixElementProblem"|>
];
