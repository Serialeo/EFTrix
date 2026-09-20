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
  rapiditySourceAttachmentRegulatorFactors,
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
    Return[Join[
      context,
      <|"RegisteredPrescriptionIDs" -> registeredPrescriptionIDs|>
    ]]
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
      "RegisteredPrescriptionIDs" -> registeredPrescriptionIDs,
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

rapiditySourceAttachmentRegulatorFactors[
  attachments_List,
  prescriptionIDs_List
] := Cases[
  attachments,
  factor : IRCutAttachmentFactor[prescriptionID_, _] /;
      MemberQ[prescriptionIDs, prescriptionID] :> factor
];

ApplyCutPhaseSpaceRegulator[
  integrand : BareIntegrandIR[integrandID_, data_Association],
  CompiledSCETProblem[problemID_, problemData_Association]
] := Module[
  {
    validation,
    declarations,
    sourceAttachments,
    registeredPrescriptionIDs,
    forbiddenSourceFactors,
    context,
    rapidityFactors,
    materializationRules,
    expression,
    cutMeasureData,
    updates,
    result
  },
  validation = ValidateBareIntegrandIR[integrand];
  If[FailureQ[validation], Return[validation]];
  If[AnyTrue[{"RapidityFactors", "RapidityRegulatorBinding", "RapidityRegulatorPrescription"},
      KeyExistsQ[data, #] &],
    Return[Failure[
      "RapidityRegulatorAlreadyApplied",
      <|"IntegrandID" -> integrandID,
        "MessageTemplate" -> "Rapidity factors have already been materialized. Apply the prescription to the original bare integrand, not to an already regulated result.",
        "MessageParameters" -> {}|>
    ]]
  ];
  If[
    ! SameQ[Lookup[data, "ProblemID", Missing["NotSpecified"]], problemID],
    Return[Failure[
      "RapidityIntegrandProblemMismatch",
      <|
        "IntegrandProblemID" -> Lookup[
          data,
          "ProblemID",
          Missing["NotSpecified"]
        ],
        "CompiledProblemID" -> problemID,
        "MessageTemplate" ->
          "The bare integrand belongs to a different compiled problem. Apply the rapidity regulator with the CompiledSCETProblem that produced this integrand.",
        "MessageParameters" -> {}
      |>
    ]]
  ];
  context = rapidityContext[problemData];
  If[FailureQ[context], Return[context]];
  registeredPrescriptionIDs = context["RegisteredPrescriptionIDs"];
  declarations = CutMeasurePhaseSpaceFactors[
    data["CutMeasureData"]
  ];
  If[FailureQ[declarations], Return[declarations]];
  sourceAttachments = Lookup[
    data,
    "CutAttachmentFactors",
    Missing["NotSpecified"]
  ];
  forbiddenSourceFactors = rapiditySourceAttachmentRegulatorFactors[
    sourceAttachments,
    registeredPrescriptionIDs
  ];
  If[forbiddenSourceFactors =!= {},
    Return[Failure[
      "RapiditySourceAttachmentAuthorityForbidden",
      <|
        "RegisteredPrescriptionIDs" -> registeredPrescriptionIDs,
        "CutAttachmentFactors" -> forbiddenSourceFactors
      |>
    ]]
  ];
  If[context["Binding"] === None,
    If[declarations =!= {},
      Return[Failure[
        "RapidityBindingRequired",
        <|
          "CutPhaseSpaceFactors" -> declarations,
          "MessageTemplate" ->
            "This integrand contains rapidity-regulator declarations, but the compiled problem has no active rapidity binding.",
          "MessageParameters" -> {}
        |>
      ]]
    ];
    result = BareIntegrandIR[
      integrandID,
      Join[
        data,
        <|"RapidityFactors" -> {}|>
      ]
    ];
    Return[result]
  ];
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
  cutMeasureData = rapidityMaterializeCutMeasureData[
    data["CutMeasureData"],
    materializationRules
  ];
  If[FailureQ[cutMeasureData], Return[cutMeasureData]];
  updates = <|
    "Expression" -> expression,
    "CutMeasureData" -> cutMeasureData,
    "RapidityFactors" -> rapidityFactors,
    "RapidityRegulatorBinding" -> context["Binding"],
    "RapidityRegulatorBindingSource" -> context["BindingSource"],
    "RapidityRegulatorPrescription" -> context["Prescription"]
  |>;
  result = BareIntegrandIR[integrandID, Join[data, updates]];
  validation = ValidateBareIntegrandIR[result];
  If[FailureQ[validation], validation, result]
];

ApplyCutPhaseSpaceRegulator[integrand_, problem_] := Failure[
  "InvalidRapidityApplicationInput",
  <|"IntegrandHead" -> Head[integrand], "ProblemHead" -> Head[problem],
    "MessageTemplate" -> "ApplyCutPhaseSpaceRegulator expects a bare integrand and its compiled problem.",
    "MessageParameters" -> {}|>
];
