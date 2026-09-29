(* Materialize a single explicitly bound cut phase-space prescription.
   Physics supplies the registered kernel and binding; no model, field, source
   sector or graph label authorizes an additional regulator factor. *)

ClearAll[
  rapidityContext,
  rapidityPhaseSpaceFactor,
  rapidityMaterializedCutParticles,
  rapidityMaterializeCutPhaseSpaceIntegrand,
  ApplyCutPhaseSpaceRegulator
];

(* The compiled rapidity context carries the bound kernel. The registered
   prescription is attached for the materialized integrand. *)
rapidityContext[problemData_Association] := Module[{context},
  context = problemData["RapidityRegulatorContext"];
  If[context["Binding"] === None, Return[context]];
  Join[context, <|"Prescription" ->
    RapidityPrescriptionFor[problemData["RuleDatabase"], context["PrescriptionID"]]|>]
];

rapidityPhaseSpaceFactor[context_Association, IRCutPhaseSpaceFactor[_, momentum_]] :=
  context["PhaseSpaceKernel"] /. IRCutMomentum -> momentum;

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
  rapidityFactors = rapidityPhaseSpaceFactor[context, #] & /@ declarations;
  materializationRules = MapThread[
    Rule,
    {declarations, rapidityFactors}
  ];
  expression = data["Expression"] /. materializationRules;
  integrationDomainExpression = data["IntegrationDomainExpression"] /. materializationRules;
  cutMeasureData = MapAt[# /. materializationRules &, data["CutMeasureData"], {All, "Measure"}];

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
] := rapidityMaterializeCutPhaseSpaceIntegrand[integrand, rapidityContext[problemData]];

ApplyCutPhaseSpaceRegulator[integrand_, problem_] := Failure[
  "InvalidRapidityApplicationInput",
  <|"IntegrandHead" -> Head[integrand], "ProblemHead" -> Head[problem],
    "ExpectedInput" -> "BareIntegrandIR and CompiledMatrixElementProblem"|>
];
