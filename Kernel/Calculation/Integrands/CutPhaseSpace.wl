(* Physical cut phase-space materialization followed by on-shell source aggregation. *)

(* Explicit regulator materialization *)
(* Materialize a single explicitly bound cut phase-space prescription.
   Physics supplies the registered kernel and binding; no model, field, source
   sector or graph label authorizes an additional regulator factor. *)

ClearAll[
  rapidityContext,
  rapidityPhaseSpaceFactor,
  rapidityMaterializedCutParticles,
  rapidityMaterializeCutPhaseSpaceIntegrand];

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
        cutPhaseSpaceIntegrandInheritedKeys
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
      cutPhaseSpaceIntegrandInheritedKeys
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

(* On-shell sources and aggregation *)
(* Calculation-side phase-space materialization.
   Generic coordinate, constraint and Jacobian mathematics lives in
   Mathematics/Kinematics/PhaseSpace.wl. *)

ClearAll[
  calculationPhaseSpaceAggregationContext,
  calculationPhaseSpaceAggregationMember,
  calculationPhaseSpaceAccumulateMember,
  calculationPhaseSpaceCloseAggregate,
  calculationPhaseSpaceCommonProvenance,
  calculationPhaseSpaceAggregateExpression,
  calculationPhaseSpaceProvenance,
  calculationPhaseSpaceSourceData,
  calculationSeparateCutPhaseSpace,
  calculationBuildOnShellPhaseSpaceIR];

(* CutPhaseSpaceIntegrandIR is the input to on-shell reduction. *)
calculationPhaseSpaceSourceData[
  CutPhaseSpaceIntegrandIR[_, data_Association]
] := Join[
  data,
  <|
    "Measure" -> bareIntegrandCutMeasure[data["CutMeasureData"]],
    "IntegrationVariables" ->
      phaseSpaceVariablesForMomenta[data["IntegrationMomenta"]]
  |>
];

(* R1 measurement separation: one covariant on-shell object per outer
   structure of the integrand; outer and transfer momenta stay covariant and
   no cut momentum is parameterized at this stage. *)
calculationSeparateCutPhaseSpace[
  CutPhaseSpaceIntegrandIR[integrandID_, data_Association]
] := Module[{sourceData, separated, failure},
  sourceData = calculationPhaseSpaceSourceData[
    CutPhaseSpaceIntegrandIR[integrandID, data]
  ];
  separated = phaseSpaceOuterMomentumData[sourceData];
  If[FailureQ[separated], Return[separated]];
  failure = SelectFirst[separated, FailureQ, None];
  If[FailureQ[failure], Return[failure]];
  Map[calculationBuildOnShellPhaseSpaceIR[
      If[Length[separated] === 1, integrandID,
        {integrandID, "OuterMomenta", phaseSpaceMomentumName /@ #["OuterMomenta"]}], #] &,
    separated]
];

(* Group source expressions only when their mathematical contexts agree. *)
calculationPhaseSpaceAggregationContext[data_Association] := <|
  "Fixed" -> KeyTake[data, {
    "Measure", "CutParticles", "CutMeasureData", "CutMomentumBasis",
    "TLoopMomentumBasis", "AntiTLoopMomentumBasis",
    "SourceMomentumMap", "IntegrationVariables",
    "SupportFactors", "ConstraintReduction",
    "MeasurementFactors", "RapidityFactors", "Dimension", "Parameters",
    "ContributionMetadata", "OuterMomenta"}]
|>;

(* Accumulation retains one exact fixed context per class of integrands
   sharing it. Members carry only mathematics and their identities.
   An accumulator is not an OnShellPhaseSpaceIR and cannot enter integration. *)
calculationPhaseSpaceAggregationMember[OnShellPhaseSpaceIR[id_, data_Association]] :=
  <|"ID"->id,"Expression"->data["Expression"],
    "Provenance"->data["Provenance"]|>;

calculationPhaseSpaceAccumulateMember[group_Association,index_Integer,member_Association] :=
 Module[{result=group, members=group["Members"],provenance=member["Provenance"]},
  AssociateTo[result,"Provenance"->If[members===<||>,
    KeyDrop[provenance,"RealizationKey"],
    calculationPhaseSpaceCommonProvenance[{group["Provenance"],KeyDrop[provenance,"RealizationKey"]}]]];
  AssociateTo[members,index->Join[KeyTake[member,{"ID","Expression"}],
    <|"RealizationKey"->provenance["RealizationKey"]|>]];
  AssociateTo[result,"Members"->members];result
];

(* The caller finalizes this state once every member of the class is present. *)
calculationPhaseSpaceCloseAggregate[group_Association] := Module[
  {members=Values[KeySort[group["Members"]]],ids,expression,data,provenance,combine},
  combine=Length[members]>1;
  ids=Lookup[members,"ID"];
  provenance=Join[group["Provenance"],<|"RealizationKey"->If[!combine,
    members[[1]]["RealizationKey"],{"Aggregate",Lookup[members,"RealizationKey"]}]|>];
  expression=If[!combine,members[[1]]["Expression"],
    calculationPhaseSpaceAggregateExpression[Lookup[members,"Expression"]]];
  If[FailureQ[expression],Return[expression]];
  data=Join[group["Fixed"],<|"Expression"->expression,"Provenance"->provenance|>];
  OnShellPhaseSpaceIR[If[!combine,First[ids],{"OnShellAggregate",ids}],data]
];

calculationPhaseSpaceCommonProvenance[records_List] := Module[
  {keys, commonKeys},
  keys = Apply[Intersection, Keys /@ records];
  commonKeys = Select[
    keys,
    Function[key, SameQ @@ Lookup[records, key]]
  ];
  AssociationThread[commonKeys, Lookup[First[records], commonKeys]]
];

calculationPhaseSpaceAggregateExpression[expressions_List] := Module[{sum, reduced},
  sum = canonicalizeIR[IRSum[expressions]];
  reduced = ReduceAlgebraIR[sum];
  If[
    FailureQ[reduced],
    Failure[
      "OnShellAggregationAlgebraReductionFailed",
      <|"Cause" -> reduced, "Expression" -> HoldForm[sum]|>
    ],
    reduced
  ]
];

calculationPhaseSpaceProvenance[data_Association] := KeyTake[
  data,
  {
    "CutGraphID",
    "RapidityRegulatorBinding",
    "RapidityRegulatorPrescription",
    "RealizationKey"
  }
];

calculationBuildOnShellPhaseSpaceIR[
  integrandID_,
  data_Association
] := Module[
  {reduction},
  reduction = data["OnShellPhaseSpaceReduction"];
  OnShellPhaseSpaceIR[
    integrandID,
    <|
      "Expression" -> data["Expression"],
      "Measure" -> data["Measure"],
      "CutParticles" -> data["CutParticles"],
      "CutMeasureData" -> data["CutMeasureData"],
      "CutMomentumBasis" -> data["CutMomentumBasis"],
      "TLoopMomentumBasis" -> data["TLoopMomentumBasis"],
      "AntiTLoopMomentumBasis" -> data["AntiTLoopMomentumBasis"],
      "SourceMomentumMap" -> data["SourceMomentumMap"],
      "IntegrationVariables" -> data["IntegrationVariables"],
      "SupportFactors" -> reduction["SupportFactors"],
      "ConstraintReduction" -> KeyDrop[reduction, "SupportFactors"],
      "MeasurementFactors" -> {data["MeasurementExpression"]},
      "RapidityFactors" -> DeleteCases[data["RapidityFactors"], IRScalar[1]],
      "Dimension" -> data["Dimension"],
      "Parameters" -> data["Parameters"],
      "ContributionMetadata" -> data["ContributionMetadata"],
      "Provenance" -> calculationPhaseSpaceProvenance[data],
      "OuterMomenta" -> data["OuterMomenta"]
    |>
  ]
];
