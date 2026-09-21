ClearAll[
  cutStateConstraintMode,
  cutStateConstraintSelection,
  cutStateConstraintProjection,
  cutStateConstraintTarget,
  cutStateSupportMode,
  cutStateSupportSelection,
  cutStateSupportProjection,
  cutStateSupportAggregation,
  cutStateSupportUpperBound,
  cutStateParticleMode,
  cutStateParticleMatchesSelectionQ,
  cutStateSelectParticles,
  cutStateSelectSupportParticles,
  cutStateRoutedMomentum,
  cutStateProjectionExpression,
  cutStateSum,
  cutStateTargetExpression,
  cutStateDifference,
  cutStateDistribution,
  cutStateConstraintDeltaExpression,
  cutStateConstraintExpression,
  cutStateConstraintIR,
  cutStateSupportExpression,
  cutStateSupportIR,
  cutStateFactor,
  cutStateKinematicsProvenance,
  cutStateCompiledData
];

cutStateConstraintMode[
  CutStateMomentumConstraint[mode_, _Association]
] := mode;

cutStateConstraintSelection[
  CutStateMomentumConstraint[_, data_Association]
] := data["Selection"];

cutStateConstraintProjection[
  CutStateMomentumConstraint[_, data_Association]
] := data["Projection"];

cutStateConstraintTarget[
  CutStateMomentumConstraint[_, data_Association]
] := data["Target"];

cutStateSupportMode[
  CutStatePhaseSpaceSupport[mode_, _Association]
] := mode;

cutStateSupportSelection[
  CutStatePhaseSpaceSupport[_, data_Association]
] := data["Selection"];

cutStateSupportProjection[
  CutStatePhaseSpaceSupport[_, data_Association]
] := data["Projection"];

cutStateSupportAggregation[
  CutStatePhaseSpaceSupport[_, data_Association]
] := data["Aggregation"];

cutStateSupportUpperBound[
  CutStatePhaseSpaceSupport[_, data_Association]
] := data["UpperBound"];

cutStateParticleMode[CutParticleIR[_, data_Association]] := data["Mode"];

cutStateParticleMatchesSelectionQ[
  particle_CutParticleIR,
  CutStateAllParticles
] := True;

cutStateParticleMatchesSelectionQ[
  particle_CutParticleIR,
  CutStateParticlesWhere[predicate_]
] := TrueQ[predicate[particle]];

cutStateSelectParticles[
  CutGraphIR[_, cutData_Association],
  constraint_CutStateMomentumConstraint
] := Module[
  {mode, selection, modeParticles},
  mode = cutStateConstraintMode[constraint];
  selection = cutStateConstraintSelection[constraint];
  modeParticles = Select[
    cutData["CutParticles"],
    cutStateParticleMode[#] === mode &
  ];
  Select[
    modeParticles,
    cutStateParticleMatchesSelectionQ[#, selection] &
  ]
];

cutStateSelectSupportParticles[
  CutGraphIR[_, cutData_Association],
  support_CutStatePhaseSpaceSupport
] := Module[
  {mode, selection, modeParticles},
  mode = cutStateSupportMode[support];
  selection = cutStateSupportSelection[support];
  modeParticles = Select[
    cutData["CutParticles"],
    cutStateParticleMode[#] === mode &
  ];
  Select[
    modeParticles,
    cutStateParticleMatchesSelectionQ[#, selection] &
  ]
];

cutStateRoutedMomentum[
  CutParticleIR[_, particleData_Association],
  MomentumRoutingIR[_, routingData_Association]
] := First@Cases[
  routingData["EdgeMomentumMap"],
  EdgeMomentumAssignment[
    particleData["EdgeID"],
    data_Association
  ] :> data["Momentum"]
];

cutStateProjectionExpression[
  CutStateLightConeProjection[direction_IRMomentum],
  momentum_IRMomentum
] := IRScalarProduct[
  direction[[2]],
  direction,
  momentum
];

cutStateProjectionExpression[
  CutStateTransverseProjection[space_IRAlgebraSpace],
  momentum_IRMomentum
] := IRTensor[
  "TransverseMomentumProjection",
  {},
  {momentum},
  <|
    "Space" -> space,
    "ArgumentStructure" -> {"Linear"}
  |>
];

cutStateSum[{}] := IRScalar[0];

cutStateSum[expressions_List] := IRSum[expressions];

cutStateTargetExpression[value_?NumberQ] := IRScalar[value];

cutStateTargetExpression[value_] := value;

cutStateDifference[0, sum_] := sum;

cutStateDifference[target_, sum_] := IRSum[{
  cutStateTargetExpression[target],
  IRProduct[{IRScalar[-1], sum}]
}];

cutStateDistribution[
  CutStateLightConeProjection[_],
  difference_
] := IRDelta[difference];

cutStateDistribution[
  CutStateTransverseProjection[space_IRAlgebraSpace],
  difference_
] := IRDelta[
  IRTensor[
    "TransverseVectorDelta",
    {},
    {difference},
    <|"Space" -> space|>
  ]
];

cutStateConstraintDeltaExpression[
  IRCutStateConstraintDelta[_, projection_, target_, momenta_List]
] := Module[{projectedMomenta, sum, difference},
  projectedMomenta = cutStateProjectionExpression[projection, #] & /@ momenta;
  sum = cutStateSum[projectedMomenta];
  difference = cutStateDifference[target, sum];
  cutStateDistribution[projection, difference]
];

cutStateConstraintExpression[
  constraint_CutStateMomentumConstraint,
  particles_List,
  routing_
] := Module[
  {mode, projection, target, momenta},
  mode = cutStateConstraintMode[constraint];
  projection = cutStateConstraintProjection[constraint];
  target = cutStateConstraintTarget[constraint];
  momenta = cutStateRoutedMomentum[#, routing] & /@ particles;
  IRCutStateConstraintDelta[mode, projection, target, momenta]
];

cutStateConstraintIR[
  constraint_CutStateMomentumConstraint,
  cutGraph_CutGraphIR,
  routing_
] := Module[
  {particles},
  particles = cutStateSelectParticles[cutGraph, constraint];
  <|
    "Mode" -> cutStateConstraintMode[constraint],
    "Momenta" -> (cutStateRoutedMomentum[#, routing] & /@ particles),
    "Expression" -> cutStateConstraintExpression[
      constraint,
      particles,
      routing
    ]
  |>
];

cutStateSupportExpression[
  support_CutStatePhaseSpaceSupport,
  particles_List,
  routing_
] := Module[
  {projection, aggregation, upperBound, momenta, projected, arguments},
  projection = cutStateSupportProjection[support];
  aggregation = cutStateSupportAggregation[support];
  upperBound = cutStateTargetExpression[cutStateSupportUpperBound[support]];
  momenta = cutStateRoutedMomentum[#, routing] & /@ particles;
  projected = cutStateProjectionExpression[projection, #] & /@ momenta;
  arguments = Switch[
    aggregation,
    "Sum",
      If[projected === {}, {}, {cutStateDifference[upperBound, cutStateSum[projected]]}],
    "Each",
      cutStateDifference[upperBound, #] & /@ projected,
    _,
      Return[Failure[
        "InvalidCutStatePhaseSpaceSupportAggregation",
        <|"Aggregation" -> aggregation, "Support" -> support|>
      ]]
  ];
  If[arguments === {}, IRScalar[1], IRProduct[IRTheta /@ arguments]]
];

cutStateSupportIR[
  support : CutStatePhaseSpaceSupport[_, data_Association],
  cutGraph_CutGraphIR,
  routing_
] := Module[
  {required, unknown, particles, expression},
  required = {"Selection", "Projection", "Aggregation", "UpperBound"};
  unknown = Complement[Keys[data], required];
  If[
    ! ContainsAll[Keys[data], required] || unknown =!= {} ||
      ! MatchQ[data["Selection"], CutStateAllParticles | _CutStateParticlesWhere] ||
      ! MatchQ[data["Projection"], _CutStateLightConeProjection] ||
      ! MemberQ[{"Sum", "Each"}, data["Aggregation"]] ||
      ! FreeQ[data["UpperBound"], _Missing | _Failure | $Failed | Indeterminate | _DirectedInfinity],
    Return[Failure[
      "InvalidCutStatePhaseSpaceSupport",
      <|"Support" -> support, "UnknownKeys" -> unknown|>
    ]]
  ];
  particles = cutStateSelectSupportParticles[cutGraph, support];
  expression = cutStateSupportExpression[support, particles, routing];
  If[FailureQ[expression], Return[expression]];
  <|
    "Mode" -> cutStateSupportMode[support],
    "Aggregation" -> cutStateSupportAggregation[support],
    "UpperBound" -> cutStateSupportUpperBound[support],
    "Momenta" -> (cutStateRoutedMomentum[#, routing] & /@ particles),
    "Expression" -> expression
  |>
];

cutStateFactor[{}] := IRScalar[1];

cutStateFactor[constraints_List] := IRProduct[
  (#["Expression"] &) /@ constraints
];

cutStateKinematicsProvenance[constraints_List, supports_List] := <|
  "ConstraintModes" -> (#["Mode"] &) /@ constraints,
  "ConstraintCount" -> Length[constraints],
  "SelectedMomenta" -> (#["Momenta"] &) /@ constraints,
  "PhaseSpaceSupportCount" -> Length[supports],
  "PhaseSpaceSupport" -> (KeyTake[
      #,
      {"Mode", "Aggregation", "UpperBound", "Momenta", "Expression"}
    ] &) /@ supports
|>;

cutStateCompiledData[constraints_List, supports_List] := <|
  "Factor" -> cutStateFactor[Join[constraints, supports]],
  "Provenance" -> cutStateKinematicsProvenance[constraints, supports]
|>;

CompileCutStateKinematics[
  kinematics : CutStateKinematics[data_Association],
  cutGraph_CutGraphIR,
  routing_
] := Module[
  {
    constraintDeclarations,
    supportDeclarations,
    compiledConstraints,
    compiledSupports,
    failure
  },
  constraintDeclarations = Lookup[data, "Constraints", Missing["NotSpecified"]];
  supportDeclarations = Lookup[data, "PhaseSpaceSupport", {}];
  If[
    ! ListQ[constraintDeclarations] || ! ListQ[supportDeclarations] ||
      ! AllTrue[constraintDeclarations, MatchQ[#, _CutStateMomentumConstraint] &] ||
      ! AllTrue[supportDeclarations, MatchQ[#, _CutStatePhaseSpaceSupport] &],
    Return[Failure[
      "InvalidCutStateKinematicsDeclarations",
      <|
        "Constraints" -> constraintDeclarations,
        "PhaseSpaceSupport" -> supportDeclarations
      |>
    ]]
  ];
  compiledConstraints = cutStateConstraintIR[#, cutGraph, routing] & /@
    constraintDeclarations;
  compiledSupports = cutStateSupportIR[#, cutGraph, routing] & /@
    supportDeclarations;
  failure = SelectFirst[Join[compiledConstraints, compiledSupports], FailureQ, None];
  If[FailureQ[failure], Return[failure]];
  CompiledCutStateKinematicsIR[
    cutStateCompiledData[
      compiledConstraints,
      compiledSupports
    ]
  ]
];

AssembleCutStateKinematics[
  CompiledCutStateKinematicsIR[data_Association]
] := data["Factor"];
