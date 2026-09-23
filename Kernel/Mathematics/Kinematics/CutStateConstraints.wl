ClearAll[
  cutStateConstraintMode,
  cutStateConstraintSelection,
  cutStateConstraintProjection,
  cutStateConstraintTarget,
  cutStateParticleMode,
  cutStateParticleMatchesSelectionQ,
  cutStateSelectParticles,
  cutStateRoutedMomentum,
  cutStateProjectionExpression,
  cutStateSum,
  cutStateTargetExpression,
  cutStateDifference,
  cutStateDistribution,
  cutStateConstraintDeltaExpression,
  cutStateConstraintExpression,
  cutStateConstraintIR,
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

cutStateFactor[{}] := IRScalar[1];

cutStateFactor[constraints_List] := IRProduct[
  (#["Expression"] &) /@ constraints
];

cutStateKinematicsProvenance[constraints_List] := <|
  "ConstraintModes" -> (#["Mode"] &) /@ constraints,
  "ConstraintCount" -> Length[constraints],
  "SelectedMomenta" -> (#["Momenta"] &) /@ constraints
|>;

cutStateCompiledData[constraints_List] := <|
  "Factor" -> cutStateFactor[constraints],
  "Provenance" -> cutStateKinematicsProvenance[constraints]
|>;

CompileCutStateKinematics[
  kinematics : CutStateKinematics[data_Association],
  cutGraph_CutGraphIR,
  routing_
] := Module[{constraintDeclarations, compiledConstraints, failure},
  constraintDeclarations = Lookup[data, "Constraints", Missing["NotSpecified"]];
  If[
    Keys[data] =!= {"Constraints"} || ! ListQ[constraintDeclarations] ||
      ! AllTrue[constraintDeclarations, MatchQ[#, _CutStateMomentumConstraint] &],
    Return[Failure[
      "InvalidCutStateKinematicsDeclarations",
      <|"Keys" -> Keys[data], "Constraints" -> constraintDeclarations|>
    ]]
  ];
  compiledConstraints = cutStateConstraintIR[#, cutGraph, routing] & /@
    constraintDeclarations;
  failure = SelectFirst[compiledConstraints, FailureQ, None];
  If[FailureQ[failure], Return[failure]];
  CompiledCutStateKinematicsIR[cutStateCompiledData[compiledConstraints]]
];

AssembleCutStateKinematics[
  CompiledCutStateKinematicsIR[data_Association]
] := data["Factor"];
