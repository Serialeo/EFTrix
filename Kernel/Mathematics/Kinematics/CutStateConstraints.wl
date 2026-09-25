ClearAll[
  cutStateConstraintMode,
  cutStateConstraintSelection,
  cutStateConstraintProjection,
  cutStateConstraintTarget,
  cutStateParticleMode,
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

cutStateSelectParticles[
  CutGraphIR[_, cutData_Association],
  constraint_CutStateMomentumConstraint
] := Module[{mode, selection},
  mode = cutStateConstraintMode[constraint];
  selection = cutStateConstraintSelection[constraint];
  If[selection =!= CutStateAllParticles,
    Return[Failure["UnsupportedCutStateParticleSelection", <|
      "Selection" -> HoldForm[selection]|>]]];
  Select[cutData["CutParticles"], cutStateParticleMode[#] === mode &]
];

cutStateRoutedMomentum[
  CutParticleIR[_, particleData_Association],
  MomentumRoutingIR[_, routingData_Association]
] := Module[{matches},
  matches = Cases[
    routingData["EdgeMomentumMap"],
    EdgeMomentumAssignment[particleData["EdgeID"], data_Association] :>
      data["Momentum"]];
  If[Length[matches] =!= 1 || ! MatchQ[First[matches], _IRMomentum],
    Return[Failure["CutParticleRoutingMustBeUnique", <|
      "EdgeID" -> particleData["EdgeID"], "AssignmentCount" -> Length[matches]|>]]];
  First[matches]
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
  momenta_List
] := Module[
  {mode, projection, target},
  mode = cutStateConstraintMode[constraint];
  projection = cutStateConstraintProjection[constraint];
  target = cutStateConstraintTarget[constraint];
  IRCutStateConstraintDelta[mode, projection, target, momenta]
];

cutStateConstraintIR[
  constraint_CutStateMomentumConstraint,
  cutGraph_CutGraphIR,
  routing_
] := Module[
  {particles, momenta, failure},
  particles = cutStateSelectParticles[cutGraph, constraint];
  If[FailureQ[particles], Return[particles]];
  momenta = cutStateRoutedMomentum[#, routing] & /@ particles;
  failure = SelectFirst[momenta, FailureQ, None];
  If[FailureQ[failure], Return[failure]];
  <|
    "Mode" -> cutStateConstraintMode[constraint],
    "Momenta" -> momenta,
    "Expression" -> cutStateConstraintExpression[constraint, momenta]
  |>
];

cutStateFactor[{}] := IRScalar[1];

cutStateFactor[constraints_List] := IRProduct[
  (#["Expression"] &) /@ constraints
];

cutStateCompiledData[constraints_List] := <|
  "Factor" -> cutStateFactor[constraints]
|>;

CompileCutStateKinematics[
  kinematics : CutStateKinematics[data_Association],
  cutGraph_CutGraphIR,
  routing_
] := Module[{constraintDeclarations, compiledConstraints, failure},
  constraintDeclarations = Lookup[data, "Constraints", Missing["NotSpecified"]];
  If[
    Keys[data] =!= {"Constraints"} || ! ListQ[constraintDeclarations] ||
      ! AllTrue[constraintDeclarations, MatchQ[#, _CutStateMomentumConstraint] &] ||
      ! MatchQ[routing, MomentumRoutingIR[_, _Association]],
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
