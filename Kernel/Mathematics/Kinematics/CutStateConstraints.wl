ClearAll[
  cutStateRoutedMomentum,
  cutStateProjectionExpression,
  cutStateSum,
  cutStateTargetExpression,
  cutStateDifference,
  cutStateDistribution,
  cutStateConstraintDeltaExpression
];

cutStateRoutedMomentum[
  CutParticleIR[_, particleData_Association],
  MomentumRoutingIR[_, routingData_Association]
] := First@Cases[
  routingData["EdgeMomentumMap"],
  EdgeMomentumAssignment[particleData["EdgeID"], data_Association] :> data["Momentum"]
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

CompileCutStateKinematics[
  CutStateKinematics[data_Association],
  CutGraphIR[_, cutData_Association],
  routing_MomentumRoutingIR
] := Module[{constraintDeclarations, expressions},
  constraintDeclarations = Lookup[data, "Constraints", Missing["NotSpecified"]];
  If[
    Keys[data] =!= {"Constraints"} || ! ListQ[constraintDeclarations] ||
      ! AllTrue[constraintDeclarations, MatchQ[#,
        CutStateMomentumConstraint[_, KeyValuePattern[{
          "Projection" -> (CutStateLightConeProjection[_IRMomentum] |
            CutStateTransverseProjection[_IRAlgebraSpace]), "Target" -> _}]]] &],
    Return[Failure[
      "InvalidCutStateKinematicsDeclarations",
      <|"Keys" -> Keys[data], "Constraints" -> constraintDeclarations|>
    ]]
  ];
  expressions = Map[Function[constraint, With[
    {mode=constraint[[1]], declaration=constraint[[2]]},
    IRCutStateConstraintDelta[mode, declaration["Projection"], declaration["Target"],
      cutStateRoutedMomentum[#, routing] & /@
        Select[cutData["CutParticles"], #[[2,"Mode"]] === mode &]]]], constraintDeclarations];
  CompiledCutStateKinematicsIR[<|"Factor" -> IRProduct[expressions]|>]
];
