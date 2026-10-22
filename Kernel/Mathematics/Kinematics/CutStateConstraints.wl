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
  (KeyValuePattern[{"ParticleID" -> _, "State" -> particleData_Association}]?(RecordQ["CutParticle"])),
  (KeyValuePattern[{"RoutingID" -> _, "MomentumRouting" -> routingData_Association}]?(RecordQ["MomentumRouting"]))
] := FirstArgument@Cases[
  routingData["EdgeMomentumMap"],
  (KeyValuePattern[{"EdgeID" -> particleData["EdgeID"], "MomentumAssignment" -> data_Association}]?(RecordQ["EdgeMomentumAssignment"])) :> data["Momentum"]
];

cutStateProjectionExpression[
  (KeyValuePattern[{"ProjectionDirection" -> direction_?(RecordQ["Momentum"])}]?(RecordQ["CutStateLightConeProjection"])),
  momentum_?(RecordQ["Momentum"])
] := <|"Metric" -> ObjectPart[direction, 2], "LeftVector" -> direction, "RightVector" -> momentum|>;

cutStateProjectionExpression[
  (KeyValuePattern[{"TransverseSpace" -> space_?(RecordQ["AlgebraSpace"])}]?(RecordQ["CutStateTransverseProjection"])),
  momentum_?(RecordQ["Momentum"])
] := <|"Tensor" -> "TransverseMomentumProjection", "Indices" -> {}, "Arguments" -> {momentum}, "Properties" -> <|
    "Space" -> space
  |>|>;

cutStateSum[{}] := (0);

cutStateSum[expressions_List] := Inactive[Total][expressions];

cutStateTargetExpression[value_?NumberQ] := (value);

cutStateTargetExpression[value_] := value;

cutStateDifference[0, sum_] := sum;

cutStateDifference[target_, sum_] := Inactive[Total][{
  cutStateTargetExpression[target],
  Inactive[Apply][Times, {(-1), sum}]
}];

cutStateDistribution[
  (KeyValuePattern[{"ProjectionDirection" -> _}]?(RecordQ["CutStateLightConeProjection"])),
  difference_
] := Inactive[DiracDelta][difference];

cutStateDistribution[
  (KeyValuePattern[{"TransverseSpace" -> space_?(RecordQ["AlgebraSpace"])}]?(RecordQ["CutStateTransverseProjection"])),
  difference_
] := Inactive[DiracDelta][<|"Tensor" -> "TransverseVectorDelta", "Indices" -> {}, "Arguments" -> {difference}, "Properties" -> <|"Space" -> space|>|>];

cutStateConstraintDeltaExpression[
  (KeyValuePattern[{"Mode" -> _, "Projection" -> projection_, "Target" -> target_, "Momenta" -> momenta_List}]?(RecordQ["CutStateConstraintDelta"]))
] := Module[{projectedMomenta, sum, difference},
  projectedMomenta = cutStateProjectionExpression[projection, #] & /@ momenta;
  sum = cutStateSum[projectedMomenta];
  difference = cutStateDifference[target, sum];
  cutStateDistribution[projection, difference]
];

CompileCutStateKinematics[
  (KeyValuePattern[{"Kinematics" -> data_Association}]?(RecordQ["CutStateKinematics"])),
  (KeyValuePattern[{"CutID" -> _, "Selection" -> cutData_Association}]?(RecordQ["CutGraph"])),
  routing_?(RecordQ["MomentumRouting"])
] := Module[{constraintDeclarations, expressions},
  constraintDeclarations = Lookup[data, "Constraints", Missing["NotSpecified"]];
  If[
    Keys[data] =!= {"Constraints"} || ! ListQ[constraintDeclarations] ||
      ! AllTrue[constraintDeclarations, MatchQ[#,
        (KeyValuePattern[{"ConstraintID" -> _, "MomentumConstraint" -> KeyValuePattern[{
          "Projection" -> (<|"ProjectionDirection" -> _?(RecordQ["Momentum"])|> |
            <|"TransverseSpace" -> _?(RecordQ["AlgebraSpace"])|>), "Target" -> _}]}]?(RecordQ["CutStateMomentumConstraint"]))] &],
    Return[Failure[
      "InvalidCutStateKinematicsDeclarations",
      <|"Keys" -> Keys[data], "Constraints" -> constraintDeclarations|>
    ]]
  ];
  expressions = Map[Function[constraint, With[
    {mode=ObjectPart[constraint, 1], declaration=ObjectPart[constraint, 2]},
    <|"Mode" -> mode, "Projection" -> declaration["Projection"], "Target" -> declaration["Target"], "Momenta" -> (cutStateRoutedMomentum[#, routing] & /@
        Select[cutData["CutParticles"], ObjectPart[#, 2, "Mode"] === mode &])|>]], constraintDeclarations];
  <|"CompiledKinematics" -> <|"Factor" -> Inactive[Apply][Times, expressions]|>|>
];
