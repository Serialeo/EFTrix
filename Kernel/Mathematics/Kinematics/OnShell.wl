(* EFT-independent on-shell distribution and momentum-measure constructors. *)

ClearAll[
  PositiveEnergyOnShellKernel,
  LorentzMomentumMeasure,
  lorentzMomentumMeasureNormalization
];

PositiveEnergyOnShellKernel[momentum_, mass_] := IRProduct[{
  IRScalar[2 Pi],
  IRPositiveEnergyTheta[momentum],
  IROnShellDelta[momentum, mass]
}];

lorentzMomentumMeasureNormalization[dimension_] :=
  IRPower[IRScalar[2 Pi], IRScalar[-dimension]];

LorentzMomentumMeasure[
  momentum_,
  momentumSpace_,
  dimension_
] := IRProduct[{
  lorentzMomentumMeasureNormalization[dimension],
  IRTensor[
    "DifferentialMomentumMeasure",
    {},
    {momentum},
    <|
      "AlgebraRole" -> "MomentumMeasure",
      "MomentumSpace" -> momentumSpace,
      "Dimension" -> dimension
    |>
  ]
}];
