(* EFT-independent on-shell distribution and momentum-measure constructors. *)

ClearAll[
  PositiveEnergyOnShellKernel,
  LorentzMomentumMeasure,
  lorentzMomentumMeasureNormalization
];

PositiveEnergyOnShellKernel[momentum_, mass_] := Inactive[Apply][Times, {
  (2 Pi),
  <|"PositiveEnergyVector" -> momentum|>,
  <|"OnShellMomentum" -> momentum, "Mass" -> mass|>
}];

lorentzMomentumMeasureNormalization[dimension_] :=
  Inactive[Power][(2 Pi), (-dimension)];

LorentzMomentumMeasure[
  momentum_,
  momentumSpace_,
  dimension_
] := Inactive[Apply][Times, {
  lorentzMomentumMeasureNormalization[dimension],
  <|"Tensor" -> "DifferentialMomentumMeasure", "Indices" -> {}, "Arguments" -> {momentum}, "Properties" -> <|
      "AlgebraRole" -> "MomentumMeasure",
      "MomentumSpace" -> momentumSpace,
      "Dimension" -> dimension
    |>|>
}];
