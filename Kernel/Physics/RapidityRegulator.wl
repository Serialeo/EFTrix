ClearAll[
  analyticRapidityComponent,
  analyticRapidityKernel,
  $analyticRapidityPhaseSpaceKernel,
  $becherBellCutPhaseSpaceFactor
];

analyticRapidityComponent[momentum_] := <|"Metric" -> LorentzSpace, "LeftVector" -> NVector, "RightVector" -> momentum|>;

analyticRapidityKernel[momentum_, scale_, exponent_] := Inactive[Power][Inactive[Apply][Times, {
    scale,
    Inactive[Power][analyticRapidityComponent[momentum], (-1)]
  }], exponent];

$analyticRapidityPhaseSpaceKernel = analyticRapidityKernel[
  CutMomentum,
  (RegulatorScale),
  (RegulatorExponent)
];

$becherBellCutPhaseSpaceFactor = <|"PrescriptionID" -> "BecherBellAnalytic", "Factor" -> CutMomentum|>;

BecherBellAnalyticPrescription = <|"PrescriptionID" -> "BecherBellAnalytic", "Regulator" -> <|
    "PhaseSpaceKernel" -> $analyticRapidityPhaseSpaceKernel
  |>|>;

BecherBellAnalyticBinding = <|"BindingID" -> "AnalyticRapidityBinding", "Binding" -> <|
    "PrescriptionID" -> "BecherBellAnalytic",
    "Scale" -> RapidityScale,
    "ScaleDomain" -> Reals,
    "ScaleAssumptions" -> {RapidityScale > 0},
    "ScaleMassDimension" -> 1,
    "Exponent" -> AnalyticExponent
  |>|>;
