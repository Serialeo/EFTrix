ClearAll[
  scetIIAnalyticRapidityComponent,
  scetIIAnalyticRapidityKernel,
  $scetIIAnalyticRapidityPhaseSpaceKernel,
  $scetIIBecherBellCutPhaseSpaceFactor
];

scetIIAnalyticRapidityComponent[momentum_] := IRScalarProduct[
  SCETIILorentzSpace,
  SCETIINVector,
  momentum
];

scetIIAnalyticRapidityKernel[momentum_, scale_, exponent_] := IRPower[
  IRProduct[{
    scale,
    IRPower[
      scetIIAnalyticRapidityComponent[momentum],
      IRScalar[-1]
    ]
  }],
  exponent
];

$scetIIAnalyticRapidityPhaseSpaceKernel = scetIIAnalyticRapidityKernel[
  IRCutMomentum,
  IRScalar[IRRapidityScale],
  IRScalar[IRRapidityExponent]
];

$scetIIBecherBellCutPhaseSpaceFactor = IRCutPhaseSpaceFactor[
  "BecherBellAnalytic",
  IRCutMomentum
];

SCETIIBecherBellAnalyticPrescription = RapidityRegulatorPrescription[
  "BecherBellAnalytic",
  <|
    "PhaseSpaceKernel" -> $scetIIAnalyticRapidityPhaseSpaceKernel
  |>
];

SCETIIBecherBellAnalyticBinding = RapidityRegulatorBinding[
  "SCETIIReferenceAnalyticBinding",
  <|
    "PrescriptionID" -> "BecherBellAnalytic",
    "Scale" -> SCETIIRapidityScale,
    "ScaleDomain" -> Reals,
    "ScaleAssumptions" -> {SCETIIRapidityScale > 0},
    "ScaleMassDimension" -> 1,
    "Exponent" -> SCETIIAnalyticExponent
  |>
];
