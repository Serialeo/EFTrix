ClearAll[
  SCETIIExponentialRapidityShift,
  scetIIAnalyticRapidityComponent,
  scetIIAnalyticRapidityKernel,
  $scetIIAnalyticRapidityPhaseSpaceKernel,
  $scetIIBecherBellCutPhaseSpaceFactor
];

(* The exponential regulator is a spacetime displacement, not a cut support.
   For a null basis with n.nbar = N, the vector

     y_reg = i b0/(N nu) (n + nbar),  b0 = 2 Exp[-EulerGamma]

   has n.y_reg = nbar.y_reg = i b0/nu.  In a source Fourier factor
   Exp[i k.y_reg] this becomes Exp[-b0 (n.k+nbar.k)/(N nu)].  The
   normalization is read from the declared basis so the construction does not
   encode the SCET-II value N=2 in the mathematics. *)
SCETIIExponentialRapidityShift[scale_IRScalar] := Module[
  {basis, normalization, b0},
  basis = SCETIIPowerCounting["LightConeBasis"];
  normalization = basis["Normalization"];
  b0 = IRScalar[2 Exp[-EulerGamma]];
  IRProduct[{
    IRScalar[I], b0, IRPower[normalization, IRScalar[-1]],
    IRPower[scale, IRScalar[-1]],
    IRSum[{basis["ProjectionDirection"], basis["ConjugateDirection"]}]
  }]
];
SCETIIExponentialRapidityShift[scale_] := Failure[
  "SCETIIExponentialRapidityScaleRequired", <|"Scale" -> HoldForm[scale]|>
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
    "Scheme" -> "BecherBellAnalytic",
    "Version" -> 3,
    "RegularizedLightConeComponent" -> <|
      "Basis" -> "SCETII.LightCone",
      "Component" -> "Plus",
      "Direction" -> SCETIINVector,
      "Projection" -> scetIIAnalyticRapidityComponent[IRCutMomentum]
    |>,
    "PositivitySource" -> "CutPositiveEnergyOnShellSupport",
    "PhaseSpaceKernel" -> $scetIIAnalyticRapidityPhaseSpaceKernel,
    "ApplicationDomain" -> "PositiveEnergyRealCutMomentum",
    "EikonalDenominatorAction" -> "Independent"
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
