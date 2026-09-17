(* Reusable single-particle light-ray detector definition. The caller supplies
   geometry and an EFTrix measurement predicate; no EFT model is selected. *)
ClearAll[
  detectorHardScaleExpression,
  detectorEnergyFraction,
  detectorSingleWeight
];

detectorHardScaleExpression[
  parameter_IRScalarParameter
] := irScalarParameterExpressionResolved[parameter];

detectorEnergyFraction[p_, geometry_Association] := IRProduct[{
  IRPower[
    detectorHardScaleExpression[geometry["HardScale"]],
    IRScalar[-1]
  ],
  IRScalarProduct[
    geometry["LorentzSpace"],
    geometry["LightConeDirection"],
    p
  ]
}];

detectorSingleWeight[p_, geometry_Association] := IRProduct[{
  IRPower[
    detectorEnergyFraction[p, geometry],
    IRSum[{
      IRScalar[2],
      IRProduct[{IRScalar[-1], geometry["Dimension"]}],
      IRProduct[{IRScalar[-1], irScalarParameterExpressionResolved[geometry["LorentzSpin"]]}]
    }]
  ],
  IRExp[IRProduct[{
    IRScalar[I geometry["FourierSign"]],
    IRPower[detectorEnergyFraction[p, geometry], IRScalar[-1]],
    IRScalarProduct[geometry["LorentzSpace"], geometry["Position"], p]
  }]]
}];

LightRayDetector[
  id_String,
  geometry_Association,
  selection_: True
] := Module[{resolution, resolvedGeometry, environment, dimensionCheck},
  resolution = resolveDetectorGeometry[geometry];
  If[FailureQ[resolution], Return[resolution]];
  resolvedGeometry = resolution["Geometry"];
  environment = resolution["MassDimensionEnvironment"];
  (* Check the declared weight as a function of a formal momentum, before
     replacing that argument by selected physical cut momenta. *)
  dimensionCheck = requireAlgebraMassDimensionResolved[
    detectorSingleWeight[
      IRMomentum[IRExternalMomentum["DetectorWeightArgument"], resolvedGeometry["LorentzSpace"]],
      resolvedGeometry], 0, environment];
  If[FailureQ[dimensionCheck],
    Return[Failure["InvalidLightRayDetectorWeightDimension", <|"Cause" -> dimensionCheck|>]]];
  MeasurementOperator[
    id,
    <|
      "Expression" -> ReduceOver[
        ParticlesWhere[selection],
        detectedParticle,
        MeasurementSum,
        detectorSingleWeight[
          ParticleMomentum[detectedParticle],
          resolvedGeometry
        ]
      ],
      "Parameters" -> <|
        "LorentzSpin" -> resolvedGeometry["LorentzSpin"],
        "HardScale" -> resolvedGeometry["HardScale"],
        "Position" -> resolvedGeometry["Position"]
      |>
    |>
  ]
];

LightRayDetector[id_, geometry_, selection_: True] := Failure[
  "InvalidLightRayDetectorInput",
  <|"MessageTemplate" -> "LightRayDetector expects a string ID and a detector-geometry Association.",
    "MessageParameters" -> {}|>
];
