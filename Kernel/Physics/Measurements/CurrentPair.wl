(* Reusable ordered-distinct-pair detector definition. The representation
   operator is supplied explicitly by the caller; this file contains no model-
   specific color choice. *)
ClearAll[
  detectorDirection,
  detectorSquare,
  detectorCurrentPairKernel
];

detectorDirection[p_, geometry_Association] := IRProduct[{
  IRPower[
    IRScalarProduct[
      geometry["LorentzSpace"],
      geometry["LightConeDirection"],
      p
    ],
    IRScalar[-1]
  ],
  IRTensor[
    "TransverseMomentumProjection",
    {},
    {p},
    <|
      "Space" -> geometry["TransverseSpace"],
      "ArgumentStructure" -> {"Linear"}
    |>
  ]
}];

detectorSquare[x_, geometry_Association] := IRScalarProduct[
  geometry["TransverseSpace"],
  x,
  x
];

detectorCurrentPairKernel[
  id_,
  arguments_List,
  geometry_Association,
  chargePairOperator_
] := Module[
  {left, right, output, ratio, delta, normalization, weight, colorOperator},
  {left, right} = detectorDirection[#, geometry] & /@ arguments[[{1, 2}]];
  output = IRMomentum[
    {"DetectorOutputDirection", id},
    geometry["TransverseSpace"]
  ];
  ratio = IRProduct[{
    detectorSquare[IRPositionDifference[left, right], geometry],
    IRPower[
      detectorSquare[IRPositionDifference[output, left], geometry],
      IRScalar[-1]
    ],
    IRPower[
      detectorSquare[IRPositionDifference[output, right], geometry],
      IRScalar[-1]
    ]
  }];
  delta = IRSum[{
    irScalarParameterExpressionResolved[geometry["LorentzSpin"]],
    geometry["Dimension"],
    IRScalar[-2]
  }];
  normalization = IRProduct[{
    IRGamma[delta],
    IRPower[
      IRGamma[IRProduct[{IRScalar[1/2], delta}]],
      IRScalar[-2]
    ]
  }];
  weight = IRDeclaredIntegral[
    {output},
    {"Full"},
    IRProduct[{
      normalization,
      IRPower[
        ratio,
        IRProduct[{IRScalar[-1/2], irScalarParameterExpressionResolved[geometry["LorentzSpin"]]}]
      ],
      IRExp[IRProduct[{
        IRScalar[I geometry["FourierSign"]],
        geometry["HardScale"],
        IRScalarProduct[
          geometry["TransverseSpace"],
          geometry["Position"],
          output
        ]
      }]]
    }],
    <|
      "Definition" -> "CurrentPairDetectorCoordinateIntegral",
      "VariableDimensions" -> {
        IRSum[{geometry["Dimension"], IRScalar[-2]}]
      },
      "Measure" -> "LebesgueTransverse"
    |>
  ];
  colorOperator = chargePairOperator[arguments[[3]], arguments[[4]]];
  If[
    ! MatchQ[colorOperator, IRCutStateOperator[_List, _, _List]],
    Return[Failure[
      "ExplicitChargeMatricesRequired",
      <|"Returned" -> colorOperator|>
    ]]
  ];
  IRCutStateOperator[
    colorOperator[[1]],
    IRProduct[{colorOperator[[2]], weight}],
    colorOperator[[3]]
  ]
];

CurrentPairDetector[
  id_String,
  geometry_Association,
  selection_,
  chargePairOperator_
] := Module[{resolution, resolvedGeometry},
  resolution = resolveDetectorGeometry[geometry];
  If[FailureQ[resolution], Return[resolution]];
  resolvedGeometry = resolution["Geometry"];
  With[
    {
      geometryData = resolvedGeometry,
      operator = chargePairOperator,
      detectorID = id
    },
    MeasurementOperator[
      id,
      <|
        "Expression" -> ReduceOver[
          OrderedPairs[ParticlesWhere[selection]],
          detectedPair,
          MeasurementSum,
          MeasurementTensor[
            "CurrentPairDetectorInsertion",
            {
              ParticleMomentum[ParticleAt[detectedPair, 1]],
              ParticleMomentum[ParticleAt[detectedPair, 2]],
              ParticleIndices[ParticleAt[detectedPair, 1]],
              ParticleIndices[ParticleAt[detectedPair, 2]]
            },
            Function[
              arguments,
              detectorCurrentPairKernel[
                detectorID,
                arguments,
                geometryData,
                operator
              ]
            ]
          ]
        ],
        "Parameters" -> <|
          "LorentzSpin" -> resolvedGeometry["LorentzSpin"],
          "HardScale" -> resolvedGeometry["HardScale"],
          "Position" -> resolvedGeometry["Position"],
          "NormalOrdering" -> "OrderedDistinctPairs"
        |>
      |>
    ]
  ]
];

CurrentPairDetector[id_, geometry_, selection_, chargePairOperator_] := Failure[
  "InvalidCurrentPairDetectorInput",
  <|"MessageTemplate" -> "CurrentPairDetector expects a string ID, a detector-geometry Association, a selection, and an explicit charge-pair operator.",
    "MessageParameters" -> {}|>
];
