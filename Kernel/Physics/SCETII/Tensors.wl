ClearAll[
  scetIIFieldSlot,
  scetIIMetric,
  scetIIFundamentalDelta,
  scetIIAdjointDelta,
  scetIIColorGenerator,
  scetIIColorStructureConstant,
  scetIIMomentumVector,
  scetIIDiracSlash,
  scetIIDiracGamma,
  scetIIDiracSlashAlgebraElement,
  scetIINegative,
  scetIIDifference,
  scetIIPerpSlash,
  scetIIPerpGamma,
  scetIICollinearQuarkGluonKinematic,
  scetIIQuarkScalarNumerator,
  scetIIQuarkSlashMomentum
];

scetIIQuarkScalarNumerator["Soft"] := Function[momentum, IRScalar[1]];

scetIIQuarkScalarNumerator["NCollinear"] := Function[
  momentum,
  IRProduct[{
    IRScalar[1/$scetIILightConeNormalization],
    IRScalarProduct[
      SCETIILorentzSpace,
      SCETIINBarVector,
      momentum
    ]
  }]
];

scetIIQuarkScalarNumerator["NBarCollinear"] := Function[
  momentum,
  IRProduct[{
    IRScalar[1/$scetIILightConeNormalization],
    IRScalarProduct[
      SCETIILorentzSpace,
      SCETIINVector,
      momentum
    ]
  }]
];

scetIIQuarkSlashMomentum["Soft"] := Function[momentum, momentum];

scetIIQuarkSlashMomentum["NCollinear"] := Function[momentum, SCETIINVector];

scetIIQuarkSlashMomentum["NBarCollinear"] :=
  Function[momentum, SCETIINBarVector];

scetIIFieldSlot[slotID_, fieldID_, orientation_, signature_List] := <|
  "SlotID" -> slotID,
  "Field" -> fieldID,
  "Orientation" -> orientation,
  "Indices" -> MapIndexed[
    IRIndex[
      {slotID, "Index", First[#2]},
      #1["Space"],
      #1["Variance"],
      IRLocalIndexOwner[{"RuleSlot", slotID}]
    ] &,
    signature
  ]
|>;

scetIIMetric[left_, right_] := IRTensor[
  "MetricTensor",
  {left, right},
  {},
  <|
    "AlgebraRole" -> "Metric",
    "TensorSpace" -> SCETIILorentzSpace
  |>
];

scetIIFundamentalDelta[left_, right_] := IRTensor[
  "ColorFundamentalDelta",
  {left, right},
  {},
  <|
    "AlgebraRole" -> "IdentityTensor",
    "AlgebraSpace" -> SCETIIColorFundamentalSpace,
    "MatrixSlots" -> {1, 2}
  |>
];

scetIIAdjointDelta[left_, right_] := IRTensor[
  "ColorAdjointDelta",
  {left, right},
  {},
  <|
    "AlgebraRole" -> "IdentityTensor",
    "AlgebraSpace" -> SCETIIColorAdjointSpace,
    "MatrixSlots" -> {1, 2}
  |>
];

scetIIColorGenerator[adjoint_, left_, right_] := IRTensor[
  "ColorGenerator",
  {adjoint, left, right},
  {},
  <|
    "AlgebraRole" -> "LieGenerator",
    "AlgebraSpace" -> SCETIIColorFundamentalSpace,
    "AdjointSpace" -> SCETIIColorAdjointSpace,
    "GeneratorSlot" -> 1,
    "MatrixSlots" -> {2, 3}
  |>
];

scetIIColorStructureConstant[first_, second_, third_] := IRTensor[
  "ColorStructureConstant",
  {first, second, third},
  {},
  <|
    "AlgebraRole" -> "StructureConstant",
    "AlgebraSpace" -> SCETIIColorAdjointSpace,
    "AlternatingSlots" -> {1, 2, 3}
  |>
];

scetIIMomentumVector[momentum_, index_] := IRTensor[
  "MomentumVector",
  {index},
  {momentum},
  <|
    "AlgebraRole" -> "VectorComponent",
    "TensorSpace" -> SCETIILorentzSpace
  |>
];

scetIIDiracSlash[momentum_, left_, right_] := IRTensor[
  "DiracSlash",
  {left, right},
  {momentum},
  <|
    "AlgebraRole" -> "Slash",
    "AlgebraSpace" -> SCETIIDiracSpace,
    "MatrixSlots" -> {1, 2},
    "VectorArgument" -> 1
  |>
];

scetIIDiracGamma[lorentz_, left_, right_] := IRTensor[
  "DiracGamma",
  {left, right, lorentz},
  {},
  <|"AlgebraRole" -> "Gamma", "AlgebraSpace" -> SCETIIDiracSpace,
    "MatrixSlots" -> {1, 2}, "VectorIndexSlot" -> 3|>
];

scetIIDiracSlashAlgebraElement[momentum_] := IRTensor[
  "DiracSlashAlgebraElement",
  {},
  {momentum},
  <|
    "AlgebraRole" -> "Slash",
    "AlgebraSpace" -> SCETIIDiracSpace,
    "VectorArgument" -> 1
  |>
];

scetIINegative[expression_] := IRProduct[{IRScalar[-1], expression}];

scetIIDifference[left_, right_] := IRSum[{
  left,
  scetIINegative[right]
}];

scetIIPerpSlash[momentum_, direction_, conjugateDirection_] := IRTensor[
  "PerpendicularDiracSlash",
  {},
  {momentum, direction, conjugateDirection},
  <|
    "AlgebraRole" -> "DefinedAlgebraElement",
    "AlgebraSpace" -> SCETIIDiracSpace,
    "Definition" -> IRSum[{
      scetIIDiracSlashAlgebraElement[momentum],
      IRProduct[{
        IRScalar[-1/$scetIILightConeNormalization],
        IRScalarProduct[
          SCETIILorentzSpace,
          conjugateDirection,
          momentum
        ],
        scetIIDiracSlashAlgebraElement[direction]
      }],
      IRProduct[{
        IRScalar[-1/$scetIILightConeNormalization],
        IRScalarProduct[
          SCETIILorentzSpace,
          direction,
          momentum
        ],
        scetIIDiracSlashAlgebraElement[conjugateDirection]
      }]
    }]
  |>
];

scetIIPerpGamma[lorentz_, direction_, conjugateDirection_] := IRTensor[
  "PerpendicularDiracGamma",
  {lorentz},
  {direction, conjugateDirection},
  <|
    "AlgebraRole" -> "DefinedAlgebraElement",
    "AlgebraSpace" -> SCETIIDiracSpace,
    "Definition" -> IRSum[{
      IRTensor[
        "DiracGammaAlgebraElement",
        {lorentz},
        {},
        <|"AlgebraRole" -> "Gamma", "AlgebraSpace" -> SCETIIDiracSpace,
          "VectorIndexSlot" -> 1|>
      ],
      IRProduct[{
        IRScalar[-1/$scetIILightConeNormalization],
        scetIIMomentumVector[direction, lorentz],
        scetIIDiracSlashAlgebraElement[conjugateDirection]
      }],
      IRProduct[{
        IRScalar[-1/$scetIILightConeNormalization],
        scetIIMomentumVector[conjugateDirection, lorentz],
        scetIIDiracSlashAlgebraElement[direction]
      }]
    }]
  |>
];

scetIICollinearQuarkGluonKinematic[
  direction_,
  conjugateDirection_,
  antiMomentum_,
  quarkMomentum_,
  lorentz_,
  antiDirac_,
  quarkDirac_
] := Module[{pPrime, definition},
  pPrime = scetIINegative[antiMomentum];
  definition = IRSum[{
    IRProduct[{
      IRScalar[1/2],
      scetIIMomentumVector[direction, lorentz],
      scetIIDiracSlashAlgebraElement[conjugateDirection]
    }],
    IRProduct[{
      IRNCProduct[
        SCETIIDiracSpace,
        {
          scetIIPerpGamma[lorentz, direction, conjugateDirection],
          scetIIPerpSlash[
            quarkMomentum,
            direction,
            conjugateDirection
          ],
          scetIIDiracSlashAlgebraElement[conjugateDirection]
        }
      ],
      IRPower[
        IRProduct[{
          IRScalar[2],
          IRScalarProduct[
            SCETIILorentzSpace,
            conjugateDirection,
            quarkMomentum
          ]
        }],
        -1
      ]
    }],
    IRProduct[{
      IRNCProduct[
        SCETIIDiracSpace,
        {
          scetIIPerpSlash[pPrime, direction, conjugateDirection],
          scetIIPerpGamma[lorentz, direction, conjugateDirection],
          scetIIDiracSlashAlgebraElement[conjugateDirection]
        }
      ],
      IRPower[
        IRProduct[{
          IRScalar[2],
          IRScalarProduct[
            SCETIILorentzSpace,
            conjugateDirection,
            pPrime
          ]
        }],
        -1
      ]
    }],
    IRProduct[{
      IRScalar[-1/2],
      scetIIMomentumVector[conjugateDirection, lorentz],
      IRNCProduct[
        SCETIIDiracSpace,
        {
          scetIIPerpSlash[pPrime, direction, conjugateDirection],
          scetIIPerpSlash[
            quarkMomentum,
            direction,
            conjugateDirection
          ],
          scetIIDiracSlashAlgebraElement[conjugateDirection]
        }
      ],
      IRPower[
        IRScalarProduct[
          SCETIILorentzSpace,
          conjugateDirection,
          pPrime
        ],
        -1
      ],
      IRPower[
        IRScalarProduct[
          SCETIILorentzSpace,
          conjugateDirection,
          quarkMomentum
        ],
        -1
      ]
    }]
  }];
  IRTensor[
    "SCETCollinearQuarkGluonKinematic",
    {antiDirac, quarkDirac, lorentz},
    {direction, conjugateDirection, antiMomentum, quarkMomentum},
    <|
      "AlgebraRole" -> "DefinedAlgebraElement",
      "AlgebraSpace" -> SCETIIDiracSpace,
      "MatrixSlots" -> {1, 2},
      "Definition" -> definition
    |>
  ]
];
