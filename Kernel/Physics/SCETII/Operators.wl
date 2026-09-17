ClearAll[SCETIIWilsonEmissionRule];

SCETIIWilsonEmissionRule[
  ruleID_,
  lineID_,
  gaugeField_,
  direction_,
  poleSign_,
  couplingSign_
] := Module[{multiplicity, emissionIndex},
  multiplicity = EmissionParameter[{lineID, "Multiplicity"}];
  emissionIndex = {lineID, "EmissionIndex"};
  SourceEmissionRule[
    ruleID,
    <|
      "LineID" -> lineID,
      "GaugeField" -> gaugeField,
      "Multiplicity" -> multiplicity,
      "PerturbativeOrderName" -> "StrongCoupling",
      "PerturbativeOrderPerEmission" -> 1,
      "RaySlots" -> EmissionList[
        emissionIndex,
        {1, multiplicity},
        SourceRaySlot[
          {
            lineID,
            "GaugeEmission",
            EmissionIndex[emissionIndex]
          },
          gaugeField,
          <|
            "Orientation" -> "Outgoing",
            "Indices" -> {
              WilsonEmissionLorentzIndex[
                lineID,
                EmissionIndex[emissionIndex],
                SCETIILorentzSpace
              ],
              WilsonEmissionAdjointIndex[
                lineID,
                EmissionIndex[emissionIndex],
                SCETIIColorAdjointSpace
              ]
            },
            "Role" -> "PhysicalGaugeField"
          |>
        ]
      ],
      "Kernel" -> BuildFundamentalWilsonEmissionKernel[
        lineID,
        direction,
        poleSign,
        couplingSign SCETIIStrongCoupling,
        multiplicity,
        $scetIIFundamentalOperatorFlow,
        SCETIILorentzSpace,
        SCETIIColorAdjointSpace
      ],
      "IndexBindings" -> {},
      "PerturbativeOrder" -> <|"StrongCoupling" -> multiplicity|>,
      "EFTPowerShift" -> 0,
      "PathDirection" -> direction,
      "PolePrescription" -> IRPolePrescription[poleSign]
    |>
  ]
];

