(* Reusable Wilson-line emission materialization.  A concrete EFT supplies the
   gauge field, representation flow, vector/index spaces, direction, pole
   prescription and coupling convention. *)

ClearAll[
  WilsonEmissionLorentzIndex,
  WilsonEmissionAdjointIndex,
  BuildFundamentalWilsonEmissionKernel
];

WilsonEmissionLorentzIndex[
  lineID_,
  emission_,
  lorentzSpace_
] := IRIndex[
  {lineID, "EmissionLorentz", emission},
  lorentzSpace,
  "Up",
  IRLocalIndexOwner[{"WilsonEmission", lineID, emission}]
];

WilsonEmissionAdjointIndex[
  lineID_,
  emission_,
  adjointSpace_
] := IRIndex[
  {lineID, "EmissionAdjoint", emission},
  adjointSpace,
  "Up",
  IRLocalIndexOwner[{"WilsonEmission", lineID, emission}]
];

BuildFundamentalWilsonEmissionKernel[
  lineID_,
  direction_,
  poleSign_,
  couplingSign_,
  multiplicity_,
  flow_Association,
  lorentzSpace_,
  adjointSpace_
] := Module[{emissionIndex, cumulativeIndex},
  emissionIndex = {lineID, "EmissionIndex"};
  cumulativeIndex = {lineID, "CumulativeIndex"};
  IRProduct[{
    IRPower[IRScalar[couplingSign], multiplicity],
    IRTensor[
      "OrderedFundamentalGenerators",
      {
        WilsonEndpointIndex[lineID, flow, "Left"],
        WilsonEndpointIndex[lineID, flow, "Right"]
      },
      {
        EmissionList[
          emissionIndex,
          {1, multiplicity},
          WilsonEmissionAdjointIndex[
            lineID,
            EmissionIndex[emissionIndex],
            adjointSpace
          ]
        ]
      },
      <|
        "AlgebraRole" -> "LieGeneratorChain",
        "AlgebraSpace" -> flow["Space"],
        "AdjointSpace" -> adjointSpace,
        "MatrixSlots" -> {1, 2},
        "GeneratorIndicesArgument" -> 1,
        "LineID" -> lineID,
        "GeneratorOrder" -> "IncreasingEmissionSlotLeftToRight",
        "ZeroEmissionValue" -> "FundamentalIdentity"
      |>
    ],
    EmissionProduct[
      emissionIndex,
      {1, multiplicity},
      IRTensor[
        "WilsonDirectionVector",
        {
          WilsonEmissionLorentzIndex[
            lineID,
            EmissionIndex[emissionIndex],
            lorentzSpace
          ]
        },
        {direction},
        <|"LineID" -> lineID, "AlgebraRole" -> "VectorComponent",
          "TensorSpace" -> lorentzSpace, "ArgumentStructure" -> {"Linear"}|>
      ]
    ],
    EmissionProduct[
      emissionIndex,
      {1, multiplicity},
      IRPower[
        IRTensor[
          "EikonalLinearDenominator",
          {},
          {
            direction,
            EmissionSum[
              cumulativeIndex,
              {1, EmissionIndex[emissionIndex]},
              IRRayMomentum[{
                lineID,
                "GaugeEmission",
                EmissionIndex[cumulativeIndex]
              }]
            ],
            IRPolePrescription[poleSign]
          },
          <|
            "LineID" -> lineID,
            "AlgebraRole" -> "LinearDenominator",
            "TensorSpace" -> lorentzSpace,
            "MomentumOrder" -> "CumulativeFromFirstEmission"
          |>
        ],
        -1
      ]
    ]
  }]
];

(* Optional source-attachment protocol implementation for Wilson emissions.
   Calculation/Assemble calls these generic private hooks; other operator
   families may add their own assignment implementations without changing the
   assembly core. *)
ClearAll[
  sourceAttachmentSlotID,
  materializeSourceAttachmentAssignment,
  sourceAttachmentRuleID
];

sourceAttachmentSlotID[
  SourceRaySlot[slotID_, _, _Association]
] := slotID;

sourceAttachmentSlotID[slot_Association] := Lookup[
  slot,
  "ID",
  Missing["NotSpecified"]
];

materializeSourceAttachmentAssignment[
  termData_Association,
  assignedRays_List,
  assignment : WilsonEmissionAssignment[lineID_, _, _]
] := Module[{attachments},
  attachments = DeleteCases[
    MapThread[
      Function[{slot, ray},
        If[
          MatchQ[
            sourceAttachmentSlotID[slot],
            {lineID, "GaugeEmission", _}
          ],
          <|
            "SourceSlotID" -> sourceAttachmentSlotID[slot],
            "EdgeLabel" -> ray["EdgeLabel"],
            "Endpoint" -> ray["Endpoint"],
            "Field" -> ray["Field"]
          |>,
          Nothing
        ]
      ],
      {Lookup[termData, "RaySlots", {}], assignedRays}
    ],
    Nothing
  ];
  If[
    attachments === {},
    Nothing,
    <|"Assignment" -> assignment, "Attachments" -> attachments|>
  ]
];

materializeSourceAttachmentAssignment[
  _Association,
  _List,
  assignment_
] := Failure[
  "UnsupportedSourceAttachmentAssignment",
  <|"Assignment" -> assignment|>
];

sourceAttachmentRuleID[
  WilsonEmissionAssignment[_, _, ruleID_]
] := ruleID;

sourceAttachmentRuleID[_] := Missing["NotSpecified"];

