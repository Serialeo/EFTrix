ClearAll[
  scetIIQuarkPropagatorRule,
  scetIIGluonPropagatorRule,
  scetIIQuarkGluonVertexRule,
  scetIIThreeGluonKinematic,
  scetIIThreeGluonVertexRule,
  scetIIFourGluonVertexRule
];

scetIIQuarkPropagatorRule[
  ruleID_,
  sector_String,
  antiField_,
  quarkField_
] := Module[{antiSlot, quarkSlot, momentum, antiIndices, quarkIndices},
  antiSlot = scetIIFieldSlot[
    {ruleID, "AntiQuark"},
    antiField,
    "Source",
    $scetIIAntiQuarkIndexSignature
  ];
  quarkSlot = scetIIFieldSlot[
    {ruleID, "Quark"},
    quarkField,
    "Target",
    $scetIIQuarkIndexSignature
  ];
  momentum = IRRayMomentum[quarkSlot["SlotID"]];
  antiIndices = antiSlot["Indices"];
  quarkIndices = quarkSlot["Indices"];
  BulkPropagatorRule[
    ruleID,
    <|
      "Slots" -> {antiSlot, quarkSlot},
      "WickContractionOrder" -> {2, 1},
      "SlotSymmetry" -> {{1, 2}},
      "Kernel" -> IRProduct[{
        IRScalar[I],
        scetIIQuarkScalarNumerator[sector][momentum],
        scetIIFundamentalDelta[
          First[antiIndices],
          First[quarkIndices]
        ],
        scetIIDiracSlash[
          scetIIQuarkSlashMomentum[sector][momentum],
          quarkIndices[[2]],
          antiIndices[[2]]
        ],
        IRPropagatorDenominator[
          momentum,
          IRScalar[0],
          1,
          IRPolePrescription[1]
        ]
      }],
      "IndexBindings" -> {},
      "PerturbativeOrder" -> <|"StrongCoupling" -> 0|>,
      "EFTPower" -> 0,
      "TopologyRole" -> "BulkPropagator"
    |>
  ]
];

scetIIGluonPropagatorRule[ruleID_, field_] := Module[
  {sourceSlot, targetSlot, momentum, sourceIndices, targetIndices},
  sourceSlot = scetIIFieldSlot[
    {ruleID, "Source"},
    field,
    "Source",
    $scetIIGluonIndexSignature
  ];
  targetSlot = scetIIFieldSlot[
    {ruleID, "Target"},
    field,
    "Target",
    $scetIIGluonIndexSignature
  ];
  momentum = IRRayMomentum[targetSlot["SlotID"]];
  sourceIndices = sourceSlot["Indices"];
  targetIndices = targetSlot["Indices"];
  BulkPropagatorRule[
    ruleID,
    <|
      "Slots" -> {sourceSlot, targetSlot},
      "SlotSymmetry" -> {{1, 2}},
      "Kernel" -> IRProduct[{
        IRScalar[-I],
        scetIIMetric[First[sourceIndices], First[targetIndices]],
        scetIIAdjointDelta[sourceIndices[[2]], targetIndices[[2]]],
        IRPropagatorDenominator[
          momentum,
          IRScalar[0],
          1,
          IRPolePrescription[1]
        ]
      }],
      "IndexBindings" -> {},
      "PerturbativeOrder" -> <|"StrongCoupling" -> 0|>,
      "EFTPower" -> 0,
      "TopologyRole" -> "BulkPropagator"
    |>
  ]
];

scetIIQuarkGluonVertexRule[
  ruleID_,
  antiField_,
  quarkField_,
  gluonField_,
  coefficient_,
  kinematicFunction_
] := Module[
  {
    antiSlot,
    quarkSlot,
    gluonSlot,
    antiIndices,
    quarkIndices,
    gluonIndices
  },
  antiSlot = scetIIFieldSlot[
    {ruleID, "AntiQuark"},
    antiField,
    "Incoming",
    $scetIIAntiQuarkIndexSignature
  ];
  quarkSlot = scetIIFieldSlot[
    {ruleID, "Quark"},
    quarkField,
    "Incoming",
    $scetIIQuarkIndexSignature
  ];
  gluonSlot = scetIIFieldSlot[
    {ruleID, "Gluon"},
    gluonField,
    "Incoming",
    $scetIIGluonIndexSignature
  ];
  antiIndices = antiSlot["Indices"];
  quarkIndices = quarkSlot["Indices"];
  gluonIndices = gluonSlot["Indices"];
  BulkVertexRule[
    ruleID,
    <|
      "Slots" -> {antiSlot, quarkSlot, gluonSlot},
      "SlotSymmetry" -> {{1, 2, 3}},
      "Kernel" -> IRProduct[{
        IRScalar[coefficient SCETIIStrongCoupling],
        scetIIColorGenerator[
          gluonIndices[[2]],
          First[antiIndices],
          First[quarkIndices]
        ],
        kinematicFunction[
          IRRayMomentum[antiSlot["SlotID"]],
          IRRayMomentum[quarkSlot["SlotID"]],
          First[gluonIndices],
          antiIndices[[2]],
          quarkIndices[[2]]
        ]
      }],
      "IndexBindings" -> {},
      "PerturbativeOrder" -> <|"StrongCoupling" -> 1|>,
      "EFTPower" -> 0,
      "TopologyRole" -> "BulkInteraction"
    |>
  ]
];

scetIIThreeGluonKinematic[
  lorentz1_,
  lorentz2_,
  lorentz3_,
  momentum1_,
  momentum2_,
  momentum3_
] := IRSum[{
  IRProduct[{
    scetIIMetric[lorentz1, lorentz2],
    scetIIMomentumVector[
      scetIIDifference[momentum2, momentum1],
      lorentz3
    ]
  }],
  IRProduct[{
    scetIIMetric[lorentz2, lorentz3],
    scetIIMomentumVector[
      scetIIDifference[momentum3, momentum2],
      lorentz1
    ]
  }],
  IRProduct[{
    scetIIMetric[lorentz3, lorentz1],
    scetIIMomentumVector[
      scetIIDifference[momentum1, momentum3],
      lorentz2
    ]
  }]
}];

scetIIThreeGluonVertexRule[ruleID_, field_] := Module[
  {slots, indices, momenta},
  slots = Map[
    scetIIFieldSlot[
      {ruleID, "Gluon", #},
      field,
      "Incoming",
      $scetIIGluonIndexSignature
    ] &,
    Range[3]
  ];
  indices = #1["Indices"] & /@ slots;
  momenta = IRRayMomentum[#1["SlotID"]] & /@ slots;
  BulkVertexRule[
    ruleID,
    <|
      "Slots" -> slots,
      "SlotSymmetry" -> {{1, 2, 3}},
      "Kernel" -> IRProduct[{
        IRScalar[SCETIIStrongCoupling],
        scetIIColorStructureConstant[
          indices[[1, 2]],
          indices[[2, 2]],
          indices[[3, 2]]
        ],
        scetIIThreeGluonKinematic[
          indices[[1, 1]],
          indices[[2, 1]],
          indices[[3, 1]],
          momenta[[1]],
          momenta[[2]],
          momenta[[3]]
        ]
      }],
      "IndexBindings" -> {},
      "PerturbativeOrder" -> <|"StrongCoupling" -> 1|>,
      "EFTPower" -> 0,
      "TopologyRole" -> "BulkInteraction"
    |>
  ]
];

scetIIFourGluonVertexRule[ruleID_, field_] := Module[
  {
    slots,
    indices,
    dummyLeft,
    dummyRight,
    color12,
    color13,
    color14,
    lorentz12,
    lorentz13,
    lorentz14
  },
  slots = Map[
    scetIIFieldSlot[
      {ruleID, "Gluon", #},
      field,
      "Incoming",
      $scetIIGluonIndexSignature
    ] &,
    Range[4]
  ];
  indices = #1["Indices"] & /@ slots;
  dummyLeft = Map[
    IRIndex[
      {ruleID, "AdjointDummy", #, "Left"},
      SCETIIColorAdjointSpace,
      "Up",
      IRLocalIndexOwner[{ruleID, "FourGluonColor"}]
    ] &,
    Range[3]
  ];
  dummyRight = Map[
    IRIndex[
      {ruleID, "AdjointDummy", #, "Right"},
      SCETIIColorAdjointSpace,
      "Down",
      IRLocalIndexOwner[{ruleID, "FourGluonColor"}]
    ] &,
    Range[3]
  ];
  color12 = IRProduct[{
    scetIIColorStructureConstant[
      indices[[1, 2]],
      indices[[2, 2]],
      dummyLeft[[1]]
    ],
    scetIIColorStructureConstant[
      indices[[3, 2]],
      indices[[4, 2]],
      dummyRight[[1]]
    ]
  }];
  color13 = IRProduct[{
    scetIIColorStructureConstant[
      indices[[1, 2]],
      indices[[3, 2]],
      dummyLeft[[2]]
    ],
    scetIIColorStructureConstant[
      indices[[2, 2]],
      indices[[4, 2]],
      dummyRight[[2]]
    ]
  }];
  color14 = IRProduct[{
    scetIIColorStructureConstant[
      indices[[1, 2]],
      indices[[4, 2]],
      dummyLeft[[3]]
    ],
    scetIIColorStructureConstant[
      indices[[2, 2]],
      indices[[3, 2]],
      dummyRight[[3]]
    ]
  }];
  lorentz12 = IRSum[{
    IRProduct[{
      scetIIMetric[indices[[1, 1]], indices[[3, 1]]],
      scetIIMetric[indices[[2, 1]], indices[[4, 1]]]
    }],
    scetIINegative@IRProduct[{
      scetIIMetric[indices[[1, 1]], indices[[4, 1]]],
      scetIIMetric[indices[[2, 1]], indices[[3, 1]]]
    }]
  }];
  lorentz13 = IRSum[{
    IRProduct[{
      scetIIMetric[indices[[1, 1]], indices[[2, 1]]],
      scetIIMetric[indices[[3, 1]], indices[[4, 1]]]
    }],
    scetIINegative@IRProduct[{
      scetIIMetric[indices[[1, 1]], indices[[4, 1]]],
      scetIIMetric[indices[[2, 1]], indices[[3, 1]]]
    }]
  }];
  lorentz14 = IRSum[{
    IRProduct[{
      scetIIMetric[indices[[1, 1]], indices[[2, 1]]],
      scetIIMetric[indices[[3, 1]], indices[[4, 1]]]
    }],
    scetIINegative@IRProduct[{
      scetIIMetric[indices[[1, 1]], indices[[3, 1]]],
      scetIIMetric[indices[[2, 1]], indices[[4, 1]]]
    }]
  }];
  BulkVertexRule[
    ruleID,
    <|
      "Slots" -> slots,
      "SlotSymmetry" -> {{1, 2, 3, 4}},
      "Kernel" -> IRProduct[{
        IRScalar[-I SCETIIStrongCoupling^2],
        IRSum[{
          IRProduct[{color12, lorentz12}],
          IRProduct[{color13, lorentz13}],
          IRProduct[{color14, lorentz14}]
        }]
      }],
      "IndexBindings" -> MapThread[
        IRIndexBinding,
        {dummyLeft, dummyRight}
      ],
      "PerturbativeOrder" -> <|"StrongCoupling" -> 2|>,
      "EFTPower" -> 0,
      "TopologyRole" -> "BulkInteraction"
    |>
  ]
];

(* Direct LP projected-quark momentum-space contact rule, m >= 2.
   The m=2 vertex is Fig. 1 of hep-ph/0011336v3 (with g -> -g).
   For an ordered color word the middle gluons carry w^mu and the internal
   labels are p + sum of all gluon momenta to their right. All legs are incoming.
   This is a Feynman-rule template, not an action or derivative evaluator.
   Label inverses act on nonzero large labels; they are not Feynman propagators. *)
ClearAll[scetIICollinearContactFamily];
scetIICollinearContactFamily[id_, antiField_, quarkField_, gluonField_, v_, w_] := Module[
  {m, leg, inner, anti, quark, gluon, p, pPrime, mu, adj, left, right},
  m = EmissionParameter[id]; leg = {id, "Leg"}; inner = {id, "InnerLeg"};
  anti = scetIIFieldSlot[{id, "AntiQuark"}, antiField, "Incoming", $scetIIAntiQuarkIndexSignature];
  quark = scetIIFieldSlot[{id, "Quark"}, quarkField, "Incoming", $scetIIQuarkIndexSignature];
  gluon[j_] := scetIIFieldSlot[{id, "Gluon", j}, gluonField, "Incoming", $scetIIGluonIndexSignature];
  mu[j_] := gluon[j]["Indices"][[1]];
  adj[j_] := gluon[j]["Indices"][[2]];
  p = IRRayMomentum[quark["SlotID"]];
  pPrime = scetIINegative[IRRayMomentum[anti["SlotID"]]];
  left = IRSum[{
    scetIIPerpGamma[mu[1], v, w],
    IRProduct[{IRScalar[-1], scetIIPerpSlash[pPrime, v, w],
      scetIIMomentumVector[w, mu[1]],
      IRPower[IRScalarProduct[SCETIILorentzSpace, w, pPrime], -1]}]
  }];
  right = IRSum[{
    scetIIPerpGamma[mu[m], v, w],
    IRProduct[{IRScalar[-1], scetIIMomentumVector[w, mu[m]],
      scetIIPerpSlash[p, v, w],
      IRPower[IRScalarProduct[SCETIILorentzSpace, w, p], -1]}]
  }];
  BulkVertexFamily[id, <|
    "MinimumMultiplicity" -> 2, "MultiplicityParameter" -> m,
    "PerturbativeOrderPerMultiplicity" -> <|"StrongCoupling" -> 1|>,
    "RuleTemplate" -> <|
      "Slots" -> {anti, quark, EmissionList[leg, {1, m}, gluon[EmissionIndex[leg]]]},
      "SymmetricSlotRange" -> {3, m + 2},
      "Kernel" -> IRProduct[{
        IRScalar[I/2], IRScalar[(-1)^(m - 2)], IRPower[IRScalar[-SCETIIStrongCoupling], m],
        IRTensor["OrderedFundamentalGenerators",
          {anti["Indices"][[1]], quark["Indices"][[1]]},
          {EmissionList[leg, {1, m}, adj[EmissionIndex[leg]]]},
          <|"AlgebraRole" -> "LieGeneratorChain", "AlgebraSpace" -> SCETIIColorFundamentalSpace,
            "AdjointSpace" -> SCETIIColorAdjointSpace, "MatrixSlots" -> {1, 2},
            "GeneratorIndicesArgument" -> 1|>],
        EmissionProduct[leg, {2, m - 1}, scetIIMomentumVector[w, mu[EmissionIndex[leg]]]],
        EmissionProduct[leg, {1, m - 1}, IRPower[
          IRScalarProduct[SCETIILorentzSpace, w, IRSum[{p,
            EmissionSum[inner, {EmissionIndex[leg] + 1, m},
              IRRayMomentum[{id, "Gluon", EmissionIndex[inner]}]]}]], -1]],
        IRMatrixElement[SCETIIDiracSpace,
          {anti["Indices"][[2]], quark["Indices"][[2]]},
          IRNCProduct[SCETIIDiracSpace, {left, right, scetIIDiracSlashAlgebraElement[w]}]]
      }],
      "IndexBindings" -> {}, "EFTPower" -> 0, "TopologyRole" -> "BulkInteraction",
      "AllRayMomentaIncoming" -> True,
      "DefinitionSource" -> "LPProjectedCollinearQuarkMultiGluon",
      "LabelInverseConvention" -> "NonzeroLargeLabelInverse",
      "Direction" -> v, "ConjugateDirection" -> w
    |>
  |>]
];

$scetIIBulkVertexFamilies = {
  scetIICollinearContactFamily["NCollinearQuarkMultiGluon",
    "NCollinearAntiQuark", "NCollinearQuark", "NCollinearGluon", SCETIINVector, SCETIINBarVector],
  scetIICollinearContactFamily["NBarCollinearQuarkMultiGluon",
    "NBarCollinearAntiQuark", "NBarCollinearQuark", "NBarCollinearGluon", SCETIINBarVector, SCETIINVector]
};

(* Linear covariant-gauge FP rules for iD = i partial - g0 A.
   L_gh = (partial_mu bar c^a)(partial^mu c^a - g0 f^{abc} A_b^mu c^c).
   All vertex momenta are incoming: V = -g0 f^{a b c} p_bar^mu.
   The closed-ghost-loop minus sign is supplied by Grassmann statistics. *)
ClearAll[scetIIGhostPropagatorRule, scetIIGhostGluonRule];
scetIIGhostPropagatorRule[mode_String] := Module[{id, anti, ghost},
  id = mode <> "GhostPropagator";
  anti = scetIIFieldSlot[{id, "AntiGhost"}, mode <> "AntiGhost", "Source", $scetIIAntiGhostIndexSignature];
  ghost = scetIIFieldSlot[{id, "Ghost"}, mode <> "Ghost", "Target", $scetIIGhostIndexSignature];
  BulkPropagatorRule[id, <|
    "Slots" -> {anti, ghost}, "WickContractionOrder" -> {2, 1}, "SlotSymmetry" -> {{1, 2}},
    "Kernel" -> IRProduct[{IRScalar[I],
      scetIIAdjointDelta[First[anti["Indices"]], First[ghost["Indices"]]],
      IRPropagatorDenominator[IRRayMomentum[ghost["SlotID"]], IRScalar[0], 1, IRPolePrescription[1]]}],
    "IndexBindings" -> {}, "PerturbativeOrder" -> <|"StrongCoupling" -> 0|>,
    "EFTPower" -> 0, "TopologyRole" -> "BulkPropagator"|>]
];
scetIIGhostGluonRule[mode_String] := Module[{id, anti, ghost, gluon},
  id = mode <> "GhostGluonVertex";
  anti = scetIIFieldSlot[{id, "AntiGhost"}, mode <> "AntiGhost", "Incoming", $scetIIAntiGhostIndexSignature];
  ghost = scetIIFieldSlot[{id, "Ghost"}, mode <> "Ghost", "Incoming", $scetIIGhostIndexSignature];
  gluon = scetIIFieldSlot[{id, "Gluon"}, mode <> "Gluon", "Incoming", $scetIIGluonIndexSignature];
  BulkVertexRule[id, <|
    "Slots" -> {anti, ghost, gluon}, "SlotSymmetry" -> {{1, 2, 3}},
    "Kernel" -> IRProduct[{IRScalar[-SCETIIStrongCoupling],
      scetIIColorStructureConstant[First[anti["Indices"]], gluon["Indices"][[2]], First[ghost["Indices"]]],
      scetIIMomentumVector[IRRayMomentum[anti["SlotID"]], First[gluon["Indices"]]]}],
    "IndexBindings" -> {}, "PerturbativeOrder" -> <|"StrongCoupling" -> 1|>,
    "EFTPower" -> 0, "TopologyRole" -> "BulkInteraction"|>]
];

$scetIIBulkPropagatorRules = Join[{
  scetIIQuarkPropagatorRule[
    "SoftQuarkPropagator",
    "Soft",
    "SoftAntiQuark",
    "SoftQuark"
  ],
  scetIIQuarkPropagatorRule[
    "NCollinearQuarkPropagator",
    "NCollinear",
    "NCollinearAntiQuark",
    "NCollinearQuark"
  ],
  scetIIQuarkPropagatorRule[
    "NBarCollinearQuarkPropagator",
    "NBarCollinear",
    "NBarCollinearAntiQuark",
    "NBarCollinearQuark"
  ],
  scetIIGluonPropagatorRule["SoftGluonPropagator", "SoftGluon"],
  scetIIGluonPropagatorRule[
    "NCollinearGluonPropagator",
    "NCollinearGluon"
  ],
  scetIIGluonPropagatorRule[
    "NBarCollinearGluonPropagator",
    "NBarCollinearGluon"
  ]
}, scetIIGhostPropagatorRule /@ {"Soft", "NCollinear", "NBarCollinear"}];

$scetIIBulkVertexRules = Join[{
  scetIIQuarkGluonVertexRule[
    "SoftQuarkGluonVertex",
    "SoftAntiQuark",
    "SoftQuark",
    "SoftGluon",
    -I,
    Function[
      {antiMomentum, quarkMomentum, lorentz, antiDirac, quarkDirac},
      scetIIDiracGamma[lorentz, antiDirac, quarkDirac]
    ]
  ],
  scetIIQuarkGluonVertexRule[
    "NCollinearQuarkGluonVertex",
    "NCollinearAntiQuark",
    "NCollinearQuark",
    "NCollinearGluon",
    -I,
    Function[
      {antiMomentum, quarkMomentum, lorentz, antiDirac, quarkDirac},
      scetIICollinearQuarkGluonKinematic[
        SCETIINVector,
        SCETIINBarVector,
        antiMomentum,
        quarkMomentum,
        lorentz,
        antiDirac,
        quarkDirac
      ]
    ]
  ],
  scetIIQuarkGluonVertexRule[
    "NBarCollinearQuarkGluonVertex",
    "NBarCollinearAntiQuark",
    "NBarCollinearQuark",
    "NBarCollinearGluon",
    -I,
    Function[
      {antiMomentum, quarkMomentum, lorentz, antiDirac, quarkDirac},
      scetIICollinearQuarkGluonKinematic[
        SCETIINBarVector,
        SCETIINVector,
        antiMomentum,
        quarkMomentum,
        lorentz,
        antiDirac,
        quarkDirac
      ]
    ]
  ],
  scetIIThreeGluonVertexRule["SoftThreeGluonVertex", "SoftGluon"],
  scetIIThreeGluonVertexRule[
    "NCollinearThreeGluonVertex",
    "NCollinearGluon"
  ],
  scetIIThreeGluonVertexRule[
    "NBarCollinearThreeGluonVertex",
    "NBarCollinearGluon"
  ],
  scetIIFourGluonVertexRule["SoftFourGluonVertex", "SoftGluon"],
  scetIIFourGluonVertexRule[
    "NCollinearFourGluonVertex",
    "NCollinearGluon"
  ],
  scetIIFourGluonVertexRule[
    "NBarCollinearFourGluonVertex",
    "NBarCollinearGluon"
  ]
}, scetIIGhostGluonRule /@ {"Soft", "NCollinear", "NBarCollinear"}];

