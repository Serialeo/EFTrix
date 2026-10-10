ClearAll[
  quarkPropagatorRule,
  gluonPropagatorRule,
  quarkGluonVertexRule,
  threeGluonKinematic,
  threeGluonVertexRule,
  fourGluonVertexRule
];

quarkPropagatorRule[
  ruleID_,
  sector_String,
  antiField_,
  quarkField_
] := Module[{antiSlot, quarkSlot, momentum, antiIndices, quarkIndices},
  antiSlot = fieldSlot[
    {ruleID, "AntiQuark"},
    antiField,
    "Source",
    $antiQuarkIndexSignature
  ];
  quarkSlot = fieldSlot[
    {ruleID, "Quark"},
    quarkField,
    "Target",
    $quarkIndexSignature
  ];
  momentum = <|"Ray" -> quarkSlot["SlotID"]|>;
  antiIndices = antiSlot["Indices"];
  quarkIndices = quarkSlot["Indices"];
  <|"RuleID" -> ruleID, "Propagator" -> <|
      "Slots" -> {antiSlot, quarkSlot},
      "WickContractionOrder" -> {2, 1},
      "SlotSymmetry" -> {{1, 2}},
      "Kernel" -> Inactive[Apply][Times, {
        (I),
        quarkScalarNumerator[sector][momentum],
        fundamentalDelta[
          FirstArgument[antiIndices],
          FirstArgument[quarkIndices]
        ],
        diracSlash[
          quarkSlashMomentum[sector][momentum],
          ObjectPart[quarkIndices, 2],
          ObjectPart[antiIndices, 2]
        ],
        <|"Momentum" -> momentum, "Mass" -> (0), "Multiplicity" -> 1, "Prescription" -> <|"BoundarySign" -> 1|>|>
      }],
      "IndexBindings" -> {},
      "PerturbativeOrder" -> <|"StrongCoupling" -> 0|>,
      "EFTPower" -> 0,
      "TopologyRole" -> "BulkPropagator"
    |>|>
];

gluonPropagatorRule[ruleID_, field_] := Module[
  {sourceSlot, targetSlot, momentum, sourceIndices, targetIndices},
  sourceSlot = fieldSlot[
    {ruleID, "Source"},
    field,
    "Source",
    $gluonIndexSignature
  ];
  targetSlot = fieldSlot[
    {ruleID, "Target"},
    field,
    "Target",
    $gluonIndexSignature
  ];
  momentum = <|"Ray" -> targetSlot["SlotID"]|>;
  sourceIndices = sourceSlot["Indices"];
  targetIndices = targetSlot["Indices"];
  <|"RuleID" -> ruleID, "Propagator" -> <|
      "Slots" -> {sourceSlot, targetSlot},
      "SlotSymmetry" -> {{1, 2}},
      "Kernel" -> Inactive[Apply][Times, {
        (-I),
        metric[FirstArgument[sourceIndices], FirstArgument[targetIndices]],
        adjointDelta[ObjectPart[sourceIndices, 2], ObjectPart[targetIndices, 2]],
        <|"Momentum" -> momentum, "Mass" -> (0), "Multiplicity" -> 1, "Prescription" -> <|"BoundarySign" -> 1|>|>
      }],
      "IndexBindings" -> {},
      "PerturbativeOrder" -> <|"StrongCoupling" -> 0|>,
      "EFTPower" -> 0,
      "TopologyRole" -> "BulkPropagator"
    |>|>
];

quarkGluonVertexRule[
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
  antiSlot = fieldSlot[
    {ruleID, "AntiQuark"},
    antiField,
    "Incoming",
    $antiQuarkIndexSignature
  ];
  quarkSlot = fieldSlot[
    {ruleID, "Quark"},
    quarkField,
    "Incoming",
    $quarkIndexSignature
  ];
  gluonSlot = fieldSlot[
    {ruleID, "Gluon"},
    gluonField,
    "Incoming",
    $gluonIndexSignature
  ];
  antiIndices = antiSlot["Indices"];
  quarkIndices = quarkSlot["Indices"];
  gluonIndices = gluonSlot["Indices"];
  <|"RuleID" -> ruleID, "Interaction" -> <|
      "Slots" -> {antiSlot, quarkSlot, gluonSlot},
      "SlotSymmetry" -> {{1, 2, 3}},
      "Kernel" -> Inactive[Apply][Times, {
        (coefficient StrongCoupling),
        colorGenerator[
          ObjectPart[gluonIndices, 2],
          FirstArgument[antiIndices],
          FirstArgument[quarkIndices]
        ],
        kinematicFunction[
          <|"Ray" -> antiSlot["SlotID"]|>,
          <|"Ray" -> quarkSlot["SlotID"]|>,
          FirstArgument[gluonIndices],
          ObjectPart[antiIndices, 2],
          ObjectPart[quarkIndices, 2]
        ]
      }],
      "IndexBindings" -> {},
      "PerturbativeOrder" -> <|"StrongCoupling" -> 1|>,
      "EFTPower" -> 0,
      "TopologyRole" -> "BulkInteraction"
    |>|>
];

threeGluonKinematic[
  lorentz1_,
  lorentz2_,
  lorentz3_,
  momentum1_,
  momentum2_,
  momentum3_
] := Inactive[Total][{
  Inactive[Apply][Times, {
    metric[lorentz1, lorentz2],
    momentumVector[
      difference[momentum2, momentum1],
      lorentz3
    ]
  }],
  Inactive[Apply][Times, {
    metric[lorentz2, lorentz3],
    momentumVector[
      difference[momentum3, momentum2],
      lorentz1
    ]
  }],
  Inactive[Apply][Times, {
    metric[lorentz3, lorentz1],
    momentumVector[
      difference[momentum1, momentum3],
      lorentz2
    ]
  }]
}];

threeGluonVertexRule[ruleID_, field_] := Module[
  {slots, indices, momenta},
  slots = Map[
    fieldSlot[
      {ruleID, "Gluon", #},
      field,
      "Incoming",
      $gluonIndexSignature
    ] &,
    Range[3]
  ];
  indices = #1["Indices"] & /@ slots;
  momenta = <|"Ray" -> #1["SlotID"]|> & /@ slots;
  <|"RuleID" -> ruleID, "Interaction" -> <|
      "Slots" -> slots,
      "SlotSymmetry" -> {{1, 2, 3}},
      "Kernel" -> Inactive[Apply][Times, {
        (StrongCoupling),
        colorStructureConstant[
          ObjectPart[indices, 1, 2],
          ObjectPart[indices, 2, 2],
          ObjectPart[indices, 3, 2]
        ],
        threeGluonKinematic[
          ObjectPart[indices, 1, 1],
          ObjectPart[indices, 2, 1],
          ObjectPart[indices, 3, 1],
          ObjectPart[momenta, 1],
          ObjectPart[momenta, 2],
          ObjectPart[momenta, 3]
        ]
      }],
      "IndexBindings" -> {},
      "PerturbativeOrder" -> <|"StrongCoupling" -> 1|>,
      "EFTPower" -> 0,
      "TopologyRole" -> "BulkInteraction"
    |>|>
];

fourGluonVertexRule[ruleID_, field_] := Module[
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
    fieldSlot[
      {ruleID, "Gluon", #},
      field,
      "Incoming",
      $gluonIndexSignature
    ] &,
    Range[4]
  ];
  indices = #1["Indices"] & /@ slots;
  dummyLeft = Map[
    <|"IndexLabel" -> {ruleID, "AdjointDummy", #, "Left"}, "IndexSpace" -> ColorAdjointSpace, "Variance" -> "Up", "Scope" -> <|"LocalScope" -> {ruleID, "FourGluonColor"}|>|> &,
    Range[3]
  ];
  dummyRight = Map[
    <|"IndexLabel" -> {ruleID, "AdjointDummy", #, "Right"}, "IndexSpace" -> ColorAdjointSpace, "Variance" -> "Down", "Scope" -> <|"LocalScope" -> {ruleID, "FourGluonColor"}|>|> &,
    Range[3]
  ];
  color12 = Inactive[Apply][Times, {
    colorStructureConstant[
      ObjectPart[indices, 1, 2],
      ObjectPart[indices, 2, 2],
      ObjectPart[dummyLeft, 1]
    ],
    colorStructureConstant[
      ObjectPart[indices, 3, 2],
      ObjectPart[indices, 4, 2],
      ObjectPart[dummyRight, 1]
    ]
  }];
  color13 = Inactive[Apply][Times, {
    colorStructureConstant[
      ObjectPart[indices, 1, 2],
      ObjectPart[indices, 3, 2],
      ObjectPart[dummyLeft, 2]
    ],
    colorStructureConstant[
      ObjectPart[indices, 2, 2],
      ObjectPart[indices, 4, 2],
      ObjectPart[dummyRight, 2]
    ]
  }];
  color14 = Inactive[Apply][Times, {
    colorStructureConstant[
      ObjectPart[indices, 1, 2],
      ObjectPart[indices, 4, 2],
      ObjectPart[dummyLeft, 3]
    ],
    colorStructureConstant[
      ObjectPart[indices, 2, 2],
      ObjectPart[indices, 3, 2],
      ObjectPart[dummyRight, 3]
    ]
  }];
  lorentz12 = Inactive[Total][{
    Inactive[Apply][Times, {
      metric[ObjectPart[indices, 1, 1], ObjectPart[indices, 3, 1]],
      metric[ObjectPart[indices, 2, 1], ObjectPart[indices, 4, 1]]
    }],
    negative@Inactive[Apply][Times, {
      metric[ObjectPart[indices, 1, 1], ObjectPart[indices, 4, 1]],
      metric[ObjectPart[indices, 2, 1], ObjectPart[indices, 3, 1]]
    }]
  }];
  lorentz13 = Inactive[Total][{
    Inactive[Apply][Times, {
      metric[ObjectPart[indices, 1, 1], ObjectPart[indices, 2, 1]],
      metric[ObjectPart[indices, 3, 1], ObjectPart[indices, 4, 1]]
    }],
    negative@Inactive[Apply][Times, {
      metric[ObjectPart[indices, 1, 1], ObjectPart[indices, 4, 1]],
      metric[ObjectPart[indices, 2, 1], ObjectPart[indices, 3, 1]]
    }]
  }];
  lorentz14 = Inactive[Total][{
    Inactive[Apply][Times, {
      metric[ObjectPart[indices, 1, 1], ObjectPart[indices, 2, 1]],
      metric[ObjectPart[indices, 3, 1], ObjectPart[indices, 4, 1]]
    }],
    negative@Inactive[Apply][Times, {
      metric[ObjectPart[indices, 1, 1], ObjectPart[indices, 3, 1]],
      metric[ObjectPart[indices, 2, 1], ObjectPart[indices, 4, 1]]
    }]
  }];
  <|"RuleID" -> ruleID, "Interaction" -> <|
      "Slots" -> slots,
      "SlotSymmetry" -> {{1, 2, 3, 4}},
      "Kernel" -> Inactive[Apply][Times, {
        (-I StrongCoupling^2),
        Inactive[Total][{
          Inactive[Apply][Times, {color12, lorentz12}],
          Inactive[Apply][Times, {color13, lorentz13}],
          Inactive[Apply][Times, {color14, lorentz14}]
        }]
      }],
      "IndexBindings" -> MapThread[
        Function[{from,to},<|"FromIndex"->from,"ToIndex"->to|>],
        {dummyLeft, dummyRight}
      ],
      "PerturbativeOrder" -> <|"StrongCoupling" -> 2|>,
      "EFTPower" -> 0,
      "TopologyRole" -> "BulkInteraction"
    |>|>
];

(* Direct LP projected-quark momentum-space contact rule, m >= 2.
   The m=2 vertex is Fig. 1 of hep-ph/0011336v3 (with g -> -g).
   For an ordered color word the middle gluons carry w^mu and the internal
   labels are p + sum of all gluon momenta to their right. All legs are incoming.
   This is a Feynman-rule template, not an action or derivative evaluator.
   Label inverses use the model's common bulk +i0 convention, including
   both endpoint labels and all internal labels of the ordered chain. *)
ClearAll[collinearContactFamily];
collinearContactFamily[id_, antiField_, quarkField_, gluonField_, v_, w_] := Module[
  {m, leg, inner, anti, quark, gluon, p, pPrime, mu, adj, left, right},
  m = Indexed[Parameters`n, {id}]; leg = {id, "Leg"}; inner = {id, "InnerLeg"};
  anti = fieldSlot[{id, "AntiQuark"}, antiField, "Incoming", $antiQuarkIndexSignature];
  quark = fieldSlot[{id, "Quark"}, quarkField, "Incoming", $quarkIndexSignature];
  gluon[j_] := fieldSlot[{id, "Gluon", j}, gluonField, "Incoming", $gluonIndexSignature];
  mu[j_] := ObjectPart[gluon[j]["Indices"], 1];
  adj[j_] := ObjectPart[gluon[j]["Indices"], 2];
  p = <|"Ray" -> quark["SlotID"]|>;
  pPrime = negative[<|"Ray" -> anti["SlotID"]|>];
  left = Inactive[Total][{
    perpGamma[mu[1], v, w],
    Inactive[Apply][Times, {(-1), perpSlash[pPrime, v, w],
      momentumVector[w, mu[1]],
      collinearLabelInverse[w, pPrime]}]
  }];
  right = Inactive[Total][{
    perpGamma[mu[m], v, w],
    Inactive[Apply][Times, {(-1), momentumVector[w, mu[m]],
      perpSlash[p, v, w],
      collinearLabelInverse[w, p]}]
  }];
  <|"FamilyID" -> id, "Expansion" -> <|
    "MinimumMultiplicity" -> 2, "MultiplicityParameter" -> m,
    "PerturbativeOrderPerMultiplicity" -> <|"StrongCoupling" -> 1|>,
    "RuleTemplate" -> <|
      "Slots" -> {anti, quark, <|"ListIndex" -> leg, "IndexRange" -> {1, m}, "Body" -> gluon[Indexed[Indices`i, {leg}]]|>},
      "SymmetricSlotRange" -> {3, m + 2},
      "Kernel" -> Inactive[Apply][Times, {
        (I/2), ((-1)^(m - 2)), Inactive[Power][(-StrongCoupling), m],
        <|"Tensor" -> "OrderedFundamentalGenerators", "Indices" -> {ObjectPart[anti["Indices"], 1], ObjectPart[quark["Indices"], 1]}, "Arguments" -> {<|"ListIndex" -> leg, "IndexRange" -> {1, m}, "Body" -> adj[Indexed[Indices`i, {leg}]]|>}, "Properties" -> <|"AlgebraRole" -> "LieGeneratorChain", "AlgebraSpace" -> ColorFundamentalSpace,
            "AdjointSpace" -> ColorAdjointSpace, "MatrixSlots" -> {1, 2},
            "GeneratorIndicesArgument" -> 1|>|>,
        <|"ProductIndex" -> leg, "IndexRange" -> {2, m - 1}, "Body" -> momentumVector[w, mu[Indexed[Indices`i, {leg}]]]|>,
        <|"ProductIndex" -> leg, "IndexRange" -> {1, m - 1}, "Body" -> collinearLabelInverse[
          w, Inactive[Total][{p,
            <|"SumIndex" -> inner, "IndexRange" -> {Indexed[Indices`i, {leg}] + 1, m}, "Body" -> <|"Ray" -> {id, "Gluon", Indexed[Indices`i, {inner}]}|>|>}]]|>,
        <|"MatrixSpace" -> DiracSpace, "Indices" -> {ObjectPart[anti["Indices"], 2], ObjectPart[quark["Indices"], 2]}, "Matrix" -> <|"AlgebraSpace" -> DiracSpace, "OrderedFactors" -> {left, right, diracSlashAlgebraElement[w]}|>|>
      }],
      "IndexBindings" -> {}, "EFTPower" -> 0, "TopologyRole" -> "BulkInteraction"
    |>
  |>|>
];

$bulkVertexFamilies = {
  collinearContactFamily["NCollinearQuarkMultiGluon",
    "NCollinearAntiQuark", "NCollinearQuark", "NCollinearGluon", NVector, NBarVector],
  collinearContactFamily["NBarCollinearQuarkMultiGluon",
    "NBarCollinearAntiQuark", "NBarCollinearQuark", "NBarCollinearGluon", NBarVector, NVector]
};

(* Linear covariant-gauge FP rules for iD = i partial - g0 A.
   L_gh = (partial_mu bar c^a)(partial^mu c^a - g0 f^{abc} A_b^mu c^c).
   All vertex momenta are incoming: V = -g0 f^{a b c} p_bar^mu.
   The closed-ghost-loop minus sign is supplied by Grassmann statistics. *)
ClearAll[ghostPropagatorRule, ghostGluonRule];
ghostPropagatorRule[mode_String] := Module[{id, anti, ghost},
  id = mode <> "GhostPropagator";
  anti = fieldSlot[{id, "AntiGhost"}, mode <> "AntiGhost", "Source", $antiGhostIndexSignature];
  ghost = fieldSlot[{id, "Ghost"}, mode <> "Ghost", "Target", $ghostIndexSignature];
  <|"RuleID" -> id, "Propagator" -> <|
    "Slots" -> {anti, ghost}, "WickContractionOrder" -> {2, 1}, "SlotSymmetry" -> {{1, 2}},
    "Kernel" -> Inactive[Apply][Times, {(I),
      adjointDelta[FirstArgument[anti["Indices"]], FirstArgument[ghost["Indices"]]],
      <|"Momentum" -> <|"Ray" -> ghost["SlotID"]|>, "Mass" -> (0), "Multiplicity" -> 1, "Prescription" -> <|"BoundarySign" -> 1|>|>}],
    "IndexBindings" -> {}, "PerturbativeOrder" -> <|"StrongCoupling" -> 0|>,
    "EFTPower" -> 0, "TopologyRole" -> "BulkPropagator"|>|>
];
ghostGluonRule[mode_String] := Module[{id, anti, ghost, gluon},
  id = mode <> "GhostGluonVertex";
  anti = fieldSlot[{id, "AntiGhost"}, mode <> "AntiGhost", "Incoming", $antiGhostIndexSignature];
  ghost = fieldSlot[{id, "Ghost"}, mode <> "Ghost", "Incoming", $ghostIndexSignature];
  gluon = fieldSlot[{id, "Gluon"}, mode <> "Gluon", "Incoming", $gluonIndexSignature];
  <|"RuleID" -> id, "Interaction" -> <|
    "Slots" -> {anti, ghost, gluon}, "SlotSymmetry" -> {{1, 2, 3}},
    "Kernel" -> Inactive[Apply][Times, {(-StrongCoupling),
      colorStructureConstant[FirstArgument[anti["Indices"]], ObjectPart[gluon["Indices"], 2], FirstArgument[ghost["Indices"]]],
      momentumVector[<|"Ray" -> anti["SlotID"]|>, FirstArgument[gluon["Indices"]]]}],
    "IndexBindings" -> {}, "PerturbativeOrder" -> <|"StrongCoupling" -> 1|>,
    "EFTPower" -> 0, "TopologyRole" -> "BulkInteraction"|>|>
];

$bulkPropagatorRules = Join[{
  quarkPropagatorRule[
    "SoftQuarkPropagator",
    "Soft",
    "SoftAntiQuark",
    "SoftQuark"
  ],
  quarkPropagatorRule[
    "NCollinearQuarkPropagator",
    "NCollinear",
    "NCollinearAntiQuark",
    "NCollinearQuark"
  ],
  quarkPropagatorRule[
    "NBarCollinearQuarkPropagator",
    "NBarCollinear",
    "NBarCollinearAntiQuark",
    "NBarCollinearQuark"
  ],
  gluonPropagatorRule["SoftGluonPropagator", "SoftGluon"],
  gluonPropagatorRule[
    "NCollinearGluonPropagator",
    "NCollinearGluon"
  ],
  gluonPropagatorRule[
    "NBarCollinearGluonPropagator",
    "NBarCollinearGluon"
  ]
}, ghostPropagatorRule /@ {"Soft", "NCollinear", "NBarCollinear"}];

$bulkVertexRules = Join[{
  quarkGluonVertexRule[
    "SoftQuarkGluonVertex",
    "SoftAntiQuark",
    "SoftQuark",
    "SoftGluon",
    -I,
    Function[
      {antiMomentum, quarkMomentum, lorentz, antiDirac, quarkDirac},
      diracGamma[lorentz, antiDirac, quarkDirac]
    ]
  ],
  quarkGluonVertexRule[
    "NCollinearQuarkGluonVertex",
    "NCollinearAntiQuark",
    "NCollinearQuark",
    "NCollinearGluon",
    -I,
    Function[
      {antiMomentum, quarkMomentum, lorentz, antiDirac, quarkDirac},
      collinearQuarkGluonKinematic[
        NVector,
        NBarVector,
        antiMomentum,
        quarkMomentum,
        lorentz,
        antiDirac,
        quarkDirac
      ]
    ]
  ],
  quarkGluonVertexRule[
    "NBarCollinearQuarkGluonVertex",
    "NBarCollinearAntiQuark",
    "NBarCollinearQuark",
    "NBarCollinearGluon",
    -I,
    Function[
      {antiMomentum, quarkMomentum, lorentz, antiDirac, quarkDirac},
      collinearQuarkGluonKinematic[
        NBarVector,
        NVector,
        antiMomentum,
        quarkMomentum,
        lorentz,
        antiDirac,
        quarkDirac
      ]
    ]
  ],
  threeGluonVertexRule["SoftThreeGluonVertex", "SoftGluon"],
  threeGluonVertexRule[
    "NCollinearThreeGluonVertex",
    "NCollinearGluon"
  ],
  threeGluonVertexRule[
    "NBarCollinearThreeGluonVertex",
    "NBarCollinearGluon"
  ],
  fourGluonVertexRule["SoftFourGluonVertex", "SoftGluon"],
  fourGluonVertexRule[
    "NCollinearFourGluonVertex",
    "NCollinearGluon"
  ],
  fourGluonVertexRule[
    "NBarCollinearFourGluonVertex",
    "NBarCollinearGluon"
  ]
}, ghostGluonRule /@ {"Soft", "NCollinear", "NBarCollinear"}];
