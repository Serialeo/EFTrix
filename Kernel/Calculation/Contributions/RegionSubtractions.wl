(* Calculation-level inclusion-exclusion assembly for region/zero-bin
   subtractions. Region construction lives in Calculation/Contributions/RegionExpansion.wl; this
   file only assigns the mathematically determined subset coefficients. *)

ClearAll[
  regionSubtractionSourceQ,
  regionSubtractionOrder,
  regionSubtractionCoefficient,
  regionSubtractionApplyCoefficient
];

regionSubtractionSourceQ[source_OnShellPhaseSpaceIR] := Module[{metadata},
  metadata = contributionMetadataFor[source];
  AssociationQ[metadata] &&
    SameQ[Lookup[metadata, "SubtractionRegion", "None"], "None"]
];

regionSubtractionOrder[
  OnShellPhaseSpaceIR[_, data_Association]
] := Module[{order},
  order = Lookup[data, "SubtractionOrder", Missing["NotSpecified"]];
  If[
    IntegerQ[order] && Positive[order],
    order,
    Failure[
      "RegionSubtractionOrderRequired",
      <|"SubtractionOrder" -> order, "ContributionData" -> data|>
    ]
  ]
];

regionSubtractionCoefficient[
  contribution_OnShellPhaseSpaceIR
] := Module[{order},
  order = regionSubtractionOrder[contribution];
  If[FailureQ[order], order, (-1)^order]
];

regionSubtractionApplyCoefficient[
  contribution : OnShellPhaseSpaceIR[id_, data_Association],
  coefficient_
] := Module[{expression, signedExpression},
  expression = Lookup[data, "Expression", Missing["NotSpecified"]];
  If[MissingQ[expression],
    Return[Failure[
      "RegionSubtractionExpressionRequired",
      <|"Contribution" -> contribution|>
    ]]
  ];
  (* Multiplication by the inclusion-exclusion sign does not introduce a new
     bound scope.  Renaming the expression alone would disconnect its dummy
     momenta from PhaseSpaceVariables, the measure and the on-shell witnesses.
     Keep the caller's coordinate identities and normalize scalar algebra only. *)
  signedExpression = canonicalizeIR[
    IRProduct[{IRScalar[coefficient], expression}]
  ];
  OnShellPhaseSpaceIR[
    id,
    Join[
      data,
      <|
        "Expression" -> signedExpression,
        "RegionSubtraction" -> <|
          "Coefficient" -> coefficient,
          "Kind" -> Lookup[data, "SubtractionRegion", Missing["NotSpecified"]],
          "Order" -> Lookup[data, "SubtractionOrder", Missing["NotSpecified"]],
          "Targets" -> Lookup[data, "SubtractionTargets", {}]
        |>
      |>
    ]
  ]
];

AssembleRegionSubtractions[
  problem_,
  source_OnShellPhaseSpaceIR
] := Module[{subtractions, signedSubtractions, coefficient},
  If[
    ! regionSubtractionSourceQ[source],
    Return[Failure[
      "OriginalRegionContributionRequired",
      <|"Source" -> source|>
    ]]
  ];
  subtractions = BuildZeroBinContributions[problem, source];
  If[FailureQ[subtractions], Return[subtractions]];
  signedSubtractions = Map[
    Function[contribution,
      coefficient = regionSubtractionCoefficient[contribution];
      If[
        FailureQ[coefficient],
        coefficient,
        regionSubtractionApplyCoefficient[contribution, coefficient]
      ]
    ],
    subtractions
  ];
  If[
    AnyTrue[signedSubtractions, FailureQ],
    Failure[
      "RegionSubtractionAssemblyFailed",
      <|
        "Source" -> source,
        "Subtractions" -> subtractions,
        "SignedSubtractions" -> signedSubtractions
      |>
    ],
    Prepend[signedSubtractions, source]
  ]
];
