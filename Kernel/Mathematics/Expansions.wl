(* Generic homogeneous region expansion.  This file knows mathematical IR
   structure only; EFT region definitions and phase-space application live in
   Physics and Calculation respectively. *)

ClearAll[
  regionExpansionData,
  regionExpansionScalingPairs,
  regionExpansionScalingPower,
  regionExpansionDependsQ,
  regionExpansionDecision,
  regionExpansionNormalizeCoefficient,
  regionExpansionCleanSum,
  regionExpansionVectorValuedQ,
  regionExpansionVectorFactorization,
  regionExpansionExpandScalarProduct,
  regionExpansionZeroQ,
  regionExpansionExactZeroQ,
  regionExpansionMinimum,
  regionExpansionResult,
  regionExpansionLeading,
  regionExpansionLeadingSum,
  regionExpansionLeadingProduct,
  regionExpansionLeadingPower,
  regionExpansionExpandValue,
  ExpandRegion
];

regionExpansionData[ScalingRegion[_, data_Association]] := data;
regionExpansionData[_] := $Failed;

regionExpansionScalingPairs[region_ScalingRegion] := Module[{rules},
  rules = Lookup[regionExpansionData[region], "ScalingRules", Missing["NotSpecified"]];
  If[! MatchQ[rules, {(_Rule | _RuleDelayed)...}], Return[$Failed]];
  rules /. {
    Rule[left_, right_] :> {HoldComplete[left], right},
    RuleDelayed[left_, right_] :> {HoldComplete[left], right}
  }
];

regionExpansionScalingPower[expr_, pairs_List] := Module[{match},
  match = SelectFirst[pairs, SameQ[First[#], HoldComplete[expr]] &, Missing["NotScaled"]];
  If[MissingQ[match], match, Last[match]]
];

regionExpansionDependsQ[expr_, pairs_List] := AnyTrue[
  pairs,
  Function[pair, ! FreeQ[Unevaluated[expr], ReleaseHold[First[pair]]]]
];

regionExpansionDecision[relation_, assumptions_] := TrueQ@Quiet@Check[
  FullSimplify[relation, Assumptions -> assumptions],
  False
];

regionExpansionCleanSum[terms_List] := Module[{nonzero},
  nonzero = DeleteCases[terms, IRScalar[0]];
  Which[
    nonzero === {}, IRScalar[0],
    Length[nonzero] === 1, First[nonzero],
    True, IRSum[nonzero]
  ]
];

regionExpansionVectorValuedQ[_IRMomentum] := True;
regionExpansionVectorValuedQ[IRSum[terms_List]] :=
  terms =!= {} && AllTrue[terms, regionExpansionVectorValuedQ];
regionExpansionVectorValuedQ[IRProduct[factors_List]] :=
  Count[regionExpansionVectorValuedQ /@ factors, True] === 1;
regionExpansionVectorValuedQ[_] := False;

regionExpansionVectorFactorization[expr_IRMomentum] :=
  {IRScalar[1], expr};
regionExpansionVectorFactorization[expr_IRProduct] := Module[
  {factors, positions},
  factors = expr[[1]];
  positions = Flatten@Position[
    regionExpansionVectorValuedQ /@ factors,
    True,
    {1}
  ];
  If[Length[positions] =!= 1, Return[{IRScalar[1], expr}]];
  {
    If[
      Length[factors] === 1,
      IRScalar[1],
      IRProduct[Delete[factors, First[positions]]]
    ],
    factors[[First[positions]]]
  }
];
regionExpansionVectorFactorization[expr_] := {IRScalar[1], expr};

regionExpansionExpandScalarProduct[space_, left_, right_] := Module[
  {factorization, coefficient, vector},
  Which[
    Head[left] === IRSum,
      regionExpansionCleanSum[
        regionExpansionExpandScalarProduct[space, #, right] & /@ left[[1]]
      ],
    Head[right] === IRSum,
      regionExpansionCleanSum[
        regionExpansionExpandScalarProduct[space, left, #] & /@ right[[1]]
      ],
    Head[left] === IRProduct,
      factorization = regionExpansionVectorFactorization[left];
      coefficient = First[factorization];
      vector = Last[factorization];
      If[
        ! SameQ[vector, left],
        IRProduct[{
          coefficient,
          regionExpansionExpandScalarProduct[space, vector, right]
        }],
        IRScalarProduct[space, left, right]
      ],
    Head[right] === IRProduct,
      factorization = regionExpansionVectorFactorization[right];
      coefficient = First[factorization];
      vector = Last[factorization];
      If[
        ! SameQ[vector, right],
        IRProduct[{
          coefficient,
          regionExpansionExpandScalarProduct[space, left, vector]
        }],
        IRScalarProduct[space, left, right]
      ],
    True,
      IRScalarProduct[space, left, right]
  ]
];

regionExpansionNormalizeCoefficient[coefficient_] := Quiet@Check[
  canonicalizeIR[ReduceLorentzAlgebraIR[FixedPoint[
    Function[value,
      value /. {
        IRPower[IRScalar[0], IRScalar[n_?Positive]] :> IRScalar[0],
        IRPower[IRScalar[0], n_?Positive] :> IRScalar[0],
        IRScalarProduct[_, IRScalar[0], _] :> IRScalar[0],
        IRScalarProduct[_, _, IRScalar[0]] :> IRScalar[0],
        IRProduct[factors_List] /; MemberQ[factors, IRScalar[0]] :> IRScalar[0],
        IRProduct[{IRScalar[-1], IRSum[terms_List]}] :>
          IRSum[(IRProduct[{IRScalar[-1], #}] &) /@ terms]
      }
    ],
    coefficient
  ]]],
  Quiet@Check[canonicalizeIR[coefficient], coefficient]
];

regionExpansionExactZeroQ[expression_] := Module[{algebraic},
  algebraic = FixedPoint[ReplaceAll[{
    IRScalar[v_] :> v, IRSum[t_List] :> Total[t],
    IRProduct[f_List] :> Times @@ f, IRPower[b_, e_] :> b^e
  }], expression];
  SameQ[Quiet[Check[Together[algebraic], algebraic]], 0]
];

regionExpansionZeroQ[coefficient_] := Module[{normalized},
  normalized = regionExpansionNormalizeCoefficient[coefficient];
  SameQ[normalized, 0] || SameQ[normalized, IRScalar[0]] ||
    regionExpansionExactZeroQ[normalized]
];

regionExpansionMinimum[orders_List, assumptions_] := Module[{minimum, relation},
  If[orders === {}, Return[$Failed]];
  minimum = First[orders];
  Do[
    relation = Which[
      SameQ[order, minimum] || regionExpansionDecision[order == minimum, assumptions],
        "Equal",
      regionExpansionDecision[order < minimum, assumptions],
        "Less",
      regionExpansionDecision[minimum < order, assumptions],
        "Greater",
      True,
        "Undetermined"
    ];
    Switch[relation,
      "Less", minimum = order,
      "Equal" | "Greater", Null,
      _, Return[$Failed]
    ],
    {order, Rest[orders]}
  ];
  minimum
];

regionExpansionResult[power_, coefficient_] := <|
  "Status" -> "Accepted",
  "Power" -> power,
  "Coefficient" -> coefficient
|>;

regionExpansionLeadingSum[terms_List, constructor_, region_, pairs_, assumptions_, leadingRules_] := Module[
  {expanded, nonzero, minimum, selected, coefficient, full},
  expanded = regionExpansionLeading[#, region, pairs, assumptions, leadingRules] & /@ terms;
  If[AnyTrue[expanded, Lookup[#, "Status", "Rejected"] =!= "Accepted" &],
    Return[<|"Status" -> "Rejected", "Reason" -> "TermExpansionFailed", "Terms" -> expanded|>]
  ];
  nonzero = Select[expanded, ! regionExpansionZeroQ[Lookup[#, "Coefficient", IRScalar[0]]] &];
  If[nonzero === {}, Return[regionExpansionResult[0, IRScalar[0]]]];
  minimum = regionExpansionMinimum[Lookup[nonzero, "Power"], assumptions];
  If[minimum === $Failed,
    Return[<|"Status" -> "Rejected", "Reason" -> "RegionPowerOrderingUndetermined", "Terms" -> nonzero|>]
  ];
  selected = Pick[
    nonzero,
    regionExpansionDecision[# == minimum, assumptions] & /@ Lookup[nonzero, "Power"],
    True
  ];
  coefficient = constructor[Lookup[selected, "Coefficient"]];
  coefficient = regionExpansionNormalizeCoefficient[coefficient];
  If[regionExpansionZeroQ[coefficient],
    (* Exact cancellation of the full sum is different from cancellation of
       only its leading terms. Use formal ring operations, not a numerical
       zero test, before certifying the former. The latter remains unresolved. *)
    full = regionExpansionNormalizeCoefficient[constructor[terms]];
    If[regionExpansionExactZeroQ[full], Return[regionExpansionResult[0, IRScalar[0]]]];
    Return[<|"Status" -> "Rejected", "Reason" -> "LeadingTermsCancel",
      "Source" -> full, "Terms" -> expanded|>]
  ];
  regionExpansionResult[minimum, coefficient]
];

regionExpansionLeadingProduct[factors_List, constructor_, region_, pairs_, assumptions_, leadingRules_] := Module[
  {expanded, coefficient},
  expanded = regionExpansionLeading[#, region, pairs, assumptions, leadingRules] & /@ factors;
  If[AnyTrue[expanded, Lookup[#, "Status", "Rejected"] =!= "Accepted" &],
    Return[<|"Status" -> "Rejected", "Reason" -> "FactorExpansionFailed", "Factors" -> expanded|>]
  ];
  coefficient = constructor[Lookup[expanded, "Coefficient"]];
  coefficient = regionExpansionNormalizeCoefficient[coefficient];
  regionExpansionResult[Total[Lookup[expanded, "Power"]], coefficient]
];

regionExpansionLeadingPower[base_, exponent_, region_, pairs_, assumptions_, leadingRules_, constructor_] := Module[
  {baseExpansion, exponentExpansion, exponentValue},
  baseExpansion = regionExpansionLeading[base, region, pairs, assumptions, leadingRules];
  exponentExpansion = regionExpansionLeading[exponent, region, pairs, assumptions, leadingRules];
  If[Lookup[baseExpansion, "Status", "Rejected"] =!= "Accepted", Return[baseExpansion]];
  If[Lookup[exponentExpansion, "Status", "Rejected"] =!= "Accepted", Return[exponentExpansion]];
  If[! regionExpansionDecision[exponentExpansion["Power"] == 0, assumptions],
    Return[<|"Status" -> "Rejected", "Reason" -> "RegionDependentExponent"|>]
  ];
  exponentValue = Replace[exponentExpansion["Coefficient"], IRScalar[value_] :> value];
  regionExpansionResult[
    baseExpansion["Power"] exponentValue,
    constructor[baseExpansion["Coefficient"], exponentExpansion["Coefficient"]]
  ]
];

regionExpansionLeading[expr_, region_, pairs_, assumptions_, leadingRules_] := Module[
  {scaledPower, custom, expanded, metadata, direction, momentum, prescription,
   space, scalar, definition, mass, propagatorPower, spaces, tensorID,
   indices, arguments, argumentStructure, argumentExpansions, argumentPowers,
   expandedScalarProduct, integrationVariables,
   integrationDomains, integrationIntegrand, integrationProperties},
  scaledPower = regionExpansionScalingPower[Unevaluated[expr], pairs];
  If[! MissingQ[scaledPower], Return[regionExpansionResult[scaledPower, expr]]];

  custom = Replace[Unevaluated[expr], leadingRules, {0}];
  If[MatchQ[custom, RegionLeadingTerm[_, _]],
    Return[regionExpansionResult[custom[[1]], custom[[2]]]]
  ];

  If[! regionExpansionDependsQ[Unevaluated[expr], pairs],
    Return[regionExpansionResult[0, expr]]
  ];

  Which[
    Head[Unevaluated[expr]] === IRSum,
      regionExpansionLeadingSum[expr[[1]], IRSum[#] &, region, pairs, assumptions, leadingRules],
    Head[Unevaluated[expr]] === Plus,
      regionExpansionLeadingSum[List @@ expr, Total, region, pairs, assumptions, leadingRules],
    Head[Unevaluated[expr]] === IRProduct,
      regionExpansionLeadingProduct[expr[[1]], IRProduct[#] &, region, pairs, assumptions, leadingRules],
    Head[Unevaluated[expr]] === Times,
      regionExpansionLeadingProduct[List @@ expr, Times @@ # &, region, pairs, assumptions, leadingRules],
    Head[Unevaluated[expr]] === IRNCProduct,
      expanded = regionExpansionLeadingProduct[expr[[2]], IRNCProduct[expr[[1]], #] &, region, pairs, assumptions, leadingRules];
      expanded,
    Head[Unevaluated[expr]] === IRPower,
      regionExpansionLeadingPower[expr[[1]], expr[[2]], region, pairs, assumptions, leadingRules, IRPower],
    Head[Unevaluated[expr]] === Power,
      regionExpansionLeadingPower[expr[[1]], expr[[2]], region, pairs, assumptions, leadingRules, Power],
    Head[Unevaluated[expr]] === IRScalarProduct,
      expandedScalarProduct = regionExpansionNormalizeCoefficient[
        regionExpansionExpandScalarProduct[expr[[1]], expr[[2]], expr[[3]]]
      ];
      If[
        ! SameQ[expandedScalarProduct, expr],
        regionExpansionLeading[
          expandedScalarProduct,
          region,
          pairs,
          assumptions,
          leadingRules
        ],
        regionExpansionLeadingProduct[{expr[[2]], expr[[3]]},
          IRScalarProduct[expr[[1]], #[[1]], #[[2]]] &, region, pairs, assumptions, leadingRules]
      ],
    Head[Unevaluated[expr]] === IRCutStateOperator,
      If[regionExpansionDependsQ[{expr[[1]], expr[[3]]}, pairs],
        Return[<|"Status" -> "Rejected", "Reason" -> "ScalingStateMatrixRequiresDefinition", "Source" -> expr|>]];
      expanded = regionExpansionLeading[expr[[2]], region, pairs, assumptions, leadingRules];
      If[Lookup[expanded, "Status", "Rejected"] =!= "Accepted", expanded,
        regionExpansionResult[expanded["Power"],
          IRCutStateOperator[expr[[1]], expanded["Coefficient"], expr[[3]]]]],
    Head[Unevaluated[expr]] === IRDeclaredIntegral,
      integrationVariables = expr[[1]];
      integrationDomains = expr[[2]];
      integrationIntegrand = expr[[3]];
      integrationProperties = expr[[4]];
      If[
        AnyTrue[
          integrationVariables,
          regionExpansionDependsQ[#, pairs] &
        ] || regionExpansionDependsQ[integrationDomains, pairs],
        Return[<|
          "Status" -> "Rejected",
          "Reason" -> "RegionDependentIntegralMeasure",
          "Source" -> expr
        |>]
      ];
      expanded = regionExpansionLeading[
        integrationIntegrand,
        region,
        pairs,
        assumptions,
        leadingRules
      ];
      If[
        Lookup[expanded, "Status", "Rejected"] =!= "Accepted",
        expanded,
        regionExpansionResult[
          expanded["Power"],
          IRDeclaredIntegral[
            integrationVariables,
            integrationDomains,
            expanded["Coefficient"],
            integrationProperties
          ]
        ]
      ],
    MatchQ[Unevaluated[expr], IRTensor["EikonalLinearDenominator", {}, {_, _, _IRPolePrescription}, _Association]],
      direction = expr[[3, 1]];
      momentum = expr[[3, 2]];
      prescription = expr[[3, 3]];
      metadata = expr[[4]];
      space = Replace[direction, IRMomentum[_, vectorSpace_] :> vectorSpace];
      expanded = regionExpansionLeading[
        IRScalarProduct[space, direction, momentum],
        region, pairs, assumptions, leadingRules
      ];
      If[Lookup[expanded, "Status", "Rejected"] =!= "Accepted", expanded,
        regionExpansionResult[
          expanded["Power"],
          IRTensor["EikonalScalarDenominator", {},
            {expanded["Coefficient"], prescription},
            Join[metadata, <|"RegionExpandedFrom" -> "EikonalLinearDenominator"|>]]
        ]
      ],
    MatchQ[Unevaluated[expr], IRTensor["EikonalScalarDenominator", {}, {_, _IRPolePrescription}, _Association]],
      scalar = expr[[3, 1]];
      prescription = expr[[3, 2]];
      metadata = expr[[4]];
      expanded = regionExpansionLeading[scalar, region, pairs, assumptions, leadingRules];
      If[Lookup[expanded, "Status", "Rejected"] =!= "Accepted", expanded,
        regionExpansionResult[
          expanded["Power"],
          IRTensor["EikonalScalarDenominator", {}, {expanded["Coefficient"], prescription}, metadata]
        ]
      ],
    MatchQ[Unevaluated[expr], IRTensor[_, _List, _List, _Association]] &&
        KeyExistsQ[expr[[4]], "Definition"],
      tensorID = expr[[1]];
      indices = expr[[2]];
      arguments = expr[[3]];
      metadata = expr[[4]];
      definition = metadata["Definition"];
      expanded = regionExpansionLeading[
        definition,
        region,
        pairs,
        assumptions,
        leadingRules
      ];
      If[Lookup[expanded, "Status", "Rejected"] =!= "Accepted", Return[expanded]];
      argumentExpansions =
        regionExpansionLeading[#, region, pairs, assumptions, leadingRules] & /@ arguments;
      If[AnyTrue[argumentExpansions, Lookup[#, "Status", "Rejected"] =!= "Accepted" &],
        Return[<|
          "Status" -> "Rejected",
          "Reason" -> "TensorArgumentExpansionFailed",
          "Source" -> expr,
          "Arguments" -> argumentExpansions
        |>]
      ];
      regionExpansionResult[
        expanded["Power"],
        IRTensor[
          tensorID,
          indices,
          Lookup[argumentExpansions, "Coefficient"],
          Join[metadata, <|"Definition" -> expanded["Coefficient"]|>]
        ]
      ],
    MatchQ[Unevaluated[expr], IRTensor[_, _List, _List, _Association]] &&
        KeyExistsQ[expr[[4]], "ArgumentStructure"],
      tensorID = expr[[1]];
      indices = expr[[2]];
      arguments = expr[[3]];
      metadata = expr[[4]];
      argumentStructure = metadata["ArgumentStructure"];
      If[
        ! MatchQ[argumentStructure, {("Linear" | "Invariant")...}] ||
          Length[argumentStructure] =!= Length[arguments],
        Return[<|
          "Status" -> "Rejected",
          "Reason" -> "InvalidTensorArgumentStructure",
          "Source" -> expr
        |>]
      ];
      argumentExpansions =
        regionExpansionLeading[#, region, pairs, assumptions, leadingRules] & /@
          arguments;
      If[
        AnyTrue[
          argumentExpansions,
          Lookup[#, "Status", "Rejected"] =!= "Accepted" &
        ],
        Return[<|
          "Status" -> "Rejected",
          "Reason" -> "TensorArgumentExpansionFailed",
          "Source" -> expr,
          "Arguments" -> argumentExpansions
        |>]
      ];
      argumentPowers = MapThread[
        Function[{structure, expansion},
          Which[
            structure === "Linear",
              expansion["Power"],
            structure === "Invariant" &&
              regionExpansionDecision[expansion["Power"] == 0, assumptions],
              0,
            True,
              Missing["InvariantTensorArgumentScales", expansion]
          ]
        ],
        {argumentStructure, argumentExpansions}
      ];
      If[
        AnyTrue[argumentPowers, MissingQ],
        Return[<|
          "Status" -> "Rejected",
          "Reason" -> "InvariantTensorArgumentScales",
          "Source" -> expr,
          "Arguments" -> argumentExpansions
        |>]
      ];
      regionExpansionResult[
        Total[argumentPowers],
        IRTensor[
          tensorID,
          indices,
          Lookup[argumentExpansions, "Coefficient"],
          metadata
        ]
      ],
    Head[Unevaluated[expr]] === IRScalarPropagatorDenominator,
      scalar = expr[[1]];
      propagatorPower = Replace[expr[[2]], IRScalar[value_] :> value];
      prescription = expr[[3]];
      expanded = regionExpansionLeading[
        scalar,
        region,
        pairs,
        assumptions,
        leadingRules
      ];
      If[
        Lookup[expanded, "Status", "Rejected"] =!= "Accepted",
        expanded,
        regionExpansionResult[
          -propagatorPower expanded["Power"],
          IRScalarPropagatorDenominator[
            expanded["Coefficient"],
            propagatorPower,
            prescription
          ]
        ]
      ],
    Head[Unevaluated[expr]] === IRPropagatorDenominator,
      momentum = expr[[1]];
      mass = expr[[2]];
      propagatorPower = Replace[expr[[3]], IRScalar[value_] :> value];
      prescription = expr[[4]];
      spaces = DeleteDuplicates@Cases[{momentum}, IRMomentum[_, vectorSpace_] :> vectorSpace, Infinity];
      If[Length[spaces] =!= 1,
        Return[<|"Status" -> "Rejected", "Reason" -> "PropagatorRegionStructureUndetermined", "Source" -> expr|>]
      ];
      scalar = IRSum[{
        IRScalarProduct[First[spaces], momentum, momentum],
        IRProduct[{IRScalar[-1], IRPower[mass, IRScalar[2]]}]
      }];
      expanded = regionExpansionLeading[scalar, region, pairs, assumptions, leadingRules];
      If[Lookup[expanded, "Status", "Rejected"] =!= "Accepted", expanded,
        regionExpansionResult[
          -propagatorPower expanded["Power"],
          IRScalarPropagatorDenominator[expanded["Coefficient"], propagatorPower, prescription]
        ]
      ],
    Head[Unevaluated[expr]] === IRExp || Head[Unevaluated[expr]] === Exp,
      expanded = regionExpansionLeading[expr[[1]], region, pairs, assumptions, leadingRules];
      If[Lookup[expanded, "Status", "Rejected"] =!= "Accepted", Return[expanded]];
      Which[
        regionExpansionDecision[expanded["Power"] > 0, assumptions],
          regionExpansionResult[0, If[Head[Unevaluated[expr]] === IRExp, IRScalar[1], 1]],
        regionExpansionDecision[expanded["Power"] == 0, assumptions],
          regionExpansionResult[0, Head[Unevaluated[expr]][expanded["Coefficient"]]],
        True,
          <|"Status" -> "Rejected", "Reason" -> "EssentialRegionExponential", "Source" -> expr|>
      ],
    Head[Unevaluated[expr]] === IRAbs || Head[Unevaluated[expr]] === Abs,
      expanded = regionExpansionLeading[expr[[1]], region, pairs, assumptions, leadingRules];
      If[Lookup[expanded, "Status", "Rejected"] =!= "Accepted", expanded,
        regionExpansionResult[expanded["Power"], Head[Unevaluated[expr]][expanded["Coefficient"]]]
      ],
    Head[Unevaluated[expr]] === IRTheta,
      expanded = regionExpansionLeading[expr[[1]], region, pairs, assumptions, leadingRules];
      If[Lookup[expanded, "Status", "Rejected"] =!= "Accepted", expanded,
        regionExpansionResult[0, IRTheta[expanded["Coefficient"]]]
      ],
    Head[Unevaluated[expr]] === IRDelta,
      expanded = regionExpansionLeading[expr[[1]], region, pairs, assumptions, leadingRules];
      If[Lookup[expanded, "Status", "Rejected"] =!= "Accepted", expanded,
        regionExpansionResult[-expanded["Power"], IRDelta[expanded["Coefficient"]]]
      ],
    Head[Unevaluated[expr]] === IRPositionDifference,
      regionExpansionLeadingSum[
        {expr[[1]], IRProduct[{IRScalar[-1], expr[[2]]}]},
        IRSum[#] &,
        region, pairs, assumptions, leadingRules
      ],
    True,
      <|"Status" -> "Rejected", "Reason" -> "UnsupportedRegionDependentNode", "Source" -> expr|>
  ]
];

regionExpansionExpandValue[{}, _, _, _, _] := <|
  "Status" -> "Accepted",
  "Power" -> {},
  "Coefficient" -> {}
|>;

regionExpansionExpandValue[value_List, region_, pairs_, assumptions_, leadingRules_] := Module[{expanded},
  expanded = regionExpansionLeading[#, region, pairs, assumptions, leadingRules] & /@ value;
  If[AnyTrue[expanded, Lookup[#, "Status", "Rejected"] =!= "Accepted" &],
    <|"Status" -> "Rejected", "Elements" -> expanded|>,
    <|"Status" -> "Accepted", "Power" -> Lookup[expanded, "Power"],
      "Coefficient" -> Lookup[expanded, "Coefficient"]|>
  ]
];
regionExpansionExpandValue[value_, region_, pairs_, assumptions_, leadingRules_] :=
  regionExpansionLeading[value, region, pairs, assumptions, leadingRules];

ExpandRegion[expr_, region_ScalingRegion] := Module[
  {pairs, data, assumptions, leadingRules, result},
  pairs = regionExpansionScalingPairs[region];
  data = regionExpansionData[region];
  If[pairs === $Failed || data === $Failed,
    Return[RegionExpansionIR[
      expr,
      <|"Status" -> "Rejected", "Reason" -> "InvalidRegionSpecification"|>
    ]]
  ];
  assumptions = Lookup[data, "Assumptions", True];
  leadingRules = Lookup[data, "LeadingRules", {}];
  If[! MatchQ[leadingRules, {(_Rule | _RuleDelayed)...}],
    Return[RegionExpansionIR[
      expr,
      <|"Status" -> "Rejected", "Reason" -> "InvalidLeadingRules"|>
    ]]
  ];
  result = regionExpansionLeading[
    expr,
    region,
    pairs,
    assumptions,
    leadingRules
  ];
  RegionExpansionIR[expr, Join[result, <|"Region" -> region|>]]
];
