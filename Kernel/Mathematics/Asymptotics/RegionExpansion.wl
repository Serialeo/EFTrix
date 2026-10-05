(* Generic homogeneous region expansion.  This file knows mathematical IR
   structure only; EFT region definitions and phase-space application live in
   Physics and Calculation respectively. *)

ClearAll[
  regionExpansionData,
  regionExpansionScalingPairs,
  regionExpansionScalingOperand,
  regionExpansionAffineData,
  regionExpansionScalingPower,
  regionExpansionDependsQ,
  regionExpansionDecision,
  regionExpansionNormalizeCoefficient,
  regionExpansionCheckCoefficient,
  regionExpansionCoefficientFailureTag,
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
  regionExpansionFormalScaleDenominator,
  regionExpansionFormalScale,
  regionExpansionFormalSeriesConvert,
  regionExpansionPolynomialValuation,
  regionExpansionResolveLeadingCancellation,
  regionExpansionExpandValue,
  ExpandRegion
];

regionExpansionData[ScalingRegion[_, data_Association]] := data;
regionExpansionData[_] := $Failed;

(* A nonzero, fixed scalar multiple has the same homogeneous power as its
   vector.  Normalize this before matching, so k and -k define one scaling
   action rather than unrelated syntactic rules. *)
regionExpansionScalingOperand[expression_] := Module[{parts, coefficient, normalized},
  normalized = regionExpansionNormalizeCoefficient[expression];
  If[! MatchQ[normalized, _IRProduct], Return[normalized]];
  parts = regionExpansionVectorFactorization[normalized];
  coefficient = coefficientDomainToOrdinary[First[parts]];
  If[MatchQ[coefficient, _Integer | _Rational] && coefficient =!= 0 &&
      MatchQ[Last[parts], _IRMomentum | _IRExternalVector],
    Last[parts], normalized]
];

(* Infer an exact affine scaling action only for declared scalar coordinates.
   If c+a x scales with power p, then x(lambda)=(lambda^p(c+a x)-c)/a.
   The fixed-center coefficient and the exact action are both retained; a
   shifted coordinate must not be mistaken for a homogeneously small x. *)
regionExpansionAffineData[coordinate_, pairs_List, coordinates_List, assumptions_] := Module[
  {records = {}, lhs, coefficient, ordinary, constant, center, record, centers},
  Do[
    lhs = ReleaseHold[First[pair]];
    If[FreeQ[lhs, coordinate], Continue[]];
    coefficient = phaseSpaceLinearCoefficient[lhs, coordinate];
    If[coefficient === $Failed, Continue[]];
    ordinary = coefficientDomainToOrdinary[coefficient];
    If[! MatchQ[ordinary, _Integer | _Rational] || ordinary === 0, Continue[]];
    constant = regionExpansionNormalizeCoefficient[IRSum[{
      lhs, IRProduct[{IRScalar[-ordinary], coordinate}]
    }]];
    If[! FreeQ[constant, coordinate], Continue[]];
    If[AnyTrue[coordinates, ! FreeQ[constant, #] &],
      Return[Failure["CoupledAffineRegionCoordinatesRequired",
        <|"Coordinate" -> coordinate, "ScalingOperand" -> lhs|>]]
    ];
    If[regionExpansionDependsQ[constant, pairs],
      Return[Failure["RegionAffineCenterMustBeInvariant",
        <|"Coordinate" -> coordinate, "CenterTerm" -> constant|>]]
    ];
    center = regionExpansionNormalizeCoefficient[
      IRProduct[{IRScalar[-1/ordinary], constant}]];
    AppendTo[records, <|"Coordinate" -> coordinate, "Operand" -> lhs,
      "Slope" -> ordinary, "Constant" -> constant,
      "Center" -> center, "Power" -> Last[pair]|>],
    {pair, pairs}
  ];
  If[records === {}, Return[Missing["NoAffineScaling"]]];
  record = First[records];
  If[! AllTrue[records, SameQ[#["Power"], record["Power"]] &&
      regionExpansionZeroQ[IRSum[{#["Center"],
        IRProduct[{IRScalar[-1], record["Center"]}]}]] &],
    Return[Failure["IncompatibleAffineRegionScalings", <|"Scalings" -> records|>]]
  ];
  If[! MatchQ[record["Power"], _Integer | _Rational],
    Return[Failure["RationalAffineRegionPowerRequired", <|"Scaling" -> record|>]]
  ];
  If[record["Power"] > 0 && ! regionExpansionZeroQ[record["Center"]],
    ordinary = coefficientDomainToOrdinary[record["Center"]];
    If[MissingQ[ordinary] || ! regionExpansionDecision[ordinary != 0, assumptions],
      Return[Failure["NonzeroAffineRegionCenterUnavailable", <|"Scaling" -> record|>]]
    ]
  ];
  record
];

regionExpansionScalingPairs[region_ScalingRegion] := Module[{rules, pairs},
  rules = Lookup[regionExpansionData[region], "ScalingRules", Missing["NotSpecified"]];
  If[! MatchQ[rules, {(_Rule | _RuleDelayed)...}], Return[$Failed]];
  pairs = Map[Function[rule,
    With[{operand = regionExpansionScalingOperand[First[rule]]},
      {HoldComplete[operand], Last[rule]}]], rules];
  If[AnyTrue[GatherBy[pairs, First], Length[DeleteDuplicates[Last /@ #]] > 1 &],
    $Failed, DeleteDuplicates[pairs]]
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

regionExpansionVectorValuedQ[_IRMomentum | _IRExternalVector] := True;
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

(* All private coefficient operations share the public ExpandRegion failure
   boundary. A failed normalization must not reach a Boolean zero test or an
   Accepted leading-power record. *)
regionExpansionCheckCoefficient[value_] := Module[{failure},
  failure = FirstCase[value,
    item : (_Failure | $Failed | $Aborted | Indeterminate | _DirectedInfinity) :> item,
    None, {0, Infinity}];
  If[failure =!= None,
    Throw[Failure["RegionCoefficientNormalizationFailed", <|"Cause" -> failure|>],
      regionExpansionCoefficientFailureTag]
  ];
  value
];

regionExpansionNormalizeCoefficient[coefficient_] := Module[{normalized},
  regionExpansionCheckCoefficient[coefficient];
  normalized = Quiet@Check[
    regionExpansionCheckCoefficient[canonicalizeIR[
      regionExpansionCheckCoefficient[ReduceLorentzAlgebraIR[FixedPoint[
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
  ]]]]],
    Failure["RegionCoefficientNormalizationMessage", <||>]
  ];
  regionExpansionCheckCoefficient[normalized]
];

regionExpansionExactZeroQ[expression_] := Module[{algebraic},
  regionExpansionCheckCoefficient[expression];
  algebraic = FixedPoint[ReplaceAll[{
    IRScalar[v_] :> v, IRSum[t_List] :> Total[t],
    IRProduct[f_List] :> Times @@ f, IRPower[b_, e_] :> b^e
  }], expression];
  algebraic = Quiet@Check[Together[algebraic],
    Failure["RegionExactZeroNormalizationFailed", <||>]];
  SameQ[regionExpansionCheckCoefficient[algebraic], 0]
];

regionExpansionZeroQ[coefficient_] := Module[{normalized},
  normalized = regionExpansionNormalizeCoefficient[coefficient];
  SameQ[normalized, 0] || SameQ[normalized, IRScalar[0]] ||
    regionExpansionExactZeroQ[normalized]
];

regionExpansionMinimum[orders_List, assumptions_] := Module[{minimum},
  If[orders === {}, Return[$Failed]];
  minimum = First[orders];
  Do[
    Which[
      SameQ[order, minimum] || regionExpansionDecision[order == minimum, assumptions],
        Null,
      regionExpansionDecision[order < minimum, assumptions],
        minimum = order,
      regionExpansionDecision[minimum < order, assumptions],
        Null,
      True,
        Return[$Failed]
    ],
    {order, Rest[orders]}
  ];
  minimum
];

(* When the individually leading terms of an exact sum cancel, the next
   nonzero region power cannot be inferred from those leading records alone.
   The fallback below introduces a private formal scaling parameter, applies
   the declared scaling rules to the complete sum, and accepts a result only
   when the scaled scalar expression is an exact rational function of that
   parameter.  Its valuation is then algebraic; no finite Series search or
   guessed truncation order is used. *)
regionExpansionFormalScaleDenominator[pairs_List, leadingRules_List] := Module[
  {powers, customPowers},
  customPowers = Join[
    Cases[leadingRules, Rule[_, RegionLeadingTerm[p_, _]] :> p],
    Cases[leadingRules, RuleDelayed[_, RegionLeadingTerm[p_, _]] :> p]
  ];
  powers = Join[Last /@ pairs, customPowers];
  If[
    ! AllTrue[powers, MatchQ[#, _Integer | _Rational] &],
    Return[Failure[
      "RegionFormalScalingRequiresRationalPowers",
      <|"Powers" -> powers|>
    ]]
  ];
  If[powers === {}, 1, Apply[LCM, Denominator /@ powers]]
];

regionExpansionFormalScale[
  expr_, pairs_List, leadingRules_List, lambda_Symbol, denominator_Integer, affine_List
] := Module[{match, custom, power, left, right, expanded, record},
  match = SelectFirst[
    pairs,
    SameQ[First[#], HoldComplete[expr]] &,
    Missing["NotScaled"]
  ];
  If[! MissingQ[match],
    power = denominator Last[match];
    If[! IntegerQ[power],
      Return[Failure[
        "RegionFormalScalingPowerNotIntegerized",
        <|"Power" -> Last[match], "Denominator" -> denominator|>
      ]]
    ];
    Return[canonicalizeIR[IRProduct[{IRScalar[lambda^power], expr}]]]
  ];
  record = SelectFirst[affine, SameQ[#["Coordinate"], expr] &, None];
  If[AssociationQ[record],
    Return[canonicalizeIR[IRProduct[{
      IRScalar[1/record["Slope"]],
      IRSum[{
        IRProduct[{IRScalar[lambda^(denominator record["Power"])], record["Operand"]}],
        IRProduct[{IRScalar[-1], record["Constant"]}]
      }]
    }]]]
  ];
  custom = Replace[Unevaluated[expr], leadingRules, {0}];
  If[MatchQ[custom, RegionLeadingTerm[_, _]],
    power = denominator custom[[1]];
    If[! IntegerQ[power],
      Return[Failure[
        "RegionFormalLeadingRulePowerNotIntegerized",
        <|"Power" -> custom[[1]], "Denominator" -> denominator|>
      ]]
    ];
    Return[canonicalizeIR[
      IRProduct[{IRScalar[lambda^power], custom[[2]]}]
    ]]
  ];
  If[Head[Unevaluated[expr]] === IRScalar,
    expanded = regionExpansionFormalScale[
      expr[[1]], pairs, leadingRules, lambda, denominator, affine
    ];
    (* A scaled ordinary coefficient must remain ordinary inside IRScalar.
       Otherwise the formal cancellation valuation freezes an IR product
       hidden in that wrapper and incorrectly counts it as power zero. *)
    Return[IRScalar[expanded //. {
      IRScalar[value_] :> value, IRProduct[terms_List] :> Times@@terms,
      IRSum[terms_List] :> Total[terms], IRPower[base_,exponent_] :> base^exponent
    }]]
  ];
  If[Head[Unevaluated[expr]] === IRScalarProduct,
    left = regionExpansionFormalScale[
      expr[[2]], pairs, leadingRules, lambda, denominator, affine
    ];
    right = regionExpansionFormalScale[
      expr[[3]], pairs, leadingRules, lambda, denominator, affine
    ];
    If[FailureQ[left], Return[left]];
    If[FailureQ[right], Return[right]];
    expanded = regionExpansionExpandScalarProduct[expr[[1]], left, right];
    Return[regionExpansionNormalizeCoefficient[expanded]]
  ];
  algebraMapChildren[
    Function[value,
      regionExpansionFormalScale[
        value, pairs, leadingRules, lambda, denominator, affine
      ]
    ],
    expr
  ]
];

regionExpansionFormalSeriesConvert[expression_, lambda_Symbol] := Module[
  {frozen = {}, freeze, scalarToOrdinary, toOrdinary, fromOrdinary, ordinary, failure = None},
  freeze[value_] := Module[{position, symbol},
    position = SelectFirst[
      Range[Length[frozen]],
      SameQ[frozen[[#, 2]], value] &,
      Missing["NotFound"]
    ];
    If[! MissingQ[position], Return[frozen[[position, 1]]]];
    symbol = Unique["EFTrix`Private`regionFormalCoefficient$"];
    AppendTo[frozen, {symbol, value}];
    symbol
  ];
  scalarToOrdinary[value_] := Which[
    AtomQ[value],value,
    Head[value]===Plus,Total[scalarToOrdinary/@(List@@value)],
    Head[value]===Times,Times@@(scalarToOrdinary/@(List@@value)),
    Head[value]===Power,scalarToOrdinary[value[[1]]]^scalarToOrdinary[value[[2]]],
    FreeQ[value,lambda],freeze[IRScalar[value]],
    True,failure=Failure["UnsupportedRegionFormalSeriesNode",
      <|"Expression"->HoldForm[value]|>];0
  ];
  toOrdinary[value_] := Which[
    MatchQ[value, IRScalar[_]], scalarToOrdinary[value[[1]]],
    Head[Unevaluated[value]] === Plus,
      Total[toOrdinary /@ (List@@value)],
    Head[Unevaluated[value]] === Times,
      Times@@(toOrdinary /@ (List@@value)),
    Head[Unevaluated[value]] === Power,
      toOrdinary[value[[1]]]^toOrdinary[value[[2]]],
    Head[Unevaluated[value]] === IRSum,
      Total[toOrdinary /@ value[[1]]],
    Head[Unevaluated[value]] === IRProduct,
      Times @@ (toOrdinary /@ value[[1]]),
    Head[Unevaluated[value]] === IRPower,
      toOrdinary[value[[1]]]^toOrdinary[value[[2]]],
    AtomQ[Unevaluated[value]], value,
    FreeQ[value, lambda] && algebraIndices[value] === {} &&
        ! lorentzVectorQ[value] &&
        FreeQ[value, _IRNCProduct | _IRMatrixElement], freeze[value],
    True,
      failure = Failure[
        "UnsupportedRegionFormalSeriesNode",
        <|"Expression" -> HoldForm[value]|>
      ];
      0
  ];
  fromOrdinary[value_] := Module[{position},
    If[AtomQ[Unevaluated[value]],
      position = SelectFirst[
        Range[Length[frozen]],
        SameQ[frozen[[#, 1]], value] &,
        Missing["NotFound"]
      ];
      If[! MissingQ[position], Return[frozen[[position, 2]]]];
      Return[IRScalar[value]]
    ];
    Which[
      Head[Unevaluated[value]] === Plus,
        canonicalizeIR[IRSum[fromOrdinary /@ (List @@ value)]],
      Head[Unevaluated[value]] === Times,
        canonicalizeIR[IRProduct[fromOrdinary /@ (List @@ value)]],
      Head[Unevaluated[value]] === Power,
        canonicalizeIR[
          IRPower[fromOrdinary[value[[1]]], fromOrdinary[value[[2]]]]
        ],
      True,
        Failure[
          "UnsupportedRegionFormalCoefficientNode",
          <|"Expression" -> HoldForm[value]|>
        ]
    ]
  ];
  ordinary = toOrdinary[expression];
  If[FailureQ[failure], Return[failure]];
  <|
    "Ordinary" -> ordinary,
    "FromOrdinary" -> fromOrdinary,
    "FrozenObjects" -> frozen
  |>
];

regionExpansionPolynomialValuation[polynomial_, lambda_Symbol] := Module[
  {expanded, rules, powers, minimum, coefficient},
  expanded = Expand[polynomial];
  If[TrueQ[expanded === 0],
    Return[Failure["RegionFormalPolynomialZero", <||>]]
  ];
  If[! PolynomialQ[expanded, lambda],
    Return[Failure[
      "RegionFormalPolynomialRequired",
      <|"Expression" -> HoldForm[expanded]|>
    ]]
  ];
  rules = CoefficientRules[expanded, lambda];
  If[rules === {},
    Return[Failure["RegionFormalPolynomialCoefficientRulesRequired", <||>]]
  ];
  powers = (First[First[#]] &) /@ rules;
  minimum = Min[powers];
  coefficient = Total[
    Last /@ Select[rules, First[First[#]] === minimum &]
  ];
  If[TrueQ[coefficient === 0],
    Return[Failure[
      "RegionFormalLeadingCoefficientZero",
      <|"Power" -> minimum|>
    ]]
  ];
  <|"Power" -> minimum, "Coefficient" -> coefficient|>
];

regionExpansionResolveLeadingCancellation[
  expression_, previousPower_, region_, pairs_List, assumptions_, leadingRules_List
] := Module[
  {denominator, lambda, scaled, failure, normalized, conversion, rational,
   numerator, denominatorPolynomial, numeratorData, denominatorData,
   power, coefficientOrdinary, coefficient},
  (* A leading-rule replacement is not an exact identity: its unknown
     remainder cannot certify the next coefficient after cancellation. *)
  If[leadingRules =!= {},
    Return[Failure["ExactRegionScalingRequiredAfterCancellation", <||>]]
  ];
  denominator = regionExpansionFormalScaleDenominator[pairs, leadingRules];
  If[FailureQ[denominator], Return[denominator]];
  lambda = Unique["EFTrix`Private`regionScale$"];
  scaled = regionExpansionFormalScale[
    expression, pairs, leadingRules, lambda, denominator,
    Lookup[region[[2]], "AffineCoordinateScalings", {}]
  ];
  failure = FirstCase[
    scaled,
    item_Failure :> item,
    Missing["NotFound"],
    {0, Infinity}
  ];
  If[FailureQ[failure], Return[failure]];
  normalized = regionExpansionNormalizeCoefficient[scaled];
  conversion = regionExpansionFormalSeriesConvert[normalized, lambda];
  If[FailureQ[conversion], Return[conversion]];
  rational = Quiet@Check[
    Cancel[Together[conversion["Ordinary"]]],
    $Failed
  ];
  If[rational === $Failed,
    Return[Failure[
      "RegionFormalRationalNormalizationFailed",
      <|"Expression" -> HoldForm[conversion["Ordinary"]]|>
    ]]
  ];
  numerator = Numerator[rational];
  denominatorPolynomial = Denominator[rational];
  numeratorData = regionExpansionPolynomialValuation[numerator, lambda];
  If[FailureQ[numeratorData], Return[numeratorData]];
  denominatorData = regionExpansionPolynomialValuation[
    denominatorPolynomial, lambda
  ];
  If[FailureQ[denominatorData], Return[denominatorData]];
  power = (numeratorData["Power"] - denominatorData["Power"])/denominator;
  If[
    ! regionExpansionDecision[power > previousPower, assumptions],
    Return[Failure[
      "RegionFormalCancellationDidNotRaisePower",
      <|"PreviousPower" -> previousPower, "FormalPower" -> power|>
    ]]
  ];
  coefficientOrdinary = Quiet@Check[
    Cancel[
      numeratorData["Coefficient"]/denominatorData["Coefficient"]
    ],
    $Failed
  ];
  If[coefficientOrdinary === $Failed || TrueQ[coefficientOrdinary === 0],
    Return[Failure[
      "RegionFormalLeadingCoefficientUnresolved",
      <|"Coefficient" -> HoldForm[coefficientOrdinary]|>
    ]]
  ];
  coefficient = conversion["FromOrdinary"][coefficientOrdinary];
  If[FailureQ[coefficient], Return[coefficient]];
  coefficient = regionExpansionNormalizeCoefficient[coefficient];
  If[regionExpansionZeroQ[coefficient],
    Return[Failure[
      "RegionFormalLeadingCoefficientReconstructsZero",
      <|"Power" -> power|>
    ]]
  ];
  regionExpansionResult[power, coefficient]
];

regionExpansionResult[power_, coefficient_] := (
  regionExpansionCheckCoefficient[{power, coefficient}];
  <|
  "Status" -> "Accepted",
  "Power" -> power,
  "Coefficient" -> coefficient
|>);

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
    Return[<|"Status" -> "Rejected", "Reason" -> "RegionPowerOrderingUnavailable", "Terms" -> nonzero|>]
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
       only its leading terms.  First certify an identically zero sum in the
       formal ring.  Otherwise use the exact rational formal-scaling fallback
       to determine the next nonzero power; if that relation cannot be resolved the
       expansion remains rejected. *)
    full = regionExpansionNormalizeCoefficient[constructor[terms]];
    If[regionExpansionExactZeroQ[full], Return[regionExpansionResult[0, IRScalar[0]]]];
    coefficient = regionExpansionResolveLeadingCancellation[
      full,
      minimum,
      region,
      pairs,
      assumptions,
      leadingRules
    ];
    If[
      AssociationQ[coefficient] &&
        Lookup[coefficient, "Status", "Rejected"] === "Accepted",
      Return[coefficient]
    ];
    Return[<|"Status" -> "Rejected", "Reason" -> "LeadingTermsCancel",
      "Source" -> full, "Terms" -> expanded,
      "FormalScalingFallback" -> coefficient|>]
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
  {scaledPower, affineRecord, custom, expanded, metadata, direction, momentum, prescription,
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

  affineRecord = SelectFirst[
    Lookup[region[[2]], "AffineCoordinateScalings", {}],
    SameQ[#["Coordinate"], expr] &, None
  ];
  If[AssociationQ[affineRecord],
    Return[Which[
      affineRecord["Power"] == 0, regionExpansionResult[0, expr],
      regionExpansionZeroQ[affineRecord["Center"]],
        regionExpansionResult[affineRecord["Power"], expr],
      affineRecord["Power"] > 0,
        regionExpansionResult[0, affineRecord["Center"]],
      True,
        regionExpansionResult[affineRecord["Power"], canonicalizeIR[IRProduct[{
          IRScalar[1/affineRecord["Slope"]], affineRecord["Operand"]}]]]
    ]]
  ];
  If[! regionExpansionDependsQ[Unevaluated[expr], pairs] &&
      AllTrue[Lookup[region[[2]], "AffineCoordinateScalings", {}],
        FreeQ[expr, #["Coordinate"]] &],
    Return[regionExpansionResult[0, expr]]
  ];

  Which[
    Head[Unevaluated[expr]] === IRScalar,
      expanded = regionExpansionLeading[expr[[1]], region, pairs, assumptions, leadingRules];
      If[Lookup[expanded, "Status", "Rejected"] =!= "Accepted", expanded,
        regionExpansionResult[expanded["Power"], IRScalar[expanded["Coefficient"] //. {
          IRScalar[value_] :> value, IRProduct[terms_List] :> Times@@terms,
          IRSum[terms_List] :> Total[terms], IRPower[base_,exponent_] :> base^exponent
        }]]
      ],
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
        Return[<|"Status" -> "Rejected", "Reason" -> "PropagatorRegionStructureUnavailable", "Source" -> expr|>]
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

ExpandRegion[expr_, region_ScalingRegion] := Catch[Module[
  {pairs, data, assumptions, leadingRules, result, affine, failure, workingRegion},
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
  affine = DeleteMissing[regionExpansionAffineData[
      #, pairs, Lookup[data, "ScalarCoordinates", {}], assumptions
    ] & /@ Lookup[data, "ScalarCoordinates", {}]];
  failure = SelectFirst[affine, FailureQ, None];
  If[FailureQ[failure], Return[RegionExpansionIR[expr, <|
    "Status" -> "Rejected", "Reason" -> "InvalidAffineRegionScaling",
    "Cause" -> failure, "Region" -> region|>]]];
  workingRegion = ScalingRegion[region[[1]], Join[data,
    <|"AffineCoordinateScalings" -> affine|>]];
  result = regionExpansionLeading[
    expr,
    workingRegion,
    pairs,
    assumptions,
    leadingRules
  ];
  RegionExpansionIR[expr, Join[result, <|"Region" -> region|>]]
], regionExpansionCoefficientFailureTag,
  Function[{failure, tag}, RegionExpansionIR[expr, <|
    "Status" -> "Rejected", "Reason" -> "RegionCoefficientNormalizationFailed",
    "Cause" -> failure, "Region" -> region|>]]
];
