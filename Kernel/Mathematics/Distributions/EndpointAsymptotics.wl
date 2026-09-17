(* Exact endpoint leading powers, gaps, Bessel branches and monomial normalization. Mathematical conditions are explicit; no model or task dispatch. *)

ClearAll[
  endpointDistributionFailure,
  endpointPowerEqualQ,
  endpointPowerLessQ,
  endpointPowerLessEqualQ,
  endpointScalarPositiveQ,
  endpointCanonicalScalarPowers,
  endpointScalarLeadingData,
  endpointExactScalarNormalize,
  endpointIRLeadingData,
  endpointEikonalMonomialData,
  endpointNormalizeEikonalMonomials,
  endpointMinimumPowerValue,
  endpointLeadingGapResult,
  endpointScalarLeadingGapData,
  endpointIRLeadingGapData,
  endpointLocalizeExpression,
  endpointLocalLeadingGapData,
  endpointAffineRegulatorPowerData,
  endpointBesselBranches,
  endpointRadialBranches,
  endpointClassifyBranch
];

endpointDistributionFailure[tag_, data_Association : <||>] := Failure[tag, data];

endpointPowerEqualQ[left_, right_, assumptions_] := TrueQ@Quiet@Check[
  FullSimplify[left == right, Assumptions -> assumptions],
  False
];

endpointPowerLessQ[left_, right_, assumptions_] := TrueQ@Quiet@Check[
  FullSimplify[left < right, Assumptions -> assumptions],
  False
];

endpointPowerLessEqualQ[left_, right_, assumptions_] :=
  endpointPowerEqualQ[left, right, assumptions] ||
    endpointPowerLessQ[left, right, assumptions];

endpointScalarPositiveQ[value_, assumptions_] := TrueQ@Quiet@Check[
  FullSimplify[value > 0, Assumptions -> assumptions],
  False
];

(* Simplification can return an affine exponent either factored or expanded.
   Normalize only the ordinary scalar coefficient, not enclosing IR metadata.
   Expanding the exponent leaves the base and its branch unchanged; this is
   not PowerExpand. Iterate because evaluation of nested integer powers may
   expose another exponent after an inner rewrite. *)
endpointCanonicalScalarPowers[expression_] := FixedPoint[
  Replace[#, HoldPattern[Power[base_, exponent_]] :>
    Power[base, Expand[exponent]], {0, Infinity}] &,
  expression
];

endpointScalarLeadingData[expression_, variable_Symbol, assumptions_] := Module[
  {terms, factors, data, powers, candidates, minimumIndex, minimumPower,
   leadingIndices, coefficient, baseData, exponent, normalized},
  Which[
    SameQ[expression, variable],
      <|"Status" -> "Accepted", "Power" -> 1, "Coefficient" -> 1|>,

    FreeQ[expression, variable],
      <|"Status" -> "Accepted", "Power" -> 0, "Coefficient" -> expression|>,

    Head[Unevaluated[expression]] === Plus,
      terms = List @@ expression;
      data = endpointScalarLeadingData[#, variable, assumptions] & /@ terms;
      If[AnyTrue[data, Lookup[#, "Status", "Rejected"] =!= "Accepted" &],
        Return[<|"Status" -> "Rejected", "Reason" -> "ScalarSumTermFailed",
          "Terms" -> data|>]
      ];
      powers = Lookup[data, "Power"];
      candidates = Select[
        Range[Length[powers]],
        Function[index,
          AllTrue[
            Range[Length[powers]],
            endpointPowerLessEqualQ[powers[[index]], powers[[#]], assumptions] &
          ]
        ]
      ];
      If[candidates === {},
        Return[<|"Status" -> "Rejected", "Reason" -> "ScalarLeadingPowerUndetermined",
          "Powers" -> powers|>]
      ];
      minimumIndex = First[candidates];
      minimumPower = powers[[minimumIndex]];
      leadingIndices = Select[
        Range[Length[powers]],
        endpointPowerEqualQ[powers[[#]], minimumPower, assumptions] &
      ];
      coefficient = Quiet@Check[
        FullSimplify[
          Total[Lookup[data[[leadingIndices]], "Coefficient"]],
          Assumptions -> assumptions
        ],
        Total[Lookup[data[[leadingIndices]], "Coefficient"]]
      ];
      If[TrueQ[coefficient === 0],
        normalized = Quiet@Check[Cancel[Together[expression]], expression];
        If[! SameQ[normalized, expression],
          Return[endpointScalarLeadingData[normalized, variable, assumptions]]
        ];
        Return[<|"Status" -> "Rejected", "Reason" -> "ScalarLeadingCancellation",
          "Power" -> minimumPower|>]
      ];
      <|"Status" -> "Accepted", "Power" -> minimumPower,
        "Coefficient" -> coefficient|>,

    Head[Unevaluated[expression]] === Times,
      factors = List @@ expression;
      data = endpointScalarLeadingData[#, variable, assumptions] & /@ factors;
      If[AnyTrue[data, Lookup[#, "Status", "Rejected"] =!= "Accepted" &],
        Return[<|"Status" -> "Rejected", "Reason" -> "ScalarProductFactorFailed",
          "Factors" -> data|>]
      ];
      <|"Status" -> "Accepted",
        "Power" -> Total[Lookup[data, "Power"]],
        "Coefficient" -> Quiet@Check[
          FullSimplify[Times @@ Lookup[data, "Coefficient"], Assumptions -> assumptions],
          Times @@ Lookup[data, "Coefficient"]
        ]|>,

    Head[Unevaluated[expression]] === Power,
      exponent = expression[[2]];
      If[! FreeQ[exponent, variable],
        Return[<|"Status" -> "Rejected", "Reason" -> "ScalarEndpointDependentExponent",
          "Expression" -> HoldForm[expression]|>]
      ];
      baseData = endpointScalarLeadingData[expression[[1]], variable, assumptions];
      If[Lookup[baseData, "Status", "Rejected"] =!= "Accepted", Return[baseData]];
      If[
        ! IntegerQ[exponent] &&
          ! endpointScalarPositiveQ[baseData["Coefficient"], assumptions],
        Return[<|"Status" -> "Rejected", "Reason" -> "ScalarPowerBranchUnproven",
          "BaseCoefficient" -> baseData["Coefficient"], "Exponent" -> exponent|>]
      ];
      <|"Status" -> "Accepted",
        "Power" -> baseData["Power"] exponent,
        "Coefficient" -> baseData["Coefficient"]^exponent|>,

    Head[Unevaluated[expression]] === Abs,
      baseData = endpointScalarLeadingData[expression[[1]], variable, assumptions];
      If[Lookup[baseData, "Status", "Rejected"] =!= "Accepted", Return[baseData]];
      <|"Status" -> "Accepted", "Power" -> baseData["Power"],
        "Coefficient" -> Abs[baseData["Coefficient"]]|>,

    True,
      <|"Status" -> "Rejected", "Reason" -> "UnsupportedScalarEndpointNode",
        "Expression" -> HoldForm[expression]|>
  ]
];

endpointExactScalarNormalize[expression_] := Module[{ordinary, normalized},
  ordinary = Quiet@Check[
    coefficientDomainToOrdinary[canonicalizeIR[expression]],
    Missing["Unsupported"]
  ];
  If[MissingQ[ordinary], Return[expression]];
  normalized = Quiet@Check[Cancel[Together[ordinary]], $Failed];
  If[normalized === $Failed, expression, canonicalizeIR[IRScalar[normalized]]]
];

endpointIRLeadingData[expression_, variable_Symbol, assumptions_] := Module[
  {normalized, data, terms, factors, powers, candidates, minimumIndex, minimumPower,
   leadingIndices, coefficient, baseData, exponentOrdinary, scalarData,
   scalar, prescription, metadata},
  normalized = endpointExactScalarNormalize[expression];
  If[! SameQ[normalized, expression],
    Return[endpointIRLeadingData[normalized, variable, assumptions]]
  ];
  Which[
    SameQ[expression, variable],
      <|"Status" -> "Accepted", "Power" -> 1, "Coefficient" -> IRScalar[1]|>,

    MatchQ[expression, IRScalar[_]],
      scalarData = endpointScalarLeadingData[expression[[1]], variable, assumptions];
      If[Lookup[scalarData, "Status", "Rejected"] =!= "Accepted", Return[scalarData]];
      <|"Status" -> "Accepted", "Power" -> scalarData["Power"],
        "Coefficient" -> IRScalar[
          endpointCanonicalScalarPowers[scalarData["Coefficient"]]
        ]|>,

    FreeQ[expression, variable],
      <|"Status" -> "Accepted", "Power" -> 0, "Coefficient" -> expression|>,

    Head[Unevaluated[expression]] === IRSum,
      terms = expression[[1]];
      data = endpointIRLeadingData[#, variable, assumptions] & /@ terms;
      If[AnyTrue[data, Lookup[#, "Status", "Rejected"] =!= "Accepted" &],
        Return[<|"Status" -> "Rejected", "Reason" -> "IRSumTermFailed",
          "Terms" -> data|>]
      ];
      powers = Lookup[data, "Power"];
      candidates = Select[
        Range[Length[powers]],
        Function[index,
          AllTrue[
            Range[Length[powers]],
            endpointPowerLessEqualQ[powers[[index]], powers[[#]], assumptions] &
          ]
        ]
      ];
      If[candidates === {},
        Return[<|"Status" -> "Rejected", "Reason" -> "IRLeadingPowerUndetermined",
          "Powers" -> powers|>]
      ];
      minimumIndex = First[candidates];
      minimumPower = powers[[minimumIndex]];
      leadingIndices = Select[
        Range[Length[powers]],
        endpointPowerEqualQ[powers[[#]], minimumPower, assumptions] &
      ];
      coefficient = canonicalizeIR[IRSum[Lookup[data[[leadingIndices]], "Coefficient"]]];
      If[SameQ[coefficient, IRScalar[0]],
        Return[<|"Status" -> "Rejected", "Reason" -> "IRLeadingCancellation",
          "Power" -> minimumPower|>]
      ];
      <|"Status" -> "Accepted", "Power" -> minimumPower,
        "Coefficient" -> coefficient|>,

    Head[Unevaluated[expression]] === IRProduct,
      factors = expression[[1]];
      data = endpointIRLeadingData[#, variable, assumptions] & /@ factors;
      If[AnyTrue[data, Lookup[#, "Status", "Rejected"] =!= "Accepted" &],
        Return[<|"Status" -> "Rejected", "Reason" -> "IRProductFactorFailed",
          "Factors" -> data|>]
      ];
      <|"Status" -> "Accepted", "Power" -> Total[Lookup[data, "Power"]],
        "Coefficient" -> canonicalizeIR[IRProduct[Lookup[data, "Coefficient"]]]|>,

    Head[Unevaluated[expression]] === IRPower,
      If[! FreeQ[expression[[2]], variable],
        Return[<|"Status" -> "Rejected", "Reason" -> "IREndpointDependentExponent",
          "Expression" -> HoldForm[expression]|>]
      ];
      exponentOrdinary = coefficientDomainToOrdinary[expression[[2]]];
      If[MissingQ[exponentOrdinary],
        Return[<|"Status" -> "Rejected", "Reason" -> "IRPowerExponentUnsupported",
          "Exponent" -> expression[[2]]|>]
      ];
      baseData = endpointIRLeadingData[expression[[1]], variable, assumptions];
      If[Lookup[baseData, "Status", "Rejected"] =!= "Accepted", Return[baseData]];
      <|"Status" -> "Accepted", "Power" -> baseData["Power"] exponentOrdinary,
        "Coefficient" -> canonicalizeIR[
          IRPower[baseData["Coefficient"], expression[[2]]]
        ]|>,

    Head[Unevaluated[expression]] === IRAbs,
      baseData = endpointIRLeadingData[expression[[1]], variable, assumptions];
      If[Lookup[baseData, "Status", "Rejected"] =!= "Accepted", Return[baseData]];
      <|"Status" -> "Accepted", "Power" -> baseData["Power"],
        "Coefficient" -> canonicalizeIR[IRAbs[baseData["Coefficient"]]]|>,

    MatchQ[
      expression,
      IRTensor["EikonalScalarDenominator", {}, {_, _IRPolePrescription}, _Association]
    ],
      scalar = expression[[3, 1]];
      prescription = expression[[3, 2]];
      metadata = expression[[4]];
      data = endpointIRLeadingData[scalar, variable, assumptions];
      If[Lookup[data, "Status", "Rejected"] =!= "Accepted", Return[data]];
      <|"Status" -> "Accepted", "Power" -> data["Power"],
        "Coefficient" -> IRTensor[
          "EikonalScalarDenominator", {},
          {data["Coefficient"], prescription}, metadata
        ]|>,

    Head[Unevaluated[expression]] === IRGamma,
      If[FreeQ[expression[[1]], variable],
        <|"Status" -> "Accepted", "Power" -> 0, "Coefficient" -> expression|>,
        <|"Status" -> "Rejected", "Reason" -> "EndpointDependentGammaArgument",
          "Expression" -> HoldForm[expression]|>
      ],

    Head[Unevaluated[expression]] === IRLog,
      If[FreeQ[expression[[1]], variable],
        <|"Status" -> "Accepted", "Power" -> 0, "Coefficient" -> expression|>,
        <|"Status" -> "Rejected", "Reason" -> "EndpointDependentLogOutsideDistributionScope",
          "Expression" -> HoldForm[expression]|>
      ],

    Head[Unevaluated[expression]] === IRBesselK,
      <|"Status" -> "Rejected", "Reason" -> "BesselKMustBeExpandedIntoEndpointBranches",
        "Expression" -> HoldForm[expression]|>,

    True,
      <|"Status" -> "Rejected", "Reason" -> "UnsupportedIREndpointNode",
        "Expression" -> HoldForm[expression]|>
  ]
];

(* A scalarized eikonal denominator can retain a simple endpoint monomial in
   its scalar argument.  Extract that factor only when the full scalar is
   exactly c x^a (1-x)^b with integer a,b and x-free c.  On 0<x<1 the extracted
   monomial is strictly positive, so the original +/-i0 prescription is
   unchanged. *)
endpointEikonalMonomialData[
  tensor : IRTensor[
    "EikonalScalarDenominator", {},
    {IRScalar[scalar_], prescription_IRPolePrescription}, metadata_Association
  ],
  variable_Symbol,
  assumptions_
] := Module[
  {lower, upperVariable, upper, lowerPower, upperPower, coefficient,
   upperCoefficient, monomial, domainAssumptions},
  lower = endpointScalarLeadingData[scalar, variable, assumptions];
  If[Lookup[lower, "Status", "Rejected"] =!= "Accepted",
    Return[Missing["NotAvailable"]]
  ];
  upperVariable = Unique["EFTrix`Private`endpointEikonalUpper$"];
  upper = endpointScalarLeadingData[
    scalar /. variable -> 1 - upperVariable,
    upperVariable,
    assumptions
  ];
  If[Lookup[upper, "Status", "Rejected"] =!= "Accepted",
    Return[Missing["NotAvailable"]]
  ];
  lowerPower = lower["Power"];
  upperPower = upper["Power"];
  If[! IntegerQ[lowerPower] || ! IntegerQ[upperPower],
    Return[Missing["NotAvailable"]]
  ];
  If[lowerPower === 0 && upperPower === 0,
    Return[Missing["NotAvailable"]]
  ];
  coefficient = lower["Coefficient"];
  upperCoefficient = upper["Coefficient"];
  If[! FreeQ[coefficient, variable], Return[Missing["NotAvailable"]]];
  domainAssumptions = assumptions && 0 < variable < 1;
  If[
    ! TrueQ@Quiet@Check[
      FullSimplify[
        coefficient == upperCoefficient,
        Assumptions -> assumptions
      ],
      False
    ],
    Return[Missing["NotAvailable"]]
  ];
  monomial = variable^lowerPower (1 - variable)^upperPower;
  If[
    ! TrueQ@Quiet@Check[
      FullSimplify[
        scalar == coefficient monomial,
        Assumptions -> domainAssumptions
      ],
      False
    ],
    Return[Missing["NotAvailable"]]
  ];
  <|
    "Factor" -> IRScalar[monomial],
    "ConstantTensor" -> IRTensor[
      "EikonalScalarDenominator", {},
      {IRScalar[coefficient], prescription}, metadata
    ],
    "LowerPower" -> lowerPower,
    "UpperPower" -> upperPower,
    "Coefficient" -> coefficient,
    "Proof" -> <|
      "ExactScalarIdentity" -> True,
      "PositiveFactorDomain" -> HoldForm[0 < variable < 1],
      "PrescriptionPreserved" -> True
    |>
  |>
];

endpointEikonalMonomialData[_, _, _] := Missing["NotAvailable"];

endpointNormalizeEikonalMonomials[
  expression_, variable_Symbol, assumptions_
] := Module[{data, exponent, converted},
  Which[
    MatchQ[
      expression,
      IRPower[
        IRTensor[
          "EikonalScalarDenominator", {},
          {IRScalar[_], _IRPolePrescription}, _Association
        ],
        _
      ]
    ],
      exponent = coefficientDomainToOrdinary[expression[[2]]];
      data = endpointEikonalMonomialData[
        expression[[1]], variable, assumptions
      ];
      If[
        ! IntegerQ[exponent] || MissingQ[data],
        canonicalizeIR[IRPower[
          endpointNormalizeEikonalMonomials[
            expression[[1]], variable, assumptions
          ],
          expression[[2]]
        ]],
        canonicalizeIR[IRProduct[{
          IRPower[data["Factor"], expression[[2]]],
          IRPower[data["ConstantTensor"], expression[[2]]]
        }]]
      ],
    MatchQ[
      expression,
      IRTensor[
        "EikonalScalarDenominator", {},
        {IRScalar[_], _IRPolePrescription}, _Association
      ]
    ],
      data = endpointEikonalMonomialData[expression, variable, assumptions];
      If[
        MissingQ[data],
        expression,
        canonicalizeIR[IRProduct[{data["Factor"], data["ConstantTensor"]}]]
      ],
    Head[Unevaluated[expression]] === IRSum,
      canonicalizeIR[IRSum[
        endpointNormalizeEikonalMonomials[#, variable, assumptions] & /@
          expression[[1]]
      ]],
    Head[Unevaluated[expression]] === IRProduct,
      canonicalizeIR[IRProduct[
        endpointNormalizeEikonalMonomials[#, variable, assumptions] & /@
          expression[[1]]
      ]],
    Head[Unevaluated[expression]] === IRPower,
      canonicalizeIR[IRPower[
        endpointNormalizeEikonalMonomials[
          expression[[1]], variable, assumptions
        ],
        expression[[2]]
      ]],
    Head[Unevaluated[expression]] === IRGamma,
      canonicalizeIR[IRGamma[
        endpointNormalizeEikonalMonomials[
          expression[[1]], variable, assumptions
        ]
      ]],
    Head[Unevaluated[expression]] === IRLog,
      canonicalizeIR[IRLog[
        endpointNormalizeEikonalMonomials[
          expression[[1]], variable, assumptions
        ]
      ]],
    Head[Unevaluated[expression]] === IRAbs,
      canonicalizeIR[IRAbs[
        endpointNormalizeEikonalMonomials[
          expression[[1]], variable, assumptions
        ]
      ]],
    Head[Unevaluated[expression]] === IRBesselK,
      converted = endpointNormalizeEikonalMonomials[#, variable, assumptions] & /@
        {expression[[1]], expression[[2]]};
      canonicalizeIR[IRBesselK[converted[[1]], converted[[2]]]],
    True,
      expression
  ]
];

(* For a Bessel-free radial term, endpoint subtraction only needs a proven
   lower bound on the first correction after the leading power.  Propagate
   that bound through exactly the scalar/IR nodes already accepted above.
   Cancellations can only raise the true next power, so the minimum candidate
   is a conservative integrability witness. *)
endpointMinimumPowerValue[values_List, assumptions_] := Module[{finite, candidates},
  finite = DeleteCases[values, Infinity];
  If[finite === {}, Return[Infinity]];
  candidates = Select[finite,
    Function[value, AllTrue[finite, endpointPowerLessEqualQ[value, #, assumptions] &]]];
  If[candidates === {}, Missing["PowerOrderUndetermined"], First[candidates]]
];

endpointLeadingGapResult[leading_Association, next_, assumptions_] := If[
  next === Infinity || endpointPowerLessQ[leading["Power"], next, assumptions],
  Join[leading, <|"NextPowerLowerBound" -> next|>],
  <|
    "Status" -> "Rejected",
    "Reason" -> "EndpointGapOrderingViolation",
    "Power" -> leading["Power"],
    "NextPowerLowerBound" -> next
  |>
];

endpointScalarLeadingGapData[expression_, variable_Symbol, assumptions_] := Module[
  {normalized, leading, terms, factors, data, power, candidates, next, gaps, gap, base, exponent},
  normalized = Quiet@Check[Cancel[Together[expression]], expression];
  If[! SameQ[normalized, expression],
    Return[endpointScalarLeadingGapData[normalized, variable, assumptions]]
  ];
  leading = endpointScalarLeadingData[expression, variable, assumptions];
  If[Lookup[leading, "Status", "Rejected"] =!= "Accepted", Return[leading]];
  power = leading["Power"];
  Which[
    SameQ[expression, variable] || FreeQ[expression, variable],
      endpointLeadingGapResult[leading, Infinity, assumptions],
    Head[Unevaluated[expression]] === Plus,
      terms = List @@ expression;
      data = endpointScalarLeadingGapData[#, variable, assumptions] & /@ terms;
      If[AnyTrue[data, Lookup[#, "Status", "Rejected"] =!= "Accepted" &],
        Return[<|"Status" -> "Rejected", "Reason" -> "ScalarGapSumTermFailed", "Terms" -> data|>]];
      candidates = (If[endpointPowerEqualQ[#Power, power, assumptions],
          #NextPowerLowerBound, #Power] &) /@ data;
      next = endpointMinimumPowerValue[candidates, assumptions];
      If[MissingQ[next],
        <|"Status" -> "Rejected", "Reason" -> "ScalarGapPowerUndetermined", "Candidates" -> candidates|>,
        endpointLeadingGapResult[leading, next, assumptions]],
    Head[Unevaluated[expression]] === Times,
      factors = List @@ expression;
      data = endpointScalarLeadingGapData[#, variable, assumptions] & /@ factors;
      If[AnyTrue[data, Lookup[#, "Status", "Rejected"] =!= "Accepted" &],
        Return[<|"Status" -> "Rejected", "Reason" -> "ScalarGapProductFactorFailed", "Factors" -> data|>]];
      gaps = (If[#NextPowerLowerBound === Infinity, Infinity,
          #NextPowerLowerBound - #Power] &) /@ data;
      gap = endpointMinimumPowerValue[gaps, assumptions];
      If[MissingQ[gap],
        <|"Status" -> "Rejected", "Reason" -> "ScalarGapSizeUndetermined", "Gaps" -> gaps|>,
        endpointLeadingGapResult[
          leading, If[gap === Infinity, Infinity, power + gap], assumptions
        ]],
    Head[Unevaluated[expression]] === Power,
      exponent = expression[[2]];
      base = endpointScalarLeadingGapData[expression[[1]], variable, assumptions];
      If[Lookup[base, "Status", "Rejected"] =!= "Accepted", Return[base]];
      endpointLeadingGapResult[
        leading,
        If[
          TrueQ[exponent === 0] || base["NextPowerLowerBound"] === Infinity,
          Infinity,
          power + base["NextPowerLowerBound"] - base["Power"]
        ],
        assumptions
      ],
    Head[Unevaluated[expression]] === Abs,
      base = endpointScalarLeadingGapData[expression[[1]], variable, assumptions];
      If[Lookup[base, "Status", "Rejected"] =!= "Accepted", base,
        endpointLeadingGapResult[
          leading, base["NextPowerLowerBound"], assumptions
        ]],
    True,
      <|"Status" -> "Rejected", "Reason" -> "UnsupportedScalarGapNode",
        "Expression" -> HoldForm[expression]|>
  ]
];

endpointIRLeadingGapData[expression_, variable_Symbol, assumptions_] := Module[
  {normalized, leading, terms, factors, data, power, candidates, next, gaps, gap,
   base, exponent, scalarData, scalar},
  normalized = endpointExactScalarNormalize[expression];
  If[! SameQ[normalized, expression],
    Return[endpointIRLeadingGapData[normalized, variable, assumptions]]
  ];
  normalized = ReduceAlgebraIR[expression];
  If[FailureQ[normalized], Return[normalized]];
  If[! SameQ[normalized, expression],
    Return[endpointIRLeadingGapData[normalized, variable, assumptions]]
  ];
  leading = endpointIRLeadingData[expression, variable, assumptions];
  If[Lookup[leading, "Status", "Rejected"] =!= "Accepted", Return[leading]];
  power = leading["Power"];
  Which[
    SameQ[expression, variable] || FreeQ[expression, variable],
      endpointLeadingGapResult[leading, Infinity, assumptions],
    MatchQ[expression, IRScalar[_]],
      scalarData = endpointScalarLeadingGapData[expression[[1]], variable, assumptions];
      If[Lookup[scalarData, "Status", "Rejected"] =!= "Accepted", scalarData,
        endpointLeadingGapResult[
          leading, scalarData["NextPowerLowerBound"], assumptions
        ]],
    Head[Unevaluated[expression]] === IRSum,
      terms = expression[[1]];
      data = endpointIRLeadingGapData[#, variable, assumptions] & /@ terms;
      If[AnyTrue[data, Lookup[#, "Status", "Rejected"] =!= "Accepted" &],
        Return[<|"Status" -> "Rejected", "Reason" -> "IRGapSumTermFailed", "Terms" -> data|>]];
      candidates = (If[endpointPowerEqualQ[#Power, power, assumptions],
          #NextPowerLowerBound, #Power] &) /@ data;
      next = endpointMinimumPowerValue[candidates, assumptions];
      If[MissingQ[next],
        <|"Status" -> "Rejected", "Reason" -> "IRGapPowerUndetermined", "Candidates" -> candidates|>,
        endpointLeadingGapResult[leading, next, assumptions]],
    Head[Unevaluated[expression]] === IRProduct,
      factors = expression[[1]];
      data = endpointIRLeadingGapData[#, variable, assumptions] & /@ factors;
      If[AnyTrue[data, Lookup[#, "Status", "Rejected"] =!= "Accepted" &],
        Return[<|"Status" -> "Rejected", "Reason" -> "IRGapProductFactorFailed", "Factors" -> data|>]];
      gaps = (If[#NextPowerLowerBound === Infinity, Infinity,
          #NextPowerLowerBound - #Power] &) /@ data;
      gap = endpointMinimumPowerValue[gaps, assumptions];
      If[MissingQ[gap],
        <|"Status" -> "Rejected", "Reason" -> "IRGapSizeUndetermined", "Gaps" -> gaps|>,
        endpointLeadingGapResult[
          leading, If[gap === Infinity, Infinity, power + gap], assumptions
        ]],
    Head[Unevaluated[expression]] === IRPower,
      exponent = coefficientDomainToOrdinary[expression[[2]]];
      base = endpointIRLeadingGapData[expression[[1]], variable, assumptions];
      If[Lookup[base, "Status", "Rejected"] =!= "Accepted", Return[base]];
      endpointLeadingGapResult[
        leading,
        If[
          TrueQ[exponent === 0] || base["NextPowerLowerBound"] === Infinity,
          Infinity,
          power + base["NextPowerLowerBound"] - base["Power"]
        ],
        assumptions
      ],
    Head[Unevaluated[expression]] === IRAbs,
      base = endpointIRLeadingGapData[expression[[1]], variable, assumptions];
      If[Lookup[base, "Status", "Rejected"] =!= "Accepted", base,
        endpointLeadingGapResult[
          leading, base["NextPowerLowerBound"], assumptions
        ]],
    MatchQ[expression,
      IRTensor["EikonalScalarDenominator", {}, {_, _IRPolePrescription}, _Association]],
      scalar = expression[[3, 1]];
      scalarData = endpointIRLeadingGapData[scalar, variable, assumptions];
      If[Lookup[scalarData, "Status", "Rejected"] =!= "Accepted", scalarData,
        endpointLeadingGapResult[
          leading, scalarData["NextPowerLowerBound"], assumptions
        ]],
    Head[Unevaluated[expression]] === IRGamma || Head[Unevaluated[expression]] === IRLog,
      endpointLeadingGapResult[leading, Infinity, assumptions],
    True,
      <|"Status" -> "Rejected", "Reason" -> "UnsupportedIRGapNode",
        "Expression" -> HoldForm[expression]|>
  ]
];

endpointLocalizeExpression[
  expression_, variable_Symbol, endpoint_Integer, localVariable_Symbol
] := Switch[endpoint,
  0, expression /. variable -> localVariable,
  1, expression /. variable -> 1 - localVariable,
  _, endpointDistributionFailure[
    "InvalidEndpointForLocalAsymptotic",
    <|"Endpoint" -> endpoint|>
  ]
];

endpointLocalLeadingGapData[
  expression_, variable_Symbol, endpoint_Integer, assumptions_
] := Module[{localVariable, localized, leading},
  localVariable = If[endpoint === 0,
    variable,
    Unique["EFTrix`Private`endpointLocalUpper$"]
  ];
  localized = endpointLocalizeExpression[
    expression, variable, endpoint, localVariable
  ];
  If[FailureQ[localized], Return[localized]];
  leading = endpointIRLeadingGapData[localized, localVariable, assumptions];
  If[FailureQ[leading], Return[leading]];
  If[Lookup[leading, "Status", "Rejected"] =!= "Accepted",
    endpointDistributionFailure[
      "EndpointLocalPowerCountingFailed",
      <|"Endpoint" -> endpoint, "LeadingData" -> leading,
        "Expression" -> HoldForm[localized]|>
    ],
    Join[leading, <|"Endpoint" -> endpoint|>]
  ]
];

endpointAffineRegulatorPowerData[
  power_, parameter_Symbol, center_, assumptions_
] := Module[{base, slope, residual},
  base = Quiet@Check[
    FullSimplify[power /. parameter -> center, Assumptions -> assumptions],
    power /. parameter -> center
  ];
  slope = Quiet@Check[
    FullSimplify[
      Together[(power - base)/(parameter - center)],
      Assumptions -> assumptions
    ],
    $Failed
  ];
  If[slope === $Failed || ! FreeQ[slope, parameter],
    Return[endpointDistributionFailure[
      "EndpointRegulatorPowerMustBeAffine",
      <|"Power" -> power, "Parameter" -> parameter,
        "Center" -> center|>
    ]]
  ];
  residual = Quiet@Check[
    FullSimplify[
      power - base - slope (parameter - center),
      Assumptions -> assumptions
    ],
    $Failed
  ];
  If[residual === $Failed || ! TrueQ[residual === 0],
    Return[endpointDistributionFailure[
      "EndpointRegulatorPowerMustBeAffine",
      <|"Power" -> power, "Parameter" -> parameter,
        "Center" -> center, "Residual" -> residual|>
    ]]
  ];
  <|"BasePower" -> base, "Slope" -> slope,
    "Residual" -> residual|>
];

endpointBesselBranches[term_, variable_Symbol, assumptions_] := Module[
  {bessels, bessel, kappa, argument, ordinaryKappa,
   lowerArgument, upperVariable, upperArgument, lowerSmall, upperSmall,
   endpoint, localVariable, localizedTerm, localBessel, localArgument,
   localArgumentPower, negativeKappa, replacements, data},
  bessels = Cases[term, _IRBesselK, {0, Infinity}];
  If[Length[bessels] =!= 1,
    Return[endpointDistributionFailure[
      "SingleEndpointBesselKPerRadialTermRequired",
      <|"Term" -> HoldForm[term], "Bessels" -> bessels|>
    ]]
  ];
  bessel = First[bessels];
  kappa = bessel[[1]];
  argument = bessel[[2]];
  lowerArgument = endpointIRLeadingData[argument, variable, assumptions];
  upperVariable = Unique["EFTrix`Private`endpointBesselUpper$"];
  upperArgument = endpointIRLeadingData[
    argument /. variable -> 1 - upperVariable,
    upperVariable,
    assumptions
  ];
  If[Lookup[lowerArgument, "Status", "Rejected"] =!= "Accepted" ||
      Lookup[upperArgument, "Status", "Rejected"] =!= "Accepted",
    Return[endpointDistributionFailure[
      "EndpointBesselArgumentPowerCountingFailed",
      <|"Lower" -> lowerArgument, "Upper" -> upperArgument|>
    ]]
  ];
  lowerSmall = endpointPowerLessQ[0, lowerArgument["Power"], assumptions] &&
    endpointPowerLessQ[upperArgument["Power"], 0, assumptions];
  upperSmall = endpointPowerLessQ[lowerArgument["Power"], 0, assumptions] &&
    endpointPowerLessQ[0, upperArgument["Power"], assumptions];
  If[! Xor[lowerSmall, upperSmall],
    Return[endpointDistributionFailure[
      "SingleSmallArgumentBesselEndpointRequired",
      <|"Argument" -> argument,
        "LowerPower" -> lowerArgument["Power"],
        "UpperPower" -> upperArgument["Power"]|>
    ]]
  ];
  endpoint = If[lowerSmall, 0, 1];
  localVariable = If[endpoint === 0,
    variable,
    Unique["EFTrix`Private`endpointBesselLocal$"]
  ];
  localizedTerm = endpointLocalizeExpression[
    term, variable, endpoint, localVariable
  ];
  If[FailureQ[localizedTerm], Return[localizedTerm]];
  localBessel = First@Cases[localizedTerm, _IRBesselK, {0, Infinity}];
  localArgument = localBessel[[2]];
  localArgumentPower = If[
    endpoint === 0,
    lowerArgument["Power"],
    upperArgument["Power"]
  ];
  ordinaryKappa = coefficientDomainToOrdinary[kappa];
  If[MissingQ[ordinaryKappa],
    Return[endpointDistributionFailure[
      "EndpointBesselOrderUnsupported",
      <|"Order" -> kappa|>
    ]]
  ];
  If[! TrueQ@Quiet@Check[
      FullSimplify[
        (-1 < ordinaryKappa < 0) || (0 < ordinaryKappa < 1),
        Assumptions -> assumptions
      ],
      False
    ],
    Return[endpointDistributionFailure[
      "NonintegerEndpointBesselOrderStripUnproven",
      <|"Order" -> kappa, "Assumptions" -> assumptions|>
    ]]
  ];
  negativeKappa = canonicalizeIR[IRProduct[{IRScalar[-1], kappa}]];
  replacements = {
    <|"Name" -> "GammaKappaBranch",
      "Replacement" -> canonicalizeIR[IRProduct[{
        IRScalar[1/2], IRGamma[kappa],
        IRPower[
          canonicalizeIR[IRProduct[{IRScalar[1/2], localArgument}]],
          negativeKappa
        ]
      }]]|>,
    <|"Name" -> "GammaMinusKappaBranch",
      "Replacement" -> canonicalizeIR[IRProduct[{
        IRScalar[1/2], IRGamma[negativeKappa],
        IRPower[
          canonicalizeIR[IRProduct[{IRScalar[1/2], localArgument}]],
          kappa
        ]
      }]]|>
  };
  data = Map[
    Function[branch,
      Module[{expandedBranch, components, componentData},
        expandedBranch = canonicalizeIR[
          algebraExpandProducts[
            localizedTerm /. localBessel -> branch["Replacement"]
          ]
        ];
        components = If[
          Head[expandedBranch] === IRSum,
          expandedBranch[[1]],
          {expandedBranch}
        ];
        componentData = MapIndexed[
          Function[{component, componentIndex},
            Module[{leading, nextPower, besselNextPower},
              leading = endpointIRLeadingGapData[
                component,
                localVariable,
                assumptions
              ];
              If[FailureQ[leading] ||
                  Lookup[leading, "Status", "Rejected"] =!= "Accepted",
                Return[endpointDistributionFailure[
                  "EndpointBesselBranchPowerCountingFailed",
                  <|"Endpoint" -> endpoint,
                    "Branch" -> branch["Name"],
                    "ComponentIndex" -> First[componentIndex],
                    "LeadingData" -> leading|>
                ], Module]
              ];
              besselNextPower = Quiet@Check[
                FullSimplify[
                  leading["Power"] + 2 localArgumentPower,
                  Assumptions -> assumptions
                ],
                leading["Power"] + 2 localArgumentPower
              ];
              nextPower = endpointMinimumPowerValue[
                {leading["NextPowerLowerBound"], besselNextPower},
                assumptions
              ];
              If[MissingQ[nextPower],
                Return[endpointDistributionFailure[
                  "EndpointBesselBranchGapUndetermined",
                  <|"Endpoint" -> endpoint,
                    "Branch" -> branch["Name"],
                    "ComponentIndex" -> First[componentIndex],
                    "CandidateNextPowers" -> {
                      leading["NextPowerLowerBound"], besselNextPower
                    }|>
                ], Module]
              ];
              <|"Name" -> branch["Name"],
                "BesselAsymptoticComponent" -> First[componentIndex],
                "SourceTerm" -> term,
                "Endpoint" -> endpoint,
                "BesselOrder" -> kappa,
                "BesselArgument" -> argument,
                "BesselArgumentLowerPower" -> lowerArgument["Power"],
                "BesselArgumentUpperPower" -> upperArgument["Power"],
                "BesselArgumentLocalPower" -> localArgumentPower,
                "OppositeEndpointBehavior" ->
                  "LargeArgumentExponentiallySuppressed",
                "Power" -> leading["Power"],
                "Coefficient" -> leading["Coefficient"],
                "NextPower" -> nextPower|>
            ]
          ],
          components
        ];
        If[AnyTrue[componentData, FailureQ],
          SelectFirst[componentData, FailureQ],
          componentData
        ]
      ]
    ],
    replacements
  ];
  If[AnyTrue[data, FailureQ],
    SelectFirst[data, FailureQ],
    Flatten[data, 1]
  ]
];

endpointRadialBranches[term_, variable_Symbol, assumptions_] := Module[
  {normalized, zero, bessels, endpointData},
  normalized = ReduceAlgebraIR[term];
  If[FailureQ[normalized], Return[normalized]];
  zero = AlgebraEquivalentQ[normalized, IRScalar[0]];
  If[TrueQ[zero], Return[{}]];
  bessels = Cases[normalized, _IRBesselK, {0, Infinity}];
  Which[
    Length[bessels] === 1,
      endpointBesselBranches[normalized, variable, And @@ assumptions],
    bessels === {},
      endpointData = endpointLocalLeadingGapData[
          normalized, variable, #, And @@ assumptions
        ] & /@ {0, 1};
      If[AnyTrue[endpointData, FailureQ],
        SelectFirst[endpointData, FailureQ],
        Map[
          <|"Name" -> "HomogeneousRadialBranch",
            "SourceTerm" -> normalized,
            "Endpoint" -> #["Endpoint"],
            "Power" -> #["Power"],
            "Coefficient" -> #["Coefficient"],
            "NextPower" -> #["NextPowerLowerBound"],
            "RemainderWitness" -> "RecursivePositivePowerGapLowerBound"|> &,
          endpointData
        ]
      ],
    True,
      endpointDistributionFailure[
        "MultipleEndpointBesselKPerRadialTermUnsupported",
        <|"Term" -> HoldForm[normalized], "Bessels" -> bessels|>
      ]
  ]
];

endpointClassifyBranch[
  branch_Association,
  analyticSymbol_Symbol,
  dimensionSymbol_Symbol,
  dimensionLimit_,
  assumptions_
] := Module[
  {power, nextPower, analyticData, alphaBase, fullLimitPower,
   dimensionData, analyticSlope, dimensionalSlope, positiveGap,
   limitNextPower, coefficient},
  power = branch["Power"];
  nextPower = Lookup[branch, "NextPower", Infinity];
  coefficient = Lookup[branch, "Coefficient", Missing["NotSpecified"]];
  If[MissingQ[coefficient],
    Return[endpointDistributionFailure[
      "EndpointBranchCoefficientRequired",
      <|"Branch" -> branch|>
    ]]
  ];
  analyticData = endpointAffineRegulatorPowerData[
    power, analyticSymbol, 0, assumptions
  ];
  If[FailureQ[analyticData], Return[analyticData]];
  alphaBase = analyticData["BasePower"];
  analyticSlope = analyticData["Slope"];
  fullLimitPower = Quiet@Check[
    FullSimplify[alphaBase /. dimensionSymbol -> dimensionLimit,
      Assumptions -> assumptions],
    alphaBase /. dimensionSymbol -> dimensionLimit
  ];
  limitNextPower = If[nextPower === Infinity, Infinity,
    Quiet@Check[
      FullSimplify[
        nextPower /. {analyticSymbol -> 0,
          dimensionSymbol -> dimensionLimit},
        Assumptions -> assumptions
      ],
      nextPower /. {analyticSymbol -> 0,
        dimensionSymbol -> dimensionLimit}
    ]
  ];
  positiveGap = TrueQ[nextPower === Infinity] ||
    TrueQ@Quiet@Check[
      FullSimplify[limitNextPower > fullLimitPower,
        Assumptions -> assumptions],
      False
    ];
  If[TrueQ@Quiet@Check[
      FullSimplify[fullLimitPower > -1, Assumptions -> assumptions],
      False
    ],
    Return[Join[branch, <|"Class" -> "EndpointIntegrable",
      "LimitPower" -> fullLimitPower|>]]
  ];
  If[endpointPowerEqualQ[alphaBase, -1, assumptions] &&
      ! endpointPowerEqualQ[analyticSlope, 0, assumptions],
    Return[Join[branch, <|
      "Class" -> "AnalyticEndpointSingular",
      "LimitPower" -> -1,
      "AnalyticSlope" -> analyticSlope,
      "InitialConvergenceCondition" ->
        Re[analyticSlope analyticSymbol] > 0|>]]
  ];
  If[endpointPowerEqualQ[fullLimitPower, -1, assumptions],
    dimensionData = endpointAffineRegulatorPowerData[
      alphaBase, dimensionSymbol, dimensionLimit, assumptions
    ];
    If[! FailureQ[dimensionData],
      dimensionalSlope = dimensionData["Slope"];
      If[! endpointPowerEqualQ[dimensionalSlope, 0, assumptions],
        Return[Join[branch, <|
          "Class" -> "DimensionalEndpointSingular",
          "LimitPower" -> -1,
          "PowerAtAnalyticLimit" -> alphaBase,
          "DimensionalSlope" -> dimensionalSlope,
          "InitialConvergenceCondition" ->
            Re[dimensionalSlope (dimensionSymbol - dimensionLimit)] > 0|>]]
      ]
    ]
  ];
  If[FreeQ[power, Alternatives[analyticSymbol, dimensionSymbol]] &&
      ! FreeQ[power, _Symbol] && positiveGap,
    Return[Join[branch, <|
      "Class" -> "ExternalParameterMeromorphicEndpoint",
      "LimitPower" -> fullLimitPower,
      "InitialConvergenceCondition" -> Re[fullLimitPower] > -1,
      "MeromorphicContinuation" ->
        "The endpoint-local power kernel is continued after subtracting the endpoint test value; additional Taylor subtractions are outside the current scope."
    |>]]
  ];
  endpointDistributionFailure[
    "UnsupportedEndpointBranchPower",
    <|"Endpoint" -> Lookup[branch, "Endpoint", Missing["NotSpecified"]],
      "Power" -> power,
      "AnalyticBasePower" -> alphaBase,
      "AnalyticSlope" -> analyticSlope,
      "FullLimitPower" -> fullLimitPower,
      "LimitNextPower" -> limitNextPower|>
  ]
];
