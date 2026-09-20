(* Endpoint convergence analysis at generic parameters. Coordinate-local powers
   and Bessel branches establish integration and causal-boundary domains; the
   full regulated kernel is retained. This is not a regulator expansion. *)

ClearAll[
  endpointDistributionFailure,
  endpointPowerEqualQ,
  endpointPowerLessQ,
  endpointPowerLessEqualQ,
  endpointScalarPositiveQ,
  endpointIRPositiveQ,
  endpointCanonicalScalarPowers,
  endpointScalarLeadingData,
  endpointExactScalarNormalize,
  endpointIRLeadingData,
  endpointMinimumPowerValue,
  endpointLeadingGapResult,
  endpointScalarLeadingGapData,
  endpointIRLeadingGapData,
  endpointLocalizeExpression,
  endpointLocalLeadingGapData,
  endpointBesselBranches,
  endpointRadialBranches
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

(* Positivity of a semantic IR scalar may depend on caller-supplied kinematic
   assumptions for objects which intentionally do not belong to the ordinary
   coefficient ring (for example a transverse radius).  Convert only the
   explicit scalar algebra wrappers and keep every other semantic object
   opaque and identical in both the condition and the assumptions.  This is a
   local logical proof; it never rewrites the mathematical result. *)
endpointIRPositiveQ[expression_, assumptions_] := Module[
  {convert, ordinary, ordinaryAssumptions},
  convert[value_] := Which[
    MatchQ[value, IRScalar[_]], convert[value[[1]]],
    Head[Unevaluated[value]] === IRSum,
      Total[convert /@ value[[1]]],
    Head[Unevaluated[value]] === IRProduct,
      Times @@ (convert /@ value[[1]]),
    Head[Unevaluated[value]] === IRPower,
      convert[value[[1]]]^convert[value[[2]]],
    Head[Unevaluated[value]] === IRAbs,
      Abs[convert[value[[1]]]],
    AtomQ[Unevaluated[value]], value,
    With[{head = Head[value]}, Context[head] === "System`"],
      With[{head = Head[value]},
        Apply[head, convert /@ (List @@ value)]
      ],
    True,
      value
  ];
  ordinary = Quiet@Check[convert[expression], $Failed];
  ordinaryAssumptions = Quiet@Check[convert[assumptions], $Failed];
  If[ordinary === $Failed || ordinaryAssumptions === $Failed,
    Return[False, Module]
  ];
  TrueQ@Quiet@Check[
    FullSimplify[ordinary > 0, Assumptions -> ordinaryAssumptions],
    False
  ]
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

endpointBesselBranches[term_, variable_Symbol, assumptions_] := Module[
  {bessels, bessel, kappa, argument, ordinaryKappa,
   lowerArgument, upperVariable, upperArgument, lowerSmall, upperSmall,
   lowerLarge, upperLarge, lowerFinite, upperFinite, lowerCoefficient,
   upperCoefficient, endpoint, oppositeBehavior, finiteEndpoint = None,
   localVariable, localizedTerm, localBessel, localArgument,
   localArgumentPower, negativeKappa, besselOrderCondition,
   besselOrderConditionReduced, replacements, data, finiteVariable,
   finiteTerm, finiteBessel, finiteArgument, finiteArgumentData,
   finiteArgumentCoefficient, finiteArgumentOrdinary, finiteConstantBessel,
   finiteReducedTerm, finiteComponents, finiteComponentData, finiteLeading,
   finiteArgumentGap, finiteNextPower, finiteBranch = {}},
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
  lowerSmall = endpointPowerLessQ[0, lowerArgument["Power"], assumptions];
  upperSmall = endpointPowerLessQ[0, upperArgument["Power"], assumptions];
  lowerLarge = endpointPowerLessQ[lowerArgument["Power"], 0, assumptions];
  upperLarge = endpointPowerLessQ[upperArgument["Power"], 0, assumptions];
  lowerFinite = endpointPowerEqualQ[lowerArgument["Power"], 0, assumptions] &&
    endpointIRPositiveQ[lowerArgument["Coefficient"], assumptions];
  upperFinite = endpointPowerEqualQ[upperArgument["Power"], 0, assumptions] &&
    endpointIRPositiveQ[upperArgument["Coefficient"], assumptions];
  If[
    ! Xor[
      lowerSmall && (upperLarge || upperFinite),
      upperSmall && (lowerLarge || lowerFinite)
    ],
    Return[endpointDistributionFailure[
      "SingleSmallArgumentBesselEndpointRequired",
      <|"Argument" -> argument,
        "LowerPower" -> lowerArgument["Power"],
        "UpperPower" -> upperArgument["Power"],
        "LowerFinitePositive" -> lowerFinite,
        "UpperFinitePositive" -> upperFinite|>
    ]]
  ];
  endpoint = If[lowerSmall, 0, 1];
  oppositeBehavior = If[
    endpoint === 0,
    If[upperLarge,
      "LargeArgumentExponentiallySuppressed",
      finiteEndpoint = 1; "FinitePositiveArgumentRegular"
    ],
    If[lowerLarge,
      "LargeArgumentExponentiallySuppressed",
      finiteEndpoint = 0; "FinitePositiveArgumentRegular"
    ]
  ];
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
  besselOrderCondition =
    (-1 < Re[ordinaryKappa] < 0) || (0 < Re[ordinaryKappa] < 1);
  besselOrderConditionReduced = Quiet@Check[
    FullSimplify[besselOrderCondition, Assumptions -> assumptions],
    besselOrderCondition
  ];
  If[SameQ[besselOrderConditionReduced, False],
    Return[endpointDistributionFailure[
      "NonintegerEndpointBesselOrderStripExcluded",
      <|"Order" -> kappa, "Assumptions" -> assumptions,
        "RequiredInitialDomain" -> besselOrderCondition|>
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
                "OppositeEndpointBehavior" -> oppositeBehavior,
                "InitialDomainConditions" ->
                  DeleteCases[{besselOrderConditionReduced}, True],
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
    Return[SelectFirst[data, FailureQ]]
  ];
  If[finiteEndpoint =!= None,
    finiteVariable = Unique["EFTrix`Private`endpointBesselFinite$"];
    finiteTerm = endpointLocalizeExpression[
      term,
      variable,
      finiteEndpoint,
      finiteVariable
    ];
    If[FailureQ[finiteTerm], Return[finiteTerm]];
    finiteBessel = First@Cases[finiteTerm, _IRBesselK, {0, Infinity}];
    finiteArgument = finiteBessel[[2]];
    finiteArgumentData = endpointIRLeadingGapData[
      finiteArgument,
      finiteVariable,
      assumptions
    ];
    If[
      FailureQ[finiteArgumentData] ||
        Lookup[finiteArgumentData, "Status", "Rejected"] =!= "Accepted" ||
        ! endpointPowerEqualQ[finiteArgumentData["Power"], 0, assumptions],
      Return[endpointDistributionFailure[
        "FiniteBesselArgumentEndpointPowerCountingFailed",
        <|"Endpoint" -> finiteEndpoint,
          "ArgumentData" -> finiteArgumentData|>
      ]]
    ];
    finiteArgumentCoefficient = finiteArgumentData["Coefficient"];
    If[
      ! endpointIRPositiveQ[finiteArgumentCoefficient, assumptions],
      Return[endpointDistributionFailure[
        "PositiveFiniteBesselArgumentEndpointUnproven",
        <|"Endpoint" -> finiteEndpoint,
          "Coefficient" -> finiteArgumentCoefficient,
          "Assumptions" -> assumptions|>
      ]]
    ];
    finiteArgumentGap = If[
      finiteArgumentData["NextPowerLowerBound"] === Infinity,
      Infinity,
      Quiet@Check[
        FullSimplify[
          finiteArgumentData["NextPowerLowerBound"] -
            finiteArgumentData["Power"],
          Assumptions -> assumptions
        ],
        finiteArgumentData["NextPowerLowerBound"] -
          finiteArgumentData["Power"]
      ]
    ];
    If[
      finiteArgumentGap =!= Infinity &&
        ! endpointPowerLessQ[0, finiteArgumentGap, assumptions],
      Return[endpointDistributionFailure[
        "PositiveFiniteBesselArgumentGapUnproven",
        <|"Endpoint" -> finiteEndpoint,
          "ArgumentData" -> finiteArgumentData,
          "Gap" -> finiteArgumentGap|>
      ]]
    ];
    finiteConstantBessel = IRBesselK[kappa, finiteArgumentCoefficient];
    finiteReducedTerm = canonicalizeIR[
      algebraExpandProducts[
        finiteTerm /. finiteBessel -> finiteConstantBessel
      ]
    ];
    finiteComponents = If[
      Head[finiteReducedTerm] === IRSum,
      finiteReducedTerm[[1]],
      {finiteReducedTerm}
    ];
    finiteComponentData = MapIndexed[
      Function[{component, componentIndex},
        finiteLeading = endpointIRLeadingGapData[
          component,
          finiteVariable,
          assumptions
        ];
        If[
          FailureQ[finiteLeading] ||
            Lookup[finiteLeading, "Status", "Rejected"] =!= "Accepted",
          Return[endpointDistributionFailure[
            "FiniteBesselEndpointPowerCountingFailed",
            <|"Endpoint" -> finiteEndpoint,
              "ComponentIndex" -> First[componentIndex],
              "LeadingData" -> finiteLeading|>
          ], Module]
        ];
        finiteNextPower = endpointMinimumPowerValue[
          {
            finiteLeading["NextPowerLowerBound"],
            If[
              finiteArgumentGap === Infinity,
              Infinity,
              finiteLeading["Power"] + finiteArgumentGap
            ]
          },
          assumptions
        ];
        If[MissingQ[finiteNextPower],
          Return[endpointDistributionFailure[
            "FiniteBesselEndpointGapUndetermined",
            <|"Endpoint" -> finiteEndpoint,
              "ComponentIndex" -> First[componentIndex],
              "LeadingData" -> finiteLeading,
              "ArgumentGap" -> finiteArgumentGap|>
          ], Module]
        ];
        <|
          "Name" -> "FinitePositiveBesselArgumentBranch",
          "BesselAsymptoticComponent" -> First[componentIndex],
          "SourceTerm" -> term,
          "Endpoint" -> finiteEndpoint,
          "BesselOrder" -> kappa,
          "BesselArgument" -> argument,
          "BesselArgumentLowerPower" -> lowerArgument["Power"],
          "BesselArgumentUpperPower" -> upperArgument["Power"],
          "BesselArgumentLocalPower" -> 0,
          "BesselArgumentEndpointCoefficient" -> finiteArgumentCoefficient,
          "OppositeEndpointBehavior" -> "SmallArgumentExpandedSeparately",
          "InitialDomainConditions" ->
            DeleteCases[{besselOrderConditionReduced}, True],
          "Power" -> finiteLeading["Power"],
          "Coefficient" -> finiteLeading["Coefficient"],
          "NextPower" -> finiteNextPower,
          "RemainderWitness" ->
            "BesselK is analytic in its positive finite real argument; the recorded positive argument gap bounds its first local correction."
        |>
      ],
      finiteComponents
    ];
    If[AnyTrue[finiteComponentData, FailureQ],
      Return[SelectFirst[finiteComponentData, FailureQ]]
    ];
    finiteBranch = finiteComponentData
  ];
  Join[Flatten[data, 1], finiteBranch]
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
