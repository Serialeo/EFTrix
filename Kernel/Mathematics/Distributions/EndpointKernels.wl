(* Endpoint meromorphic kernels and exact coefficient-series conversion. Retains the explicitly bounded order/pole scope; not a general distribution solver. *)

ClearAll[
  endpointLaurentOrderGuard,
  endpointSeriesConvert,
  endpointSeriesCoefficientIR,
  endpointMathematicalReplace
];

(* Certify the complete Laurent window before taking selected coefficients.
   A vanishing coefficient at -1 does not exclude a pole at -2, and a vanishing
   coefficient at -2 does not exclude a pole at -3. Normal[Series] retains every
   lower order through the requested upper order; exact polynomial-coordinate
   decomposition rejects noninteger powers, logarithmic coefficient dependence
   and unresolved non-Laurent series instead of silently discarding them. *)
endpointLaurentOrderGuard[
  expression_, parameter_Symbol, center_, minimum_Integer, through_Integer
] := Module[{conversion, series, shift, decomposition, powers},
  If[minimum > through || ! FreeQ[center, parameter],
    Return[endpointDistributionFailure["InvalidEndpointLaurentWindow"]]];
  conversion = endpointSeriesConvert[expression, parameter];
  If[FailureQ[conversion], Return[conversion]];
  series = Block[{$Assumptions = True}, Quiet@Check[
    Series[conversion["Ordinary"], {parameter, center, through}], $Failed]];
  If[series === $Failed || ! FreeQ[series, _Series | _SeriesCoefficient],
    Return[endpointDistributionFailure["EndpointLaurentOrderUnproven"]]];
  decomposition = polynomialLaurentDecomposition[
    Normal[series] /. parameter -> center + shift, {shift}];
  If[FailureQ[decomposition],
    Return[endpointDistributionFailure["EndpointLaurentOrderUnproven",
      <|"Cause" -> decomposition|>]]];
  powers = (#[[1, 1]] &) /@ decomposition["Terms"];
  If[powers =!= {} && Min[powers] < minimum,
    Return[endpointDistributionFailure["EndpointRegulatorPoleOrderOutsideScope",
      <|"Parameter" -> parameter, "Center" -> center,
        "MinimumAllowedOrder" -> minimum, "ActualMinimumOrder" -> Min[powers],
        "ExpansionThroughOrder" -> through|>]]];
  True
];

(* Convert an x-free IR coefficient to an ordinary scalar expression for a
   regulator series while freezing non-scalar semantic objects.  Identical IR
   objects reuse the same frozen symbol, so cancellations remain visible. *)
endpointSeriesConvert[expression_, parameter_Symbol] := Module[
  {frozen = {}, freeze, toOrdinary, fromOrdinary, ordinary, reduced, failure = None},
  freeze[value_] := Module[{position, symbol},
    position = SelectFirst[
      Range[Length[frozen]],
      SameQ[frozen[[#, 2]], value] &,
      Missing["NotFound"]
    ];
    If[! MissingQ[position], Return[frozen[[position, 1]]]];
    AppendTo[frozen, {symbol, value}];
    symbol
  ];
  toOrdinary[value_] := Which[
    MatchQ[value, IRScalar[_]], value[[1]],
    Head[Unevaluated[value]] === IRSum,
      Total[toOrdinary /@ value[[1]]],
    Head[Unevaluated[value]] === IRProduct,
      Times @@ (toOrdinary /@ value[[1]]),
    Head[Unevaluated[value]] === IRPower,
      toOrdinary[value[[1]]]^toOrdinary[value[[2]]],
    Head[Unevaluated[value]] === IRGamma,
      Gamma[toOrdinary[value[[1]]]],
    Head[Unevaluated[value]] === IRLog,
      Log[toOrdinary[value[[1]]]],
    Head[Unevaluated[value]] === IRAbs,
      Abs[toOrdinary[value[[1]]]],
    Head[Unevaluated[value]] === IRBesselK,
      BesselK[toOrdinary[value[[1]]], toOrdinary[value[[2]]]],
    MatchQ[value, IRTensor["EikonalScalarDenominator", {}, {_, _IRPolePrescription}, _Association]],
      If[
        FreeQ[value[[3]], parameter],
        freeze[value],
        failure = endpointDistributionFailure[
          "RegulatorDependentFrozenEikonalTensorUnsupported",
          <|"Tensor" -> HoldForm[value], "Parameter" -> parameter|>
        ];
        0
      ],
    MatchQ[value, IRScalarProduct[_IRAlgebraSpace, _, _]],
      reduced = ReduceAlgebraIR[value];
      If[
        FailureQ[reduced],
        failure = reduced; 0,
        If[
          ! SameQ[reduced, value],
          toOrdinary[reduced],
          If[
            FreeQ[{value[[2]], value[[3]]}, parameter],
            freeze[value],
            failure = endpointDistributionFailure[
              "RegulatorDependentScalarProductUnsupported",
              <|"ScalarProduct" -> HoldForm[value], "Parameter" -> parameter|>
            ];
            0
          ]
        ]
      ],
    Head[Unevaluated[value]] === IRTransverseRadius,
      freeze[value],
    AtomQ[Unevaluated[value]], value,
    FreeQ[value, parameter], freeze[value],
    True,
      failure = endpointDistributionFailure[
        "UnsupportedRegulatorSeriesIRNode",
        <|"Expression" -> HoldForm[value], "Parameter" -> parameter|>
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
        canonicalizeIR[IRPower[fromOrdinary[value[[1]]], fromOrdinary[value[[2]]]]],
      Head[Unevaluated[value]] === Gamma,
        canonicalizeIR[IRGamma[fromOrdinary[value[[1]]]]],
      Head[Unevaluated[value]] === Log,
        canonicalizeIR[IRLog[fromOrdinary[value[[1]]]]],
      Head[Unevaluated[value]] === Abs,
        canonicalizeIR[IRAbs[fromOrdinary[value[[1]]]]],
      Head[Unevaluated[value]] === BesselK,
        canonicalizeIR[IRBesselK[fromOrdinary[value[[1]]], fromOrdinary[value[[2]]]]],
      True,
        endpointDistributionFailure[
          "UnsupportedOrdinaryRegulatorSeriesNode",
          <|"Expression" -> HoldForm[value]|>
        ]
    ]
  ];
  ordinary = toOrdinary[expression];
  If[FailureQ[failure], Return[failure]];
  <|"Ordinary" -> ordinary, "FromOrdinary" -> fromOrdinary,
    "FrozenObjects" -> frozen|>
];

endpointSeriesCoefficientIR[
  expression_, parameter_Symbol, center_, order_Integer
] := Module[{conversion, coefficient, converted, failure},
  conversion = endpointSeriesConvert[expression, parameter];
  If[FailureQ[conversion], Return[conversion]];
  coefficient = Quiet@Check[
    SeriesCoefficient[conversion["Ordinary"], {parameter, center, order}],
    $Failed
  ];
  If[coefficient === $Failed ||
      ! FreeQ[coefficient, _SeriesCoefficient | parameter] ||
      ! polynomialCoordinateExactQ[coefficient],
    Return[endpointDistributionFailure[
      "EndpointRegulatorSeriesCoefficientFailed",
      <|"Parameter" -> parameter, "Center" -> center, "Order" -> order,
        "Expression" -> HoldForm[expression]|>
    ]]
  ];
  converted = conversion["FromOrdinary"][coefficient];
  failure = FirstCase[converted, item_Failure :> item, None, {0, Infinity}];
  If[FailureQ[failure], failure, canonicalizeIR[converted]]
];

(* Replace regulator symbols only in mathematical data.  Algebra-space and
   tensor metadata are semantic declarations, not scalar regulator dependence;
   changing a formal Dimension field there would make otherwise identical
   eikonal/fourier objects fail to cancel against Laurent coefficients whose
   semantic objects were intentionally frozen during SeriesCoefficient. *)
endpointMathematicalReplace[expression_, rules_List] := Module[
  {symbols, converted, reduced},
  symbols = First /@ rules;
  converted = Which[
    MatchQ[expression, IRScalar[_]],
      canonicalizeIR[IRScalar[expression[[1]] /. rules]],
    AtomQ[Unevaluated[expression]],
      Replace[expression, rules],
    Head[Unevaluated[expression]] === IRSum,
      canonicalizeIR[IRSum[endpointMathematicalReplace[#, rules] & /@ expression[[1]]]],
    Head[Unevaluated[expression]] === IRProduct,
      canonicalizeIR[IRProduct[endpointMathematicalReplace[#, rules] & /@ expression[[1]]]],
    Head[Unevaluated[expression]] === IRPower,
      canonicalizeIR[IRPower[
        endpointMathematicalReplace[expression[[1]], rules],
        endpointMathematicalReplace[expression[[2]], rules]
      ]],
    Head[Unevaluated[expression]] === IRGamma,
      canonicalizeIR[IRGamma[endpointMathematicalReplace[expression[[1]], rules]]],
    Head[Unevaluated[expression]] === IRLog,
      canonicalizeIR[IRLog[endpointMathematicalReplace[expression[[1]], rules]]],
    Head[Unevaluated[expression]] === IRAbs,
      canonicalizeIR[IRAbs[endpointMathematicalReplace[expression[[1]], rules]]],
    Head[Unevaluated[expression]] === IRExp,
      canonicalizeIR[IRExp[endpointMathematicalReplace[expression[[1]], rules]]],
    Head[Unevaluated[expression]] === IRBesselJ,
      canonicalizeIR[IRBesselJ[
        endpointMathematicalReplace[expression[[1]], rules],
        endpointMathematicalReplace[expression[[2]], rules]
      ]],
    Head[Unevaluated[expression]] === IRBesselK,
      canonicalizeIR[IRBesselK[
        endpointMathematicalReplace[expression[[1]], rules],
        endpointMathematicalReplace[expression[[2]], rules]
      ]],
    MatchQ[
      expression,
      IRTensor["EikonalScalarDenominator", {}, {_, _IRPolePrescription}, _Association]
    ],
      IRTensor[
        "EikonalScalarDenominator", {},
        {
          endpointMathematicalReplace[expression[[3, 1]], rules],
          expression[[3, 2]]
        },
        expression[[4]]
      ],
    MatchQ[expression, IRScalarProduct[_IRAlgebraSpace, _, _]],
      reduced = ReduceAlgebraIR[expression];
      If[
        FailureQ[reduced],
        reduced,
        If[
          ! SameQ[reduced, expression],
          endpointMathematicalReplace[reduced, rules],
          If[
            FreeQ[{expression[[2]], expression[[3]]}, Alternatives @@ symbols],
            expression,
            endpointDistributionFailure[
              "RegulatorDependentScalarProductSubstitutionUnsupported",
              <|"ScalarProduct" -> HoldForm[expression], "Rules" -> rules|>
            ]
          ]
        ]
      ],
    Head[Unevaluated[expression]] === IRTransverseRadius,
      expression,
    FreeQ[expression, Alternatives @@ symbols],
      expression,
    True,
      endpointDistributionFailure[
        "UnsupportedMathematicalRegulatorSubstitutionNode",
        <|"Expression" -> HoldForm[expression], "Rules" -> rules|>
      ]
  ];
  converted
];
