(* Physical-to-mathematical coefficient expression conversion. This boundary
   is consumed before native coefficient-domain classification. *)

ClearAll[coefficientDomainToOrdinary];

coefficientDomainToOrdinary[IRScalar[value_]] := value;

coefficientDomainToOrdinary[IRSum[terms_List]] := Module[{converted},
  converted = coefficientDomainToOrdinary /@ terms;
  If[AnyTrue[converted, MissingQ], Missing["Unsupported"], Total[converted]]
];

coefficientDomainToOrdinary[IRProduct[factors_List]] := Module[{converted},
  converted = coefficientDomainToOrdinary /@ factors;
  If[AnyTrue[converted, MissingQ], Missing["Unsupported"], Times @@ converted]
];

coefficientDomainToOrdinary[IRPower[base_, exponent_]] := Module[
  {convertedBase, convertedExponent},
  convertedBase = coefficientDomainToOrdinary[base];
  convertedExponent = coefficientDomainToOrdinary[exponent];
  If[
    MissingQ[convertedBase] || MissingQ[convertedExponent],
    Missing["Unsupported"],
    If[
      TrueQ[convertedBase === 0] && IntegerQ[convertedExponent] &&
        TrueQ[convertedExponent < 0],
      Missing["ZeroDenominator"],
      Power[convertedBase, convertedExponent]
    ]
  ]
];

coefficientDomainToOrdinary[value_Plus] := Module[{converted},
  converted = coefficientDomainToOrdinary /@ (List @@ value);
  If[AnyTrue[converted, MissingQ], Missing["Unsupported"], Total[converted]]
];

coefficientDomainToOrdinary[value_Times] := Module[{converted},
  converted = coefficientDomainToOrdinary /@ (List @@ value);
  If[AnyTrue[converted, MissingQ], Missing["Unsupported"], Times @@ converted]
];

coefficientDomainToOrdinary[value_Power] := Module[
  {convertedBase, convertedExponent},
  convertedBase = coefficientDomainToOrdinary[value[[1]]];
  convertedExponent = coefficientDomainToOrdinary[value[[2]]];
  If[
    MissingQ[convertedBase] || MissingQ[convertedExponent],
    Missing["Unsupported"],
    If[
      TrueQ[convertedBase === 0] && IntegerQ[convertedExponent] &&
        TrueQ[convertedExponent < 0],
      Missing["ZeroDenominator"],
      Power[convertedBase, convertedExponent]
    ]
  ]
];

coefficientDomainToOrdinary[value_Integer] := value;
coefficientDomainToOrdinary[value_Rational] := value;
coefficientDomainToOrdinary[value_Symbol] := value;
coefficientDomainToOrdinary[_] := Missing["Unsupported"];
