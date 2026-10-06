(* Exact rational-function predicates over the declared scalar variables.
   Every polynomial coefficient must be an exact rational number. *)

ClearAll[
  coefficientDomainRationalCoefficientQ,
  coefficientDomainRationalPolynomialQ,
  coefficientDomainRationalQ
];

coefficientDomainRationalCoefficientQ[value_] :=
  IntegerQ[value] || MatchQ[value, _Rational];

coefficientDomainRationalPolynomialQ[polynomial_, declarations_List] := Module[
  {coefficients},
  If[! PolynomialQ[polynomial, declarations], Return[False]];
  coefficients = If[
    declarations === {},
    {polynomial},
    Quiet@Check[Last /@ CoefficientRules[polynomial, declarations], $Failed]
  ];
  coefficients =!= $Failed &&
    AllTrue[coefficients, coefficientDomainRationalCoefficientQ]
];

coefficientDomainRationalQ[ordinary_, declarations_List] := Module[
  {together, numerator, denominator},
  If[MissingQ[ordinary], Return[False]];
  together = Quiet@Check[Together[ordinary], $Failed];
  If[together === $Failed || ! FreeQ[together, _Real], Return[False]];
  numerator = Numerator[together];
  denominator = Denominator[together];
  coefficientDomainRationalPolynomialQ[numerator, declarations] &&
    coefficientDomainRationalPolynomialQ[denominator, declarations] &&
    ! TrueQ[denominator === 0]
];
