(* Exact scalar coefficient domains and identically-zero decisions. *)

(* Coefficient domains *)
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

(* Identical zero *)
(* Exact test whether an expression vanishes identically: whether its
   canonical rational form is zero. That form treats a function of symbols,
   such as Gamma[d/2], Log[x] or a scalar product, as an atom of its own. The
   nonzero certificate evaluates the same rational function at a fixed point:
   each such atom gets a distinct integer, and every symbol a distinct
   multiple of the denominators of the rational numbers in its symbolic
   exponents, so that exponents such as d/2 are integers there and sums,
   products and powers evaluate to one exact rational number. A finite
   nonzero exact value proves that the form is not zero. Only a zero value, a
   pole, or a value that is not an exact rational number is decided by the
   canonical rational form itself. The point is fixed, so the decision and
   its cost are reproducible. *)
ClearAll[identicallyZeroEvaluationPoint,identicallyZeroQ];

identicallyZeroEvaluationPoint[variables_List,scale_Integer] :=
  Thread[variables->scale Table[Prime[40+3 k],{k,Length[variables]}]];

identicallyZeroQ[expression_] := Module[{atoms=<||>,atomic,variables,scale,value},
  If[expression===0,Return[True]];
  If[NumberQ[expression],Return[expression===0]];
  atomic=expression/.x_/;!AtomQ[x] && !MemberQ[{Plus,Times,Power},Head[x]] && !FreeQ[x,s_Symbol/;!NumericQ[s]]:>
    Lookup[atoms,Key[x],atoms[x]=N[Prime[40+Length[atoms]],30]];
  variables=DeleteDuplicates@Cases[atomic,s_Symbol/;!NumericQ[s],{0,Infinity}];
  scale=LCM@@Prepend[Denominator[DeleteDuplicates@Cases[
    Cases[atomic,Power[_,e_]/;!FreeQ[e,s_Symbol/;!NumericQ[s]]:>e,{0,Infinity}],_Rational,{0,Infinity}]],1];
  value=Quiet[atomic/.Thread[variables->N[scale Table[Prime[4+k],{k,Length[variables]}],30]]];
  If[!NumberQ[value] && NumericQ[value],value=Quiet[N[value,30]]];
  If[NumberQ[value] && Precision[value]>=15 && value!=0,Return[False]];
  TrueQ@Quiet@Check[Cancel[Together[expression]]===0,False]
];
