(* Exact ordinary-polynomial coordinate algorithms, independent of loop count,
   model, propagator head and backend. These routines never interpret an i0,
   distribution or integration domain. Callers retain those semantics and must
   carry the returned branch conditions into subsequent transformations. *)

ClearAll[
  polynomialCoordinateFailure,
  polynomialCoordinateVariablesQ,
  polynomialCoordinateExactQ,
  polynomialAffineData,
  polynomialAffineDependencyData,
  polynomialAffineCoordinateMap,
  polynomialCoordinateCoefficients,
  polynomialLaurentDecomposition
];

(* Extract an ordinary polynomial over its coordinate-independent coefficient
   field. A positive-coefficient skeleton supplies a superset of its monomial
   support without expanding the spectator parameters. Coefficient then reads
   the actual coefficients from the original expression, including cancellations.
   Callers have already classified the expression as a coordinate polynomial. *)
polynomialCoordinateCoefficients[expression_,variables_List] := Module[{support,exponents,rules},
  support[value_] := Which[
    FreeQ[value,Alternatives@@variables],1,
    Head[value]===Power,support[First[value]]^Last[value],
    AtomQ[value],value,True,Map[support,value]];
  WithCleanup[
    exponents=First/@CoefficientRules[support[expression],variables];
    rules=Map[Function[powers,powers->Fold[Coefficient[#1,First[#2],Last[#2]]&,
      expression,Transpose[{variables,powers}]]],exponents];
    Select[rules,Last[#]=!=0&],
    Clear[support]]
];

polynomialCoordinateFailure[tag_, data_Association : <||>] := Failure[tag, data];
polynomialCoordinateVariablesQ[variables_List] := variables =!= {} &&
  AllTrue[variables, MatchQ[#, _Symbol] &] && DuplicateFreeQ[variables];
polynomialCoordinateVariablesQ[_] := False;
polynomialCoordinateExactQ[expression_] := FreeQ[expression,
  _Real | _Missing | _Failure | Indeterminate | _DirectedInfinity | $Failed];

(* The residual check rejects mixed terms and powers of degree greater than one;
   taking Coefficient alone would silently discard them. Rectangular matrices
   are allowed here so coordinate completion can use the same decomposition. *)
polynomialAffineData[polynomials_List, variables_List] := Module[
  {rows, constants, residual},
  If[! polynomialCoordinateVariablesQ[variables] ||
      ! polynomialCoordinateExactQ[polynomials] ||
      ! AllTrue[polynomials, PolynomialQ[#, variables] &],
    Return[polynomialCoordinateFailure["ExactPolynomialCoordinatesRequired"]]];
  rows = Table[Coefficient[polynomial, variable],
    {polynomial, polynomials}, {variable, variables}];
  constants = (# /. Thread[variables -> 0]) & /@ polynomials;
  residual = MapThread[Expand[#1 - #2.variables - #3] &,
    {polynomials, rows, constants}];
  If[! AllTrue[residual, SameQ[#, 0] &],
    Return[polynomialCoordinateFailure["AffinePolynomialCoordinatesRequired",
      <|"Residual" -> residual|>]]];
  <|"Rows" -> rows, "Constants" -> constants|>
];

(* Exact dependencies among affine forms p_i=A_i.u+b_i.  A null vector c of
   Transpose[A] gives Sum_i c_i p_i = c.b, so a nonzero constant on the right
   is precisely the algebraic datum needed for denominator partial fractions.
   This layer deliberately knows nothing about pole prescriptions. *)
polynomialAffineDependencyData[polynomials_List, variables_List] := Module[
  {data, rows, constants, basis, relationConstants, rank},
  If[polynomials === {},
    Return[<|"Rank" -> 0, "NullSpaceBasis" -> {}, "RelationConstants" -> {}|>]
  ];
  data = polynomialAffineData[polynomials, variables];
  If[FailureQ[data], Return[data]];
  rows = data["Rows"];
  constants = data["Constants"];
  basis = Quiet@Check[NullSpace[Transpose[rows]], $Failed];
  If[basis === $Failed,
    Return[polynomialCoordinateFailure["AffineDependencySolveFailed",
      <|"Rows" -> rows|>]]
  ];
  rank = Length[polynomials] - Length[basis];
  relationConstants = (Cancel[Together[# . constants]] &) /@ basis;
  <|"Rank" -> rank,
    "NullSpaceBasis" -> basis, "RelationConstants" -> relationConstants|>
];

polynomialAffineCoordinateMap[
  polynomials_List, variables_List, coordinates_List
] := Module[
  {data, rows, constants, determinant, solution, inverse, conditions},
  If[! polynomialCoordinateVariablesQ[variables] ||
      ! polynomialCoordinateVariablesQ[coordinates] ||
      Length[variables] =!= Length[coordinates] ||
      Length[polynomials] =!= Length[variables] ||
      ! DuplicateFreeQ[Join[variables, coordinates]] ||
      ! AllTrue[coordinates, FreeQ[polynomials, #] &],
    Return[polynomialCoordinateFailure["InvalidPolynomialCoordinateMapVariables"]]];
  data = polynomialAffineData[polynomials, variables];
  If[FailureQ[data], Return[data]];
  rows = data["Rows"];
  constants = data["Constants"];
  determinant = Factor[Det[rows]];
  If[TrueQ[determinant === 0],
    Return[polynomialCoordinateFailure["SingularPolynomialCoordinateMap",
      <|"Determinant" -> determinant|>]]];
  solution = Quiet@Check[LinearSolve[rows, coordinates - constants], $Failed];
  If[solution === $Failed,
    Return[polynomialCoordinateFailure["PolynomialCoordinateSolveFailed"]]];
  inverse = Thread[variables -> solution];
  conditions = DeleteCases[DeleteDuplicates[
    (# != 0 &) /@ Join[{determinant},
      (Denominator[Together[#]] &) /@ Flatten[{rows, constants}]]], True];
  <|"InverseRules" -> inverse, "BranchConditions" -> conditions|>
];

(* Cancel the complete rational expression first. A Laurent polynomial is
   exactly a polynomial divided by one coordinate monomial with a coordinate-
   independent coefficient. CoefficientRules therefore handles arbitrary
   dimension, numerator degree and integer indices without enumerating syntax
   patterns or individual physical expressions. *)
polynomialLaurentDecomposition[expression_, variables_List] := Module[
  {normalized, numerator, denominator, denominatorRules, denominatorPower,
   denominatorCoefficient, numeratorRules, terms},
  If[! polynomialCoordinateVariablesQ[variables] ||
      ! polynomialCoordinateExactQ[expression],
    Return[polynomialCoordinateFailure["ExactLaurentCoordinatesRequired"]]];
  normalized = Quiet@Check[Cancel[Together[expression]], $Failed];
  If[normalized === $Failed,
    Return[polynomialCoordinateFailure["LaurentNormalizationFailed"]]];
  numerator = Numerator[normalized];
  denominator = Denominator[normalized];
  If[! PolynomialQ[numerator, variables] || ! PolynomialQ[denominator, variables],
    Return[polynomialCoordinateFailure["RationalPolynomialCoordinatesRequired"]]];
  denominatorRules = CoefficientRules[denominator, variables];
  If[Length[denominatorRules] =!= 1,
    Return[polynomialCoordinateFailure["NonLaurentPolynomialCoordinates",
      <|"Expression" -> normalized, "Denominator" -> denominator|>]]];
  denominatorPower = denominatorRules[[1, 1]];
  denominatorCoefficient = denominatorRules[[1, 2]];
  numeratorRules = CoefficientRules[numerator, variables];
  terms = ({#[[1]] - denominatorPower,
      Cancel[#[[2]]/denominatorCoefficient]} &) /@ numeratorRules;
  terms = Select[terms, ! TrueQ[#[[2]] === 0] &];
  <|"Terms" -> terms|>
];
