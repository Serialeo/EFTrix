(* Exact ordinary-polynomial coordinate algorithms, independent of loop count,
   model, propagator head and backend. These routines never interpret an i0,
   distribution or integration domain. Callers retain those semantics and must
   carry the returned branch conditions into their transformation evidence. *)

ClearAll[
  polynomialCoordinateFailure,
  polynomialCoordinateVariablesQ,
  polynomialCoordinateExactQ,
  polynomialAffineData,
  polynomialAffineDependencyData,
  polynomialAffineCoordinateMap,
  polynomialLaurentDecomposition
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
  {data, rows, constants, basis, relationConstants, residuals, rank},
  If[polynomials === {},
    Return[<|"Polynomials" -> {}, "Rows" -> {}, "Constants" -> {},
      "Rank" -> 0, "NullSpaceBasis" -> {}, "RelationConstants" -> {},
      "RelationResiduals" -> {}|>]
  ];
  data = polynomialAffineData[polynomials, variables];
  If[FailureQ[data], Return[data]];
  rows = data["Rows"];
  constants = data["Constants"];
  rank = MatrixRank[rows];
  basis = Quiet@Check[NullSpace[Transpose[rows]], $Failed];
  If[basis === $Failed || ! ListQ[basis],
    Return[polynomialCoordinateFailure["AffineDependencySolveFailed",
      <|"Rows" -> rows|>]]
  ];
  relationConstants = (Cancel[Together[# . constants]] &) /@ basis;
  residuals = MapThread[
    Function[{coefficients, constant},
      Cancel[Together[coefficients . polynomials - constant]]
    ],
    {basis, relationConstants}
  ];
  If[! AllTrue[residuals, SameQ[#, 0] &],
    Return[polynomialCoordinateFailure["AffineDependencyIdentityFailed",
      <|"Residuals" -> residuals|>]]
  ];
  <|"Polynomials" -> polynomials, "Rows" -> rows,
    "Constants" -> constants, "Rank" -> rank,
    "NullSpaceBasis" -> basis, "RelationConstants" -> relationConstants,
    "RelationResiduals" -> residuals|>
];

polynomialAffineCoordinateMap[
  polynomials_List, variables_List, coordinates_List
] := Module[
  {data, rows, constants, determinant, solution, forward, inverse,
   forwardResidual, inverseResidual, conditions},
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
  If[TrueQ[determinant === 0] || ! polynomialCoordinateExactQ[determinant],
    Return[polynomialCoordinateFailure["SingularPolynomialCoordinateMap",
      <|"Determinant" -> determinant|>]]];
  solution = Quiet@Check[LinearSolve[rows, coordinates - constants], $Failed];
  If[! ListQ[solution] || ! polynomialCoordinateExactQ[solution],
    Return[polynomialCoordinateFailure["PolynomialCoordinateSolveFailed"]]];
  forward = Thread[coordinates -> polynomials];
  inverse = Thread[variables -> solution];
  forwardResidual = (Cancel[Together[#]] &) /@ ((polynomials /. inverse) - coordinates);
  inverseResidual = (Cancel[Together[#]] &) /@ ((solution /. forward) - variables);
  If[! AllTrue[Join[forwardResidual, inverseResidual], SameQ[#, 0] &],
    Return[polynomialCoordinateFailure["PolynomialCoordinateInverseIdentityFailed",
      <|"ForwardResidual" -> forwardResidual,
        "InverseResidual" -> inverseResidual|>]]];
  conditions = DeleteCases[DeleteDuplicates[
    (# != 0 &) /@ Join[{determinant},
      (Denominator[Together[#]] &) /@ Flatten[{rows, constants}]]], True];
  <|"Variables" -> variables, "Coordinates" -> coordinates,
    "Polynomials" -> polynomials, "Rows" -> rows, "Constants" -> constants,
    "Determinant" -> determinant, "ForwardRules" -> forward,
    "InverseRules" -> inverse, "BranchConditions" -> conditions,
    "ForwardResidual" -> forwardResidual, "InverseResidual" -> inverseResidual|>
];

(* Cancel the complete rational expression first. A Laurent polynomial is
   exactly a polynomial divided by one coordinate monomial with a coordinate-
   independent coefficient. CoefficientRules therefore handles arbitrary
   dimension, numerator degree and integer indices without enumerating syntax
   patterns or individual physical expressions. *)
polynomialLaurentDecomposition[expression_, variables_List] := Module[
  {normalized, numerator, denominator, denominatorRules, denominatorPower,
   denominatorCoefficient, numeratorRules, terms, reconstructed, residual},
  If[! polynomialCoordinateVariablesQ[variables] ||
      ! polynomialCoordinateExactQ[expression],
    Return[polynomialCoordinateFailure["ExactLaurentCoordinatesRequired"]]];
  normalized = Quiet@Check[Cancel[Together[expression]], $Failed];
  If[! polynomialCoordinateExactQ[normalized],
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
  reconstructed = Total[(#[[2]] Times @@ MapThread[Power,
      {variables, #[[1]]}]) & /@ terms];
  residual = Cancel[Together[normalized - reconstructed]];
  If[! SameQ[residual, 0],
    Return[polynomialCoordinateFailure["LaurentReconstructionFailed",
      <|"Residual" -> residual|>]]];
  <|"Terms" -> terms, "Expression" -> normalized,
    "ReconstructionResidual" -> residual|>
];
