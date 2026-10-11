(* Scalar-family objects, powers, coordinates and affine master-basis algebra. *)

(* Family objects and effective powers *)
(* Backend-neutral IBP reduction problem/result contracts.  A problem is an
   explicitly declared loop-integral family plus reduction targets.  It is not
   an MathematicalIntegral-to-IBP transformation, and a reduction result is not
   an evaluated master integral. *)

ClearAll[
  ibpSymbolicBaseVector,
  ibpIntegralEffectivePowers
];

(* Integral labels are integer lattice offsets.  Kira's symbolic_ibp entries
   supply the algebraic base powers carried by selected family lines. *)
ibpSymbolicBaseVector[data_Association] := Module[{count, result},
  count = Length[data["Propagators"]];
  result = ConstantArray[0, count];
  KeyValueMap[(result[[#1]] = #2) &, data["SymbolicIBP"]];
  result
];

(* A condition on a record reads its fields: a condition on several named
   KeyValuePattern bindings is tried before all of them are bound. *)
ibpIntegralEffectivePowers[
  Inactive[Integrate][integral_?(RecordQ["FamilyIntegral"])],
  data_Association
] /; integral["Family"] === data["Family"] && Length[integral["Powers"]] === Length[data["Propagators"]] :=
  integral["Powers"] + ibpSymbolicBaseVector[data];

(* A master-evaluation remainder is the unresolved mathematical family
   problem, not a solver status. Completed values and remaining masters form
   an exact partition of the masters required by the reduction targets. *)

ClearAll[ibpMasterEvaluationIntegral];

ibpMasterEvaluationIntegral[
  (KeyValuePattern[{"Evaluation"->data_Association}]?(RecordQ["FamilyIntegralEvaluation"]))
] := Lookup[data, "Integral", Missing["NotSpecified"]];

(* Inactive[Integrate][<|"Family"->family,"Powers"->powers|>] is the scalar
   integral of the named polynomial family with these propagator powers, with
   the explicit measure, cut distributions and boundary prescriptions of its
   IBP problem. *)

(* Scalar-family coordinates and unprescribed factors *)
(* Coordinates of an ordinary scalar-product polynomial family. *)
ClearAll[ibpLoopList,ibpLoopPairs,ibpLoopCoordinateIndex,ibpExternalCoordinateIndex,ibpFamilyCancelUnprescribedFactors];
ibpLoopList[x_] := If[ListQ[x],x,{x}];
ibpLoopPairs[n_Integer?Positive] := Flatten[Table[{i,j},{i,n},{j,i,n}],1];
ibpLoopCoordinateIndex[i_Integer,j_Integer,n_Integer?Positive] := With[{a=Min[i,j],b=Max[i,j]},
  (a-1)(2 n-a+2)/2+b-a+1];
ibpExternalCoordinateIndex[i_Integer,j_Integer,n_Integer?Positive,e_Integer?NonNegative] :=
  n(n+1)/2+(i-1)e+j;

ibpFamilyCancelUnprescribedFactors[expression_, variables_List,
    records_List, formal_List] := Module[
  {positions, rules, rational, numerator, denominator, powers, coefficient,
   candidate, quotient, low, high},
  positions = Select[Range[Length[records]],
    MatchQ[records[[#, "Prescription"]], 0 | None] &&
      ! TrueQ[Lookup[records[[#]], "CutQ", False]] &];
  If[positions === {}, Return[expression, Module]];
  rules = Thread[formal[[positions]] -> Lookup[records[[positions]], "UPolynomial"]];
  rational = Cancel[Together[expression]];
  numerator = Expand[Numerator[rational] /. rules];
  denominator = Denominator[rational];
  powers = Exponent[denominator, #] & /@ formal[[positions]];
  If[! AllTrue[powers, IntegerQ[#] && # >= 0 &],
    Return[Failure["UnprescribedDenominatorPowersRequired"], Module]];
  coefficient = Cancel[denominator / Times @@ MapThread[Power, {formal[[positions]], powers}]];
  If[! FreeQ[coefficient, Alternatives @@ formal[[positions]]],
    Return[Failure["FormalDenominatorMonomialRequired"], Module]];
  (* The largest power of each polynomial that divides the numerator, at most
     its denominator power: divisibility is monotone in the power, so the
     full power is tried first and otherwise found by bisection. *)
  Do[If[powers[[i]] > 0, With[{polynomial = records[[positions[[i]], "UPolynomial"]]},
    quotient[k_] := Cancel[Together[numerator / polynomial^k]];
    candidate = quotient[powers[[i]]];
    If[PolynomialQ[candidate, Join[variables, formal]],
      numerator = candidate; powers[[i]] = 0,
      low = 0; high = powers[[i]] - 1;
      While[low < high, With[{middle = Ceiling[(low + high)/2]},
        If[PolynomialQ[quotient[middle], Join[variables, formal]], low = middle, high = middle - 1]]];
      If[low > 0, numerator = quotient[low]; powers[[i]] -= low]]]],
    {i, Length[positions]}];
  numerator / (coefficient Times @@ MapThread[Power, {formal[[positions]], powers}])
];

(* Rational coefficients and affine master combinations *)
(* Structural helpers for exact linear combinations of family integrals with
   rational scalar coefficients. Backend adapters own parsing; their parsed
   reduction rules are used as returned. *)
ClearAll[
  ibpManifestRationalFunctionQ,
  ibpAffineMasterDecomposition
];

(* Exact rational functions are closed under addition, multiplication and
   integer powers. Recognize that manifest structure without first combining
   a large numerator and denominator. *)
ibpManifestRationalFunctionQ[_Integer | _Rational, _List] := True;
ibpManifestRationalFunctionQ[symbol_Symbol, parameters_List] :=
  MemberQ[parameters, symbol];
ibpManifestRationalFunctionQ[sum_Plus, parameters_List] :=
  AllTrue[List @@ sum, ibpManifestRationalFunctionQ[#, parameters] &];
ibpManifestRationalFunctionQ[product_Times, parameters_List] :=
  AllTrue[List @@ product, ibpManifestRationalFunctionQ[#, parameters] &];
ibpManifestRationalFunctionQ[
  Power[base_, exponent_Integer], parameters_List
] := ibpManifestRationalFunctionQ[base, parameters] &&
  (exponent >= 0 || ! TrueQ[PossibleZeroQ[base]]);
ibpManifestRationalFunctionQ[_, _List] := False;

(* Decompose an expression as constant + Sum[coefficient_i master_i] without
   distributing scalar parameter expressions. A product is affine only when
   at most one factor depends on the master variables; all remaining factors
   stay together as its scalar coefficient. Coefficients are collected by
   master position and form one row at the end. *)
ibpAffineMasterDecomposition[expression_, variables_List] := Module[
  {index, variablePattern, walk, result},
  index = First /@ PositionIndex[variables];
  variablePattern = Alternatives @@ variables;
  walk[value_] := Module[
    {parts, factors, dependent, scalar, part},
    If[KeyExistsQ[index, value], Return[{0, <|index[value] -> 1|>}, Module]];
    If[FreeQ[value, variablePattern], Return[{value, <||>}, Module]];
    Switch[Head[value],
      Plus,
        parts = walk /@ (List @@ value);
        If[MemberQ[parts, $Failed], Return[$Failed, Module]];
        {
          Total[parts[[All, 1]]],
          Merge[parts[[All, 2]], Total]
        },
      Times,
        factors = List @@ value;
        dependent = Select[factors, ! FreeQ[#, variablePattern] &];
        If[Length[dependent] =!= 1, Return[$Failed, Module]];
        scalar = Times @@ Select[factors, FreeQ[#, variablePattern] &];
        part = walk[First[dependent]];
        If[part === $Failed, Return[$Failed, Module]];
        {scalar part[[1]], scalar # & /@ part[[2]]},
      Power,
        If[value[[2]] =!= 1, Return[$Failed, Module]];
        walk[value[[1]]],
      _,
        $Failed
    ]
  ];
  result = walk[expression];
  If[result === $Failed, $Failed,
    {First[result], Lookup[Last[result], Range[Length[variables]], 0]}]
];

(* Complete affine propagator bases and coefficient rows *)
(* Complete affine propagator bases and linear coefficient rows in a declared
   master-integral basis. *)
ClearAll[ibpDifferentialFailure, ibpCompletePropagatorBasisQ,
  ibpDifferentialRows];

ibpDifferentialFailure[tag_, data_Association : <||>] := Failure[tag, data];

(* Every loop scalar coordinate (l.l, l.p) must lie in the affine span. *)
ibpCompletePropagatorBasisQ[propagators_List, loops_List, externals_List, scalarRules_List] := Module[
  {coordinates, variables, linear, matrix, constants},
  coordinates = DeleteDuplicates@Join[
    Flatten@Table[loops[[i]] loops[[j]], {i, Length[loops]}, {j, i, Length[loops]}],
    Flatten@Outer[Times, loops, externals]];
  variables = Array[executionSymbol["ibpdu"] &, Length[coordinates]];
  linear = Expand[Expand[propagators] /. Thread[coordinates -> variables] /. scalarRules];
  matrix = Outer[Coefficient, linear, variables];
  constants = Expand[linear - matrix.variables];
  FreeQ[{matrix, constants}, Alternatives @@ Join[loops, externals, variables]] &&
    MatrixRank[matrix] === Length[variables]
];

(* One exact coefficient row per distinct integral, not one substitution per
   matrix entry. *)
ibpDifferentialRows[expressions_List, masters_List] := Module[{parts},
  parts=Table[With[{part=ibpAffineMasterDecomposition[expression,masters]},
    If[part===$Failed,
      Return[ibpDifferentialFailure["NonlinearDifferentialReduction",<|"Expression"->expression|>],Module]];
    part[[2]]],{expression,expressions}];
  parts
];
