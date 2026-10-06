(* Exact scalar-product coordinates in a complete propagator basis and
   linear coefficient rows in a declared master-integral basis. *)
ClearAll[ibpDifferentialFailure, ibpPropagatorCoordinates,
  ibpDifferentialRows];

ibpDifferentialFailure[tag_, data_Association : <||>] := Failure[tag, data];

(* Loop scalar coordinates (l.l, l.p) as affine combinations of propagators. *)
ibpPropagatorCoordinates[propagators_List, loops_List, externals_List, scalarRules_List] := Module[
  {coordinates, variables, linear, matrix, constants, symbols, independent, rank},
  coordinates = DeleteDuplicates@Join[
    Flatten@Table[loops[[i]] loops[[j]], {i, Length[loops]}, {j, i, Length[loops]}],
    Flatten@Outer[Times, loops, externals]];
  variables = Array[executionSymbol["ibpdu"] &, Length[coordinates]];
  linear = Expand[Expand[propagators] /. Thread[coordinates -> variables] /. scalarRules];
  matrix = Outer[Coefficient, linear, variables];
  constants = Expand[linear - matrix.variables];
  If[! FreeQ[{matrix, constants}, Alternatives @@ Join[loops, externals, variables]] ||
      MatrixRank[matrix] =!= Length[variables],
    Return[ibpDifferentialFailure["CompletePropagatorBasisRequired"]]];
  independent = {}; rank = 0;
  Do[
    If[MatrixRank[matrix[[Append[independent, i]]]] > rank,
      AppendTo[independent, i]; rank++];
    If[rank === Length[variables], Break[]],
    {i, Length[propagators]}];
  symbols = Array[executionSymbol["ibpdD"] &, Length[propagators]];
  <|"PropagatorSymbols" -> symbols,
    "Rules" -> Thread[coordinates -> Expand[
      LinearSolve[matrix[[independent]], (symbols - constants)[[independent]]]]]|>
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
