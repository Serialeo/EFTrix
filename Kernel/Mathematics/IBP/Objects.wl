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

ibpIntegralEffectivePowers[
  FamilyIntegral[family_String, powers_List],
  data_Association
] /; family === data["Family"] && Length[powers] === Length[data["Propagators"]] :=
  powers + ibpSymbolicBaseVector[data];

(* A master-evaluation remainder is the unresolved mathematical family
   problem, not a solver status. Completed values and remaining masters form
   an exact partition of the masters required by the reduction targets. *)

ClearAll[ibpMasterEvaluationIntegral];

ibpMasterEvaluationIntegral[
  FamilyIntegralEvaluation[_, data_Association]
] := Lookup[data, "Integral", Missing["NotSpecified"]];

FamilyIntegral::usage = "FamilyIntegral[family,powers] labels a scalar polynomial-family integral with the explicit measure, cut distributions and boundary prescriptions of its IBPProblem.";
IBPProblem::usage = "IBPProblem[id,data] specifies ordinary propagator polynomials, independent vector coordinates, Gram data, integral powers and boundary conditions for integration by parts. It has no model, graph or physical-IR dependency.";
