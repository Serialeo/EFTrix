(* Backend-neutral IBP reduction problem/result contracts.  A problem is an
   explicitly declared loop-integral family plus reduction targets.  It is not
   an IntegralTaskIR-to-IBP transformation, and a reduction result is not
   an evaluated master integral. *)

ClearAll[
  ibpReductionFailure,
  ibpReductionExplicitQ,
  ibpSymbolicBaseVector,
  ibpIntegralEffectivePowers,
  IBPFamilyProjectionProblems,
  IBPFamilyProjectionProblem
];

ibpReductionFailure[tag_, data_Association : <||>] := Failure[tag, data];

ibpReductionExplicitQ[value_] := FreeQ[
  HoldComplete[value],
  _Missing | _Failure | $Failed | Indeterminate | _DirectedInfinity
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
  IBPIntegralIR[family_String, powers_List],
  data_Association
] /; family === data["Family"] && Length[powers] === Length[data["Propagators"]] :=
  powers + ibpSymbolicBaseVector[data];

IBPFamilyProjectionProblems[IBPFamilyProjectionIR[_, data_Association]] :=
  data["Problems"];

IBPFamilyProjectionProblems[projection_] := ibpReductionFailure[
  "InvalidIBPFamilyProjectionIR",
  <|"Projection" -> HoldForm[projection]|>
];

IBPFamilyProjectionProblem[IBPFamilyProjectionIR[_, data_Association]] :=
  If[Length[data["Problems"]] === 1,
    First[data["Problems"]],
    ibpReductionFailure[
      "UniqueIBPFamilyProjectionProblemRequired",
      <|"ProblemIDs" -> (#[[1]] &) /@ data["Problems"]|>
    ]
  ];

IBPFamilyProjectionProblem[projection_] := ibpReductionFailure[
  "InvalidIBPFamilyProjectionIR",
  <|"Projection" -> HoldForm[projection]|>
];
