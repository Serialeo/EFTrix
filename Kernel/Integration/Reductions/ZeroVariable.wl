(* Exact evaluation of an integral with no remaining integration variables,
   cut particles, support factors, unresolved distributions or declared
   subintegrals: its explicit scalar kernel is the value. *)

ClearAll[zeroVariableIntegralAdmission, zeroVariableIntegralEvaluation, zeroVariablePrepare];

DefineIntegralReduction["ZeroVariable", <|
  "Structure" -> <|"CoordinateRoles" -> {}|>,
  "Priority" -> 0, "Prepare" -> zeroVariablePrepare,
  "Evaluate" -> zeroVariableIntegralEvaluation|>];

(* The explicit scalar kernel, or None when the integral is not of this form. *)
zeroVariableIntegralAdmission[d_Association] := Module[{expression=d["Expression"]},
  If[d["Integration"]["Variables"]=!={}||d["Constraints"]=!={}||!FreeQ[expression,_ScalarIntegral]||
      !completedFamilyIntegralExpressionQ[expression],Return[None]];
  <|"Expression"->expression|>
];

zeroVariableIntegralEvaluation[d_Association] := IntegralReductionValue[d["Expression"]];
zeroVariablePrepare[input_Association, _Association] := zeroVariableIntegralAdmission[input];
