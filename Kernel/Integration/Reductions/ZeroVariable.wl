(* Exact evaluation of an integral with no remaining integration variables,
   cut particles, support factors, unresolved distributions or declared
   subintegrals: its explicit scalar kernel is the value. *)

ClearAll[zeroVariableIntegralAdmission, zeroVariableIntegralEvaluation, zeroVariablePrepare];

DefineIntegralReduction["ZeroVariable", <|
  "Structure" -> <|"CoordinateRoles" -> {}|>,
  "Priority" -> 0, "Prepare" -> zeroVariablePrepare, "Prepared" -> Association,
  "Evaluate" -> zeroVariableIntegralEvaluation|>];

(* The explicit scalar kernel, or None when the integral is not of this form. *)
zeroVariableIntegralAdmission[d_Association] := Module[{expr,native},
  If[d["Integration"]["Variables"] =!= {} ||
      d["Integration"]["DeclaredSubintegrals"] =!= {} ||
      d["ResidualConstraints"] =!= {} || d["CutCount"] =!= 0 ||
      d["Integration"]["SupportFactors"] =!= {},
    Return[None, Module]];
  native = wolframScalarIntegralData[d["Expression"], {}, True];
  If[native === None || FailureQ[native], Return[native, Module]];
  expr = native["Expression"];
  If[! analyticExpressionStructureQ[expr] ||
      ! FreeQ[expr, _IRMomentum | _IRDeclaredIntegral | _IRIndex | _IRTensor | _IRPlusDistribution],
    Return[None, Module]];
  <|"Expression" -> ibpSourceAnalyticExpression[expr, native["RestoreRules"]]|>
];

zeroVariableIntegralEvaluation[d_Association] := IntegralReductionValue[d["Expression"]];
zeroVariablePrepare[input_Association, _Association] := zeroVariableIntegralAdmission[input];
