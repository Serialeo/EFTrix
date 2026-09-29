(* An integrand that is identically zero integrates to zero over any domain,
   support and regulator values: the identity holds pointwise before any
   integration, limit or continuation. *)

ClearAll[zeroIntegrandQ];

DefineIntegralReduction["ZeroIntegrand", <|
  "Priority" -> 0,
  "When" -> zeroIntegrandQ,
  "Rule" -> ({_, _} :> IntegralReductionValue[IRScalar[0]])
|>];

zeroIntegrandQ[input_Association, _Association] := SameQ[input["Expression"], IRScalar[0]];
