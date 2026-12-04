(* An integrand that is identically zero integrates to zero over any domain,
   support and regulator values: the identity holds pointwise before any
   integration, limit or continuation. *)

ClearAll[zeroIntegrandQ];

DefineIntegralReduction["ZeroIntegrand", <|
  "Priority" -> -100,
  "When" -> zeroIntegrandQ,
  "Rule" -> ({_, _} :> IntegralReductionValue[0])
|>];

zeroIntegrandQ[input_Association, _Association] := With[{e = input["Expression"]},
  e === 0 || (MemberQ[{Plus, Times}, Head[e]] && identicallyZeroQ[e])];
