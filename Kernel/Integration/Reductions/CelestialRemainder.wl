(* An integral over three cut particles of a kernel minus its local limits:
   no loop is left to reduce. Its ordered expansion follows from its residues
   and its vanishing at the point of the limit
   (Kernel/Mathematics/OuterIntegrals/CelestialRemainders.wl). *)
ClearAll[celestialRemainderPrepare,celestialRemainderEvaluation];

DefineIntegralReduction["CelestialRemainder",<|
  "Priority"->-30,"Prepare"->celestialRemainderPrepare,"Evaluate"->celestialRemainderEvaluation|>];

celestialRemainderPrepare[input_Association,context_Association] := Module[{records},
  If[FreeQ[input["Expression"],_CelestialFourierRemainder],Return[None]];
  records=psdRemainderRecords[input];
  If[!ListQ[records] || !AllTrue[records,#["Contour"]===None && Length[#["Simplices"]]===2 && Length[#["Simplices"][[2]]]===3&],Return[None]];
  <|"Integral"->input,"Records"->records,"OrderedLimits"->Lookup[context,"OrderedLimits",{}]|>
];

(* The pairs differ in their invariants, read from each record. *)
celestialRemainderEvaluation[data_Association] := Module[
  {kernels=DeleteDuplicatesBy[Cases[data["Integral"]["Expression"],_CelestialFourierRemainder,{0,Infinity}],{#[[1]],#[[2]],Sort[#[[4]]]}&],value},
  If[Length[kernels]=!=1,Return[Failure["CelestialRemainderFormRequired",<|"Kernels"->kernels|>]]];
  value=celestialRemainderValue[data["Records"],First[kernels],data["OrderedLimits"]];
  If[value===None,Failure["CelestialRemainderFormRequired",<|"Kernels"->kernels|>],
    IntegralReductionValue[value,<|"BranchConventions"->{<|"Definition"->"CelestialRemainders",
      "Remainder"->"The Laurent series of the residues are truncated one order beyond the declared one; terms that vanish at the point of the limit and are regular at the poles are omitted."|>}|>]]
];
