(* An integral whose total momentum is fixed to c (n + nbar)/2 is unchanged
   when its integrand is averaged over the direction of n
   (Kernel/Mathematics/Integrals/RotationAverages.wl). The averaged integral
   continues to the other reductions. *)
ClearAll[rotationAveragePrepare];
DefineIntegralReduction["RotationAverage",<|
  "Structure"-><|"CoordinateRoles"->{"VectorIntegration"}|>,"Priority"->-50,
  "Prepare"->rotationAveragePrepare|>];
rotationAveragePrepare[input_Association,_Association] := With[{averaged=integralRotationAverage[input]},
  If[averaged===None,None,IntegralReductionRemainder[averaged]]];
