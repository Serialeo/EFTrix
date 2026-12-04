(* Integrate the homogeneous real radius and the lightlike triangle directly.
   Its Euler measure is analytic after the two measurement supports are paired. *)
DefineIntegralReduction["NullTriangleCut",<|
  "Structure"-><|"CoordinateRoles"->{"VectorIntegration"}|>,"Priority"->-15,
  "Prepare"->nullTrianglePrepare,
  "Evaluate"->Function[data,IntegralReductionValue[nullTriangleValue[data]]]|>];
