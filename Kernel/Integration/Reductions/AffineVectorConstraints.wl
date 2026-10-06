(* A fully constrained vector integral needs no IBP family. *)
ClearAll[affineVectorConstraintPrepare];
DefineIntegralReduction["AffineVectorConstraints",<|
  "Structure"-><|"CoordinateRoles"->{"VectorIntegration"}|>,"Priority"->-20,
  "Prepare"->affineVectorConstraintPrepare|>];
affineVectorConstraintPrepare[input_Association,_Association] :=
  vectorIntegralConstraintRepresentation[input];
