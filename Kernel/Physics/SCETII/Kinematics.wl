(* Model geometry is independent of the EFT scaling declarations. *)
SCETIILightConeBasis = <|
  "ProjectionDirection" -> SCETIINVector,
  "ConjugateDirection" -> SCETIINBarVector,
  "MomentumSpace" -> SCETIILorentzSpace,
  "TransverseSpace" -> SCETIITransverseSpace,
  "Normalization" -> IRScalar[2],
  (* Both null basis vectors are future directed.  This explicit domain fact
     is required before positive k.n can discharge a positive-energy theta. *)
  "PositiveEnergyProjectionDirections" -> {
    SCETIINVector,
    SCETIINBarVector
  }
|>;
