(* SCET-II region and overlap metadata.  These are Physics declarations:
   Mathematics consumes only an instantiated ScalingRegion. *)

(* Fourier positions in the declared transverse space are conjugate to
   transverse momenta.  Their powers follow from b_perp.p_perp being invariant;
   this is explicit model data, not an Exp heuristic in Mathematics. *)
SCETIIRegionSpecifications = Map[
  Function[specification, Join[specification, <|
    "DualCoordinateScalings" -> {<|
      "Space" -> SCETIIPowerCounting["LightConeBasis"]["TransverseSpace"],
      "Power" -> -specification["MomentumScaling"]["Transverse"]
    |>}
  |>]],
<|
  "SCETII.Soft" -> <|
    "RegionID" -> "SCETII.Soft",
    "Mode" -> "Soft",
    "BindingKind" -> "LightConeOnShell",
    "ExpansionParameter" -> SCETIIPowerCounting["ExpansionParameter"],
    "MomentumScaling" ->
      SCETIIPowerCounting["ModeScalings"]["Soft"]["Momentum"],
    "LightConeBasis" -> SCETIIPowerCounting["LightConeBasis"]
  |>,
  "SCETII.NCollinear" -> <|
    "RegionID" -> "SCETII.NCollinear",
    "Mode" -> "NCollinear",
    "BindingKind" -> "LightConeOnShell",
    "ExpansionParameter" -> SCETIIPowerCounting["ExpansionParameter"],
    "MomentumScaling" ->
      SCETIIPowerCounting["ModeScalings"]["NCollinear"]["Momentum"],
    "LightConeBasis" -> SCETIIPowerCounting["LightConeBasis"]
  |>,
  "SCETII.NBarCollinear" -> <|
    "RegionID" -> "SCETII.NBarCollinear",
    "Mode" -> "NBarCollinear",
    "BindingKind" -> "LightConeOnShell",
    "ExpansionParameter" -> SCETIIPowerCounting["ExpansionParameter"],
    "MomentumScaling" ->
      SCETIIPowerCounting["ModeScalings"]["NBarCollinear"]["Momentum"],
    "LightConeBasis" -> SCETIIPowerCounting["LightConeBasis"]
  |>
|>];

SCETIIOverlapRegions = {
  <|
    "OverlapID" -> "SCETII.NCollinearToSoft",
    "ParentMode" -> "NCollinear",
    "LimitMode" -> "Soft",
    "RegionID" -> "SCETII.Soft",
    "SubtractionKind" -> "ZeroBin",
    "SupportExpansion" -> "LeadingHomogeneousTerm"
  |>,
  <|
    "OverlapID" -> "SCETII.NBarCollinearToSoft",
    "ParentMode" -> "NBarCollinear",
    "LimitMode" -> "Soft",
    "RegionID" -> "SCETII.Soft",
    "SubtractionKind" -> "ZeroBin",
    "SupportExpansion" -> "LeadingHomogeneousTerm"
  |>
};
