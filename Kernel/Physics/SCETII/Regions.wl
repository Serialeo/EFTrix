(* SCET-II region and overlap metadata.  These are Physics declarations:
   Mathematics consumes only an instantiated ScalingRegion. *)

SCETIIRegionSpecifications = <|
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
|>;

SCETIIOverlapRegions = {
  <|
    "OverlapID" -> "SCETII.NCollinearToSoft",
    "ParentMode" -> "NCollinear",
    "LimitMode" -> "Soft",
    "RegionID" -> "SCETII.Soft",
    "SubtractionKind" -> "ZeroBin"
  |>,
  <|
    "OverlapID" -> "SCETII.NBarCollinearToSoft",
    "ParentMode" -> "NBarCollinear",
    "LimitMode" -> "Soft",
    "RegionID" -> "SCETII.Soft",
    "SubtractionKind" -> "ZeroBin"
  |>
};
