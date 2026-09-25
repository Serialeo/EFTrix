(* SCET-II EFT power counting.  These data describe scaling in the low-energy
   expansion parameter lambda.  They do not encode loop order. *)

SCETIIPowerCounting = <|
  "ExpansionParameter" -> SCETIILambda,
  "PowerConvention" -> "RelativeToLeadingPower",
  "LeadingPower" -> 0,
  "LightConeBasis" -> <|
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
  |>,
  "MomentumComponentConvention" -> <|
    "NDot" -> "n.p",
    "NBarDot" -> "nbar.p",
    "Transverse" -> "p_perp"
  |>,
  "ModeScalings" -> <|
    "Soft" -> <|
      "Momentum" -> <|
        "NDot" -> 1,
        "NBarDot" -> 1,
        "Transverse" -> 1
      |>,
      "Derivative" -> <|
        "NDot" -> 1,
        "NBarDot" -> 1,
        "Transverse" -> 1
      |>
    |>,
    "NCollinear" -> <|
      "Momentum" -> <|
        "NDot" -> 2,
        "NBarDot" -> 0,
        "Transverse" -> 1
      |>,
      "Derivative" -> <|
        "NDot" -> 2,
        "NBarDot" -> 0,
        "Transverse" -> 1
      |>
    |>,
    "NBarCollinear" -> <|
      "Momentum" -> <|
        "NDot" -> 0,
        "NBarDot" -> 2,
        "Transverse" -> 1
      |>,
      "Derivative" -> <|
        "NDot" -> 0,
        "NBarDot" -> 2,
        "Transverse" -> 1
      |>
    |>
  |>,
  "FieldScalings" -> <|
    "SoftGhost" -> <|"Mode" -> "Soft", "Power" -> 1|>,
    "SoftAntiGhost" -> <|"Mode" -> "Soft", "Power" -> 1|>,
    "NCollinearGhost" -> <|"Mode" -> "NCollinear", "Power" -> 1|>,
    "NCollinearAntiGhost" -> <|"Mode" -> "NCollinear", "Power" -> 1|>,
    "NBarCollinearGhost" -> <|"Mode" -> "NBarCollinear", "Power" -> 1|>,
    "NBarCollinearAntiGhost" -> <|"Mode" -> "NBarCollinear", "Power" -> 1|>,
    "SoftQuark" -> <|"Mode" -> "Soft", "Power" -> 3/2|>,
    "SoftAntiQuark" -> <|"Mode" -> "Soft", "Power" -> 3/2|>,
    "SoftGluon" -> <|
      "Mode" -> "Soft",
      "Components" -> <|
        "NDot" -> 1,
        "NBarDot" -> 1,
        "Transverse" -> 1
      |>
    |>,
    "NCollinearQuark" -> <|"Mode" -> "NCollinear", "Power" -> 1|>,
    "NCollinearAntiQuark" -> <|"Mode" -> "NCollinear", "Power" -> 1|>,
    "NCollinearGluon" -> <|
      "Mode" -> "NCollinear",
      "Components" -> <|
        "NDot" -> 2,
        "NBarDot" -> 0,
        "Transverse" -> 1
      |>
    |>,
    "NBarCollinearQuark" -> <|"Mode" -> "NBarCollinear", "Power" -> 1|>,
    "NBarCollinearAntiQuark" -> <|"Mode" -> "NBarCollinear", "Power" -> 1|>,
    "NBarCollinearGluon" -> <|
      "Mode" -> "NBarCollinear",
      "Components" -> <|
        "NDot" -> 0,
        "NBarDot" -> 2,
        "Transverse" -> 1
      |>
    |>
  |>
|>;
