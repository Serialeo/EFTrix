(* OPMC quark DGLAP detector.
   This file only declares the detector measurement. It does not define a
   source, matrix element, perturbative contribution, integral, subtraction,
   or renormalization prescription. The Lorentz-spin value is taken from an
   IRScalarParameter so its Domain/Assumptions stay in the request contract. *)

Needs["EFTrix`"];
Needs["EFTrix`Physics`SCETII`"];

ClearAll[
  OPMCHardScale,
  OPMCImpactParameter,
  OPMCQuarkDGLAPDetector
];

OPMCHardScale = ValidateIRScalarParameter@IRScalarParameter[
  "OPMC.Q",
  <|
    "Expression" -> IRScalar[Q],
    "Domain" -> Reals,
    "Assumptions" -> {Q > 0},
    "MassDimension" -> 1
  |>
];

OPMCImpactParameter = ValidateIRExternalVector@IRExternalVector[
  "OPMC.b",
  SCETIITransverseSpace,
  <|
    "GeometricRole" -> "Position",
    "Domain" -> Reals,
    "MassDimension" -> -1
  |>
];

OPMCQuarkDGLAPDetector[lorentzSpinParameter_] :=
  LightRayDetector[
    "OPMC.QuarkDGLAP",
    <|
      "Dimension" -> IRScalar[SCETIILorentzSpace[[2, "Dimension"]]],
      "LorentzSpace" -> SCETIILorentzSpace,
      "TransverseSpace" -> SCETIITransverseSpace,
      "LightConeDirection" -> SCETIINVector,
      "HardScale" -> OPMCHardScale,
      "LorentzSpin" -> lorentzSpinParameter,
      (* The manuscript phase uses a Euclidean transverse dot product.
         b_perp.p in the inherited Lorentz metric is minus that product. *)
      "FourierSign" -> 1,
      "Position" -> OPMCImpactParameter
    |>,
    MeasurementMember[
      ParticleQuantumNumber[CandidateParticle, "FermionNumber"],
      {-1, 1}
    ]
  ];
