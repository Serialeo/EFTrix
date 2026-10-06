(* SCET-II spaces, parameters, fields, geometry and independent EFT power counting. *)

(* Spaces, parameters and field content *)
$scetIILightConeNormalization = 2;
$scetIIColorParameterPresentation = <|
  SCETIINc -> <|"TeX" -> "N_c", "Name" -> "Number of fundamental colors"|>,
  SCETIICF -> <|"TeX" -> "C_F", "Name" -> "Fundamental quadratic Casimir"|>
|>;

SCETIILorentzSpace = DeclareAlgebraSpace[
  "SCETII.LorentzD",
  <|
    "AlgebraKind" -> "Bilinear",
    "IndexConvention" -> "ComponentLabels",
    "Symmetric" -> True,
    "Presentation" -> <|
      "TeX" -> "g", "Name" -> "Lorentz scalar product",
      "Symbols" -> {
        <|"Expression" -> SCETIIDimension, "TeX" -> "D", "Name" -> "Spacetime dimension"|>,
        <|"Expression" -> IRLightConeDirection["SCETII.LightCone", "N", "SCETII.n"],
          "TeX" -> "n", "Name" -> "Lightlike Wilson-line direction"|>,
        <|"Expression" -> IRLightConeDirection["SCETII.LightCone", "NBar", "SCETII.nbar"],
          "TeX" -> "\\bar n", "Name" -> "Lightlike Wilson-line direction"|>
      }
    |>,
    "BasisScalarProducts" -> {
      {IRLightConeDirection["SCETII.LightCone", "N", "SCETII.n"],
       IRLightConeDirection["SCETII.LightCone", "N", "SCETII.n"], 0},
      {IRLightConeDirection["SCETII.LightCone", "NBar", "SCETII.nbar"],
       IRLightConeDirection["SCETII.LightCone", "NBar", "SCETII.nbar"], 0},
      {IRLightConeDirection["SCETII.LightCone", "N", "SCETII.n"],
       IRLightConeDirection["SCETII.LightCone", "NBar", "SCETII.nbar"], $scetIILightConeNormalization}
    },
    "Dimension" -> SCETIIDimension,
    "Signature" -> {1, SCETIIDimension - 1}
  |>
];

SCETIITransverseSpace = DeclareAlgebraSpace[
  "SCETII.Transverse",
  <|
    "AlgebraKind" -> "Bilinear",
    "IndexConvention" -> "ComponentLabels",
    "Symmetric" -> True,
    "Presentation" -> <|"TeX" -> "g_\\perp", "Name" -> "Transverse scalar product"|>,
    "ParentSpace" -> SCETIILorentzSpace,
    "OrthogonalTo" -> {
      IRLightConeDirection["SCETII.LightCone", "N", "SCETII.n"],
      IRLightConeDirection["SCETII.LightCone", "NBar", "SCETII.nbar"]
    },
    (* Euclidean transverse dot products are minus the inherited mostly-minus
       Lorentz scalar product.  Mathematics consumers must read this declared
       geometry rather than infer it from a sector name or momentum label. *)
    "EuclideanNormFactor" -> IRScalar[-1],
    "Dimension" -> SCETIIDimension - 2,
    "Signature" -> {SCETIIDimension - 2, 0}
  |>
];

SCETIIColorFundamentalSpace = DeclareAlgebraSpace[
  "SCETII.ColorFundamental",
  <|
    "AlgebraKind" -> "LieColor",
    "IndexConvention" -> "ComponentLabels",
    "Representation" -> "Fundamental",
    "Presentation" -> <|
      "TeX" -> "F", "Name" -> "Fundamental color representation",
      "Symbols" -> KeyValueMap[Join[<|"Expression"->#1|>,#2]&, $scetIIColorParameterPresentation]
    |>,
    "GeneratorsTraceless" -> True,
    "Dimension" -> SCETIINc,
    "QuadraticCasimir" -> SCETIICF,
    "GeneratorCommutatorCoefficient" -> I,
    "GeneratorTraceNormalization" -> 1/2
  |>
];

SCETIIColorAdjointSpace = DeclareAlgebraSpace[
  "SCETII.ColorAdjoint",
  <|
    "AlgebraKind" -> "LieColor",
    "IndexConvention" -> "ComponentLabels",
    "Representation" -> "Adjoint",
    "Presentation" -> <|"TeX" -> "A", "Name" -> "Adjoint color representation"|>,
    "GeneratorsTraceless" -> True,
    "Dimension" -> SCETIINc^2 - 1,
    "QuadraticCasimir" -> SCETIINc,
    "GeneratorCommutatorCoefficient" -> I,
    "GeneratorTraceNormalization" -> SCETIINc
  |>
];

SCETIIDiracSpace = DeclareAlgebraSpace[
  "SCETII.Dirac",
  <|
    "AlgebraKind" -> "Clifford",
    "IndexConvention" -> "ComponentLabels",
    "Presentation" -> <|"TeX" -> "Dirac", "Name" -> "Dirac spinor space"|>,
    "VectorSpace" -> SCETIILorentzSpace,
    "TraceIdentity" -> 4
  |>
];

$scetIIAlgebraSpaces = {
  SCETIILorentzSpace,
  SCETIITransverseSpace,
  SCETIIColorFundamentalSpace,
  SCETIIColorAdjointSpace,
  SCETIIDiracSpace
};

SCETIINVector = IRMomentum[
  IRLightConeDirection["SCETII.LightCone", "N", "SCETII.n"],
  SCETIILorentzSpace
];

SCETIINBarVector = IRMomentum[
  IRLightConeDirection["SCETII.LightCone", "NBar", "SCETII.nbar"],
  SCETIILorentzSpace
];

$scetIIQuarkIndexSignature = {
  <|
    "Name" -> "Color",
    "Space" -> SCETIIColorFundamentalSpace,
    "Variance" -> "Up",
    "OperatorChannel" -> "FundamentalColor",
    "OperatorSideByOrientation" -> <|
      "Outgoing" -> "Left",
      "Incoming" -> "Right"
    |>
  |>,
  <|
    "Name" -> "Dirac",
    "Space" -> SCETIIDiracSpace,
    "Variance" -> "Up"
  |>
};

$scetIIAntiQuarkIndexSignature = {
  <|
    "Name" -> "Color",
    "Space" -> SCETIIColorFundamentalSpace,
    "Variance" -> "Down",
    "OperatorChannel" -> "FundamentalColor",
    "OperatorSideByOrientation" -> <|
      "Outgoing" -> "Left",
      "Incoming" -> "Right"
    |>
  |>,
  <|
    "Name" -> "Dirac",
    "Space" -> SCETIIDiracSpace,
    "Variance" -> "Down"
  |>
};

$scetIIGluonIndexSignature = {
  <|
    "Name" -> "Lorentz",
    "Space" -> SCETIILorentzSpace,
    "Variance" -> "Up"
  |>,
  <|
    "Name" -> "AdjointColor",
    "Space" -> SCETIIColorAdjointSpace,
    "Variance" -> "Up"
  |>
};

$scetIIFundamentalOperatorFlow = <|
  "Channel" -> "FundamentalColor",
  "Space" -> SCETIIColorFundamentalSpace,
  "LeftVariance" -> "Up",
  "RightVariance" -> "Up"
|>;

$scetIIOperatorIndexFlows = <|
  "Fundamental" -> {$scetIIFundamentalOperatorFlow}
|>;

$scetIIFermionStatistics = <|
  "Kind" -> "Fermion",
  "GrassmannParity" -> 1,
  "QGRAFSign" -> "-"
|>;

$scetIIBosonStatistics = <|
  "Kind" -> "Boson",
  "GrassmannParity" -> 0,
  "QGRAFSign" -> "+"
|>;

$scetIIQuarkSpinRepresentation = <|
  "LorentzRepresentation" -> "DiracSpinor",
  "MasslessLittleGroup" -> "HelicityHalf"
|>;

$scetIIAntiQuarkSpinRepresentation = <|
  "LorentzRepresentation" -> "ConjugateDiracSpinor",
  "MasslessLittleGroup" -> "HelicityHalf"
|>;

$scetIIGluonSpinRepresentation = <|
  "LorentzRepresentation" -> "Vector",
  "MasslessLittleGroup" -> "HelicityOne"
|>;

$scetIIQuarkQuantumNumbers = <|
  "ElectricCharge" -> SCETIIQuarkElectricCharge,
  "FermionNumber" -> 1,
  "BaryonNumber" -> 1/3,
  "FlavorNumber" -> 1,
  "UserFlavorCharge" -> SCETIIQuarkFlavorCharge,
  "ColorTriality" -> 1,
  "GhostNumber" -> 0,
  "LeptonNumber" -> 0
|>;

$scetIIAntiQuarkQuantumNumbers = <|
  "ElectricCharge" -> -SCETIIQuarkElectricCharge,
  "FermionNumber" -> -1,
  "BaryonNumber" -> -1/3,
  "FlavorNumber" -> -1,
  "UserFlavorCharge" -> -SCETIIQuarkFlavorCharge,
  "ColorTriality" -> -1,
  "GhostNumber" -> 0,
  "LeptonNumber" -> 0
|>;

$scetIIGluonQuantumNumbers = <|
  "ElectricCharge" -> 0,
  "FermionNumber" -> 0,
  "BaryonNumber" -> 0,
  "FlavorNumber" -> 0,
  "UserFlavorCharge" -> 0,
  "ColorTriality" -> 0,
  "GhostNumber" -> 0,
  "LeptonNumber" -> 0
|>;

(* Faddeev--Popov ghosts are Grassmann-odd Lorentz scalars, not spinors.
   No physical CutRule is supplied for them. *)
$scetIIGhostStatistics = <|"Kind" -> "Ghost", "GrassmannParity" -> 1, "QGRAFSign" -> "-"|>;
$scetIIGhostIndexSignature = {
  <|"Name" -> "AdjointColor", "Space" -> SCETIIColorAdjointSpace, "Variance" -> "Up"|>
};
$scetIIAntiGhostIndexSignature = {
  <|"Name" -> "AdjointColor", "Space" -> SCETIIColorAdjointSpace, "Variance" -> "Down"|>
};
ClearAll[scetIIGhostFields];
scetIIGhostFields[mode_String] := Module[{suffix, modeName},
  Switch[mode,
    "Soft", suffix = "s"; modeName = "Soft",
    "NCollinear", suffix = "n"; modeName = "n-collinear",
    "NBarCollinear", suffix = "\\bar n"; modeName = "n-bar-collinear"
  ];
  {
  EFTField[mode <> "Ghost", <|
    "Sector" -> mode, "ConjugateField" -> mode <> "AntiGhost",
    "Presentation" -> <|"TeX" -> "c_" <> suffix, "Name" -> modeName <> " ghost"|>,
    "Statistics" -> $scetIIGhostStatistics, "Spin" -> 0,
    "SpinRepresentation" -> <|"LorentzRepresentation" -> "GrassmannScalar"|>,
    "IndexSignature" -> $scetIIGhostIndexSignature,
    "QuantumNumbers" -> Join[$scetIIGluonQuantumNumbers, <|"GhostNumber" -> 1|>]|>],
  EFTField[mode <> "AntiGhost", <|
    "Sector" -> mode, "ConjugateField" -> mode <> "Ghost",
    "Presentation" -> <|"TeX" -> "\\bar c_" <> suffix, "Name" -> modeName <> " antighost"|>,
    "Statistics" -> $scetIIGhostStatistics, "Spin" -> 0,
    "SpinRepresentation" -> <|"LorentzRepresentation" -> "ConjugateGrassmannScalar"|>,
    "IndexSignature" -> $scetIIAntiGhostIndexSignature,
    "QuantumNumbers" -> Join[$scetIIGluonQuantumNumbers, <|"GhostNumber" -> -1|>]|>]
  }
];

$scetIIFields = Join[{

  EFTField[
    "SoftQuark",
    <|
      "Sector" -> "Soft",
      "ConjugateField" -> "SoftAntiQuark",
      "Presentation" -> <|"TeX" -> "q_s", "Name" -> "Soft quark"|>,
      "Statistics" -> $scetIIFermionStatistics,
      "Spin" -> 1/2,
      "SpinRepresentation" -> $scetIIQuarkSpinRepresentation,
      "IndexSignature" -> $scetIIQuarkIndexSignature,
      "QuantumNumbers" -> $scetIIQuarkQuantumNumbers
    |>
  ],
  EFTField[
    "SoftAntiQuark",
    <|
      "Sector" -> "Soft",
      "ConjugateField" -> "SoftQuark",
      "Presentation" -> <|"TeX" -> "\\bar q_s", "Name" -> "Soft antiquark"|>,
      "Statistics" -> $scetIIFermionStatistics,
      "Spin" -> 1/2,
      "SpinRepresentation" -> $scetIIAntiQuarkSpinRepresentation,
      "IndexSignature" -> $scetIIAntiQuarkIndexSignature,
      "QuantumNumbers" -> $scetIIAntiQuarkQuantumNumbers
    |>
  ],
  EFTField[
    "NCollinearQuark",
    <|
      "Sector" -> "NCollinear",
      "ConjugateField" -> "NCollinearAntiQuark",
      "Presentation" -> <|"TeX" -> "q_n", "Name" -> "n-collinear quark"|>,
      "Statistics" -> $scetIIFermionStatistics,
      "Spin" -> 1/2,
      "SpinRepresentation" -> $scetIIQuarkSpinRepresentation,
      "IndexSignature" -> $scetIIQuarkIndexSignature,
      "QuantumNumbers" -> $scetIIQuarkQuantumNumbers
    |>
  ],
  EFTField[
    "NCollinearAntiQuark",
    <|
      "Sector" -> "NCollinear",
      "ConjugateField" -> "NCollinearQuark",
      "Presentation" -> <|"TeX" -> "\\bar q_n", "Name" -> "n-collinear antiquark"|>,
      "Statistics" -> $scetIIFermionStatistics,
      "Spin" -> 1/2,
      "SpinRepresentation" -> $scetIIAntiQuarkSpinRepresentation,
      "IndexSignature" -> $scetIIAntiQuarkIndexSignature,
      "QuantumNumbers" -> $scetIIAntiQuarkQuantumNumbers
    |>
  ],
  EFTField[
    "NBarCollinearQuark",
    <|
      "Sector" -> "NBarCollinear",
      "ConjugateField" -> "NBarCollinearAntiQuark",
      "Presentation" -> <|"TeX" -> "q_{\\bar n}", "Name" -> "n-bar-collinear quark"|>,
      "Statistics" -> $scetIIFermionStatistics,
      "Spin" -> 1/2,
      "SpinRepresentation" -> $scetIIQuarkSpinRepresentation,
      "IndexSignature" -> $scetIIQuarkIndexSignature,
      "QuantumNumbers" -> $scetIIQuarkQuantumNumbers
    |>
  ],
  EFTField[
    "NBarCollinearAntiQuark",
    <|
      "Sector" -> "NBarCollinear",
      "ConjugateField" -> "NBarCollinearQuark",
      "Presentation" -> <|"TeX" -> "\\bar q_{\\bar n}", "Name" -> "n-bar-collinear antiquark"|>,
      "Statistics" -> $scetIIFermionStatistics,
      "Spin" -> 1/2,
      "SpinRepresentation" -> $scetIIAntiQuarkSpinRepresentation,
      "IndexSignature" -> $scetIIAntiQuarkIndexSignature,
      "QuantumNumbers" -> $scetIIAntiQuarkQuantumNumbers
    |>
  ],
  EFTField[
    "SoftGluon",
    <|
      "Sector" -> "Soft",
      "ConjugateField" -> "SoftGluon",
      "Presentation" -> <|"TeX" -> "A_s", "Name" -> "Soft gluon"|>,
      "Statistics" -> $scetIIBosonStatistics,
      "Spin" -> 1,
      "SpinRepresentation" -> $scetIIGluonSpinRepresentation,
      "IndexSignature" -> $scetIIGluonIndexSignature,
      "QuantumNumbers" -> $scetIIGluonQuantumNumbers
    |>
  ],
  EFTField[
    "NCollinearGluon",
    <|
      "Sector" -> "NCollinear",
      "ConjugateField" -> "NCollinearGluon",
      "Presentation" -> <|"TeX" -> "A_n", "Name" -> "n-collinear gluon"|>,
      "Statistics" -> $scetIIBosonStatistics,
      "Spin" -> 1,
      "SpinRepresentation" -> $scetIIGluonSpinRepresentation,
      "IndexSignature" -> $scetIIGluonIndexSignature,
      "QuantumNumbers" -> $scetIIGluonQuantumNumbers
    |>
  ],
  EFTField[
    "NBarCollinearGluon",
    <|
      "Sector" -> "NBarCollinear",
      "ConjugateField" -> "NBarCollinearGluon",
      "Presentation" -> <|"TeX" -> "A_{\\bar n}", "Name" -> "n-bar-collinear gluon"|>,
      "Statistics" -> $scetIIBosonStatistics,
      "Spin" -> 1,
      "SpinRepresentation" -> $scetIIGluonSpinRepresentation,
      "IndexSignature" -> $scetIIGluonIndexSignature,
      "QuantumNumbers" -> $scetIIGluonQuantumNumbers
    |>
  ]
}, Flatten[scetIIGhostFields /@ {"Soft", "NCollinear", "NBarCollinear"}, 1]];

(* Light-cone geometry *)
(* Model geometry is independent of the EFT scaling declarations. *)
SCETIILightConeBasis = <|
  "ProjectionDirection" -> SCETIINVector,
  "ConjugateDirection" -> SCETIINBarVector,
  "MomentumSpace" -> SCETIILorentzSpace,
  "TransverseSpace" -> SCETIITransverseSpace,
  "Normalization" -> IRScalar[$scetIILightConeNormalization],
  (* Both null basis vectors are future directed.  This explicit domain fact
     is required before positive k.n can discharge a positive-energy theta. *)
  "PositiveEnergyProjectionDirections" -> {
    SCETIINVector,
    SCETIINBarVector
  }
|>;

(* EFT scaling and overlap declarations *)
(* Momentum-component scaling, field modes and overlap subtractions.
   These exponents define the EFT expansion independently of loop order. *)
SCETIIPowerCounting = <|
  "LeadingPower" -> 0,
  "MomentumComponentConvention" -> <|
    "NDot" -> SCETIINVector,
    "NBarDot" -> SCETIINBarVector,
    "Transverse" -> SCETIITransverseSpace|>,
  "ModeScalings" -> <|
    "Soft" -> <|"Momentum" -> <|"NDot" -> 1, "NBarDot" -> 1, "Transverse" -> 1|>|>,
    "NCollinear" -> <|"Momentum" -> <|"NDot" -> 2, "NBarDot" -> 0, "Transverse" -> 1|>|>,
    "NBarCollinear" -> <|"Momentum" -> <|"NDot" -> 0, "NBarDot" -> 2, "Transverse" -> 1|>|>|>,
  "ZeroBins" -> <|"NCollinear" -> "Soft", "NBarCollinear" -> "Soft"|>,
  "FieldScalings" -> Association[(#[[1]]-><|"Mode"->#[[2,"Sector"]]|>)&/@$scetIIFields]
|>;
