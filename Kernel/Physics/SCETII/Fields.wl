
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
       IRLightConeDirection["SCETII.LightCone", "NBar", "SCETII.nbar"], 2}
    },
    "Dimension" -> SCETIIDimension,
    "Signature" -> {1, SCETIIDimension - 1},
    "FeynCalcIndexMap" -> FeynCalcIndexMap[
      FeynCalcHead["LorentzIndex"],
      "IdentityAndDimension"
    ]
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
    "Signature" -> {SCETIIDimension - 2, 0},
    "FeynCalcIndexMap" -> FeynCalcIndexMap[
      FeynCalcHead["LorentzIndex"],
      "IdentityAndDimension"
    ]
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
      "Symbols" -> {
        <|"Expression" -> SCETIINc, "TeX" -> "N_c", "Name" -> "Number of fundamental colors"|>,
        <|"Expression" -> SCETIICF, "TeX" -> "C_F", "Name" -> "Fundamental quadratic Casimir"|>
      }
    |>,
    "GeneratorsTraceless" -> True,
    "Dimension" -> SCETIINc,
    "QuadraticCasimir" -> SCETIICF,
    "GeneratorCommutatorCoefficient" -> I,
    "GeneratorTraceNormalization" -> 1/2,
    "FeynCalcIndexMap" -> FeynCalcIndexMap[
      FeynCalcHead["SUNFIndex"],
      "IdentityOnly"
    ]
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
    "GeneratorTraceNormalization" -> SCETIINc,
    "FeynCalcIndexMap" -> FeynCalcIndexMap[
      FeynCalcHead["SUNIndex"],
      "IdentityOnly"
    ]
  |>
];

SCETIIDiracSpace = DeclareAlgebraSpace[
  "SCETII.Dirac",
  <|
    "AlgebraKind" -> "Clifford",
    "IndexConvention" -> "ComponentLabels",
    "Presentation" -> <|"TeX" -> "Dirac", "Name" -> "Dirac spinor space"|>,
    "VectorSpace" -> SCETIILorentzSpace,
    "TraceIdentity" -> 4,
    "FeynCalcIndexMap" -> FeynCalcIndexMap[
      FeynCalcHead["DiracIndex"],
      "IdentityOnly"
    ],
    "FeynCalcProductMap" -> FeynCalcProductMap[FeynCalcHead["DOT"]]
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
    "Presentation" -> <|"TeX" -> "c_" <> suffix, "Name" -> modeName <> " ghost", "LineStyle" -> "Dotted", "ArrowAtField" -> "Into"|>,
    "Statistics" -> $scetIIGhostStatistics, "Spin" -> 0,
    "SpinRepresentation" -> <|"LorentzRepresentation" -> "GrassmannScalar"|>,
    "IndexSignature" -> $scetIIGhostIndexSignature,
    "QuantumNumbers" -> Join[$scetIIGluonQuantumNumbers, <|"GhostNumber" -> 1|>],
    "Mass" -> IRScalar[0], "PhysicalState" -> False|>],
  EFTField[mode <> "AntiGhost", <|
    "Sector" -> mode, "ConjugateField" -> mode <> "Ghost",
    "Presentation" -> <|"TeX" -> "\\bar c_" <> suffix, "Name" -> modeName <> " antighost", "LineStyle" -> "Dotted", "ArrowAtField" -> "OutOf"|>,
    "Statistics" -> $scetIIGhostStatistics, "Spin" -> 0,
    "SpinRepresentation" -> <|"LorentzRepresentation" -> "ConjugateGrassmannScalar"|>,
    "IndexSignature" -> $scetIIAntiGhostIndexSignature,
    "QuantumNumbers" -> Join[$scetIIGluonQuantumNumbers, <|"GhostNumber" -> -1|>],
    "Mass" -> IRScalar[0], "PhysicalState" -> False|>]
  }
];

$scetIIFields = Join[{

  EFTField[
    "SoftQuark",
    <|
      "Sector" -> "Soft",
      "ConjugateField" -> "SoftAntiQuark",
      "Presentation" -> <|"TeX" -> "q_s", "Name" -> "Soft quark", "LineStyle" -> "Solid", "ArrowAtField" -> "Into"|>,
      "Statistics" -> $scetIIFermionStatistics,
      "Spin" -> 1/2,
      "SpinRepresentation" -> $scetIIQuarkSpinRepresentation,
      "IndexSignature" -> $scetIIQuarkIndexSignature,
      "QuantumNumbers" -> $scetIIQuarkQuantumNumbers,
      "Mass" -> IRScalar[0]
    |>
  ],
  EFTField[
    "SoftAntiQuark",
    <|
      "Sector" -> "Soft",
      "ConjugateField" -> "SoftQuark",
      "Presentation" -> <|"TeX" -> "\\bar q_s", "Name" -> "Soft antiquark", "LineStyle" -> "Solid", "ArrowAtField" -> "OutOf"|>,
      "Statistics" -> $scetIIFermionStatistics,
      "Spin" -> 1/2,
      "SpinRepresentation" -> $scetIIAntiQuarkSpinRepresentation,
      "IndexSignature" -> $scetIIAntiQuarkIndexSignature,
      "QuantumNumbers" -> $scetIIAntiQuarkQuantumNumbers,
      "Mass" -> IRScalar[0]
    |>
  ],
  EFTField[
    "NCollinearQuark",
    <|
      "Sector" -> "NCollinear",
      "ConjugateField" -> "NCollinearAntiQuark",
      "Presentation" -> <|"TeX" -> "q_n", "Name" -> "n-collinear quark", "LineStyle" -> "Solid", "ArrowAtField" -> "Into"|>,
      "Statistics" -> $scetIIFermionStatistics,
      "Spin" -> 1/2,
      "SpinRepresentation" -> $scetIIQuarkSpinRepresentation,
      "IndexSignature" -> $scetIIQuarkIndexSignature,
      "QuantumNumbers" -> $scetIIQuarkQuantumNumbers,
      "Mass" -> IRScalar[0]
    |>
  ],
  EFTField[
    "NCollinearAntiQuark",
    <|
      "Sector" -> "NCollinear",
      "ConjugateField" -> "NCollinearQuark",
      "Presentation" -> <|"TeX" -> "\\bar q_n", "Name" -> "n-collinear antiquark", "LineStyle" -> "Solid", "ArrowAtField" -> "OutOf"|>,
      "Statistics" -> $scetIIFermionStatistics,
      "Spin" -> 1/2,
      "SpinRepresentation" -> $scetIIAntiQuarkSpinRepresentation,
      "IndexSignature" -> $scetIIAntiQuarkIndexSignature,
      "QuantumNumbers" -> $scetIIAntiQuarkQuantumNumbers,
      "Mass" -> IRScalar[0]
    |>
  ],
  EFTField[
    "NBarCollinearQuark",
    <|
      "Sector" -> "NBarCollinear",
      "ConjugateField" -> "NBarCollinearAntiQuark",
      "Presentation" -> <|"TeX" -> "q_{\\bar n}", "Name" -> "n-bar-collinear quark", "LineStyle" -> "Solid", "ArrowAtField" -> "Into"|>,
      "Statistics" -> $scetIIFermionStatistics,
      "Spin" -> 1/2,
      "SpinRepresentation" -> $scetIIQuarkSpinRepresentation,
      "IndexSignature" -> $scetIIQuarkIndexSignature,
      "QuantumNumbers" -> $scetIIQuarkQuantumNumbers,
      "Mass" -> IRScalar[0]
    |>
  ],
  EFTField[
    "NBarCollinearAntiQuark",
    <|
      "Sector" -> "NBarCollinear",
      "ConjugateField" -> "NBarCollinearQuark",
      "Presentation" -> <|"TeX" -> "\\bar q_{\\bar n}", "Name" -> "n-bar-collinear antiquark", "LineStyle" -> "Solid", "ArrowAtField" -> "OutOf"|>,
      "Statistics" -> $scetIIFermionStatistics,
      "Spin" -> 1/2,
      "SpinRepresentation" -> $scetIIAntiQuarkSpinRepresentation,
      "IndexSignature" -> $scetIIAntiQuarkIndexSignature,
      "QuantumNumbers" -> $scetIIAntiQuarkQuantumNumbers,
      "Mass" -> IRScalar[0]
    |>
  ],
  EFTField[
    "SoftGluon",
    <|
      "Sector" -> "Soft",
      "ConjugateField" -> "SoftGluon",
      "Presentation" -> <|"TeX" -> "A_s", "Name" -> "Soft gluon", "LineStyle" -> "Curly"|>,
      "Statistics" -> $scetIIBosonStatistics,
      "Spin" -> 1,
      "SpinRepresentation" -> $scetIIGluonSpinRepresentation,
      "IndexSignature" -> $scetIIGluonIndexSignature,
      "QuantumNumbers" -> $scetIIGluonQuantumNumbers,
      "Mass" -> IRScalar[0]
    |>
  ],
  EFTField[
    "NCollinearGluon",
    <|
      "Sector" -> "NCollinear",
      "ConjugateField" -> "NCollinearGluon",
      "Presentation" -> <|"TeX" -> "A_n", "Name" -> "n-collinear gluon", "LineStyle" -> "Curly"|>,
      "Statistics" -> $scetIIBosonStatistics,
      "Spin" -> 1,
      "SpinRepresentation" -> $scetIIGluonSpinRepresentation,
      "IndexSignature" -> $scetIIGluonIndexSignature,
      "QuantumNumbers" -> $scetIIGluonQuantumNumbers,
      "Mass" -> IRScalar[0]
    |>
  ],
  EFTField[
    "NBarCollinearGluon",
    <|
      "Sector" -> "NBarCollinear",
      "ConjugateField" -> "NBarCollinearGluon",
      "Presentation" -> <|"TeX" -> "A_{\\bar n}", "Name" -> "n-bar-collinear gluon", "LineStyle" -> "Curly"|>,
      "Statistics" -> $scetIIBosonStatistics,
      "Spin" -> 1,
      "SpinRepresentation" -> $scetIIGluonSpinRepresentation,
      "IndexSignature" -> $scetIIGluonIndexSignature,
      "QuantumNumbers" -> $scetIIGluonQuantumNumbers,
      "Mass" -> IRScalar[0]
    |>
  ]
}, Flatten[scetIIGhostFields /@ {"Soft", "NCollinear", "NBarCollinear"}, 1]];
