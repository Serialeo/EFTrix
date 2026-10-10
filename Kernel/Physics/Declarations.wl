(* Spaces, parameters, fields, geometry and independent mode power counting. *)

(* Spaces, parameters and field content *)
$lightConeNormalization = 2;
$colorParameterPresentation = <|
  ColorCount -> <|"TeX" -> "N_c", "Name" -> "Number of fundamental colors"|>,
  FundamentalCasimir -> <|"TeX" -> "C_F", "Name" -> "Fundamental quadratic Casimir"|>
|>;

LorentzSpace = DeclareAlgebraSpace[
  "LorentzD",
  <|
    "AlgebraKind" -> "Bilinear",
    "IndexConvention" -> "ComponentLabels",
    "Symmetric" -> True,
    "Presentation" -> <|
      "TeX" -> "g", "Name" -> "Lorentz scalar product",
      "Symbols" -> {
        <|"Expression" -> SpacetimeDimension, "TeX" -> "D", "Name" -> "Spacetime dimension"|>,
        <|"Expression" -> <|"Basis" -> "LightCone", "Direction" -> "N", "VectorName" -> "n"|>,
          "TeX" -> "n", "Name" -> "Lightlike Wilson-line direction"|>,
        <|"Expression" -> <|"Basis" -> "LightCone", "Direction" -> "NBar", "VectorName" -> "nbar"|>,
          "TeX" -> "\\bar n", "Name" -> "Lightlike Wilson-line direction"|>
      }
    |>,
    "BasisScalarProducts" -> {
      {<|"Basis" -> "LightCone", "Direction" -> "N", "VectorName" -> "n"|>,
       <|"Basis" -> "LightCone", "Direction" -> "N", "VectorName" -> "n"|>, 0},
      {<|"Basis" -> "LightCone", "Direction" -> "NBar", "VectorName" -> "nbar"|>,
       <|"Basis" -> "LightCone", "Direction" -> "NBar", "VectorName" -> "nbar"|>, 0},
      {<|"Basis" -> "LightCone", "Direction" -> "N", "VectorName" -> "n"|>,
       <|"Basis" -> "LightCone", "Direction" -> "NBar", "VectorName" -> "nbar"|>, $lightConeNormalization}
    },
    "Dimension" -> SpacetimeDimension,
    "Signature" -> {1, SpacetimeDimension - 1}
  |>
];

TransverseSpace = DeclareAlgebraSpace[
  "Transverse",
  <|
    "AlgebraKind" -> "Bilinear",
    "IndexConvention" -> "ComponentLabels",
    "Symmetric" -> True,
    "Presentation" -> <|"TeX" -> "g_\\perp", "Name" -> "Transverse scalar product"|>,
    "ParentSpace" -> LorentzSpace,
    "OrthogonalTo" -> {
      <|"Basis" -> "LightCone", "Direction" -> "N", "VectorName" -> "n"|>,
      <|"Basis" -> "LightCone", "Direction" -> "NBar", "VectorName" -> "nbar"|>
    },
    (* Euclidean transverse dot products are minus the inherited mostly-minus
       Lorentz scalar product.  Mathematics consumers must read this declared
       geometry rather than infer it from a sector name or momentum label. *)
    "EuclideanNormFactor" -> (-1),
    "Dimension" -> SpacetimeDimension - 2,
    "Signature" -> {SpacetimeDimension - 2, 0}
  |>
];

ColorFundamentalSpace = DeclareAlgebraSpace[
  "ColorFundamental",
  <|
    "AlgebraKind" -> "LieColor",
    "IndexConvention" -> "ComponentLabels",
    "Representation" -> "Fundamental",
    "Presentation" -> <|
      "TeX" -> "F", "Name" -> "Fundamental color representation",
      "Symbols" -> KeyValueMap[Join[<|"Expression"->#1|>,#2]&, $colorParameterPresentation]
    |>,
    "GeneratorsTraceless" -> True,
    "Dimension" -> ColorCount,
    "QuadraticCasimir" -> FundamentalCasimir,
    "GeneratorCommutatorCoefficient" -> I,
    "GeneratorTraceNormalization" -> 1/2
  |>
];

ColorAdjointSpace = DeclareAlgebraSpace[
  "ColorAdjoint",
  <|
    "AlgebraKind" -> "LieColor",
    "IndexConvention" -> "ComponentLabels",
    "Representation" -> "Adjoint",
    "Presentation" -> <|"TeX" -> "A", "Name" -> "Adjoint color representation"|>,
    "GeneratorsTraceless" -> True,
    "Dimension" -> ColorCount^2 - 1,
    "QuadraticCasimir" -> ColorCount,
    "GeneratorCommutatorCoefficient" -> I,
    "GeneratorTraceNormalization" -> ColorCount
  |>
];

DiracSpace = DeclareAlgebraSpace[
  "Dirac",
  <|
    "AlgebraKind" -> "Clifford",
    "IndexConvention" -> "ComponentLabels",
    "Presentation" -> <|"TeX" -> "Dirac", "Name" -> "Dirac spinor space"|>,
    "VectorSpace" -> LorentzSpace,
    "TraceIdentity" -> 4
  |>
];

$algebraSpaces = {
  LorentzSpace,
  TransverseSpace,
  ColorFundamentalSpace,
  ColorAdjointSpace,
  DiracSpace
};

NVector = <|"VectorLabel" -> <|"Basis" -> "LightCone", "Direction" -> "N", "VectorName" -> "n"|>, "VectorSpace" -> LorentzSpace|>;

NBarVector = <|"VectorLabel" -> <|"Basis" -> "LightCone", "Direction" -> "NBar", "VectorName" -> "nbar"|>, "VectorSpace" -> LorentzSpace|>;

$quarkIndexSignature = {
  <|
    "Name" -> "Color",
    "Space" -> ColorFundamentalSpace,
    "Variance" -> "Up",
    "OperatorChannel" -> "FundamentalColor",
    "OperatorSideByOrientation" -> <|
      "Outgoing" -> "Left",
      "Incoming" -> "Right"
    |>
  |>,
  <|
    "Name" -> "Dirac",
    "Space" -> DiracSpace,
    "Variance" -> "Up"
  |>
};

$antiQuarkIndexSignature = {
  <|
    "Name" -> "Color",
    "Space" -> ColorFundamentalSpace,
    "Variance" -> "Down",
    "OperatorChannel" -> "FundamentalColor",
    "OperatorSideByOrientation" -> <|
      "Outgoing" -> "Left",
      "Incoming" -> "Right"
    |>
  |>,
  <|
    "Name" -> "Dirac",
    "Space" -> DiracSpace,
    "Variance" -> "Down"
  |>
};

$gluonIndexSignature = {
  <|
    "Name" -> "Lorentz",
    "Space" -> LorentzSpace,
    "Variance" -> "Up"
  |>,
  <|
    "Name" -> "AdjointColor",
    "Space" -> ColorAdjointSpace,
    "Variance" -> "Up"
  |>
};

$fundamentalOperatorFlow = <|
  "Channel" -> "FundamentalColor",
  "Space" -> ColorFundamentalSpace,
  "LeftVariance" -> "Up",
  "RightVariance" -> "Up"
|>;

$operatorIndexFlows = <|
  "Fundamental" -> {$fundamentalOperatorFlow}
|>;

$fermionStatistics = <|
  "Kind" -> "Fermion",
  "GrassmannParity" -> 1,
  "QGRAFSign" -> "-"
|>;

$bosonStatistics = <|
  "Kind" -> "Boson",
  "GrassmannParity" -> 0,
  "QGRAFSign" -> "+"
|>;

$quarkSpinRepresentation = <|
  "LorentzRepresentation" -> "DiracSpinor",
  "MasslessLittleGroup" -> "HelicityHalf"
|>;

$antiQuarkSpinRepresentation = <|
  "LorentzRepresentation" -> "ConjugateDiracSpinor",
  "MasslessLittleGroup" -> "HelicityHalf"
|>;

$gluonSpinRepresentation = <|
  "LorentzRepresentation" -> "Vector",
  "MasslessLittleGroup" -> "HelicityOne"
|>;

$quarkQuantumNumbers = <|
  "ElectricCharge" -> QuarkElectricCharge,
  "FermionNumber" -> 1,
  "BaryonNumber" -> 1/3,
  "FlavorNumber" -> 1,
  "UserFlavorCharge" -> QuarkFlavorCharge,
  "ColorTriality" -> 1,
  "GhostNumber" -> 0,
  "LeptonNumber" -> 0
|>;

$antiQuarkQuantumNumbers = <|
  "ElectricCharge" -> -QuarkElectricCharge,
  "FermionNumber" -> -1,
  "BaryonNumber" -> -1/3,
  "FlavorNumber" -> -1,
  "UserFlavorCharge" -> -QuarkFlavorCharge,
  "ColorTriality" -> -1,
  "GhostNumber" -> 0,
  "LeptonNumber" -> 0
|>;

$gluonQuantumNumbers = <|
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
$ghostStatistics = <|"Kind" -> "Ghost", "GrassmannParity" -> 1, "QGRAFSign" -> "-"|>;
$ghostIndexSignature = {
  <|"Name" -> "AdjointColor", "Space" -> ColorAdjointSpace, "Variance" -> "Up"|>
};
$antiGhostIndexSignature = {
  <|"Name" -> "AdjointColor", "Space" -> ColorAdjointSpace, "Variance" -> "Down"|>
};
ClearAll[ghostFields];
ghostFields[mode_String] := Module[{suffix, modeName},
  Switch[mode,
    "Soft", suffix = "s"; modeName = "Soft",
    "NCollinear", suffix = "n"; modeName = "n-collinear",
    "NBarCollinear", suffix = "\\bar n"; modeName = "n-bar-collinear"
  ];
  {
  <|"FieldID" -> mode <> "Ghost", "Definition" -> <|
    "Sector" -> mode, "ConjugateField" -> mode <> "AntiGhost",
    "Presentation" -> <|"TeX" -> "c_" <> suffix, "Name" -> modeName <> " ghost"|>,
    "Statistics" -> $ghostStatistics, "Spin" -> 0,
    "SpinRepresentation" -> <|"LorentzRepresentation" -> "GrassmannScalar"|>,
    "IndexSignature" -> $ghostIndexSignature,
    "QuantumNumbers" -> Join[$gluonQuantumNumbers, <|"GhostNumber" -> 1|>]|>|>,
  <|"FieldID" -> mode <> "AntiGhost", "Definition" -> <|
    "Sector" -> mode, "ConjugateField" -> mode <> "Ghost",
    "Presentation" -> <|"TeX" -> "\\bar c_" <> suffix, "Name" -> modeName <> " antighost"|>,
    "Statistics" -> $ghostStatistics, "Spin" -> 0,
    "SpinRepresentation" -> <|"LorentzRepresentation" -> "ConjugateGrassmannScalar"|>,
    "IndexSignature" -> $antiGhostIndexSignature,
    "QuantumNumbers" -> Join[$gluonQuantumNumbers, <|"GhostNumber" -> -1|>]|>|>
  }
];

$fields = Join[{

  <|"FieldID" -> "SoftQuark", "Definition" -> <|
      "Sector" -> "Soft",
      "ConjugateField" -> "SoftAntiQuark",
      "Presentation" -> <|"TeX" -> "q_s", "Name" -> "Soft quark"|>,
      "Statistics" -> $fermionStatistics,
      "Spin" -> 1/2,
      "SpinRepresentation" -> $quarkSpinRepresentation,
      "IndexSignature" -> $quarkIndexSignature,
      "QuantumNumbers" -> $quarkQuantumNumbers
    |>|>,
  <|"FieldID" -> "SoftAntiQuark", "Definition" -> <|
      "Sector" -> "Soft",
      "ConjugateField" -> "SoftQuark",
      "Presentation" -> <|"TeX" -> "\\bar q_s", "Name" -> "Soft antiquark"|>,
      "Statistics" -> $fermionStatistics,
      "Spin" -> 1/2,
      "SpinRepresentation" -> $antiQuarkSpinRepresentation,
      "IndexSignature" -> $antiQuarkIndexSignature,
      "QuantumNumbers" -> $antiQuarkQuantumNumbers
    |>|>,
  <|"FieldID" -> "NCollinearQuark", "Definition" -> <|
      "Sector" -> "NCollinear",
      "ConjugateField" -> "NCollinearAntiQuark",
      "Presentation" -> <|"TeX" -> "q_n", "Name" -> "n-collinear quark"|>,
      "Statistics" -> $fermionStatistics,
      "Spin" -> 1/2,
      "SpinRepresentation" -> $quarkSpinRepresentation,
      "IndexSignature" -> $quarkIndexSignature,
      "QuantumNumbers" -> $quarkQuantumNumbers
    |>|>,
  <|"FieldID" -> "NCollinearAntiQuark", "Definition" -> <|
      "Sector" -> "NCollinear",
      "ConjugateField" -> "NCollinearQuark",
      "Presentation" -> <|"TeX" -> "\\bar q_n", "Name" -> "n-collinear antiquark"|>,
      "Statistics" -> $fermionStatistics,
      "Spin" -> 1/2,
      "SpinRepresentation" -> $antiQuarkSpinRepresentation,
      "IndexSignature" -> $antiQuarkIndexSignature,
      "QuantumNumbers" -> $antiQuarkQuantumNumbers
    |>|>,
  <|"FieldID" -> "NBarCollinearQuark", "Definition" -> <|
      "Sector" -> "NBarCollinear",
      "ConjugateField" -> "NBarCollinearAntiQuark",
      "Presentation" -> <|"TeX" -> "q_{\\bar n}", "Name" -> "n-bar-collinear quark"|>,
      "Statistics" -> $fermionStatistics,
      "Spin" -> 1/2,
      "SpinRepresentation" -> $quarkSpinRepresentation,
      "IndexSignature" -> $quarkIndexSignature,
      "QuantumNumbers" -> $quarkQuantumNumbers
    |>|>,
  <|"FieldID" -> "NBarCollinearAntiQuark", "Definition" -> <|
      "Sector" -> "NBarCollinear",
      "ConjugateField" -> "NBarCollinearQuark",
      "Presentation" -> <|"TeX" -> "\\bar q_{\\bar n}", "Name" -> "n-bar-collinear antiquark"|>,
      "Statistics" -> $fermionStatistics,
      "Spin" -> 1/2,
      "SpinRepresentation" -> $antiQuarkSpinRepresentation,
      "IndexSignature" -> $antiQuarkIndexSignature,
      "QuantumNumbers" -> $antiQuarkQuantumNumbers
    |>|>,
  <|"FieldID" -> "SoftGluon", "Definition" -> <|
      "Sector" -> "Soft",
      "ConjugateField" -> "SoftGluon",
      "Presentation" -> <|"TeX" -> "A_s", "Name" -> "Soft gluon"|>,
      "Statistics" -> $bosonStatistics,
      "Spin" -> 1,
      "SpinRepresentation" -> $gluonSpinRepresentation,
      "IndexSignature" -> $gluonIndexSignature,
      "QuantumNumbers" -> $gluonQuantumNumbers
    |>|>,
  <|"FieldID" -> "NCollinearGluon", "Definition" -> <|
      "Sector" -> "NCollinear",
      "ConjugateField" -> "NCollinearGluon",
      "Presentation" -> <|"TeX" -> "A_n", "Name" -> "n-collinear gluon"|>,
      "Statistics" -> $bosonStatistics,
      "Spin" -> 1,
      "SpinRepresentation" -> $gluonSpinRepresentation,
      "IndexSignature" -> $gluonIndexSignature,
      "QuantumNumbers" -> $gluonQuantumNumbers
    |>|>,
  <|"FieldID" -> "NBarCollinearGluon", "Definition" -> <|
      "Sector" -> "NBarCollinear",
      "ConjugateField" -> "NBarCollinearGluon",
      "Presentation" -> <|"TeX" -> "A_{\\bar n}", "Name" -> "n-bar-collinear gluon"|>,
      "Statistics" -> $bosonStatistics,
      "Spin" -> 1,
      "SpinRepresentation" -> $gluonSpinRepresentation,
      "IndexSignature" -> $gluonIndexSignature,
      "QuantumNumbers" -> $gluonQuantumNumbers
    |>|>
}, Flatten[ghostFields /@ {"Soft", "NCollinear", "NBarCollinear"}, 1]];

(* Light-cone geometry *)
(* Model geometry is independent of the EFT scaling declarations. *)
LightConeBasis = <|
  "ProjectionDirection" -> NVector,
  "ConjugateDirection" -> NBarVector,
  "MomentumSpace" -> LorentzSpace,
  "TransverseSpace" -> TransverseSpace,
  "Normalization" -> ($lightConeNormalization),
  (* Both null basis vectors are future directed.  This explicit domain fact
     is required before positive k.n can discharge a positive-energy theta. *)
  "PositiveEnergyProjectionDirections" -> {
    NVector,
    NBarVector
  }
|>;

(* EFT scaling and overlap declarations *)
(* Momentum-component scaling, field modes and overlap subtractions.
   These exponents define the EFT expansion independently of loop order. *)
ModePowerCounting = <|
  "LeadingPower" -> 0,
  "MomentumComponentConvention" -> <|
    "NDot" -> NVector,
    "NBarDot" -> NBarVector,
    "Transverse" -> TransverseSpace|>,
  "ModeScalings" -> <|
    "Soft" -> <|"Momentum" -> <|"NDot" -> 1, "NBarDot" -> 1, "Transverse" -> 1|>|>,
    "NCollinear" -> <|"Momentum" -> <|"NDot" -> 2, "NBarDot" -> 0, "Transverse" -> 1|>|>,
    "NBarCollinear" -> <|"Momentum" -> <|"NDot" -> 0, "NBarDot" -> 2, "Transverse" -> 1|>|>|>,
  "ZeroBins" -> <|"NCollinear" -> "Soft", "NBarCollinear" -> "Soft"|>,
  "FieldScalings" -> Association[(ObjectPart[#, 1]-><|"Mode"->ObjectPart[#, 2, "Sector"]|>)&/@$fields]
|>;
