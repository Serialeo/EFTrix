(* Spaces, parameters, fields, geometry and independent mode power counting. *)

(* Spaces, parameters and field content *)
$lightConeNormalization = 2;
$colorParameterPresentation = <|
  ColorCount -> <|"TeX" -> "N_c", "Name" -> "Number of fundamental colors"|>,
  FundamentalCasimir -> <|"TeX" -> "C_F", "Name" -> "Fundamental quadratic Casimir"|>
|>;
$flavorParameterPresentation = <|"TeX" -> "n_f", "Name" -> "Number of massless quark flavors"|>;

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
          "TeX" -> "n", "Name" -> "Light-cone basis vector"|>,
        <|"Expression" -> <|"Basis" -> "LightCone", "Direction" -> "NBar", "VectorName" -> "nbar"|>,
          "TeX" -> "\\bar n", "Name" -> "Conjugate light-cone basis vector"|>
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
    "GeneratorTraceNormalization" -> 1/2,
    "GeneratorsComplete" -> True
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
    "GeneratorTraceNormalization" -> ColorCount,
    "TraceRepresentation" -> ColorFundamentalSpace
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
   Their cut rules belong to Feynman-gauge cut schemes only (Cuts.wl). *)
$ghostStatistics = <|"Kind" -> "Ghost", "GrassmannParity" -> 1, "QGRAFSign" -> "-"|>;
$ghostIndexSignature = {
  <|"Name" -> "AdjointColor", "Space" -> ColorAdjointSpace, "Variance" -> "Up"|>
};
$antiGhostIndexSignature = {
  <|"Name" -> "AdjointColor", "Space" -> ColorAdjointSpace, "Variance" -> "Down"|>
};
(* Each mode supplies its identity and notation once. Field species, their
   conjugates and quantum numbers are shared by both SCET models. The quark
   stands for n_f massless flavors: its FlavorMultiplicity is the number of
   flavors a closed loop of it sums over (ForwardGraphs.wl). *)
ClearAll[gaugeModeFields];
gaugeModeFields[mode_Association] := With[
  {id = mode["Mode"], suffix = mode["TeXSuffix"], name = mode["Name"]},
  {
    <|"FieldID" -> id <> "Quark", "Definition" -> <|
      "Sector" -> id, "ConjugateField" -> id <> "AntiQuark",
      "Presentation" -> <|"TeX" -> "q_" <> suffix, "Name" -> name <> " quark"|>,
      "Statistics" -> $fermionStatistics, "Spin" -> 1/2,
      "SpinRepresentation" -> $quarkSpinRepresentation,
      "IndexSignature" -> $quarkIndexSignature,
      "QuantumNumbers" -> $quarkQuantumNumbers,
      "FlavorMultiplicity" -> FlavorCount|>|>,
    <|"FieldID" -> id <> "AntiQuark", "Definition" -> <|
      "Sector" -> id, "ConjugateField" -> id <> "Quark",
      "Presentation" -> <|"TeX" -> "\\bar q_" <> suffix, "Name" -> name <> " antiquark"|>,
      "Statistics" -> $fermionStatistics, "Spin" -> 1/2,
      "SpinRepresentation" -> $antiQuarkSpinRepresentation,
      "IndexSignature" -> $antiQuarkIndexSignature,
      "QuantumNumbers" -> $antiQuarkQuantumNumbers,
      "FlavorMultiplicity" -> FlavorCount|>|>,
    <|"FieldID" -> id <> "Gluon", "Definition" -> <|
      "Sector" -> id, "ConjugateField" -> id <> "Gluon",
      "Presentation" -> <|"TeX" -> "A_" <> suffix, "Name" -> name <> " gluon"|>,
      "Statistics" -> $bosonStatistics, "Spin" -> 1,
      "SpinRepresentation" -> $gluonSpinRepresentation,
      "IndexSignature" -> $gluonIndexSignature,
      "QuantumNumbers" -> $gluonQuantumNumbers|>|>,
    <|"FieldID" -> id <> "Ghost", "Definition" -> <|
      "Sector" -> id, "ConjugateField" -> id <> "AntiGhost",
      "Presentation" -> <|"TeX" -> "c_" <> suffix, "Name" -> name <> " ghost"|>,
      "Statistics" -> $ghostStatistics, "Spin" -> 0,
      "SpinRepresentation" -> <|"LorentzRepresentation" -> "GrassmannScalar"|>,
      "IndexSignature" -> $ghostIndexSignature,
      "QuantumNumbers" -> Join[$gluonQuantumNumbers, <|"GhostNumber" -> 1|>]|>|>,
    <|"FieldID" -> id <> "AntiGhost", "Definition" -> <|
      "Sector" -> id, "ConjugateField" -> id <> "Ghost",
      "Presentation" -> <|"TeX" -> "\\bar c_" <> suffix, "Name" -> name <> " antighost"|>,
      "Statistics" -> $ghostStatistics, "Spin" -> 0,
      "SpinRepresentation" -> <|"LorentzRepresentation" -> "ConjugateGrassmannScalar"|>,
      "IndexSignature" -> $antiGhostIndexSignature,
      "QuantumNumbers" -> Join[$gluonQuantumNumbers, <|"GhostNumber" -> -1|>]|>|>
  }
];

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

(* Momentum exponents and quark projections are independent declarations.
   None denotes an unprojected massless spinor; {v,w} denotes the leading
   collinear numerator (w.p) slash[v]/(v.w). *)
$scetCollinearModes = {
  <|"Mode" -> "NCollinear", "Name" -> "n-collinear", "TeXSuffix" -> "n",
    "Momentum" -> <|"NDot" -> 2, "NBarDot" -> 0, "Transverse" -> 1|>,
    "QuarkProjection" -> {NVector, NBarVector}|>,
  <|"Mode" -> "NBarCollinear", "Name" -> "n-bar-collinear", "TeXSuffix" -> "{\\bar n}",
    "Momentum" -> <|"NDot" -> 0, "NBarDot" -> 2, "Transverse" -> 1|>,
    "QuarkProjection" -> {NBarVector, NVector}|>
};

$scet1Modes = Prepend[$scetCollinearModes,
  <|"Mode" -> "Ultrasoft", "Name" -> "Ultrasoft", "TeXSuffix" -> "{us}",
    "Momentum" -> <|"NDot" -> 2, "NBarDot" -> 2, "Transverse" -> 2|>,
    "QuarkProjection" -> None|>];

$scet2Modes = Prepend[$scetCollinearModes,
  <|"Mode" -> "Soft", "Name" -> "Soft", "TeXSuffix" -> "s",
    "Momentum" -> <|"NDot" -> 1, "NBarDot" -> 1, "Transverse" -> 1|>,
    "QuarkProjection" -> None|>];

(* Full QCD is the single unexpanded mode: every momentum component has the
   same scaling, so no propagator or vertex is expanded. *)
$qcdModes = {
  <|"Mode" -> "Hard", "Name" -> "Hard", "TeXSuffix" -> "h",
    "Momentum" -> <|"NDot" -> 0, "NBarDot" -> 0, "Transverse" -> 0|>,
    "QuarkProjection" -> None|>};

(* Power counting is built from the same modes and fields as the rules.
   Overlap targets are explicit model input, independent of loop order. *)
ClearAll[gaugeModePowerCounting];
gaugeModePowerCounting[modes_List, fields_List, zeroBins_Association] := <|
  "MomentumComponentConvention" -> <|
    "NDot" -> NVector,
    "NBarDot" -> NBarVector,
    "Transverse" -> TransverseSpace|>,
  "ModeScalings" -> Association[(#["Mode"] -> <|"Momentum" -> #["Momentum"]|>) & /@ modes],
  "ZeroBins" -> zeroBins,
  "FieldScalings" -> Association[
    (ObjectPart[#, 1] -> <|"Mode" -> ObjectPart[#, 2, "Sector"]|>) & /@ fields]
|>;
