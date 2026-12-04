$tensorConjugation = AssociationMap[Identity,{
  "MetricTensor", "ColorFundamentalDelta", "ColorAdjointDelta",
  "ColorStructureConstant", "MomentumVector", "PerpendicularDiracSlash",
  "PerpendicularDiracGamma", "DiracSlashAlgebraElement", "DiracGammaAlgebraElement"
}];

ClearAll[gaugeBranchConjugation];
gaugeBranchConjugation[fields_List] := <|"MapID" -> "BulkTToAntiT", "Adjoint" -> <|
    "Scalars" -> <|
      (* Algebra reduction may introduce these real representation/dimension
         invariants after branch materialization. Declaring them here keeps
         conjugation involutive on both rule-level and reduced expressions. *)
      SpacetimeDimension -> SpacetimeDimension,
      ColorCount -> ColorCount,
      FundamentalCasimir -> FundamentalCasimir,
      FlavorCount -> FlavorCount,
      StrongCoupling -> StrongCoupling,
      QuarkElectricCharge -> QuarkElectricCharge,
      QuarkFlavorCharge -> QuarkFlavorCharge,
      RapidityScale -> RapidityScale,
      AnalyticExponent -> AnalyticExponent
    |>,
    "AlgebraSpaces" -> AssociationMap[Identity,$algebraSpaces],
    "IndexSpaces" -> AssociationMap[Identity,$algebraSpaces],
    "Variances" -> <|"Up" -> "Down", "Down" -> "Up"|>,
    (* A branch adjoint reverses physical incoming/outgoing rays and the
       labelled ends of each two-point kernel. The compiler uses this complete
       model map; it does not infer missing endpoint images. *)
    "Orientations" -> <|"Incoming" -> "Outgoing", "Outgoing" -> "Incoming",
      "Source" -> "Target", "Target" -> "Source"|>,
    "Fields" -> Association[(ObjectPart[#, 1] -> ObjectPart[#, 2, "ConjugateField"]) & /@ fields],
    "Representations" -> <|
      "Fundamental" -> "AntiFundamental",
      "AntiFundamental" -> "Fundamental",
      "Adjoint" -> "Adjoint",
      "DiracSpinor" -> "ConjugateDiracSpinor",
      "ConjugateDiracSpinor" -> "DiracSpinor",
      "Vector" -> "Vector",
      "GrassmannScalar" -> "ConjugateGrassmannScalar",
      "ConjugateGrassmannScalar" -> "GrassmannScalar"
    |>,
    "MomentumMap" -> <|"MomentumMapping" -> "Identity"|>,
    "RayMomentumSign" -> -1,
    "PolePrescriptions" -> <|1 -> -1, -1 -> 1|>,
    "Tensors" -> Join[$tensorConjugation, <|
      "DiracSlash" -> <|"TensorID" -> "DiracSlash", "IndexPermutation" -> {2, 1}|>,
      "DiracGamma" -> <|"TensorID" -> "DiracGamma", "IndexPermutation" -> {2, 1, 3}|>,
      "ColorGenerator" -> <|"TensorID" -> "ColorGenerator", "IndexPermutation" -> {1, 3, 2}|>,
      "CollinearQuarkGluonKinematic" -> <|
        "TensorID" -> "CollinearQuarkGluonKinematic", "IndexPermutation" -> {2, 1, 3}|>,
      "OrderedFundamentalGenerators" -> <|
        "TensorID" -> "OrderedFundamentalGenerators",
        "IndexPermutation" -> {2, 1}, "ReverseListArguments" -> {1}|>,
      "WilsonDirectionVector" -> "WilsonDirectionVector",
      "EikonalLinearDenominator" -> "EikonalLinearDenominator"
    |>]
  |>|>;

(* Every model is built from gauge modes with sector-local fields. In SCET I
   these are the fields after the BPS redefinition: ultrasoft interactions
   with the current are declared through its Wilson lines, using
   SemiInfiniteWilsonEmissionRule. QCD is the single unexpanded mode.
   Shared rules contain no model-ID, process or loop-order dispatch. *)
ClearAll[gaugeModeModel];
gaugeModeModel[id_, presentation_Association, modes_List, zeroBins_Association,
    rapidity_Association] := Module[{fields},
  fields = Flatten[gaugeModeFields /@ modes, 1];
  <|"ModelID" -> id, "Definition" -> <|
    "Presentation" -> presentation,
    "Fields" -> fields,
    "Parameters" -> Join[<|
      "StrongCoupling" -> <|"ParameterID" -> "BareStrongCoupling", "Declaration" -> <|
        "Expression" -> (StrongCoupling), "Domain" -> Reals,
        "Assumptions" -> {}, "MassDimension" -> (4 - SpacetimeDimension)/2,
        "Presentation" -> <|"TeX" -> "g_0", "Name" -> "Bare strong coupling"|>,
        "Convention" -> "BareDimensionfulCoupling"|>|>,
      "ColorCount" -> <|"ParameterID" -> "Nc", "Declaration" -> <|
        "Expression" -> (ColorCount), "Domain" -> Reals,
        "Assumptions" -> {ColorCount > 0}, "MassDimension" -> 0,
        "Presentation" -> $colorParameterPresentation[ColorCount]|>|>,
      "FundamentalCasimir" -> <|"ParameterID" -> "CF", "Declaration" -> <|
        "Expression" -> (FundamentalCasimir), "Domain" -> Reals,
        "Assumptions" -> {FundamentalCasimir > 0}, "MassDimension" -> 0,
        "Presentation" -> $colorParameterPresentation[FundamentalCasimir]|>|>,
      "FlavorCount" -> <|"ParameterID" -> "nf", "Declaration" -> <|
        "Expression" -> (FlavorCount), "Domain" -> Reals,
        "Assumptions" -> {FlavorCount > 0}, "MassDimension" -> 0,
        "Presentation" -> $flavorParameterPresentation|>|>
    |>, rapidity["Parameters"]],
    "BulkPropagatorRules" -> Flatten[gaugeModePropagatorRules /@ modes, 1],
    "BulkVertexRules" -> Flatten[gaugeModeVertexRules /@ modes, 1],
    "BulkVertexFamilies" -> Flatten[gaugeModeVertexFamilies /@ modes, 1],
    "CutRules" -> Flatten[gaugeModeCutRules[#, rapidity["CutPhaseSpaceFactors"]] & /@ modes, 1],
    "SourceEmissionRules" -> {},
    "BranchConjugation" -> gaugeBranchConjugation[fields],
    "BulkBranchOverrides" -> {},
    "AlgebraSpaces" -> $algebraSpaces,
    "OperatorIndexFlows" -> $operatorIndexFlows,
    "PowerCounting" -> gaugeModePowerCounting[modes, fields, zeroBins],
    "LightConeBasis" -> LightConeBasis,
    "RapidityRegulatorPrescriptions" -> rapidity["Prescriptions"],
    "DefaultRapidityRegulatorBinding" -> rapidity["Binding"],
    "PerturbativeOrderNames" -> {"StrongCoupling"},
    "PerturbativeOrderPerLoop" -> <|"StrongCoupling" -> 2|>
  |>|>
];

SCET1Model = gaugeModeModel[
  "SCET1",
  <|"Name" -> "SCET I", "TeX" -> "\\mathrm{SCET}_{\\mathrm{I}}",
    "Description" -> "Leading-power ultrasoft and collinear gauge theory after the BPS field redefinition; ultrasoft Wilson lines belong to the declared source operators."|>,
  $scet1Modes,
  <|"NCollinear" -> "Ultrasoft", "NBarCollinear" -> "Ultrasoft"|>,
  <|"Parameters" -> <||>, "CutPhaseSpaceFactors" -> {},
    "Prescriptions" -> {}, "Binding" -> None|>
];

SCET2Model = gaugeModeModel[
  "SCET2",
  <|"Name" -> "SCET II", "TeX" -> "\\mathrm{SCET}_{\\mathrm{II}}",
    "Description" -> "Leading-power soft and collinear gauge theory with sector-local bulk rules and the Becher-Bell analytic real-cut rapidity prescription."|>,
  $scet2Modes,
  <|"NCollinear" -> "Soft", "NBarCollinear" -> "Soft"|>,
  <|"Parameters" -> <|
      (* Domain, assumptions and dimension come from the default binding. *)
      "RapidityScale" -> With[{binding = ObjectPart[BecherBellAnalyticBinding, 2]},
        <|"ParameterID" -> "nu", "Declaration" -> <|
          "Expression" -> (binding["Scale"]), "Domain" -> binding["ScaleDomain"],
          "Assumptions" -> binding["ScaleAssumptions"], "MassDimension" -> binding["ScaleMassDimension"],
          "Presentation" -> <|"TeX" -> "\\nu", "Name" -> "Rapidity-regulator scale"|>|>|>]
    |>,
    "CutPhaseSpaceFactors" -> {$becherBellCutPhaseSpaceFactor},
    "Prescriptions" -> {BecherBellAnalyticPrescription},
    "Binding" -> BecherBellAnalyticBinding|>
];

QCDModel = gaugeModeModel[
  "QCD",
  <|"Name" -> "QCD", "TeX" -> "\\mathrm{QCD}",
    "Description" -> "Massless QCD in Feynman gauge with a single unexpanded mode and no rapidity regulator."|>,
  $qcdModes,
  <||>,
  <|"Parameters" -> <||>, "CutPhaseSpaceFactors" -> {},
    "Prescriptions" -> {}, "Binding" -> None|>
];
