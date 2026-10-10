$fieldConjugation = Association[(ObjectPart[#, 1]->ObjectPart[#, 2, "ConjugateField"])&/@$fields];

$tensorConjugation = AssociationMap[Identity,{
  "MetricTensor", "ColorFundamentalDelta", "ColorAdjointDelta",
  "ColorStructureConstant", "MomentumVector", "PerpendicularDiracSlash",
  "PerpendicularDiracGamma", "DiracSlashAlgebraElement", "DiracGammaAlgebraElement"
}];

$branchConjugation = <|"MapID" -> "BulkTToAntiT", "Adjoint" -> <|
    "Scalars" -> <|
      (* Algebra reduction may introduce these real representation/dimension
         invariants after branch materialization. Declaring them here keeps
         conjugation involutive on both rule-level and reduced expressions. *)
      SpacetimeDimension -> SpacetimeDimension,
      ColorCount -> ColorCount,
      FundamentalCasimir -> FundamentalCasimir,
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
    "Fields" -> $fieldConjugation,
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

ReferenceModel = <|"ModelID" -> "Reference", "Definition" -> <|
    "Presentation" -> <|"Name" -> "Soft and collinear gauge fields", "TeX" -> "\\text{Soft and collinear gauge fields}",
      "Description" -> "Gauge fields with explicitly declared momentum modes, interactions and prescriptions."|>,
    "Fields" -> $fields,
    "Parameters" -> <|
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
      (* Domain, assumptions and dimension are those of the default binding. *)
      "RapidityScale" -> With[{binding = ObjectPart[BecherBellAnalyticBinding, 2]},
        <|"ParameterID" -> "nu", "Declaration" -> <|
          "Expression" -> (binding["Scale"]), "Domain" -> binding["ScaleDomain"],
          "Assumptions" -> binding["ScaleAssumptions"], "MassDimension" -> binding["ScaleMassDimension"],
          "Presentation" -> <|"TeX" -> "\\nu", "Name" -> "Rapidity-regulator scale"|>|>|>]
    |>,
    "BulkPropagatorRules" -> $bulkPropagatorRules,
    "BulkVertexRules" -> $bulkVertexRules,
    "BulkVertexFamilies" -> $bulkVertexFamilies,
    "CutRules" -> $cutRules,
    "SourceEmissionRules" -> {},
    "BranchConjugation" -> $branchConjugation,
    "BulkBranchOverrides" -> {},
    "AlgebraSpaces" -> $algebraSpaces,
    "OperatorIndexFlows" -> $operatorIndexFlows,
    "PowerCounting" -> ModePowerCounting,
    "LightConeBasis" -> LightConeBasis,
    "RapidityRegulatorPrescriptions" -> {
      BecherBellAnalyticPrescription
    },
    "DefaultRapidityRegulatorBinding" ->
      BecherBellAnalyticBinding,
    "PerturbativeOrderNames" -> {"StrongCoupling"},
    "PerturbativeOrderPerLoop" -> <|"StrongCoupling" -> 2|>
  |>|>;
