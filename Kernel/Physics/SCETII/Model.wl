$scetIIFieldConjugation = Association[(#[[1]]->#[[2,"ConjugateField"]])&/@$scetIIFields];

$scetIITensorConjugation = AssociationMap[Identity,{
  "MetricTensor", "ColorFundamentalDelta", "ColorAdjointDelta",
  "ColorStructureConstant", "MomentumVector", "PerpendicularDiracSlash",
  "PerpendicularDiracGamma", "DiracSlashAlgebraElement", "DiracGammaAlgebraElement"
}];

$scetIIBranchConjugation = BranchConjugationMap[
  "SCETIIBulkTToAntiT",
  <|
    "Scalars" -> <|
      (* Algebra reduction may introduce these real representation/dimension
         invariants after branch materialization. Declaring them here keeps
         conjugation involutive on both rule-level and reduced expressions. *)
      SCETIIDimension -> SCETIIDimension,
      SCETIINc -> SCETIINc,
      SCETIICF -> SCETIICF,
      SCETIIStrongCoupling -> SCETIIStrongCoupling,
      SCETIIQuarkElectricCharge -> SCETIIQuarkElectricCharge,
      SCETIIQuarkFlavorCharge -> SCETIIQuarkFlavorCharge,
      SCETIIRapidityScale -> SCETIIRapidityScale,
      SCETIIAnalyticExponent -> SCETIIAnalyticExponent
    |>,
    "AlgebraSpaces" -> AssociationMap[Identity,$scetIIAlgebraSpaces],
    "IndexSpaces" -> AssociationMap[Identity,$scetIIAlgebraSpaces],
    "Variances" -> <|"Up" -> "Down", "Down" -> "Up"|>,
    (* A branch adjoint reverses physical incoming/outgoing rays and the
       labelled ends of each two-point kernel. The compiler uses this complete
       model map; it does not infer missing endpoint images. *)
    "Orientations" -> <|"Incoming" -> "Outgoing", "Outgoing" -> "Incoming",
      "Source" -> "Target", "Target" -> "Source"|>,
    "Fields" -> $scetIIFieldConjugation,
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
    "MomentumMap" -> IRMomentumMap["Identity"],
    "RayMomentumSign" -> -1,
    "PolePrescriptions" -> <|1 -> -1, -1 -> 1|>,
    "Tensors" -> Join[$scetIITensorConjugation, <|
      "DiracSlash" -> <|"TensorID" -> "DiracSlash", "IndexPermutation" -> {2, 1}|>,
      "DiracGamma" -> <|"TensorID" -> "DiracGamma", "IndexPermutation" -> {2, 1, 3}|>,
      "ColorGenerator" -> <|"TensorID" -> "ColorGenerator", "IndexPermutation" -> {1, 3, 2}|>,
      "SCETCollinearQuarkGluonKinematic" -> <|
        "TensorID" -> "SCETCollinearQuarkGluonKinematic", "IndexPermutation" -> {2, 1, 3}|>,
      "OrderedFundamentalGenerators" -> <|
        "TensorID" -> "OrderedFundamentalGenerators",
        "IndexPermutation" -> {2, 1}, "ReverseListArguments" -> {1}|>,
      "WilsonDirectionVector" -> "WilsonDirectionVector",
      "EikonalLinearDenominator" -> "EikonalLinearDenominator"
    |>]
  |>
];

SCETIIReferenceModel = EFTModel[
  "SCETIIReference",
  <|
    "Presentation" -> <|"Name" -> "SCET II", "TeX" -> "\\mathrm{SCET}_{\\mathrm{II}}",
      "Description" -> "Soft-collinear effective theory with soft and collinear modes."|>,
    "Fields" -> $scetIIFields,
    "Parameters" -> <|
      "StrongCoupling" -> IRScalarParameter["SCETII.BareStrongCoupling", <|
        "Expression" -> IRScalar[SCETIIStrongCoupling], "Domain" -> Reals,
        "Assumptions" -> {}, "MassDimension" -> (4 - SCETIIDimension)/2,
        "Presentation" -> <|"TeX" -> "g_0", "Name" -> "Bare strong coupling"|>,
        "Convention" -> "BareDimensionfulCoupling"|>],
      "ColorCount" -> IRScalarParameter["SCETII.Nc", <|
        "Expression" -> IRScalar[SCETIINc], "Domain" -> Reals,
        "Assumptions" -> {SCETIINc > 0}, "MassDimension" -> 0,
        "Presentation" -> $scetIIColorParameterPresentation[SCETIINc]|>],
      "FundamentalCasimir" -> IRScalarParameter["SCETII.CF", <|
        "Expression" -> IRScalar[SCETIICF], "Domain" -> Reals,
        "Assumptions" -> {SCETIICF > 0}, "MassDimension" -> 0,
        "Presentation" -> $scetIIColorParameterPresentation[SCETIICF]|>],
      (* Domain, assumptions and dimension are those of the default binding. *)
      "RapidityScale" -> With[{binding = SCETIIBecherBellAnalyticBinding[[2]]},
        IRScalarParameter["SCETII.nu", <|
          "Expression" -> IRScalar[binding["Scale"]], "Domain" -> binding["ScaleDomain"],
          "Assumptions" -> binding["ScaleAssumptions"], "MassDimension" -> binding["ScaleMassDimension"],
          "Presentation" -> <|"TeX" -> "\\nu", "Name" -> "Rapidity-regulator scale"|>|>]]
    |>,
    "BulkPropagatorRules" -> $scetIIBulkPropagatorRules,
    "BulkVertexRules" -> $scetIIBulkVertexRules,
    "BulkVertexFamilies" -> $scetIIBulkVertexFamilies,
    "CutRules" -> $scetIICutRules,
    "SourceEmissionRules" -> {},
    "BranchConjugation" -> $scetIIBranchConjugation,
    "BulkBranchOverrides" -> {},
    "AlgebraSpaces" -> $scetIIAlgebraSpaces,
    "OperatorIndexFlows" -> $scetIIOperatorIndexFlows,
    "PowerCounting" -> SCETIIPowerCounting,
    "LightConeBasis" -> SCETIILightConeBasis,
    "RapidityRegulatorPrescriptions" -> {
      SCETIIBecherBellAnalyticPrescription
    },
    "DefaultRapidityRegulatorBinding" ->
      SCETIIBecherBellAnalyticBinding,
    "PerturbativeOrderNames" -> {"StrongCoupling"},
    "PerturbativeOrderPerLoop" -> <|"StrongCoupling" -> 2|>
  |>
];
