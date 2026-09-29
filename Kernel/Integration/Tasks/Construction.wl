(* Materialize a complete, still-unevaluated integral task from the current
   phase-space representation and the compiled calculation request. *)

ClearAll[
  integralTaskVariableRecords,
  integralTaskParameterData,
  integralTaskBuildData,
  integralTaskFromContract
];

integralTaskVariableRecords[data_Association] := Module[
  {cutMomenta, outerMomenta},
  cutMomenta = Cases[
    data["CutMomentumBasis"],
    MomentumBasisElement[_, momentum_] :> momentum,
    {1}
  ];
  outerMomenta = data["OuterMomenta"];
  (* Outer momenta (R1) are integrated outside the covariant family. *)
  Function[variable, <|
      "Variable" -> variable[[1]],
      "Dimension" -> variable[[2]],
      "Domain" -> variable[[3]],
      "Role" -> Which[
        MemberQ[outerMomenta, variable[[1]]], "Outer",
        MemberQ[cutMomenta, variable[[1]]], "CutIntegration",
        True, "Integration"]|>] /@
    data["IntegrationVariables"]
];

integralTaskParameterData[
  data_Association,
  requestContract_Association
] := <|
    "Request" -> requestContract["Parameters"],
    "Regulators" -> requestContract["Regulators"],
    "Source" -> data["Parameters"]
  |>;

integralTaskBuildData[
  data_Association,
  requestContract_Association
] := Module[
  {provenance},
  provenance = data["Provenance"];
  <|
    "Expression" -> data["Expression"],
    "Integration" -> <|
      "Variables" -> integralTaskVariableRecords[data],
      "Measure" -> data["Measure"],
      "SupportFactors" -> data["SupportFactors"],
      "DeclaredSubintegrals" -> DeleteDuplicates@Cases[
        data["Expression"], integral_IRDeclaredIntegral :> integral, Infinity],
      "Dimension" -> data["Dimension"]
    |>,
    "Parameters" -> integralTaskParameterData[data, requestContract],
    "Cut" -> <|
      "Particles" -> data["CutParticles"],
      "MeasureData" -> data["CutMeasureData"],
      "ConstraintReduction" -> data["ConstraintReduction"],
      "MomentumBases" -> <|
        "Cut" -> data["CutMomentumBasis"],
        "T" -> data["TLoopMomentumBasis"],
        "AntiT" -> data["AntiTLoopMomentumBasis"]
      |>
    |>,
    "Poles" -> data["PolePrescriptions"],
    "Regulators" -> <|
      "Factors" -> data["RapidityFactors"],
      "Expansion" -> requestContract["RegulatorExpansion"],
      "Binding" -> provenance["RapidityRegulatorBinding"],
      "Prescription" -> provenance["RapidityRegulatorPrescription"]
    |>,
    "Transforms" -> <|
      "SourceMomentumRouting" -> data["SourceMomentumMap"],
      "MeasurementFactors" -> data["MeasurementFactors"]
    |>,
    "ContributionIdentity" -> <|
      "CutGraphSignature" -> Hash[provenance["CutGraphID"], "SHA256"],
      "ContributionMetadata" -> data["ContributionMetadata"]
    |>
  |>
];

integralTaskFromContract[
  OnShellPhaseSpaceIR[onShellID_, data_Association],
  problemID_, requestContract_Association
] := IntegralTaskIR[
  {"IntegralTask", Hash[{problemID,onShellID}, "SHA256"]},
  integralTaskBuildData[data, requestContract]
];
