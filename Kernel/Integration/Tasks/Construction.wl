(* Materialize a complete, still-unevaluated integral task from the current
   phase-space representation and the compiled calculation request. *)

ClearAll[
  integralTaskCalculationFailure,
  integralTaskRequestContract,
  integralTaskParameterizedCoordinates,
  integralTaskVariableRecords,
  integralTaskParameterRecord,
  integralTaskParameterData,
  integralTaskBuildData,
  integralTaskFromContract,
  BuildIntegralTaskIR
];

integralTaskCalculationFailure[tag_, data_Association] := Failure[tag, data];

(* The request contract is the request part of the resolved specification,
   exactly as the source producer uses it. *)
integralTaskRequestContract[problemData_Association] := KeyTake[
  problemData["CalculationSpecification"][[2]],
  resolveCalculationRequiredRequestKeys[]
];

integralTaskParameterizedCoordinates[data_Association] := DeleteDuplicates@Cases[
  data["OnShellParameterization"],
  parameterization_Association :> DeleteMissing[{
    Lookup[parameterization, "PlusVariable", Missing["NotSpecified"]],
    Lookup[parameterization, "TransverseVariable", Missing["NotSpecified"]]
  }],
  Infinity
] // Flatten;

integralTaskVariableRecords[data_Association] := Module[
  {parameterizedCoordinates, cutMomenta, outerMomenta, baseRecords, phaseRecords},
  parameterizedCoordinates = integralTaskParameterizedCoordinates[data];
  cutMomenta = Cases[
    data["CutMomentumBasis"],
    MomentumBasisElement[_, momentum_] :> momentum,
    {1}
  ];
  outerMomenta = Lookup[data, "OuterMomenta", {}];
  (* Outer momenta (R1) are integrated outside the covariant family. *)
  baseRecords = Function[variable, <|
      "Variable" -> variable[[1]],
      "Dimension" -> variable[[2]],
      "Domain" -> variable[[3]],
      "Role" -> Which[
        MemberQ[outerMomenta, variable[[1]]], "Outer",
        MemberQ[cutMomenta, variable[[1]]], "CutIntegration",
        True, "Integration"]|>] /@
    Select[data["IntegrationVariables"], ! MemberQ[parameterizedCoordinates, #[[1]]] &];
  phaseRecords = Join[
      KeyTake[#, {"Variable", "Dimension", "Domain", "Role"}],
      KeyTake[#, {"SourceMomentum"}]] & /@ data["PhaseSpaceVariables"];
  Join[baseRecords, phaseRecords]
];

integralTaskParameterRecord[parameter : IRScalarParameter[id_, data_Association]] := <|
  "Kind" -> "Scalar", "ID" -> id, "Declaration" -> parameter,
  "Domain" -> data["Domain"], "Assumptions" -> data["Assumptions"]|>;

integralTaskParameterRecord[parameter : IRExternalVector[id_, _, data_Association]] := <|
  "Kind" -> "ExternalVector", "ID" -> id, "Declaration" -> parameter,
  "Domain" -> data["Domain"], "Assumptions" -> Lookup[data, "Assumptions", {}]|>;

integralTaskParameterData[
  data_Association,
  requestContract_Association
] := Module[
  {renormalization, declarations, records},
  renormalization = requestContract["Renormalization"];
  declarations = <|
    "Request" -> requestContract["Parameters"],
    "Regulators" -> requestContract["Regulators"],
    "RenormalizationScale" -> If[
      AssociationQ[renormalization],
      renormalization["Scale"],
      None
    ],
    "Source" -> data["Parameters"]
  |>;
  records = DeleteDuplicatesBy[
    integralTaskParameterRecord /@ Cases[
      declarations,
      parameter : (_IRScalarParameter | _IRExternalVector) :> parameter,
      Infinity
    ],
    {#["Kind"], #["ID"]} &
  ];
  <|
    "Declarations" -> declarations,
    "Domains" -> (KeyTake[#, {"Kind", "ID", "Domain"}] & /@ records),
    "Assumptions" -> (
      KeyTake[#, {"Kind", "ID", "Assumptions"}] & /@ records
    )
  |>
];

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
      "OnShellParameterization" -> data["OnShellParameterization"],
      "Dimension" -> data["Dimension"]
    |>,
    "Parameters" -> integralTaskParameterData[data, requestContract],
    "Cut" -> <|
      "Particles" -> data["CutParticles"],
      "MeasureData" -> data["CutMeasureData"],
      "ConstraintReduction" -> data["ConstraintReduction"],
      "Transfers" -> Lookup[data, "TransferMomenta", {}],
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
      "Binding" -> Lookup[
        provenance,
        "RapidityRegulatorBinding",
        None
      ],
      "Prescription" -> Lookup[
        provenance,
        "RapidityRegulatorPrescription",
        None
      ]
    |>,
    "Transforms" -> <|
      "SourceMomentumRouting" -> data["SourceMomentumMap"],
      "MeasurementFactors" -> data["MeasurementFactors"]
    |>,
    "CalculationTarget" -> <|
      "Stage" -> requestContract["TargetStage"],
      "RegulatorExpansion" -> requestContract["RegulatorExpansion"],
      "AnalyticTarget" -> requestContract["AnalyticTarget"],
      "Renormalization" -> requestContract["Renormalization"]
    |>,
    "ContributionIdentity" -> <|
      "CutGraphSignature" -> Hash[provenance["CutGraphID"], "SHA256"],
      "ContributionMetadata" -> data["ContributionMetadata"]
    |>,
    "RegionExpansion" -> Lookup[data, "RegionExpansion", None]
  |>
];

integralTaskFromContract[
  OnShellPhaseSpaceIR[onShellID_, data_Association],
  problemID_, requestContract_Association
] := IntegralTaskIR[
  {"IntegralTask", Hash[{problemID,onShellID}, "SHA256"]},
  integralTaskBuildData[data, requestContract]
];

BuildIntegralTaskIR[
  source : OnShellPhaseSpaceIR[_,_Association],
  CompiledMatrixElementProblem[problemID_, problemData_Association]
] := integralTaskFromContract[source, problemID, integralTaskRequestContract[problemData]];

(* R1 separation yields one covariant task per outer structure; outer and
   transfer momenta stay covariant, remaining cut momenta are family lines. *)
BuildIntegralTaskIR[
  source : CutPhaseSpaceIntegrandIR[_, _Association],
  CompiledMatrixElementProblem[problemID_, problemData_Association]
] := Module[{contract, onShell},
  contract = integralTaskRequestContract[problemData];
  onShell = calculationSeparateCutPhaseSpace[source];
  If[FailureQ[onShell], Return[onShell]];
  integralTaskFromContract[#, problemID, contract] & /@ onShell
];

BuildIntegralTaskIR[source_, problem_] := integralTaskCalculationFailure[
  "InvalidIntegralTaskBuildInput",
  <|
    "Source" -> HoldForm[source],
    "Problem" -> HoldForm[problem]
  |>
];
