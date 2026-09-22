(* Materialized cut phase-space integrand. This is a distinct stage from
   BareIntegrandIR: all cut-local rapidity placeholders have been resolved,
   including the explicit no-binding case. The object retains only data used
   by phase-space reduction and subsequent OnShell construction. *)

ClearAll[
  cutPhaseSpaceIntegrandInheritedKeys,
  cutPhaseSpaceIntegrandRequiredKeys,
  cutPhaseSpaceIntegrandOptionalKeys,
  cutPhaseSpaceIntegrandFailure,
  ValidateCutPhaseSpaceIntegrandIR
];

cutPhaseSpaceIntegrandInheritedKeys = {
  "Expression",
  "IntegrationDomainExpression",
  "IntegrationMomenta",
  "Dimension",
  "CutMeasureData",
  "CutParticles",
  "CutMomentumBasis",
  "TLoopMomentumBasis",
  "AntiTLoopMomentumBasis",
  "Parameters",
  "KinematicRules",
  "LightConeBasis",
  "PerturbativeOrder",
  "ContributionMetadata",
  "MeasurementExpression",
  "EdgeMomentumMap",
  "SourceMomentumMap",
  "OpenIndices",
  "OpenDiracProjection",
  "ProblemID",
  "CutGraphID",
  "RealizationKey"
};

cutPhaseSpaceIntegrandRequiredKeys = Join[
  cutPhaseSpaceIntegrandInheritedKeys,
  {
    "RapidityFactors",
    "RapidityRegulatorBinding",
    "RapidityRegulatorPrescription"
  }
];

cutPhaseSpaceIntegrandOptionalKeys = {"OpenIndexPairs"};

cutPhaseSpaceIntegrandFailure[tag_, data_Association : <||>] :=
  Failure[tag, data];

ValidateCutPhaseSpaceIntegrandIR[
  object : CutPhaseSpaceIntegrandIR[_, data_Association]
] := Module[
  {
    missing,
    unknown,
    factors,
    declarations,
    binding,
    prescription,
    prescriptionID
  },
  missing = Complement[cutPhaseSpaceIntegrandRequiredKeys, Keys[data]];
  unknown = Complement[
    Keys[data],
    Join[cutPhaseSpaceIntegrandRequiredKeys, cutPhaseSpaceIntegrandOptionalKeys]
  ];
  If[missing =!= {} || unknown =!= {},
    Return[cutPhaseSpaceIntegrandFailure[
      "InvalidCutPhaseSpaceIntegrandFields",
      <|"MissingKeys" -> missing, "UnknownKeys" -> unknown|>
    ]]
  ];

  factors = data["RapidityFactors"];
  If[
    ! ListQ[factors] ||
      ! FreeQ[factors, _Failure | _Missing | $Failed | $Aborted |
        Indeterminate | _DirectedInfinity | _IRCutPhaseSpaceFactor],
    Return[cutPhaseSpaceIntegrandFailure[
      "InvalidMaterializedRapidityFactors",
      <|"RapidityFactors" -> factors|>
    ]]
  ];

  declarations = CutMeasurePhaseSpaceFactors[data["CutMeasureData"]];
  If[
    FailureQ[declarations] ||
      declarations =!= {} ||
      ! FreeQ[data, _IRCutPhaseSpaceFactor],
    Return[cutPhaseSpaceIntegrandFailure[
      "UnmaterializedCutPhaseSpaceRegulator",
      <|"CutMeasurePhaseSpaceFactors" -> declarations|>
    ]]
  ];

  binding = data["RapidityRegulatorBinding"];
  prescription = data["RapidityRegulatorPrescription"];
  Which[
    binding === None,
      If[prescription =!= None || factors =!= {},
        Return[cutPhaseSpaceIntegrandFailure[
          "NoBindingMaterializationMismatch",
          <|"Prescription" -> prescription, "RapidityFactors" -> factors|>
        ]]
      ],
    MatchQ[binding, RapidityRegulatorBinding[_, _Association]],
      prescriptionID = Lookup[
        binding[[2]],
        "PrescriptionID",
        Missing["NotSpecified"]
      ];
      If[
        MissingQ[prescriptionID] ||
          ! MatchQ[
            prescription,
            RapidityRegulatorPrescription[prescriptionID, _Association]
          ],
        Return[cutPhaseSpaceIntegrandFailure[
          "MaterializedRapidityBindingMismatch",
          <|"Binding" -> binding, "Prescription" -> prescription|>
        ]]
      ],
    True,
      Return[cutPhaseSpaceIntegrandFailure[
        "InvalidMaterializedRapidityBinding",
        <|"Binding" -> binding|>
      ]]
  ];

  object
];

ValidateCutPhaseSpaceIntegrandIR[_] :=
  cutPhaseSpaceIntegrandFailure["InvalidCutPhaseSpaceIntegrandIR"];
