(* Auditable transformation and backend-qualification IR.  Qualified evidence
   records proof obligations explicitly; planned/unsupported transformations
   remain Unqualified rather than pretending a transformed expression exists. *)

ClearAll[
  transformEvidenceFailure,
  transformEvidenceExplicitQ,
  transformEvidenceRequiredKeys,
  transformEvidenceStatusQ,
  transformEvidenceDomainQ,
  transformEvidenceOrientationQ,
  transformEvidenceBoundaryQ,
  transformEvidenceValidation,
  ValidateTransformEvidenceIR,
  coefficientDomainCategoryQ,
  ValidateCoefficientDomainIR,
  backendQualificationStatusQ,
  ValidateBackendInputQualificationIR
];

transformEvidenceFailure[tag_, data_Association] := Failure[tag, data];

transformEvidenceExplicitQ[value_] := FreeQ[
  HoldComplete[value],
  _Missing | _Failure | $Failed | Indeterminate | _DirectedInfinity
];

transformEvidenceRequiredKeys[] := {
  "Kind",
  "Status",
  "SourceRepresentation",
  "TargetRepresentation",
  "Substitution",
  "Jacobian",
  "Domain",
  "Orientation",
  "BranchConditions",
  "BoundaryTerms",
  "Provenance",
  "Diagnostics"
};

transformEvidenceStatusQ[value_] := MemberQ[
  {"Qualified", "Unqualified"},
  value
];

transformEvidenceDomainQ[data_Association] :=
  And @@ (KeyExistsQ[data, #] & /@ {"Status", "Source", "Target"}) &&
    MemberQ[
      {"Preserved", "MappedWithSupport", "NotApplicable", "Unproven"},
      data["Status"]
    ];

transformEvidenceDomainQ[_] := False;

transformEvidenceOrientationQ[data_Association] :=
  And @@ (KeyExistsQ[data, #] & /@ {"Status", "Factor"}) &&
    MemberQ[
      {
        "Preserved",
        "Reversed",
        "AccountedForByAbsoluteJacobian",
        "NotApplicable",
        "Unproven"
      },
      data["Status"]
    ];

transformEvidenceOrientationQ[_] := False;

transformEvidenceBoundaryQ[data_Association] :=
  KeyExistsQ[data, "Status"] && MemberQ[
    {"Absent", "AccountedFor", "NotApplicable", "Unproven"},
    data["Status"]
  ];

transformEvidenceBoundaryQ[_] := False;

transformEvidenceValidation[id_, data_Association] := Module[
  {missing, unknown, status},
  missing = Select[
    transformEvidenceRequiredKeys[],
    ! KeyExistsQ[data, #] &
  ];
  If[missing =!= {},
    Return[transformEvidenceFailure[
      "IncompleteTransformEvidence",
      <|"ID" -> id, "MissingKeys" -> missing|>
    ]]
  ];
  unknown = Complement[Keys[data], transformEvidenceRequiredKeys[]];
  If[unknown =!= {},
    Return[transformEvidenceFailure[
      "UnknownTransformEvidenceFields",
      <|"ID" -> id, "Fields" -> unknown|>
    ]]
  ];
  status = data["Status"];
  If[! transformEvidenceStatusQ[status],
    Return[transformEvidenceFailure[
      "InvalidTransformEvidenceStatus",
      <|"ID" -> id, "Status" -> status|>
    ]]
  ];
  If[
    ! StringQ[data["Kind"]] || StringLength[StringTrim[data["Kind"]]] == 0 ||
      ! transformEvidenceDomainQ[data["Domain"]] ||
      ! transformEvidenceOrientationQ[data["Orientation"]] ||
      ! ListQ[data["BranchConditions"]] ||
      ! transformEvidenceBoundaryQ[data["BoundaryTerms"]] ||
      ! AssociationQ[data["Provenance"]] ||
      ! ListQ[data["Diagnostics"]],
    Return[transformEvidenceFailure[
      "InvalidTransformEvidenceData",
      <|"ID" -> id, "Data" -> data|>
    ]]
  ];
  If[status === "Qualified",
    If[
      ! transformEvidenceExplicitQ[data["SourceRepresentation"]] ||
        ! transformEvidenceExplicitQ[data["TargetRepresentation"]] ||
        ! transformEvidenceExplicitQ[data["Substitution"]] ||
        ! transformEvidenceExplicitQ[data["Jacobian"]] ||
        data["Domain"]["Status"] === "Unproven" ||
        data["Orientation"]["Status"] === "Unproven" ||
        data["BoundaryTerms"]["Status"] === "Unproven",
      Return[transformEvidenceFailure[
        "UnprovenQualifiedTransformEvidence",
        <|"ID" -> id, "Data" -> data|>
      ]]
    ],
    If[data["Diagnostics"] === {},
      Return[transformEvidenceFailure[
        "UnqualifiedTransformDiagnosticsRequired",
        <|"ID" -> id|>
      ]]
    ]
  ];
  True
];

ValidateTransformEvidenceIR[
  evidence : TransformEvidenceIR[id_, data_Association]
] := Module[{validation},
  validation = transformEvidenceValidation[id, data];
  If[FailureQ[validation], validation, evidence]
];

ValidateTransformEvidenceIR[evidence_] := transformEvidenceFailure[
  "InvalidTransformEvidenceIR",
  <|"Evidence" -> HoldForm[evidence]|>
];

coefficientDomainCategoryQ[value_] := MemberQ[
  {
    "RationalFunction",
    "AlgebraicExtension",
    "GeneralPowerExponential",
    "SpecialFunction",
    "Distributional",
    "UnsupportedStructure",
    "Inexact"
  },
  value
];

ValidateCoefficientDomainIR[
  object : CoefficientDomainIR[category_, data_Association]
] := Module[{required, missing},
  required = {
    "Expression",
    "Variables",
    "Parameters",
    "Exact",
    "Features",
    "UndeclaredSymbols"
  };
  missing = Select[required, ! KeyExistsQ[data, #] &];
  If[
    ! coefficientDomainCategoryQ[category] || missing =!= {} ||
      ! ListQ[data["Variables"]] || ! ListQ[data["Parameters"]] ||
      ! BooleanQ[data["Exact"]] || ! ListQ[data["Features"]] ||
      ! ListQ[data["UndeclaredSymbols"]],
    transformEvidenceFailure[
      "InvalidCoefficientDomainIR",
      <|"Category" -> category, "MissingKeys" -> missing|>
    ],
    object
  ]
];

ValidateCoefficientDomainIR[object_] := transformEvidenceFailure[
  "InvalidCoefficientDomainIR",
  <|"Object" -> HoldForm[object]|>
];

backendQualificationStatusQ[value_] := MemberQ[
  {"Eligible", "Ineligible"},
  value
];

ValidateBackendInputQualificationIR[
  object : BackendInputQualificationIR[backend_, data_Association]
] := Module[{required, missing},
  required = {
    "Status",
    "CoefficientDomain",
    "Denominator",
    "SpecialKinematicDegeneracyRisk",
    "Requirements",
    "Reasons"
  };
  missing = Select[required, ! KeyExistsQ[data, #] &];
  If[
    ! StringQ[backend] || ! backendQualificationStatusQ[data["Status"]] ||
      missing =!= {} || ! BooleanQ[data["SpecialKinematicDegeneracyRisk"]] ||
      ! AssociationQ[data["Requirements"]] || ! ListQ[data["Reasons"]] ||
      FailureQ[ValidateCoefficientDomainIR[data["CoefficientDomain"]]],
    transformEvidenceFailure[
      "InvalidBackendInputQualificationIR",
      <|"Backend" -> backend, "MissingKeys" -> missing|>
    ],
    object
  ]
];

ValidateBackendInputQualificationIR[object_] := transformEvidenceFailure[
  "InvalidBackendInputQualificationIR",
  <|"Object" -> HoldForm[object]|>
];
