(* Complete integral-task equivalence.  Candidate matching is only a cheap
   structural prefilter.  A successful proof must preserve the full current
   mathematical task semantics.  Unsupported transformations remain
   Undetermined rather than being reported as different. *)

ClearAll[
  integralEquivalenceFailure,
  integralEquivalenceResult,
  integralEquivalenceCanonicalString,
  integralEquivalenceTaskData,
  integralEquivalenceVariableRecords,
  integralEquivalenceVariableValues,
  integralEquivalenceNormalizeDeclaredIntegral,
  integralEquivalenceNormalizeDeclaredIntegrals,
  integralEquivalenceTaskCanonicalRules,
  integralEquivalenceCandidateDenominators,
  integralEquivalenceCandidateSignature,
  integralEquivalenceParameterSortKey,
  integralEquivalenceNormalizeAssumptionPayload,
  integralEquivalenceNormalizeParameterData,
  integralEquivalenceAssumptions,
  integralEquivalenceVariableMapping,
  integralEquivalenceApplyRules,
  integralEquivalenceExpressionComparison,
  integralEquivalenceExpressionListComparison,
  integralEquivalenceCutParticleView,
  integralEquivalenceCutMeasureGroups,
  integralEquivalenceMomentumBasisView,
  integralEquivalenceCutComparison,
  integralEquivalencePoleView,
  integralEquivalenceRegulatorComparison,
  integralEquivalenceSourceRoutingView,
  integralEquivalenceTransformComparison,
  integralEquivalenceDeclaredSubintegralView,
  integralEquivalenceCheckResult,
  integralEquivalenceCompleteProof,
  CompareIntegralTasks
];

integralEquivalenceFailure[tag_, data_Association] := Failure[tag, data];

integralEquivalenceResult[status_String, data_Association] :=
  IntegralEquivalenceResult[status, data];

integralEquivalenceCanonicalString[value_] :=
  ToString[FullForm[Unevaluated[value]], InputForm];

integralEquivalenceTaskData[
  IntegralTaskIR[_, data_Association]
] := data;

integralEquivalenceVariableRecords[data_Association] := Lookup[
  Lookup[data, "Integration", <||>],
  "Variables",
  {}
];

integralEquivalenceVariableValues[data_Association] := Lookup[
  integralEquivalenceVariableRecords[data],
  "Variable",
  {}
];

integralEquivalenceNormalizeDeclaredIntegral[
  integral : IRDeclaredIntegral[
    variables_List,
    domains_List,
    integrand_,
    properties_Association
  ]
] := Module[{validated, canonicalVariables, rules},
  validated = ValidateIRDeclaredIntegral[integral];
  If[FailureQ[validated], Return[validated]];
  canonicalVariables = Table[
    integralEquivalenceDeclaredDummy[index],
    {index, Length[variables]}
  ];
  rules = Thread[variables -> canonicalVariables];
  IRDeclaredIntegral[
    canonicalVariables,
    domains /. rules,
    integrand /. rules,
    properties /. rules
  ]
];

integralEquivalenceNormalizeDeclaredIntegral[integral_] :=
  integralEquivalenceFailure[
    "InvalidIntegralEquivalenceDeclaredIntegral",
    <|"Integral" -> HoldForm[integral]|>
  ];

integralEquivalenceNormalizeDeclaredIntegrals[expression_] := Module[
  {normalized},
  normalized = expression /. integral : IRDeclaredIntegral[
      _List,
      _List,
      _,
      _Association
    ] :> integralEquivalenceNormalizeDeclaredIntegral[integral];
  If[! FreeQ[normalized, _Failure],
    Return[integralEquivalenceFailure[
      "IntegralEquivalenceDeclaredIntegralNormalizationFailed",
      <|"Expression" -> HoldForm[expression], "Result" -> normalized|>
    ]]
  ];
  normalized
];

integralEquivalenceTaskCanonicalRules[data_Association] := Module[
  {variables},
  variables = integralEquivalenceVariableValues[data];
  Thread[
    variables -> Table[
      integralEquivalenceTaskDummy[index],
      {index, Length[variables]}
    ]
  ]
];

integralEquivalenceCandidateDenominators[data_Association] := Module[
  {expression, normalized, rules, denominators},
  expression = data["Expression"];
  normalized = integralEquivalenceNormalizeDeclaredIntegrals[expression];
  If[FailureQ[normalized], Return[normalized]];
  rules = integralEquivalenceTaskCanonicalRules[data];
  normalized = normalized /. rules;
  denominators = Join[
    Cases[
      normalized,
      IRPropagatorDenominator[momentum_, mass_, _, _] :>
        integralEquivalenceQuadraticDenominator[momentum, mass],
      Infinity
    ],
    Cases[
      normalized,
      IRScalarPropagatorDenominator[denominator_, _, _] :>
        integralEquivalenceScalarDenominator[denominator],
      Infinity
    ],
    Cases[
      normalized,
      tensor : IRTensor[
        "EikonalLinearDenominator" | "EikonalScalarDenominator",
        _,
        _,
        _Association
      ] :> (
        tensor /. _IRPolePrescription -> integralEquivalencePolePlaceholder
      ),
      Infinity
    ]
  ];
  SortBy[DeleteDuplicates[denominators], integralEquivalenceCanonicalString]
];

integralEquivalenceCandidateSignature[data_Association] := Module[
  {denominators, cut, declaredSubintegrals},
  denominators = integralEquivalenceCandidateDenominators[data];
  If[FailureQ[denominators], Return[denominators]];
  cut = data["Cut"];
  declaredSubintegrals = data["Integration"]["DeclaredSubintegrals"];
  <|
    "VariableCount" -> Length[integralEquivalenceVariableValues[data]],
    "CutParticleCount" -> Length[cut["Particles"]],
    "DeclaredSubintegralCount" -> Length[declaredSubintegrals],
    "DenominatorFamily" -> denominators
  |>
];

integralEquivalenceParameterSortKey[record_Association] := {
  Lookup[record, "Kind", ""],
  ToString[Lookup[record, "ID", ""], InputForm]
};

integralEquivalenceNormalizeAssumptionPayload[value_List] :=
  SortBy[value, integralEquivalenceCanonicalString];

integralEquivalenceNormalizeAssumptionPayload[value_] := value;

integralEquivalenceNormalizeParameterData[data_Association] := Module[
  {domains, assumptions, declarations},
  domains = SortBy[
    Lookup[data, "Domains", {}],
    integralEquivalenceParameterSortKey
  ];
  assumptions = SortBy[
    Map[
      Function[record,
        If[
          AssociationQ[record] && KeyExistsQ[record, "Assumptions"],
          Join[
            KeyDrop[record, "Assumptions"],
            <|
              "Assumptions" ->
                integralEquivalenceNormalizeAssumptionPayload[
                  record["Assumptions"]
                ]
            |>
          ],
          record
        ]
      ],
      Lookup[data, "Assumptions", {}]
    ],
    integralEquivalenceParameterSortKey
  ];
  declarations = Lookup[data, "Declarations", <||>];
  If[AssociationQ[declarations], declarations = KeySort[declarations]];
  <|
    "Declarations" -> declarations,
    "Domains" -> domains,
    "Assumptions" -> assumptions
  |>
];

integralEquivalenceAssumptions[data_Association] := Module[
  {records, payloads, flattened},
  records = Lookup[Lookup[data, "Parameters", <||>], "Assumptions", {}];
  payloads = Lookup[records, "Assumptions", {}];
  flattened = Flatten[
    Map[
      Function[value,
        Which[
          value === True, {},
          ListQ[value], value,
          True, {value}
        ]
      ],
      payloads
    ],
    1
  ];
  If[flattened === {}, True, And @@ flattened]
];

integralEquivalenceVariableMapping[
  leftData_Association,
  rightData_Association
] := Module[
  {
    leftRecords,
    rightRecords,
    leftVariables,
    rightVariables,
    leftMetadata,
    rightMetadata,
    collisions,
    rules,
    kind
  },
  leftRecords = integralEquivalenceVariableRecords[leftData];
  rightRecords = integralEquivalenceVariableRecords[rightData];
  If[Length[leftRecords] =!= Length[rightRecords],
    Return[<|
      "Status" -> "Undetermined",
      "Reason" -> "IntegrationVariableCountMismatch"
    |>]
  ];
  leftMetadata = KeyTake[#, {"Dimension", "Domain", "Role"}] & /@ leftRecords;
  rightMetadata = KeyTake[#, {"Dimension", "Domain", "Role"}] & /@ rightRecords;
  If[leftMetadata =!= rightMetadata,
    Return[<|
      "Status" -> "Different",
      "Witness" -> <|
        "Field" -> "Integration.Variables",
        "LeftMetadata" -> leftMetadata,
        "RightMetadata" -> rightMetadata
      |>
    |>]
  ];
  leftVariables = Lookup[leftRecords, "Variable", {}];
  rightVariables = Lookup[rightRecords, "Variable", {}];
  If[leftVariables === rightVariables,
    Return[<|
      "Status" -> "Ready",
      "Kind" -> "ExactCurrentRepresentation",
      "Rules" -> {},
      "Jacobian" -> IRScalar[1],
      "DomainPreserved" -> True,
      "DimensionPreserved" -> True,
      "OrientationPreserved" -> True
    |>]
  ];
  collisions = Select[
    Intersection[leftVariables, rightVariables],
    Function[variable,
      ! AnyTrue[
        Transpose[{leftVariables, rightVariables}],
        SameQ[#[[1]], variable] && SameQ[#[[2]], variable] &
      ]
    ]
  ];
  If[collisions =!= {},
    Return[<|
      "Status" -> "Undetermined",
      "Reason" -> "VariablePermutationOrCaptureRequiresTransformProof",
      "Collisions" -> collisions
    |>]
  ];
  rules = Thread[leftVariables -> rightVariables];
  kind = "DummyVariableRenaming";
  <|
    "Status" -> "Ready",
    "Kind" -> kind,
    "Rules" -> rules,
    "Jacobian" -> IRScalar[1],
    "DomainPreserved" -> True,
    "DimensionPreserved" -> True,
    "OrientationPreserved" -> True
  |>
];

integralEquivalenceApplyRules[value_, rules_List] := value /. rules;

integralEquivalenceExpressionComparison[
  left_,
  right_,
  assumptions_
] := Module[
  {leftNormalized, rightNormalized, leftAlgebra, rightAlgebra, equivalent},
  leftNormalized = integralEquivalenceNormalizeDeclaredIntegrals[left];
  If[FailureQ[leftNormalized],
    Return[<|"Status" -> "Failure", "Cause" -> leftNormalized|>]
  ];
  rightNormalized = integralEquivalenceNormalizeDeclaredIntegrals[right];
  If[FailureQ[rightNormalized],
    Return[<|"Status" -> "Failure", "Cause" -> rightNormalized|>]
  ];
  If[leftNormalized === rightNormalized,
    Return[<|"Status" -> "Equal", "Method" -> "SameQ"|>]
  ];
  leftAlgebra = equivalenceNormalizeAlgebra[leftNormalized, assumptions];
  If[FailureQ[leftAlgebra],
    Return[<|"Status" -> "Failure", "Cause" -> leftAlgebra|>]
  ];
  rightAlgebra = equivalenceNormalizeAlgebra[rightNormalized, assumptions];
  If[FailureQ[rightAlgebra],
    Return[<|"Status" -> "Failure", "Cause" -> rightAlgebra|>]
  ];
  If[leftAlgebra === rightAlgebra,
    Return[<|"Status" -> "Equal", "Method" -> "NormalizedSameQ"|>]
  ];
  If[
    MatchQ[leftAlgebra, IRScalar[_]] &&
      MatchQ[rightAlgebra, IRScalar[_]] &&
      TrueQ[FullSimplify[leftAlgebra[[1]] != rightAlgebra[[1]], assumptions]],
    Return[<|
      "Status" -> "Different",
      "Method" -> "ExplicitScalarInequality",
      "LeftNormal" -> leftAlgebra,
      "RightNormal" -> rightAlgebra
    |>]
  ];
  equivalent = AlgebraEquivalentQ[
    leftNormalized,
    rightNormalized,
    assumptions
  ];
  If[FailureQ[equivalent],
    Return[<|"Status" -> "Failure", "Cause" -> equivalent|>]
  ];
  If[
    TrueQ[equivalent],
    <|"Status" -> "Equal", "Method" -> "AlgebraEquivalentQ"|>,
    <|
      "Status" -> "Undetermined",
      "Reason" -> "AlgebraicEquivalenceNotProven"
    |>
  ]
];

integralEquivalenceExpressionListComparison[
  left_List,
  right_List,
  assumptions_
] := integralEquivalenceExpressionComparison[
  IRProduct[If[left === {}, {IRScalar[1]}, left]],
  IRProduct[If[right === {}, {IRScalar[1]}, right]],
  assumptions
];

integralEquivalenceCutParticleView[CutParticleIR[_, data_Association]] :=
  KeyDrop[
    data,
    {"EdgeID", "MomentumPlaceholder", "StateVariable"}
  ];

integralEquivalenceCutParticleView[particle_] := particle;

integralEquivalenceCutMeasureGroups[records_List] := Module[
  {normalized, grouped},
  normalized = Map[
    Function[record,
      If[
        AssociationQ[record],
        KeyDrop[record, "ParticleID"],
        record
      ]
    ],
    records
  ];
  grouped = GroupBy[
    normalized,
    If[AssociationQ[#], Lookup[#, "CutRuleID", Missing["NotSpecified"]], #] &,
    If[AssociationQ[#], Lookup[#, "Measure", Missing["NotSpecified"]], #] &
  ];
  KeySort[grouped]
];

integralEquivalenceMomentumBasisView[basis_Association] := KeySort@Map[
  Function[elements,
    SortBy[
      Cases[
        elements,
        MomentumBasisElement[_, momentum_] :> momentum,
        Infinity
      ],
      integralEquivalenceCanonicalString
    ]
  ],
  basis
];

integralEquivalenceCutComparison[
  left_Association,
  right_Association,
  assumptions_
] := Module[
  {
    leftParticles,
    rightParticles,
    leftMeasures,
    rightMeasures,
    measureKeys,
    comparison,
    leftBases,
    rightBases
  },
  leftParticles = SortBy[
    integralEquivalenceCutParticleView /@ left["Particles"],
    integralEquivalenceCanonicalString
  ];
  rightParticles = SortBy[
    integralEquivalenceCutParticleView /@ right["Particles"],
    integralEquivalenceCanonicalString
  ];
  If[leftParticles =!= rightParticles,
    Return[<|
      "Status" -> "Different",
      "Witness" -> <|
        "Field" -> "Cut.Particles",
        "Left" -> leftParticles,
        "Right" -> rightParticles
      |>
    |>]
  ];
  leftMeasures = integralEquivalenceCutMeasureGroups[left["MeasureData"]];
  rightMeasures = integralEquivalenceCutMeasureGroups[right["MeasureData"]];
  If[Keys[leftMeasures] =!= Keys[rightMeasures],
    Return[<|
      "Status" -> "Different",
      "Witness" -> <|
        "Field" -> "Cut.MeasureData.CutRuleIDs",
        "Left" -> Keys[leftMeasures],
        "Right" -> Keys[rightMeasures]
      |>
    |>]
  ];
  measureKeys = Keys[leftMeasures];
  Do[
    comparison = integralEquivalenceExpressionListComparison[
      leftMeasures[key],
      rightMeasures[key],
      assumptions
    ];
    If[comparison["Status"] =!= "Equal",
      Return[Join[
        comparison,
        <|"Field" -> {"Cut.MeasureData", key}|>
      ]]
    ],
    {key, measureKeys}
  ];
  If[left["ConstraintReduction"] =!= right["ConstraintReduction"],
    Return[<|
      "Status" -> "Undetermined",
      "Reason" -> "ConstraintTransformationProofRequired",
      "Field" -> "Cut.ConstraintReduction"
    |>]
  ];
  leftBases = integralEquivalenceMomentumBasisView[left["MomentumBases"]];
  rightBases = integralEquivalenceMomentumBasisView[right["MomentumBases"]];
  If[leftBases =!= rightBases,
    Return[<|
      "Status" -> "Undetermined",
      "Reason" -> "MomentumRoutingProofRequired",
      "Field" -> "Cut.MomentumBases",
      "Left" -> leftBases,
      "Right" -> rightBases
    |>]
  ];
  <|"Status" -> "Equal"|>
];

integralEquivalencePoleView[poles_Association] := KeySort@Map[
  SortBy[#, integralEquivalenceCanonicalString] &,
  poles
];

integralEquivalenceRegulatorComparison[
  left_Association,
  right_Association,
  assumptions_
] := Module[{comparison},
  If[left["FactorApplication"] =!= right["FactorApplication"],
    Return[<|
      "Status" -> "Different",
      "Witness" -> <|
        "Field" -> "Regulators.FactorApplication",
        "Left" -> left["FactorApplication"],
        "Right" -> right["FactorApplication"]
      |>
    |>]
  ];
  If[left["RequestedLimits"] =!= right["RequestedLimits"],
    Return[<|
      "Status" -> "Different",
      "Witness" -> <|
        "Field" -> "Regulators.RequestedLimits",
        "Left" -> left["RequestedLimits"],
        "Right" -> right["RequestedLimits"]
      |>
    |>]
  ];
  If[
    left["Binding"] =!= right["Binding"] ||
      left["Prescription"] =!= right["Prescription"],
    Return[<|
      "Status" -> "Different",
      "Witness" -> <|
        "Field" -> "Regulators.BindingOrPrescription",
        "Left" -> KeyTake[left, {"Binding", "Prescription"}],
        "Right" -> KeyTake[right, {"Binding", "Prescription"}]
      |>
    |>]
  ];
  comparison = integralEquivalenceExpressionListComparison[
    left["Factors"],
    right["Factors"],
    assumptions
  ];
  If[comparison["Status"] =!= "Equal",
    Return[Join[comparison, <|"Field" -> "Regulators.Factors"|>]]
  ];
  <|"Status" -> "Equal"|>
];

integralEquivalenceSourceRoutingView[
  SourceMomentumRouting["PositionSpace", data_Association]
] := <|
  "Mode" -> "PositionSpace",
  "Factor" -> Lookup[data, "FourierPhase", Missing["NotSpecified"]],
  "TransferMomentum" -> Lookup[
    data,
    "TransferMomentum",
    Missing["NotSpecified"]
  ],
  "Displacement" -> Lookup[data, "Displacement", Missing["NotSpecified"]]
|>;

integralEquivalenceSourceRoutingView[
  SourceMomentumRouting["FixedTransfer", data_Association]
] := <|
  "Mode" -> "FixedTransfer",
  "Factor" -> Lookup[data, "MomentumConstraint", Missing["NotSpecified"]],
  "TransferMomentum" -> Lookup[
    data,
    "TransferMomentum",
    Missing["NotSpecified"]
  ],
  "DeclaredMomentum" -> Lookup[
    data,
    "DeclaredMomentum",
    Missing["NotSpecified"]
  ]
|>;

integralEquivalenceSourceRoutingView[routing_] := <|
  "Mode" -> "Other",
  "Routing" -> routing
|>;

integralEquivalenceTransformComparison[
  left_Association,
  right_Association,
  assumptions_
] := Module[
  {leftRouting, rightRouting, comparison, leftMeta, rightMeta},
  If[left["WeightApplication"] =!= right["WeightApplication"],
    Return[<|
      "Status" -> "Different",
      "Witness" -> <|
        "Field" -> "Transforms.WeightApplication",
        "Left" -> left["WeightApplication"],
        "Right" -> right["WeightApplication"]
      |>
    |>]
  ];
  leftRouting = integralEquivalenceSourceRoutingView[
    left["SourceMomentumRouting"]
  ];
  rightRouting = integralEquivalenceSourceRoutingView[
    right["SourceMomentumRouting"]
  ];
  If[leftRouting["Mode"] =!= rightRouting["Mode"],
    Return[<|
      "Status" -> "Different",
      "Witness" -> <|
        "Field" -> "Transforms.SourceMomentumRouting.Mode",
        "Left" -> leftRouting["Mode"],
        "Right" -> rightRouting["Mode"]
      |>
    |>]
  ];
  If[KeyExistsQ[leftRouting, "Factor"] && KeyExistsQ[rightRouting, "Factor"],
    comparison = integralEquivalenceExpressionComparison[
      leftRouting["Factor"],
      rightRouting["Factor"],
      assumptions
    ];
    If[comparison["Status"] =!= "Equal",
      Return[Join[
        comparison,
        <|"Field" -> "Transforms.SourceMomentumRouting.Factor"|>
      ]]
    ];
    leftMeta = KeyDrop[leftRouting, "Factor"];
    rightMeta = KeyDrop[rightRouting, "Factor"];
    If[leftMeta =!= rightMeta,
      Return[<|
        "Status" -> "Undetermined",
        "Reason" -> "SourceMomentumRoutingProofRequired",
        "Field" -> "Transforms.SourceMomentumRouting",
        "Left" -> leftMeta,
        "Right" -> rightMeta
      |>]
    ],
    If[leftRouting =!= rightRouting,
      Return[<|
        "Status" -> "Undetermined",
        "Reason" -> "UnsupportedSourceMomentumRouting",
        "Field" -> "Transforms.SourceMomentumRouting"
      |>]
    ]
  ];
  comparison = integralEquivalenceExpressionListComparison[
    left["MeasurementFactors"],
    right["MeasurementFactors"],
    assumptions
  ];
  If[comparison["Status"] =!= "Equal",
    Return[Join[
      comparison,
      <|"Field" -> "Transforms.MeasurementFactors"|>
    ]]
  ];
  <|"Status" -> "Equal"|>
];

integralEquivalenceDeclaredSubintegralView[integrals_List] := Module[
  {normalized, failure},
  normalized = integralEquivalenceNormalizeDeclaredIntegral /@ integrals;
  failure = SelectFirst[normalized, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure]];
  SortBy[normalized, integralEquivalenceCanonicalString]
];

integralEquivalenceCheckResult[
  check_Association,
  candidate_Association,
  transformation_Association,
  leftData_Association,
  rightData_Association
] := Switch[
  check["Status"],
  "Equal",
    Missing["Continue"],
  "Different",
    integralEquivalenceResult[
      "ProvenDifferent",
      <|
        "Phase" -> "CompleteSemantics",
        "Candidate" -> candidate,
        "Transformation" -> transformation,
        "Witness" -> KeyDrop[check, "Status"],
        "LeftIdentity" -> leftData["ContributionIdentity"],
        "RightIdentity" -> rightData["ContributionIdentity"]
      |>
    ],
  "Undetermined",
    integralEquivalenceResult[
      "Undetermined",
      <|
        "Phase" -> "CompleteSemantics",
        "Candidate" -> candidate,
        "Transformation" -> transformation,
        "Reason" -> KeyDrop[check, "Status"],
        "LeftIdentity" -> leftData["ContributionIdentity"],
        "RightIdentity" -> rightData["ContributionIdentity"]
      |>
    ],
  "Failure",
    integralEquivalenceFailure[
      "IntegralEquivalenceProofFailed",
      <|
        "Candidate" -> candidate,
        "Transformation" -> transformation,
        "Cause" -> Lookup[check, "Cause", check]
      |>
    ],
  _,
    integralEquivalenceFailure[
      "InvalidIntegralEquivalenceCheckStatus",
      <|"Check" -> check|>
    ]
];

integralEquivalenceCompleteProof[
  leftData_Association,
  rightData_Association,
  candidate_Association,
  transformation_Association
] := Module[
  {
    rules,
    assumptions,
    leftIntegration,
    rightIntegration,
    check,
    result,
    leftDeclared,
    rightDeclared,
    leftCut,
    rightCut,
    leftPoles,
    rightPoles,
    leftRegulators,
    rightRegulators,
    leftTransforms,
    rightTransforms,
    leftExpansionTargets,
    rightExpansionTargets,
    leftCalculationTarget,
    rightCalculationTarget,
    leftRegion,
    rightRegion,
    leftExpression,
    rightExpression
  },
  rules = transformation["Rules"];
  assumptions = And[
    integralEquivalenceAssumptions[leftData],
    integralEquivalenceAssumptions[rightData]
  ];

  If[
    integralEquivalenceNormalizeParameterData[leftData["Parameters"]] =!=
      integralEquivalenceNormalizeParameterData[rightData["Parameters"]],
    Return[integralEquivalenceResult[
      "ProvenDifferent",
      <|
        "Phase" -> "CompleteSemantics",
        "Candidate" -> candidate,
        "Transformation" -> transformation,
        "Witness" -> <|
          "Field" -> "Parameters",
          "Left" -> leftData["Parameters"],
          "Right" -> rightData["Parameters"]
        |>,
        "LeftIdentity" -> leftData["ContributionIdentity"],
        "RightIdentity" -> rightData["ContributionIdentity"]
      |>
    ]]
  ];

  leftIntegration = integralEquivalenceApplyRules[
    leftData["Integration"],
    rules
  ];
  rightIntegration = rightData["Integration"];
  If[
    KeyTake[leftIntegration, {"MeasureApplication", "SupportApplication", "Dimension"}] =!=
      KeyTake[rightIntegration, {"MeasureApplication", "SupportApplication", "Dimension"}],
    Return[integralEquivalenceResult[
      "ProvenDifferent",
      <|
        "Phase" -> "CompleteSemantics",
        "Candidate" -> candidate,
        "Transformation" -> transformation,
        "Witness" -> <|
          "Field" -> "Integration.MeasureSupportOrDimension",
          "Left" -> KeyTake[leftIntegration, {"MeasureApplication", "SupportApplication", "Dimension"}],
          "Right" -> KeyTake[rightIntegration, {"MeasureApplication", "SupportApplication", "Dimension"}]
        |>,
        "LeftIdentity" -> leftData["ContributionIdentity"],
        "RightIdentity" -> rightData["ContributionIdentity"]
      |>
    ]]
  ];
  check = integralEquivalenceExpressionComparison[
    leftIntegration["Measure"],
    rightIntegration["Measure"],
    assumptions
  ];
  result = integralEquivalenceCheckResult[
    Join[check, <|"Field" -> "Integration.Measure"|>],
    candidate,
    transformation,
    leftData,
    rightData
  ];
  If[! MissingQ[result], Return[result]];
  check = integralEquivalenceExpressionListComparison[
    leftIntegration["SupportFactors"],
    rightIntegration["SupportFactors"],
    assumptions
  ];
  result = integralEquivalenceCheckResult[
    Join[check, <|"Field" -> "Integration.SupportFactors"|>],
    candidate,
    transformation,
    leftData,
    rightData
  ];
  If[! MissingQ[result], Return[result]];
  leftDeclared = integralEquivalenceDeclaredSubintegralView[
    leftIntegration["DeclaredSubintegrals"]
  ];
  If[FailureQ[leftDeclared],
    Return[integralEquivalenceFailure[
      "IntegralEquivalenceDeclaredSubintegralFailed",
      <|"Cause" -> leftDeclared|>
    ]]
  ];
  rightDeclared = integralEquivalenceDeclaredSubintegralView[
    rightIntegration["DeclaredSubintegrals"]
  ];
  If[FailureQ[rightDeclared],
    Return[integralEquivalenceFailure[
      "IntegralEquivalenceDeclaredSubintegralFailed",
      <|"Cause" -> rightDeclared|>
    ]]
  ];
  If[leftDeclared =!= rightDeclared,
    Return[integralEquivalenceResult[
      "Undetermined",
      <|
        "Phase" -> "CompleteSemantics",
        "Candidate" -> candidate,
        "Transformation" -> transformation,
        "Reason" -> "DeclaredSubintegralTransformationUnsupported",
        "LeftIdentity" -> leftData["ContributionIdentity"],
        "RightIdentity" -> rightData["ContributionIdentity"]
      |>
    ]]
  ];

  leftCut = integralEquivalenceApplyRules[leftData["Cut"], rules];
  rightCut = rightData["Cut"];
  check = integralEquivalenceCutComparison[leftCut, rightCut, assumptions];
  result = integralEquivalenceCheckResult[
    check,
    candidate,
    transformation,
    leftData,
    rightData
  ];
  If[! MissingQ[result], Return[result]];

  leftPoles = integralEquivalencePoleView[
    integralEquivalenceApplyRules[leftData["Poles"], rules]
  ];
  rightPoles = integralEquivalencePoleView[rightData["Poles"]];
  If[leftPoles =!= rightPoles,
    Return[integralEquivalenceResult[
      "ProvenDifferent",
      <|
        "Phase" -> "CompleteSemantics",
        "Candidate" -> candidate,
        "Transformation" -> transformation,
        "Witness" -> <|
          "Field" -> "Poles",
          "Left" -> leftPoles,
          "Right" -> rightPoles
        |>,
        "LeftIdentity" -> leftData["ContributionIdentity"],
        "RightIdentity" -> rightData["ContributionIdentity"]
      |>
    ]]
  ];

  leftRegulators = integralEquivalenceApplyRules[
    leftData["Regulators"],
    rules
  ];
  rightRegulators = rightData["Regulators"];
  check = integralEquivalenceRegulatorComparison[
    leftRegulators,
    rightRegulators,
    assumptions
  ];
  result = integralEquivalenceCheckResult[
    check,
    candidate,
    transformation,
    leftData,
    rightData
  ];
  If[! MissingQ[result], Return[result]];

  leftTransforms = integralEquivalenceApplyRules[
    leftData["Transforms"],
    rules
  ];
  rightTransforms = rightData["Transforms"];
  check = integralEquivalenceTransformComparison[
    leftTransforms,
    rightTransforms,
    assumptions
  ];
  result = integralEquivalenceCheckResult[
    check,
    candidate,
    transformation,
    leftData,
    rightData
  ];
  If[! MissingQ[result], Return[result]];

  leftExpansionTargets = integralEquivalenceApplyRules[
    leftData["ExpansionTargets"],
    rules
  ];
  rightExpansionTargets = rightData["ExpansionTargets"];
  If[leftExpansionTargets =!= rightExpansionTargets,
    Return[integralEquivalenceResult[
      "ProvenDifferent",
      <|
        "Phase" -> "CompleteSemantics",
        "Candidate" -> candidate,
        "Transformation" -> transformation,
        "Witness" -> <|
          "Field" -> "ExpansionTargets",
          "Left" -> leftExpansionTargets,
          "Right" -> rightExpansionTargets
        |>,
        "LeftIdentity" -> leftData["ContributionIdentity"],
        "RightIdentity" -> rightData["ContributionIdentity"]
      |>
    ]]
  ];
  leftCalculationTarget = integralEquivalenceApplyRules[
    leftData["CalculationTarget"],
    rules
  ];
  rightCalculationTarget = rightData["CalculationTarget"];
  If[leftCalculationTarget =!= rightCalculationTarget,
    Return[integralEquivalenceResult[
      "ProvenDifferent",
      <|
        "Phase" -> "CompleteSemantics",
        "Candidate" -> candidate,
        "Transformation" -> transformation,
        "Witness" -> <|
          "Field" -> "CalculationTarget",
          "Left" -> leftCalculationTarget,
          "Right" -> rightCalculationTarget
        |>,
        "LeftIdentity" -> leftData["ContributionIdentity"],
        "RightIdentity" -> rightData["ContributionIdentity"]
      |>
    ]]
  ];
  leftRegion = integralEquivalenceApplyRules[leftData["RegionExpansion"], rules];
  rightRegion = rightData["RegionExpansion"];
  If[leftRegion =!= rightRegion,
    Return[integralEquivalenceResult[
      "ProvenDifferent",
      <|
        "Phase" -> "CompleteSemantics",
        "Candidate" -> candidate,
        "Transformation" -> transformation,
        "Witness" -> <|
          "Field" -> "RegionExpansion",
          "Left" -> leftRegion,
          "Right" -> rightRegion
        |>,
        "LeftIdentity" -> leftData["ContributionIdentity"],
        "RightIdentity" -> rightData["ContributionIdentity"]
      |>
    ]]
  ];

  leftExpression = integralEquivalenceApplyRules[leftData["Expression"], rules];
  rightExpression = rightData["Expression"];
  check = integralEquivalenceExpressionComparison[
    leftExpression,
    rightExpression,
    assumptions
  ];
  result = integralEquivalenceCheckResult[
    Join[check, <|"Field" -> "Expression"|>],
    candidate,
    transformation,
    leftData,
    rightData
  ];
  If[! MissingQ[result], Return[result]];

  integralEquivalenceResult[
    "ProvenEquivalent",
    <|
      "Phase" -> "CompleteProof",
      "Candidate" -> candidate,
      "Transformation" -> KeyDrop[transformation, "Status"],
      "Proof" -> <|
        "ExpressionEquivalent" -> True,
        "MeasureAndSupportPreserved" -> True,
        "ParameterDomainsAndAssumptionsPreserved" -> True,
        "CutAndBranchSemanticsPreserved" -> True,
        "PolePrescriptionsPreserved" -> True,
        "RegulatorSemanticsPreserved" -> True,
        "TransformWeightsPreserved" -> True,
        "ExpansionAndTargetSemanticsPreserved" -> True
      |>,
      "LeftIdentity" -> leftData["ContributionIdentity"],
      "RightIdentity" -> rightData["ContributionIdentity"]
    |>
  ]
];

CompareIntegralTasks[
  left : IntegralTaskIR[_, _Association],
  right : IntegralTaskIR[_, _Association]
] := Module[
  {
    leftValidated,
    rightValidated,
    leftData,
    rightData,
    leftCandidate,
    rightCandidate,
    candidate,
    transformation
  },
  leftValidated = ValidateIntegralTaskIR[left];
  If[FailureQ[leftValidated],
    Return[integralEquivalenceFailure[
      "InvalidIntegralEquivalenceLeftTask",
      <|"Cause" -> leftValidated|>
    ]]
  ];
  rightValidated = ValidateIntegralTaskIR[right];
  If[FailureQ[rightValidated],
    Return[integralEquivalenceFailure[
      "InvalidIntegralEquivalenceRightTask",
      <|"Cause" -> rightValidated|>
    ]]
  ];
  leftData = integralEquivalenceTaskData[leftValidated];
  rightData = integralEquivalenceTaskData[rightValidated];
  leftCandidate = integralEquivalenceCandidateSignature[leftData];
  If[FailureQ[leftCandidate], Return[leftCandidate]];
  rightCandidate = integralEquivalenceCandidateSignature[rightData];
  If[FailureQ[rightCandidate], Return[rightCandidate]];
  candidate = <|
    "Match" -> SameQ[leftCandidate, rightCandidate],
    "LeftSignature" -> leftCandidate,
    "RightSignature" -> rightCandidate
  |>;
  If[! TrueQ[candidate["Match"]],
    Return[integralEquivalenceResult[
      "Undetermined",
      <|
        "Phase" -> "Candidate",
        "Reason" -> "TopologyOrDenominatorCandidateMismatch",
        "Candidate" -> candidate,
        "LeftIdentity" -> leftData["ContributionIdentity"],
        "RightIdentity" -> rightData["ContributionIdentity"]
      |>
    ]]
  ];
  transformation = integralEquivalenceVariableMapping[leftData, rightData];
  Switch[
    transformation["Status"],
    "Different",
      Return[integralEquivalenceResult[
        "ProvenDifferent",
        <|
          "Phase" -> "VariableSemantics",
          "Candidate" -> candidate,
          "Witness" -> KeyDrop[transformation, "Status"],
          "LeftIdentity" -> leftData["ContributionIdentity"],
          "RightIdentity" -> rightData["ContributionIdentity"]
        |>
      ]],
    "Undetermined",
      Return[integralEquivalenceResult[
        "Undetermined",
        <|
          "Phase" -> "VariableTransformation",
          "Candidate" -> candidate,
          "Reason" -> KeyDrop[transformation, "Status"],
          "LeftIdentity" -> leftData["ContributionIdentity"],
          "RightIdentity" -> rightData["ContributionIdentity"]
        |>
      ]],
    "Ready",
      Null,
    _,
      Return[integralEquivalenceFailure[
        "InvalidIntegralEquivalenceTransformationStatus",
        <|"Transformation" -> transformation|>
      ]]
  ];
  integralEquivalenceCompleteProof[
    leftData,
    rightData,
    candidate,
    transformation
  ]
];

CompareIntegralTasks[left_, right_] := integralEquivalenceFailure[
  "InvalidIntegralEquivalenceInput",
  <|"Left" -> HoldForm[left], "Right" -> HoldForm[right]|>
];
