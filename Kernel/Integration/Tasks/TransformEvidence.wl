(* Build auditable transformation evidence from current IntegralTaskIR data.
   This exposes transformations that actually occurred in the current pipeline
   and keeps future transform classes explicitly unqualified. *)

ClearAll[
  transformClassQualification,
  TransformClassQualification,
  integralTransformFailure,
  integralTransformProduct,
  integralTransformUnqualifiedEvidence,
  integralTransformConstraintSystemEvidence,
  integralTransformConstraintEvidence,
  integralTransformParameterizationEvidence,
  integralTransformRoutingEvidence,
  integralTransformFourierWeightEvidence,
  integralTaskTransformEvidence,
  BuildIntegralTaskTransformEvidence
];

transformClassQualification[kind_String] := Switch[
  kind,
  "ConstraintElimination",
    <|
      "Class" -> kind,
      "Status" -> "Qualified",
      "Scope" -> "ExactLinearCurrentPhaseSpaceEvidence",
      "Implementation" -> "Mathematics/Kinematics/PhaseSpace.wl"
    |>,
  "OnShellParameterization",
    <|
      "Class" -> kind,
      "Status" -> "Qualified",
      "Scope" -> "CurrentPositiveEnergyLightConeParameterization",
      "Implementation" -> "Mathematics/Kinematics/PhaseSpace.wl"
    |>,
  "CanonicalMomentumRouting",
    <|
      "Class" -> kind,
      "Status" -> "Qualified",
      "Scope" -> "CanonicalConstructionOnly",
      "Implementation" -> "Mathematics/Graphs/MomentumRouting.wl"
    |>,
  "FourierWeightDeclaration",
    <|
      "Class" -> kind,
      "Status" -> "Qualified",
      "Scope" -> "DeclaredPositionSpaceSourceWeightOnly",
      "Implementation" -> "Mathematics/Graphs/MomentumRouting.wl"
    |>,
  "IBPFamilyProjection",
    <|
      "Class" -> kind,
      "Status" -> "Qualified",
      "Scope" -> "ExactFullVirtualPolynomialFamilyProjection",
      "Implementation" -> "Integration/IBP/FamilyProjection.wl"
    |>,
  "PositivePhaseSpaceCompactification",
    <|
      "Class" -> kind,
      "Status" -> "Qualified",
      "Scope" -> "PositiveLightConeMobiusChartsWithUnchangedTransverseIntegration",
      "Implementation" -> "Integration/Representations/PhaseSpaceParameterizations.wl"
    |>,
  "MomentumRerouting",
    <|
      "Class" -> kind,
      "Status" -> "Unqualified",
      "Reason" ->
        "No general current-task rerouting proof with substitution/Jacobian/domain evidence is implemented."
    |>,
  "ReverseUnitarity",
    <|
      "Class" -> kind,
      "Status" -> "Unqualified",
      "Reason" ->
        "No reverse-unitarity transform is implemented in the current source."
    |>,
  "FourierBesselTransform",
    <|
      "Class" -> kind,
      "Status" -> "Qualified",
      "Scope" -> "SingleScalarFullTransverseVectorWithDeclaredEuclideanMetricAndLinearRealFourierPhase",
      "Implementation" -> "Integration/Evaluators/TransverseFourier.wl"
    |>,
  "RadialBesselTransform",
    <|
      "Class" -> kind,
      "Status" -> "Qualified",
      "Scope" -> "SingleNonNegativeRadialHankelIntegralWithPositiveAffineQuadraticOrProvenHomogeneousMasslessDenominatorsAndControlledPoleResolution",
      "Implementation" -> "Integration/Evaluators/RadialBessel.wl"
    |>,
  "ScalarEndpointSupportParameterization",
    <|
      "Class" -> kind,
      "Status" -> "Qualified",
      "Scope" -> "SingleFiniteOpenScalarSupportIntervalMappedAffinelyToOpenUnitInterval",
      "Implementation" -> "Integration/Representations/ScalarEndpointParameterizations.wl"
    |>,
  "MellinBarnes",
    <|
      "Class" -> kind,
      "Status" -> "Unqualified",
      "Reason" ->
        "No Mellin-Barnes transform is implemented in the current source."
    |>,
  "FiniteFieldRationalReconstruction",
    <|
      "Class" -> kind,
      "Status" -> "QualificationOnly",
      "Reason" ->
        "C2.4 classifies eligibility only; no finite-field backend is installed or invoked."
    |>,
  _,
    <|
      "Class" -> kind,
      "Status" -> "Unqualified",
      "Reason" -> "Unknown transformation class."
    |>
];

TransformClassQualification[kind_String] := transformClassQualification[kind];

TransformClassQualification[kind_] := Failure[
  "InvalidTransformClass",
  <|"Class" -> HoldForm[kind]|>
];

integralTransformFailure[tag_, data_Association] := Failure[tag, data];

integralTransformProduct[factors_List] := Which[
  factors === {}, IRScalar[1],
  Length[factors] === 1, First[factors],
  True, IRProduct[factors]
];

integralTransformUnqualifiedEvidence[
  id_,
  kind_String,
  source_,
  target_,
  diagnostics_List,
  provenance_Association : <||>
] := TransformEvidenceIR[
  id,
  <|
    "Kind" -> kind,
    "Status" -> "Unqualified",
    "SourceRepresentation" -> source,
    "TargetRepresentation" -> target,
    "Substitution" -> Missing["NotProven"],
    "Jacobian" -> Missing["NotProven"],
    "Domain" -> <|
      "Status" -> "Unproven",
      "Source" -> Missing["NotProven"],
      "Target" -> Missing["NotProven"]
    |>,
    "Orientation" -> <|
      "Status" -> "Unproven",
      "Factor" -> Missing["NotProven"]
    |>,
    "BranchConditions" -> {},
    "BoundaryTerms" -> <|"Status" -> "Unproven"|>,
    "Provenance" -> provenance,
    "Diagnostics" -> diagnostics
  |>
];

integralTransformConstraintSystemEvidence[
  taskID_,
  index_Integer,
  system_Association
] := Module[{status, jacobian, role, thetaFactors, evidence},
  status = Lookup[system, "Status", "Unreduced"];
  role = Lookup[system, "Role", Missing["NotSpecified"]];
  If[status =!= "Accepted",
    Return[integralTransformUnqualifiedEvidence[
      {taskID, "ConstraintElimination", index},
      "ConstraintElimination",
      <|"Role" -> role, "Constraints" -> Lookup[system, "ResidualConstraints", {}]|>,
      Missing["NotProduced"],
      Lookup[
        system,
        "Diagnostics",
        {<|
          "Code" -> "ConstraintEliminationUnproven",
          "Message" -> "The current constraint system was not exactly eliminated."
        |>}
      ],
      KeyTake[system, {"Rank", "PivotDeterminant"}]
    ]]
  ];
  jacobian = integralTransformProduct[
    Lookup[system, "JacobianFactors", {}]
  ];
  thetaFactors = Lookup[system, "ThetaFactors", {}];
  evidence = TransformEvidenceIR[
    {taskID, "ConstraintElimination", index},
    <|
      "Kind" -> "ConstraintElimination",
      "Status" -> "Qualified",
      "SourceRepresentation" -> <|
        "Kind" -> "LinearCutStateConstraints",
        "Role" -> role,
        "Constraints" -> Lookup[system, "EliminatedConstraints", {}]
      |>,
      "TargetRepresentation" -> <|
        "Kind" -> "ReducedCoordinates",
        "EliminatedCoordinates" ->
          Lookup[system, "EliminatedCoordinates", {}]
      |>,
      "Substitution" -> Lookup[system, "CoordinateRules", {}],
      "Jacobian" -> jacobian,
      "Domain" -> <|
        "Status" -> If[
          thetaFactors === {},
          "Preserved",
          "MappedWithSupport"
        ],
        "Source" -> <|"Role" -> role|>,
        "Target" -> <|
          "Role" -> role,
          "SupportFactors" -> thetaFactors
        |>
      |>,
      "Orientation" -> <|
        "Status" -> "AccountedForByAbsoluteJacobian",
        "Factor" -> jacobian
      |>,
      "BranchConditions" -> thetaFactors,
      "BoundaryTerms" -> <|"Status" -> "NotApplicable"|>,
      "Provenance" -> KeyTake[
        system,
        {
          "Rank",
          "ConstraintCount",
          "VariableCount",
          "PivotColumns",
          "FreeColumns",
          "PivotDeterminant"
        }
      ],
      "Diagnostics" -> {}
    |>
  ];
  ValidateTransformEvidenceIR[evidence]
];

integralTransformConstraintEvidence[
  taskID_,
  reduction_Association
] := Module[{systems, status},
  systems = Lookup[reduction, "Systems", {}];
  status = Lookup[reduction, "Status", Missing["NotSpecified"]];
  If[
    MissingQ[status],
    Return[
      {
        integralTransformUnqualifiedEvidence[
          {taskID, "ConstraintElimination"},
          "ConstraintElimination",
          <|"ConstraintReduction" -> reduction|>,
          Missing["NotProduced"],
          {<|
            "Code" -> "ConstraintReductionStatusRequired",
            "Message" ->
              "Constraint reduction status must be explicit before transform evidence can be classified."
          |>},
          <|"Status" -> status|>
        ]
      },
      Module
    ]
  ];
  If[systems =!= {},
    Return[MapIndexed[
      integralTransformConstraintSystemEvidence[
        taskID,
        First[#2],
        #1
      ] &,
      systems
    ]]
  ];
  Which[
    status === "NotRequired",
      {},
    status === "Accepted" && Lookup[reduction, "EliminatedConstraints", {}] === {},
      {},
    True,
      {integralTransformUnqualifiedEvidence[
        {taskID, "ConstraintElimination"},
        "ConstraintElimination",
        <|"Constraints" -> Lookup[reduction, "OriginalConstraints", {}]|>,
        Missing["NotProduced"],
        Lookup[
          reduction,
          "Diagnostics",
          {<|
            "Code" -> "ConstraintEliminationUnproven",
            "Message" -> "No complete exact current constraint transform evidence is available."
          |>}
        ],
        <|"Status" -> status|>
      ]}
  ]
];

integralTransformParameterizationEvidence[
  taskID_,
  index_Integer,
  parameterization_Association
] := Module[
  {
    required,
    missing,
    original,
    plus,
    transverse,
    jacobian,
    rule,
    target,
    evidence
  },
  required = {
    "OriginalMomentum",
    "PlusVariable",
    "PlusDomain",
    "TransverseVariable",
    "TransverseDomain",
    "MomentumRule",
    "JacobianFactor"
  };
  missing = Select[required, ! KeyExistsQ[parameterization, #] &];
  If[missing =!= {},
    Return[integralTransformUnqualifiedEvidence[
      {taskID, "OnShellParameterization", index},
      "OnShellParameterization",
      Lookup[parameterization, "OriginalMomentum", Missing["NotSpecified"]],
      Missing["NotProduced"],
      {<|
        "Code" -> "IncompleteOnShellParameterizationEvidence",
        "MissingKeys" -> missing
      |>}
    ]]
  ];
  original = parameterization["OriginalMomentum"];
  plus = parameterization["PlusVariable"];
  transverse = parameterization["TransverseVariable"];
  jacobian = parameterization["JacobianFactor"];
  rule = original -> parameterization["MomentumRule"];
  target = <|
    "PlusVariable" -> plus,
    "PlusDomain" -> parameterization["PlusDomain"],
    "TransverseVariable" -> transverse,
    "TransverseDomain" -> parameterization["TransverseDomain"]
  |>;
  evidence = TransformEvidenceIR[
    {taskID, "OnShellParameterization", index},
    <|
      "Kind" -> "OnShellParameterization",
      "Status" -> "Qualified",
      "SourceRepresentation" -> <|
        "Kind" -> "PositiveEnergyOnShellMomentum",
        "Momentum" -> original,
        "Mass" -> Lookup[parameterization, "Mass", Missing["NotSpecified"]]
      |>,
      "TargetRepresentation" -> target,
      "Substitution" -> {rule},
      "Jacobian" -> jacobian,
      "Domain" -> <|
        "Status" -> "MappedWithSupport",
        "Source" -> "PositiveEnergyOnShell",
        "Target" -> target
      |>,
      "Orientation" -> <|
        "Status" -> "AccountedForByAbsoluteJacobian",
        "Factor" -> jacobian
      |>,
      "BranchConditions" -> {
        <|"Condition" -> "PositivePlus", "Variable" -> plus|>
      },
      "BoundaryTerms" -> <|"Status" -> "NotApplicable"|>,
      "Provenance" -> KeyTake[
        parameterization,
        {
          "Dimension",
          "TransverseDimension",
          "PlusEliminatedQ",
          "TransverseEliminatedQ"
        }
      ],
      "Diagnostics" -> {}
    |>
  ];
  ValidateTransformEvidenceIR[evidence]
];

integralTransformRoutingEvidence[
  taskID_,
  cut_Association,
  transforms_Association,
  provenance_Association
] := Module[{routing, momentumBases, sourceRouting, evidence},
  momentumBases = Lookup[cut, "MomentumBases", <||>];
  sourceRouting = Lookup[
    transforms,
    "SourceMomentumRouting",
    Missing["NotSpecified"]
  ];
  If[! AssociationQ[momentumBases] || MissingQ[sourceRouting],
    Return[integralTransformUnqualifiedEvidence[
      {taskID, "CanonicalMomentumRouting"},
      "CanonicalMomentumRouting",
      "CutGraphConnectivity",
      Missing["NotProduced"],
      {<|
        "Code" -> "CanonicalMomentumRoutingEvidenceMissing",
        "Message" -> "The current task does not retain canonical momentum routing evidence."
      |>}
    ]]
  ];
  routing = <|
    "MomentumBases" -> momentumBases,
    "SourceMomentumRouting" -> sourceRouting
  |>;
  evidence = TransformEvidenceIR[
    {taskID, "CanonicalMomentumRouting"},
    <|
      "Kind" -> "CanonicalMomentumRouting",
      "Status" -> "Qualified",
      "SourceRepresentation" -> "CutGraphConnectivity",
      "TargetRepresentation" -> routing,
      "Substitution" -> routing,
      "Jacobian" -> <|"Status" -> "NotApplicable"|>,
      "Domain" -> <|
        "Status" -> "NotApplicable",
        "Source" -> "GraphMomentumLabels",
        "Target" -> "CanonicalIndependentMomentumLabels"
      |>,
      "Orientation" -> <|
        "Status" -> "NotApplicable",
        "Factor" -> IRScalar[1]
      |>,
      "BranchConditions" -> {},
      "BoundaryTerms" -> <|"Status" -> "NotApplicable"|>,
      "Provenance" -> KeyTake[
        provenance,
        {"MomentumRoutingID", "CutGraphID", "ForwardGraphID"}
      ],
      "Diagnostics" -> {}
    |>
  ];
  ValidateTransformEvidenceIR[evidence]
];

integralTransformFourierWeightEvidence[
  taskID_,
  transforms_Association,
  provenance_Association
] := Module[{routing, data, evidence},
  routing = Lookup[
    transforms,
    "SourceMomentumRouting",
    Missing["NotSpecified"]
  ];
  If[! MatchQ[routing, SourceMomentumRouting["PositionSpace", _Association]],
    Return[{}]
  ];
  data = routing[[2]];
  evidence = TransformEvidenceIR[
    {taskID, "FourierWeightDeclaration"},
    <|
      "Kind" -> "FourierWeightDeclaration",
      "Status" -> "Qualified",
      "SourceRepresentation" -> <|
        "Kind" -> "PositionSpaceSourceContract",
        "Displacement" -> Lookup[data, "Displacement", Missing["NotSpecified"]]
      |>,
      "TargetRepresentation" -> <|
        "Kind" -> "WeightIncludedInCurrentExpression",
        "TransferMomentum" -> Lookup[
          data,
          "TransferMomentum",
          Missing["NotSpecified"]
        ]
      |>,
      "Substitution" -> {},
      "Jacobian" -> <|"Status" -> "NotApplicable"|>,
      "Domain" -> <|
        "Status" -> "NotApplicable",
        "Source" -> "DeclaredSourceGeometry",
        "Target" -> "DeclaredFourierWeight"
      |>,
      "Orientation" -> <|
        "Status" -> "NotApplicable",
        "Factor" -> IRScalar[1]
      |>,
      "BranchConditions" -> {},
      "BoundaryTerms" -> <|"Status" -> "NotApplicable"|>,
      "Provenance" -> Join[
        KeyTake[provenance, {"MomentumRoutingID"}],
        <|
          "FourierPhase" -> Lookup[
            data,
            "FourierPhase",
            Missing["NotSpecified"]
          ],
          "ExecutionScope" -> "WeightDeclarationOnly"
        |>
      ],
      "Diagnostics" -> {}
    |>
  ];
  {ValidateTransformEvidenceIR[evidence]}
];

integralTaskTransformEvidence[
  task : IntegralTaskIR[taskID_, data_Association]
] := Module[
  {
    integration,
    cut,
    transforms,
    provenance,
    reduction,
    parameterizations,
    constraintEvidence,
    parameterizationEvidence,
    routingEvidence,
    fourierEvidence,
    evidence,
    failure
  },
  integration = data["Integration"];
  cut = data["Cut"];
  transforms = data["Transforms"];
  provenance = data["Provenance"];
  reduction = cut["ConstraintReduction"];
  parameterizations = Lookup[
    integration,
    "OnShellParameterization",
    Missing["NotPreserved"]
  ];
  If[MissingQ[parameterizations] || ! ListQ[parameterizations],
    Return[integralTransformFailure[
      "IntegralTaskParameterizationEvidenceRequired",
      <|"TaskID" -> taskID|>
    ]]
  ];
  constraintEvidence = integralTransformConstraintEvidence[
    taskID,
    reduction
  ];
  parameterizationEvidence = MapIndexed[
    integralTransformParameterizationEvidence[
      taskID,
      First[#2],
      #1
    ] &,
    parameterizations
  ];
  routingEvidence = integralTransformRoutingEvidence[
    taskID,
    cut,
    transforms,
    provenance
  ];
  fourierEvidence = integralTransformFourierWeightEvidence[
    taskID,
    transforms,
    provenance
  ];
  evidence = Join[
    constraintEvidence,
    parameterizationEvidence,
    {routingEvidence},
    fourierEvidence
  ];
  failure = SelectFirst[evidence, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure]];
  evidence
];

BuildIntegralTaskTransformEvidence[task_IntegralTaskIR] := Module[{validated},
  validated=ValidateIntegralTaskIR[task];If[FailureQ[validated],Return[validated]];
  integralTaskTransformEvidence[task]
];

BuildIntegralTaskTransformEvidence[task_] := integralTransformFailure[
  "InvalidIntegralTaskTransformEvidenceInput",
  <|"Task" -> HoldForm[task]|>
];
