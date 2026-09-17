(* Qualification of explicitly declared polynomial loop families for current
   IBP backends.  Each backend narrows the family to its own mathematical scope;
   this layer never manufactures a family from IntegralTaskIR. *)

ClearAll[
  ibpQualificationFailure,
  ibpQualificationUserSymbols,
  ibpQualificationPolynomialQ,
  ibpQualificationRationalScalarQ,
  ibpQualificationMomentumRulesQ,
  ibpQualificationScalarProductRulesQ,
  ibpQualificationNumericRulesQ,
  ibpQualificationScalarFieldComponents,
  ibpQualificationCoefficientDomainSummary,
  ibpQualificationFiniteFieldQualification,
  ibpQualifiedFamilyProjectionEvidenceQ,
  neatIBPFiniteFieldQualification,
  neatIBPQualificationReasons,
  QualifyNeatIBPIBPInput,
  ibpQualificationStructureReasons,
  kiraIBPDimensionParameters,
  kiraIBPKinematicParameters,
  ibpQuadraticPropagatorData,
  kiraIBPQualificationReasons,
  QualifyBladeIBPInput,
  QualifyBladeIntegralTaskInput,
  QualifyKiraIBPInput,
  QualifyKiraIntegralTaskInput
];

ibpQualificationFailure[tag_, data_Association : <||>] := Failure[tag, data];

ibpQualificationUserSymbols[expression_] := DeleteDuplicates@Cases[
  HoldComplete[expression],
  symbol_Symbol /; Context[Unevaluated[symbol]] =!= "System`" :> Unevaluated[symbol],
  Infinity
];

ibpQualificationPolynomialQ[expression_, declarations_List] := Module[
  {expanded, symbols},
  If[! FreeQ[HoldComplete[expression], _Real], Return[False]];
  expanded = Quiet@Check[Expand[expression], $Failed];
  If[expanded === $Failed, Return[False]];
  symbols = ibpQualificationUserSymbols[expanded];
  ContainsAll[declarations, symbols] &&
    coefficientDomainRationalPolynomialQ[expanded, declarations]
];

ibpQualificationRationalScalarQ[expression_, parameters_List] := Module[
  {together, symbols},
  If[! FreeQ[HoldComplete[expression], _Real], Return[False]];
  together = Quiet@Check[Together[expression], $Failed];
  If[together === $Failed, Return[False]];
  symbols = ibpQualificationUserSymbols[together];
  ContainsAll[parameters, symbols] &&
    coefficientDomainRationalQ[together, parameters]
];

ibpQualificationMomentumRulesQ[
  rules_List,
  externalMomenta_List,
  parameters_List
] := AllTrue[
  rules,
  MatchQ[#, Rule[left_Symbol, right_] /;
    MemberQ[externalMomenta, left] &&
      ibpQualificationPolynomialQ[right, Join[externalMomenta, parameters]]] &
];

ibpQualificationScalarProductRulesQ[
  rules_List,
  externalMomenta_List,
  parameters_List
] := AllTrue[
  rules,
  MatchQ[#, Rule[left_, right_] /;
    ibpQualificationPolynomialQ[left, externalMomenta] &&
      ibpQualificationRationalScalarQ[right, parameters]] &
];

ibpQualificationNumericRulesQ[rules_List, parameters_List] := Module[{lhs},
  lhs = rules /. Rule[left_, _] :> left;
  DuplicateFreeQ[lhs] && ContainsAll[parameters, lhs] && AllTrue[
    rules,
    MatchQ[#, Rule[left_Symbol, right_] /;
      MemberQ[parameters, left] && (IntegerQ[right] || MatchQ[right, _Rational])] &
  ]
];

ibpQualificationScalarFieldComponents[
  IBPReductionProblemIR[_, data_Association]
] := Join[
  {
    <|
      "Kind" -> "Dimension",
      "Index" -> 1,
      "Expression" -> IRScalar[data["Dimension"]]
    |>
  },
  MapIndexed[
    Function[{rule, index},
      <|
        "Kind" -> "ScalarProduct",
        "Index" -> First[index],
        "Source" -> First[rule],
        "Expression" -> IRScalar[Last[rule]]
      |>
    ],
    data["ScalarProducts"]
  ],
  MapIndexed[
    Function[{rule, index},
      <|
        "Kind" -> "NumericRule",
        "Index" -> First[index],
        "Source" -> First[rule],
        "Expression" -> IRScalar[Last[rule]]
      |>
    ],
    data["NumericRules"]
  ]
];

ibpQualificationCoefficientDomainSummary[
  components_List,
  qualifications_List
] := Module[{domains, domainData, categories, category},
  domains = (#[[2]]["CoefficientDomain"]) & /@ qualifications;
  domainData = (#[[2]]) & /@ domains;
  categories = First /@ domains;
  category = If[
    AllTrue[categories, SameQ[#, "RationalFunction"] &],
    "RationalFunction",
    SelectFirst[
      {
        "Distributional",
        "SpecialFunction",
        "GeneralPowerExponential",
        "AlgebraicExtension",
        "Inexact",
        "UnsupportedStructure"
      },
      MemberQ[categories, #] &,
      "UnsupportedStructure"
    ]
  ];
  CoefficientDomainIR[
    category,
    <|
      "Expression" -> Lookup[components, "Expression"],
      "Variables" -> Lookup[First[domainData], "Variables", {}],
      "Parameters" -> Lookup[First[domainData], "Parameters", {}],
      "Exact" -> AllTrue[domainData, TrueQ[Lookup[#, "Exact", False]] &],
      "Features" -> DeleteDuplicates@Flatten[Lookup[domainData, "Features", {}]],
      "UndeclaredSymbols" ->
        DeleteDuplicates@Flatten[Lookup[domainData, "UndeclaredSymbols", {}]],
      "OrdinaryExpression" -> Lookup[domainData, "OrdinaryExpression", {}],
      "Components" -> MapThread[
        <|"Component" -> #1, "Domain" -> #2|> &,
        {components, domains}
      ]
    |>
  ]
];

ibpQualificationFiniteFieldQualification[
  problem_IBPReductionProblemIR,
  finiteRequirements_Association
] := Module[
  {
    components,
    qualifications,
    failure,
    reasons,
    domain,
    denominators,
    risk,
    baseRequirements,
    componentRequirements,
    exclusions,
    object,
    validation
  },
  components = ibpQualificationScalarFieldComponents[problem];
  qualifications = QualifyFiniteFieldInput[
      #["Expression"],
      finiteRequirements
    ] & /@ components;
  failure = SelectFirst[qualifications, FailureQ, None];
  If[FailureQ[failure], Return[failure]];
  reasons = Flatten@MapThread[
    Function[{component, qualification},
      Map[
        Join[#, <|"Component" -> KeyDrop[component, {"Expression"}]|>] &,
        qualification[[2]]["Reasons"]
      ]
    ],
    {components, qualifications}
  ];
  domain = ibpQualificationCoefficientDomainSummary[components, qualifications];
  denominators = MapThread[
    <|
      "Component" -> KeyDrop[#1, {"Expression"}],
      "Denominator" -> #2[[2]]["Denominator"]
    |> &,
    {components, qualifications}
  ];
  risk = AnyTrue[
    qualifications,
    TrueQ[#[[2]]["SpecialKinematicDegeneracyRisk"]] &
  ];
  baseRequirements = qualifications[[1]][[2]]["Requirements"];
  componentRequirements = MapThread[
    <|
      "Component" -> KeyDrop[#1, {"Expression"}],
      "Denominator" -> #2[[2]]["Denominator"],
      "SpecialKinematicDegeneracyRisk" ->
        #2[[2]]["SpecialKinematicDegeneracyRisk"]
    |> &,
    {components, qualifications}
  ];
  exclusions = DeleteDuplicates@Flatten[
    Lookup[#[[2]]["Requirements"], "ExcludedSpecialKinematics", {}] & /@
      qualifications
  ];
  object = BackendInputQualificationIR[
    "FiniteFieldRationalReconstruction",
    <|
      "Status" -> If[reasons === {}, "Eligible", "Ineligible"],
      "CoefficientDomain" -> domain,
      "Denominator" -> denominators,
      "SpecialKinematicDegeneracyRisk" -> risk,
      "Requirements" -> Join[
        baseRequirements,
        <|
          "ExcludedSpecialKinematics" -> exclusions,
          "Components" -> componentRequirements
        |>
      ],
      "Reasons" -> reasons
    |>
  ];
  validation = ValidateBackendInputQualificationIR[object];
  If[FailureQ[validation], validation, object]
];

ibpQualifiedFamilyProjectionEvidenceQ[
  IBPReductionProblemIR[_, data_Association]
] := Module[{sourceTask, evidence},
  sourceTask = data["SourceTask"];
  evidence = data["TransformEvidence"];
  sourceTask =!= None && AnyTrue[
    evidence,
    MatchQ[
      #,
      TransformEvidenceIR[_, ev_Association] /;
        ev["Kind"] === "IBPFamilyProjection" &&
          ev["Status"] === "Qualified" &&
          SameQ[ev["SourceRepresentation"], sourceTask]
    ] &
  ]
];

neatIBPQualificationReasons[
  problem : IBPReductionProblemIR[_, data_Association]
] := Module[
  {reasons, loopCount, externalCount, scalarDimension},
  reasons = ibpQualificationStructureReasons[problem];
  (* NeatIBP introduces its own formal dimension d; the source-task dimension
     is substituted back only after the exact reduction has been parsed. *)
  reasons = Select[reasons, Lookup[#, "Code", None] =!= "InvalidIBPDimensionField" &];
  reasons = Map[
    If[
      Lookup[#, "Code", None] === "BladeCutFamilyNotSupportedInCurrentAdapter",
      Join[#, <|"Code" -> "NeatIBPPhysicalCutFamilyNotSupported"|>],
      #
    ] &,
    reasons
  ];
  loopCount = Length[data["LoopMomenta"]];
  externalCount = Length[data["ExternalMomenta"]];
  scalarDimension = loopCount (loopCount + 1)/2 + loopCount externalCount;
  If[
    Length[data["Propagators"]] =!= scalarDimension,
    AppendTo[reasons, <|
      "Code" -> "NeatIBPScalarProductCoordinateCountMismatch",
      "PropagatorCount" -> Length[data["Propagators"]],
      "RequiredCount" -> scalarDimension,
      "LoopMomentumCount" -> loopCount,
      "ExternalMomentumCount" -> externalCount
    |>]
  ];
  If[data["MomentumConservation"] =!= {},
    AppendTo[reasons, <|
      "Code" -> "NeatIBPMomentumConservationMustBeResolved",
      "RequiredRepresentation" -> "Independent external momenta and explicit scalar products"
    |>]
  ];
  reasons
];

neatIBPFiniteFieldQualification[
  problem : IBPReductionProblemIR[_, data_Association],
  finiteFieldRequirements_Association
] := Module[
  {parameters, base, propagatorReq, scalarReq, components, requirements,
   qualifications, failure, reasons, domain, denominators, risk, object, validation},
  parameters = data["Parameters"];
  If[
    Lookup[finiteFieldRequirements, "Parameters", Missing["NotSpecified"]] =!= parameters,
    Return[ibpQualificationFailure[
      "NeatIBPFiniteFieldParameterMismatch",
      <|"Expected" -> parameters,
        "Provided" -> Lookup[finiteFieldRequirements, "Parameters", Missing["NotSpecified"]]|>
    ]]
  ];
  If[
    ! And @@ (KeyExistsQ[finiteFieldRequirements, #] & /@
      {"GenericKinematics", "BadPrimePolicy", "IndependentExactSamples"}),
    Return[ibpQualificationFailure[
      "IncompleteNeatIBPFiniteFieldRequirements",
      <|"Requirements" -> finiteFieldRequirements|>
    ]]
  ];
  base = KeyTake[
    finiteFieldRequirements,
    {"GenericKinematics", "BadPrimePolicy", "IndependentExactSamples"}
  ];
  propagatorReq = Join[
    base,
    <|"Variables" -> Join[data["LoopMomenta"], data["ExternalMomenta"]],
      "Parameters" -> parameters|>
  ];
  scalarReq = Join[base, <|"Variables" -> {}, "Parameters" -> parameters|>];
  components = Join[
    MapIndexed[
      <|"Kind" -> "Propagator", "Index" -> First[#2],
        "Expression" -> IRScalar[#1]|> &,
      data["Propagators"]
    ],
    MapIndexed[
      <|"Kind" -> "ScalarProduct", "Index" -> First[#2],
        "Source" -> First[#1], "Expression" -> IRScalar[Last[#1]]|> &,
      data["ScalarProducts"]
    ],
    MapIndexed[
      <|"Kind" -> "NumericRule", "Index" -> First[#2],
        "Source" -> First[#1], "Expression" -> IRScalar[Last[#1]]|> &,
      data["NumericRules"]
    ]
  ];
  requirements = Join[
    ConstantArray[propagatorReq, Length[data["Propagators"]]],
    ConstantArray[
      scalarReq,
      Length[data["ScalarProducts"]] + Length[data["NumericRules"]]
    ]
  ];
  qualifications = MapThread[
    QualifyFiniteFieldInput[#1["Expression"], #2] &,
    {components, requirements}
  ];
  failure = SelectFirst[qualifications, FailureQ, None];
  If[FailureQ[failure], Return[failure]];
  reasons = Flatten@MapThread[
    Function[{component, qualification},
      Map[
        Join[#, <|"Component" -> KeyDrop[component, {"Expression"}]|>] &,
        qualification[[2]]["Reasons"]
      ]
    ],
    {components, qualifications}
  ];
  domain = ibpQualificationCoefficientDomainSummary[components, qualifications];
  denominators = MapThread[
    <|"Component" -> KeyDrop[#1, {"Expression"}],
      "Denominator" -> #2[[2]]["Denominator"]|> &,
    {components, qualifications}
  ];
  risk = AnyTrue[
    qualifications,
    TrueQ[#[[2]]["SpecialKinematicDegeneracyRisk"]] &
  ];
  object = BackendInputQualificationIR[
    "NeatIBPFiniteFieldSelection",
    <|
      "Status" -> If[reasons === {}, "Eligible", "Ineligible"],
      "CoefficientDomain" -> domain,
      "Denominator" -> denominators,
      "SpecialKinematicDegeneracyRisk" -> risk,
      "Requirements" -> <|
        "Parameters" -> parameters,
        "FormalDimension" -> "d",
        "GenericKinematics" -> finiteFieldRequirements["GenericKinematics"],
        "BadPrimePolicy" -> finiteFieldRequirements["BadPrimePolicy"],
        "IndependentExactSamples" -> finiteFieldRequirements["IndependentExactSamples"]
      |>,
      "Reasons" -> reasons
    |>
  ];
  validation = ValidateBackendInputQualificationIR[object];
  If[FailureQ[validation], validation, object]
];

QualifyNeatIBPIBPInput[
  problem : IBPReductionProblemIR[problemID_, data_Association],
  finiteFieldRequirements_Association
] := Module[
  {validated, finite, finiteData, reasons, object, validation},
  validated = ValidateIBPReductionProblemIR[problem];
  If[FailureQ[validated], Return[validated]];
  finite = neatIBPFiniteFieldQualification[problem, finiteFieldRequirements];
  If[FailureQ[finite], Return[finite]];
  finiteData = finite[[2]];
  reasons = Join[neatIBPQualificationReasons[problem], finiteData["Reasons"]];
  object = BackendInputQualificationIR[
    "NeatIBPKiraIBPReduction",
    <|
      "Status" -> If[reasons === {}, "Eligible", "Ineligible"],
      "CoefficientDomain" -> finiteData["CoefficientDomain"],
      "Denominator" -> finiteData["Denominator"],
      "SpecialKinematicDegeneracyRisk" -> finiteData["SpecialKinematicDegeneracyRisk"],
      "Requirements" -> <|
        "ProblemID" -> problemID,
        "Problem" -> problem,
        "Representation" -> "GeneralPolynomialScalarProductFamily",
        "FiniteField" -> finiteData["Requirements"],
        "TransformEvidence" -> data["TransformEvidence"],
        "IBPBoundaryTerms" -> data["IBPBoundaryTerms"],
        "PrescriptionSemantics" ->
          "Retained in the family contract; NeatIBP generates algebraic IBP equations for the fixed declared family."
      |>,
      "Reasons" -> reasons
    |>
  ];
  validation = ValidateBackendInputQualificationIR[object];
  If[FailureQ[validation], validation, object]
];

QualifyNeatIBPIBPInput[arguments___] := ibpQualificationFailure[
  "InvalidNeatIBPIBPQualificationInput",
  <|"Arguments" -> HoldForm[{arguments}]|>
];

ibpQualificationStructureReasons[
  problem : IBPReductionProblemIR[_, data_Association]
] := Module[
  {
    reasons = {},
    declarations,
    loopMomenta,
    externalMomenta,
    parameters,
    evidence,
    sourceTask,
    boundary
  },
  loopMomenta = data["LoopMomenta"];
  externalMomenta = data["ExternalMomenta"];
  parameters = data["Parameters"];
  declarations = Join[loopMomenta, externalMomenta, parameters];
  evidence = data["TransformEvidence"];
  sourceTask = data["SourceTask"];
  boundary = data["IBPBoundaryTerms"];
  If[
    ! AllTrue[data["Propagators"], ibpQualificationPolynomialQ[#, declarations] &],
    AppendTo[reasons, <|
      "Code" -> "NonPolynomialIBPPropagator",
      "RequiredRepresentation" -> "Exact polynomial propagators"
    |>]
  ];
  If[
    ! ibpQualificationRationalScalarQ[data["Dimension"], parameters],
    AppendTo[reasons, <|"Code" -> "InvalidIBPDimensionField"|>]
  ];
  If[
    ! ibpQualificationMomentumRulesQ[
      data["MomentumConservation"], externalMomenta, parameters
    ],
    AppendTo[reasons, <|"Code" -> "InvalidIBPMomentumConservation"|>]
  ];
  If[
    ! ibpQualificationScalarProductRulesQ[
      data["ScalarProducts"], externalMomenta, parameters
    ],
    AppendTo[reasons, <|"Code" -> "InvalidIBPScalarProductField"|>]
  ];
  If[
    ! ibpQualificationNumericRulesQ[data["NumericRules"], parameters],
    AppendTo[reasons, <|"Code" -> "InvalidIBPNumericRules"|>]
  ];
  If[MemberQ[data["Cut"], 1],
    AppendTo[reasons, <|
      "Code" -> "BladeCutFamilyNotSupportedInCurrentAdapter",
      "RequiredEvidence" -> "Cut-preserving IBP mapping with boundary proof"
    |>]
  ];
  If[boundary["Status"] === "Unproven",
    AppendTo[reasons, <|
      "Code" -> "IBPBoundaryTermsUnproven",
      "Assumptions" -> boundary["Assumptions"]
    |>]
  ];
  If[
    AnyTrue[evidence, MatchQ[#, TransformEvidenceIR[_, ev_Association] /;
      ev["Status"] =!= "Qualified"] &],
    AppendTo[reasons, <|
      "Code" -> "UnqualifiedIBPTransformEvidence",
      "EvidenceIDs" -> Cases[
        evidence,
        TransformEvidenceIR[id_, ev_Association] /; ev["Status"] =!= "Qualified" :> id
      ]
    |>]
  ];
  If[
    sourceTask =!= None && ! TrueQ[ibpQualifiedFamilyProjectionEvidenceQ[problem]],
    AppendTo[reasons, <|
      "Code" -> "IntegralTaskToIBPFamilyProjectionRequired",
      "RequiredTransformKinds" -> {"IBPFamilyProjection"}
    |>]
  ];
  reasons
];

kiraIBPDimensionParameters[
  IBPReductionProblemIR[_, data_Association]
] := Module[{symbols},
  symbols = ibpQualificationUserSymbols[data["Dimension"]];
  Select[data["Parameters"], MemberQ[symbols, #] &]
];

kiraIBPKinematicParameters[
  problem : IBPReductionProblemIR[_, data_Association]
] := Module[{dimensionParameters},
  dimensionParameters = kiraIBPDimensionParameters[problem];
  Select[data["Parameters"], ! MemberQ[dimensionParameters, #] &]
];

(* Exact rank-one quadratic reconstruction, independent of expression layout.
   A positive rational overall factor preserves the standard +i0 prescription;
   the renderer retains it for conversion of the returned reduction rules. *)
ibpQuadraticPropagatorData[denominator_, momenta_List, parameters_List] := Module[
  {expanded, matrix, pivot, factor, weights, momentum, massSquared, residual},
  expanded = Expand[denominator];
  matrix = Table[D[expanded, momenta[[i]], momenta[[j]]]/2,
    {i, Length[momenta]}, {j, Length[momenta]}];
  If[! AllTrue[Flatten[matrix], IntegerQ[#] || MatchQ[#, _Rational] &],
    Return[Failure["NonRationalQuadraticMomentumForm", <|"Denominator" -> denominator|>]]];
  pivot = SelectFirst[Range[Length[momenta]], TrueQ[matrix[[#, #]] > 0] &,
    Missing["NotFound"]];
  If[MissingQ[pivot], Return[Failure["PositiveQuadraticNormalizationRequired",
    <|"Denominator" -> denominator, "Reason" -> "Preserve the standard +i0 prescription"|>]]];
  factor = matrix[[pivot, pivot]];
  weights = matrix[[pivot]]/factor;
  momentum = weights . momenta;
  massSquared = -Expand[expanded /. Thread[momenta -> 0]]/factor;
  residual = Expand[denominator - factor (momentum^2 - massSquared)];
  If[residual =!= 0 || ! ibpQualificationRationalScalarQ[massSquared, parameters],
    Return[Failure["QuadraticPropagatorReconstructionFailed", <|
      "Denominator" -> denominator, "Residual" -> residual|>]]];
  <|"Momentum" -> momentum, "MassSquared" -> massSquared, "Factor" -> factor|>
];

kiraIBPQualificationReasons[
  problem : IBPReductionProblemIR[_, data_Association],
  propagatorData_List
] := Module[
  {
    reasons,
    dimensions,
    dimensionParameters,
    kinematicParameters,
    standardPrescriptionQ
  },
  reasons = ibpQualificationStructureReasons[problem];
  reasons = Map[
    If[
      Lookup[#, "Code", None] === "BladeCutFamilyNotSupportedInCurrentAdapter",
      Join[#, <|"Code" -> "KiraCutFamilyNotSupportedInCurrentAdapter"|>],
      #
    ] &,
    reasons
  ];
  dimensions = Lookup[data, "KinematicInvariantDimensions", <||>];
  dimensionParameters = kiraIBPDimensionParameters[problem];
  kinematicParameters = kiraIBPKinematicParameters[problem];
  standardPrescriptionQ = And @@ MapThread[
    If[#1 === 1, #2 === 1, #2 === 0] &,
    {data["TopSector"], data["Prescription"]}
  ];
  If[data["ExternalMomenta"] === {},
    AppendTo[reasons, <|
      "Code" -> "KiraExternalMomentumRequiredInCurrentAdapter",
      "RequiredRepresentation" -> "At least one independent external momentum"
    |>]
  ];
  If[data["MomentumConservation"] =!= {},
    AppendTo[reasons, <|
      "Code" -> "KiraMomentumConservationUnsupportedInCurrentAdapter",
      "RequiredRepresentation" -> "Independent external momenta"
    |>]
  ];
  If[data["PreferredIntegrals"] =!= {},
    AppendTo[reasons, <|
      "Code" -> "KiraPreferredMastersUnsupportedInCurrentAdapter",
      "RequiredRepresentation" -> "PreferredIntegrals -> {}"
    |>]
  ];
  If[! standardPrescriptionQ,
    AppendTo[reasons, <|
      "Code" -> "KiraNonstandardPrescriptionUnsupported",
      "RequiredPrescription" -> "Standard +i0 denominators and zero-prescription ISPs"
    |>]
  ];
  If[
    data["SourceTask"] =!= None && ! TrueQ[ibpQualifiedFamilyProjectionEvidenceQ[problem]],
    AppendTo[reasons, <|
      "Code" -> "KiraSourceTaskProjectionEvidenceRequired",
      "RequiredRepresentation" -> "Qualified IBPFamilyProjection evidence sourced from the current IntegralTaskIR"
    |>]
  ];
  If[AnyTrue[propagatorData, FailureQ],
    AppendTo[reasons, <|"Code" -> "KiraPropagatorNormalizationFailed",
      "Causes" -> Select[propagatorData, FailureQ]|>]];
  If[
    Sort[Keys[dimensions]] =!= Sort[kinematicParameters],
    AppendTo[reasons, <|
      "Code" -> "KiraKinematicInvariantDimensionsRequired",
      "ExpectedInvariants" -> kinematicParameters,
      "DeclaredDimensions" -> dimensions
    |>]
  ];
  If[
    ! FreeQ[
      {data["Propagators"], Last /@ data["ScalarProducts"]},
      Alternatives @@ dimensionParameters
    ],
    AppendTo[reasons, <|
      "Code" -> "KiraDimensionParameterInKinematicsUnsupported",
      "DimensionParameters" -> dimensionParameters
    |>]
  ];
  reasons
];

QualifyKiraIBPInput[
  problem : IBPReductionProblemIR[problemID_, data_Association],
  finiteFieldRequirements_Association
] := Module[
  {
    validated,
    structureReasons,
    finiteRequirements,
    finiteQualification,
    finiteData,
    reasons,
    propagatorData,
    object,
    validation
  },
  validated = ValidateIBPReductionProblemIR[problem];
  If[FailureQ[validated], Return[validated]];
  propagatorData = ibpQuadraticPropagatorData[#,
    Join[data["LoopMomenta"], data["ExternalMomenta"]],
    kiraIBPKinematicParameters[problem]] & /@ data["Propagators"];
  structureReasons = kiraIBPQualificationReasons[problem, propagatorData];
  finiteRequirements = Join[
    finiteFieldRequirements,
    <|"Variables" -> {}, "Parameters" -> data["Parameters"]|>
  ];
  finiteQualification = ibpQualificationFiniteFieldQualification[
    problem,
    finiteRequirements
  ];
  If[FailureQ[finiteQualification], Return[finiteQualification]];
  finiteData = finiteQualification[[2]];
  reasons = Join[structureReasons, finiteData["Reasons"]];
  object = BackendInputQualificationIR[
    "KiraFireFlyIBPReduction",
    <|
      "Status" -> If[reasons === {}, "Eligible", "Ineligible"],
      "CoefficientDomain" -> finiteData["CoefficientDomain"],
      "Denominator" -> finiteData["Denominator"],
      "SpecialKinematicDegeneracyRisk" ->
        finiteData["SpecialKinematicDegeneracyRisk"],
      "Requirements" -> <|
        "ProblemID" -> problemID,
        "Problem" -> problem,
        "Representation" -> "DirectStandardScalarKiraFamily",
        "DimensionParameters" -> kiraIBPDimensionParameters[problem],
        "KinematicParameters" -> kiraIBPKinematicParameters[problem],
        "KinematicInvariantDimensions" ->
          Lookup[data, "KinematicInvariantDimensions", <||>],
        "PropagatorData" -> propagatorData,
        "TransformEvidence" -> data["TransformEvidence"],
        "IBPBoundaryTerms" -> data["IBPBoundaryTerms"],
        "FiniteField" -> finiteData["Requirements"]
      |>,
      "Reasons" -> reasons
    |>
  ];
  validation = ValidateBackendInputQualificationIR[object];
  If[FailureQ[validation], validation, object]
];

QualifyKiraIBPInput[arguments___] := ibpQualificationFailure[
  "InvalidKiraIBPQualificationInput",
  <|"Arguments" -> HoldForm[{arguments}]|>
];

QualifyBladeIBPInput[
  problem : IBPReductionProblemIR[problemID_, data_Association],
  finiteFieldRequirements_Association
] := Module[
  {
    validated,
    structureReasons,
    finiteRequirements,
    finiteQualification,
    finiteData,
    reasons,
    object,
    validation
  },
  validated = ValidateIBPReductionProblemIR[problem];
  If[FailureQ[validated], Return[validated]];
  structureReasons = ibpQualificationStructureReasons[problem];
  finiteRequirements = Join[
    finiteFieldRequirements,
    <|"Variables" -> {}, "Parameters" -> data["Parameters"]|>
  ];
  finiteQualification = ibpQualificationFiniteFieldQualification[
    problem,
    finiteRequirements
  ];
  If[FailureQ[finiteQualification], Return[finiteQualification]];
  finiteData = finiteQualification[[2]];
  reasons = Join[structureReasons, finiteData["Reasons"]];
  object = BackendInputQualificationIR[
    "BladeIBPReduction",
    <|
      "Status" -> If[reasons === {}, "Eligible", "Ineligible"],
      "CoefficientDomain" -> finiteData["CoefficientDomain"],
      "Denominator" -> finiteData["Denominator"],
      "SpecialKinematicDegeneracyRisk" ->
        finiteData["SpecialKinematicDegeneracyRisk"],
      "Requirements" -> <|
        "ProblemID" -> problemID,
        "Problem" -> problem,
        "Representation" -> "DirectStandardScalarLoopFamily",
        "TransformEvidence" -> data["TransformEvidence"],
        "IBPBoundaryTerms" -> data["IBPBoundaryTerms"],
        "FiniteField" -> finiteData["Requirements"]
      |>,
      "Reasons" -> reasons
    |>
  ];
  validation = ValidateBackendInputQualificationIR[object];
  If[FailureQ[validation], validation, object]
];

QualifyBladeIBPInput[arguments___] := ibpQualificationFailure[
  "InvalidBladeIBPQualificationInput",
  <|"Arguments" -> HoldForm[{arguments}]|>
];

QualifyBladeIntegralTaskInput[
  task : IntegralTaskIR[taskID_, data_Association]
] := Module[{validated, evidence, domain, object, validation, reasons},
  validated = ValidateIntegralTaskIR[task];
  If[FailureQ[validated], Return[validated]];
  evidence = BuildIntegralTaskTransformEvidence[task];
  If[FailureQ[evidence], Return[evidence]];
  domain = ClassifyIntegralTaskCoefficientDomain[task];
  If[FailureQ[domain], Return[domain]];
  reasons = {
    <|
      "Code" -> "IntegralTaskToIBPFamilyProjectionRequired",
      "RequiredTransformKinds" -> {"IBPFamilyProjection"}
    |>
  };
  If[domain[[1]] =!= "RationalFunction",
    reasons = Append[reasons, <|
      "Code" -> "NonRationalIntegralTaskCoefficientDomain",
      "Category" -> domain[[1]],
      "Features" -> domain[[2]]["Features"]
    |>]
  ];
  If[
    AnyTrue[evidence, MatchQ[#, TransformEvidenceIR[_, ev_Association] /;
      ev["Status"] =!= "Qualified"] &],
    reasons = Append[reasons, <|
      "Code" -> "UnqualifiedIBPTransformEvidence",
      "EvidenceIDs" -> Cases[
        evidence,
        TransformEvidenceIR[id_, ev_Association] /; ev["Status"] =!= "Qualified" :> id
      ]
    |>]
  ];
  object = BackendInputQualificationIR[
    "BladeIBPReduction",
    <|
      "Status" -> "Ineligible",
      "CoefficientDomain" -> domain,
      "Denominator" -> Missing["IBPFamilyNotProjected"],
      "SpecialKinematicDegeneracyRisk" -> False,
      "Requirements" -> <|
        "SourceTaskID" -> taskID,
        "SourceTask" -> task,
        "TransformEvidence" -> evidence,
        "RequiredRepresentation" -> "IBPReductionProblemIR"
      |>,
      "Reasons" -> reasons
    |>
  ];
  validation = ValidateBackendInputQualificationIR[object];
  If[FailureQ[validation], validation, object]
];

QualifyBladeIntegralTaskInput[task_] := ibpQualificationFailure[
  "InvalidBladeIntegralTaskQualificationInput",
  <|"Task" -> HoldForm[task]|>
];

QualifyKiraIntegralTaskInput[
  task : IntegralTaskIR[taskID_, _Association],
  finiteFieldRequirements_Association
] := Module[{projection, problem, base, data, object, validation},
  projection = BuildIBPFamilyProjection[task];
  If[FailureQ[projection], Return[projection]];
  problem = IBPFamilyProjectionProblem[projection];
  If[FailureQ[problem], Return[problem]];
  base = QualifyKiraIBPInput[problem, finiteFieldRequirements];
  If[FailureQ[base], Return[base]];
  data = base[[2]];
  object = BackendInputQualificationIR[
    "KiraFireFlyIntegralTask",
    Join[
      data,
      <|
        "Requirements" -> Join[
          data["Requirements"],
          <|
            "SourceTaskID" -> taskID,
            "SourceTask" -> task,
            "Projection" -> projection
          |>
        ]
      |>
    ]
  ];
  validation = ValidateBackendInputQualificationIR[object];
  If[FailureQ[validation], validation, object]
];

QualifyKiraIntegralTaskInput[
  task : IntegralTaskIR[taskID_, _Association]
] := Module[{projection, problem, domain, object, validation},
  projection = BuildIBPFamilyProjection[task];
  If[FailureQ[projection], Return[projection]];
  problem = IBPFamilyProjectionProblem[projection];
  If[FailureQ[problem], Return[problem]];
  domain = ClassifyCoefficientDomain[
    Join[
      {problem[[2]]["Dimension"]},
      Last /@ problem[[2]]["ScalarProducts"],
      Last /@ problem[[2]]["NumericRules"]
    ],
    {},
    problem[[2]]["Parameters"]
  ];
  If[FailureQ[domain], Return[domain]];
  object = BackendInputQualificationIR[
    "KiraFireFlyIntegralTask",
    <|
      "Status" -> "Ineligible",
      "CoefficientDomain" -> domain,
      "Denominator" -> Missing["FiniteFieldRequirementsNotSpecified"],
      "SpecialKinematicDegeneracyRisk" -> False,
      "Requirements" -> <|
        "SourceTaskID" -> taskID,
        "SourceTask" -> task,
        "Projection" -> projection,
        "Problem" -> problem,
        "RequiredInput" -> "finiteFieldRequirements"
      |>,
      "Reasons" -> {<|"Code" -> "KiraFiniteFieldRequirementsRequired"|>}
    |>
  ];
  validation = ValidateBackendInputQualificationIR[object];
  If[FailureQ[validation], validation, object]
];

QualifyKiraIntegralTaskInput[arguments___] := ibpQualificationFailure[
  "InvalidKiraIntegralTaskQualificationInput",
  <|"Arguments" -> HoldForm[{arguments}]|>
];
