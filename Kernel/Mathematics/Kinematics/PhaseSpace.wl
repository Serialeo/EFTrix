ClearAll[
  phaseSpaceBasisTag,
  phaseSpaceLightConeBasisData,
  phaseSpaceLightConeScalarProduct,
  phaseSpaceLightConeProjection,
  phaseSpacePositionNormalize,
  phaseSpaceCutBasisMomenta,
  phaseSpaceMomentumName,
  phaseSpacePlus,
  phaseSpaceTransverseMomentum,
  phaseSpaceMomentumDimension,
  phaseSpaceCutRecord,
  phaseSpaceDomainExpression,
  phaseSpaceCutRecords,
  phaseSpaceCutRecordsWithNames,
  phaseSpaceCoordinateNames,
  phaseSpaceReadableName,
  phaseSpaceExportedNames,
  phaseSpaceExistingCoordinateNames,
  phaseSpaceCoordinateNamesUniqueQ,
  phaseSpaceReplacement,
  phaseSpaceProjectionReplacement,
  phaseSpaceSolvedReplacement,
  phaseSpaceRemovalRules,
  phaseSpaceKinematicRules,
  phaseSpaceVariablesForMomenta,
  phaseSpaceOrderedRecords,
  phaseSpaceConstraintDiagnostic,
  phaseSpaceIRScale,
  phaseSpaceIRLinearCombination,
  phaseSpaceAlgebraSpaceDimension,
  phaseSpaceDimensionEquivalentQ,
  phaseSpaceNumericConstraintCoefficient,
  phaseSpaceLinearConstraintGroupReduce,
  phaseSpaceResolveConstraintSystemOverlaps,
  phaseSpaceConstraintProjectionData,
  phaseSpaceAdditiveTerms,
  phaseSpaceConstraintTermReduction,
  phaseSpaceConstraintReductionSignature,
  phaseSpaceConstraintReduction,
  phaseSpaceRemainingCutBasis,
  phaseSpaceParameterizationData,
  phaseSpaceUnparameterizedData,
  phaseSpaceLinearScalarQ,
  phaseSpacePropagatorPowerQ,
  phaseSpaceOuterFactors,
  phaseSpaceOuterCombination,
  phaseSpaceOuterLinearFunctionals,
  phaseSpaceOuterCombinations,
  phaseSpaceSupportCombination,
  phaseSpaceOuterTerms,
  phaseSpaceMomentumTerms,
  phaseSpaceMomentumCombination,
  phaseSpaceScalarProductTerm,
  phaseSpaceCombineMomenta,
  phaseSpaceInsertOuterMomenta,
  phaseSpaceOuterMomentumData,
  phaseSpaceReduceData,
  phaseSpaceProduct,
  phaseSpacePower,
  phaseSpaceNegative,
  phaseSpaceDataLightConeBasis,
  phaseSpaceScalarReduceWithBasis,
  phaseSpaceTransverseCoefficient,
  phaseSpaceLinearCoefficient,
  phaseSpaceConstraintArgument,
  phaseSpaceTransverseConstraintFactorQ,
  phaseSpaceTransverseConstraintSpace,
  phaseSpaceConstraintSystemData,
  phaseSpaceVariableRecords,
  phaseSpaceEikonalScalarReduce,
  phaseSpaceScalarReduce,
  phaseSpacePlusProjectionRules,
  phaseSpaceResolveConstraints,
  ResolvePhaseSpaceConstraints,
  PhaseSpacePlusProjectionRules,
  ReducePhaseSpaceScalar,
  PhaseSpaceLinearCoefficient
];

phaseSpaceBasisTag[tag_String] := tag;

phaseSpaceBasisTag[tag_Symbol] := SymbolName[Unevaluated[tag]];

phaseSpaceBasisTag[tag_] := ToString[Unevaluated[tag], InputForm];

phaseSpaceLightConeBasisData[basis_Association] := Module[
  {
    projectionDirection,
    conjugateDirection,
    momentumSpace,
    normalization,
    transverseSpace,
    positiveEnergyProjectionDirections,
    dimension
  },
  projectionDirection = Lookup[
    basis,
    "ProjectionDirection",
    Missing["NotSpecified"]
  ];
  conjugateDirection = Lookup[
    basis,
    "ConjugateDirection",
    Missing["NotSpecified"]
  ];
  momentumSpace = Lookup[
    basis,
    "MomentumSpace",
    Missing["NotSpecified"]
  ];
  normalization = Lookup[
    basis,
    "Normalization",
    Missing["NotSpecified"]
  ];
  transverseSpace = Lookup[
    basis,
    "TransverseSpace",
    Missing["NotSpecified"]
  ];
  positiveEnergyProjectionDirections = Lookup[
    basis,
    "PositiveEnergyProjectionDirections",
    {}
  ];
  If[
    MissingQ[projectionDirection] ||
      MissingQ[conjugateDirection] ||
      MissingQ[momentumSpace] ||
      MissingQ[normalization],
    Return[Failure[
      "IncompleteLightConeBasis",
      <|"Basis" -> basis|>
    ]]
  ];
  If[
    ! MatchQ[projectionDirection, IRMomentum[_, _IRAlgebraSpace]] ||
      ! MatchQ[conjugateDirection, IRMomentum[_, _IRAlgebraSpace]] ||
      ! MatchQ[momentumSpace, _IRAlgebraSpace] ||
      ! SameQ[projectionDirection[[2]], momentumSpace] ||
      ! SameQ[conjugateDirection[[2]], momentumSpace] ||
      SameQ[projectionDirection, conjugateDirection] ||
      SameQ[normalization, 0] ||
      SameQ[normalization, IRScalar[0]] ||
      ! ListQ[positiveEnergyProjectionDirections] ||
      ! DuplicateFreeQ[positiveEnergyProjectionDirections] ||
      ! ContainsAll[
        {projectionDirection, conjugateDirection},
        positiveEnergyProjectionDirections
      ],
    Return[Failure[
      "InvalidLightConeBasis",
      <|"Basis" -> basis|>
    ]]
  ];
  dimension = phaseSpaceAlgebraSpaceDimension[momentumSpace];
  If[MissingQ[dimension],
    Return[Failure[
      "LightConeMomentumSpaceDimensionUnavailable",
      <|"MomentumSpace" -> momentumSpace|>
    ]]
  ];
  <|
    "ProjectionDirection" -> projectionDirection,
    "ConjugateDirection" -> conjugateDirection,
    "MomentumSpace" -> momentumSpace,
    "TransverseSpace" -> transverseSpace,
    "Normalization" -> canonicalizeIR[normalization],
    "PositiveEnergyProjectionDirections" ->
      positiveEnergyProjectionDirections,
    "Dimension" -> dimension
  |>
];

phaseSpaceLightConeBasisData[basis_] := Failure[
  "InvalidLightConeBasis",
  <|"Basis" -> basis|>
];

phaseSpaceLightConeScalarProduct[
  left_,
  right_,
  basis_Association
] := Module[{basisData, projectionDirection, conjugateDirection, normalization},
  basisData = phaseSpaceLightConeBasisData[basis];
  If[FailureQ[basisData], Return[$Failed]];
  projectionDirection = basisData["ProjectionDirection"];
  conjugateDirection = basisData["ConjugateDirection"];
  normalization = basisData["Normalization"];
  Which[
    SameQ[left, projectionDirection] && SameQ[right, projectionDirection],
      IRScalar[0],
    SameQ[left, conjugateDirection] && SameQ[right, conjugateDirection],
      IRScalar[0],
    SameQ[left, projectionDirection] && SameQ[right, conjugateDirection],
      normalization,
    SameQ[left, conjugateDirection] && SameQ[right, projectionDirection],
      normalization,
    True,
      $Failed
  ]
];

phaseSpaceLightConeProjection[
  direction_,
  expr_,
  transverseVariables_List,
  basis_Association
] := Module[{basisData, factors, projections, vectorPositions, projection, terms},
  basisData = phaseSpaceLightConeBasisData[basis];
  If[FailureQ[basisData], Return[$Failed]];
  If[
    ! MemberQ[
      {basisData["ProjectionDirection"], basisData["ConjugateDirection"]},
      direction
    ],
    Return[$Failed]
  ];
  Which[
    SameQ[expr, basisData["ProjectionDirection"]] ||
        SameQ[expr, basisData["ConjugateDirection"]],
      phaseSpaceLightConeScalarProduct[direction, expr, basisData],
    MemberQ[transverseVariables, expr],
      IRScalar[0],
    SameQ[expr, IRScalar[0]],
      IRScalar[0],
    Head[expr] === IRSum,
      terms = phaseSpaceLightConeProjection[
          direction,
          #,
          transverseVariables,
          basisData
        ] & /@ expr[[1]];
      If[MemberQ[terms, $Failed], $Failed, canonicalizeIR[IRSum[terms]]],
    Head[expr] === IRProduct,
      factors = expr[[1]];
      projections = phaseSpaceLightConeProjection[
          direction,
          #,
          transverseVariables,
          basisData
        ] & /@ factors;
      vectorPositions = Flatten@Position[
        projections,
        item_ /; item =!= $Failed,
        {1},
        Heads -> False
      ];
      If[Length[vectorPositions] =!= 1, Return[$Failed]];
      projection = projections[[First[vectorPositions]]];
      canonicalizeIR[IRProduct[{
        IRProduct[Delete[factors, First[vectorPositions]]],
        projection
      }]],
    True,
      $Failed
  ]
];

phaseSpacePositionNormalize[expression_] := expression /. {
  IRPositionDifference[position_, IRScalar[0]] :> position,
  IRPositionDifference[position_, 0] :> position
};

phaseSpaceCutBasisMomenta[data_Association] := DeleteDuplicates@Cases[
  Lookup[data, "CutMomentumBasis", {}],
  MomentumBasisElement[_, momentum_] :> momentum,
  Infinity
];

phaseSpaceMomentumName[IRMomentum[IRDummyMomentum[name_String], _]] :=
  Last[StringSplit[name, "."]];

phaseSpaceMomentumName[IRMomentum[IRDummyMomentum[name_List], _]] :=
  StringJoin[ToString /@ Flatten[name]];

phaseSpaceMomentumName[IRMomentum[IRDummyMomentum[name_Symbol], _]] :=
  SymbolName[Unevaluated[name]];

phaseSpaceMomentumName[IRMomentum[IRDummyMomentum[name_], _]] :=
  ToString[Unevaluated[name], InputForm];

phaseSpaceMomentumName[_] := $Failed;

phaseSpacePlus[momentum_] := IRPhaseSpacePlus[phaseSpaceMomentumName[momentum]];

phaseSpaceTransverseMomentum[
  momentum : IRMomentum[IRDummyMomentum[name_], space_]
] := IRMomentum[IRDummyMomentum[phaseSpaceMomentumName[momentum] <> "Perp"], space];

phaseSpaceMomentumDimension[
  IRMomentum[_, space_IRAlgebraSpace]
] := phaseSpaceAlgebraSpaceDimension[space];

phaseSpaceMomentumDimension[_] := Missing["NotSpecified"];

phaseSpaceCutRecord[expression_, momentum_] := Module[
  {shells, thetas, name, mass, dimension},
  shells = DeleteDuplicates@Cases[
    expression,
    IROnShellDelta[momentum, shellMass_] :> shellMass,
    Infinity
  ];
  thetas = Cases[
    expression,
    IRPositiveEnergyTheta[momentum] :> momentum,
    Infinity
  ];
  name = phaseSpaceMomentumName[momentum];
  dimension = phaseSpaceMomentumDimension[momentum];
  If[
    Length[shells] =!= 1 || thetas === {} || name === $Failed ||
      MissingQ[dimension],
    Nothing,
    mass = First[shells];
    <|
      "Momentum" -> momentum,
      "Mass" -> mass,
      "Name" -> name,
      "Plus" -> phaseSpacePlus[momentum],
      "TransverseMomentum" -> phaseSpaceTransverseMomentum[momentum],
      "Dimension" -> dimension
    |>
  ]
];

(* A zero numerator does not erase the integration domain.  The current Bare
   object carries only the compact canonical domain expression needed for that
   case; no pre-reduction algebra tree is retained or reconstructed here. *)
phaseSpaceDomainExpression[IRScalar[0], data_Association] :=
  data["IntegrationDomainExpression"];
phaseSpaceDomainExpression[expression_, _Association] := expression;

phaseSpaceCutRecords[expression_, data_Association] :=
  phaseSpaceCutRecordsWithNames[
    expression, data, phaseSpaceExistingCoordinateNames[data]
  ];

phaseSpaceCutRecordsWithNames[
  expression_, data_Association, existingNames_List
] := Module[
  {records},
  records = DeleteCases[
    phaseSpaceCutRecord[phaseSpaceDomainExpression[expression, data], #] & /@
      phaseSpaceCutBasisMomenta[data],
    Nothing
  ];
  If[
    DuplicateFreeQ[records[[All, "Name"]]] &&
      phaseSpaceCoordinateNamesUniqueQ[records, existingNames],
    records,
    {}
  ]
];

phaseSpaceCoordinateNames[records_List] := Flatten[
  ({#1["Name"] <> "Plus", #1["Name"] <> "Perp"} &) /@ records
];

phaseSpaceReadableName[name_String] := Last[StringSplit[name, "."]];

phaseSpaceReadableName[parts_List] := StringJoin[ToString /@ Flatten[parts]];

phaseSpaceReadableName[name_Symbol] := SymbolName[Unevaluated[name]];

phaseSpaceReadableName[_?NumberQ] := $Failed;

phaseSpaceReadableName[value_] := ToString[Unevaluated[value], InputForm];

phaseSpaceExportedNames[expr_] := DeleteCases[
  Join[
    Cases[
      expr,
      IRMomentum[IRDummyMomentum[name_], _] :>
        phaseSpaceReadableName[name],
      Infinity
    ],
    Cases[
      expr,
      IRMomentum[IRExternalMomentum[name_], _] :>
        phaseSpaceReadableName[name],
      Infinity
    ],
    Cases[
      expr,
      IRPhaseSpacePlus[name_] :>
        phaseSpaceReadableName[name] <> "Plus",
      Infinity
    ],
    Cases[
      expr,
      IRScalar[value_Symbol] :> phaseSpaceReadableName[value],
      Infinity
    ]
  ],
  $Failed
];

(* Existing names depend on the complete original data, not on one additive
   term or its recovered domain. Reuse this list only within the current call. *)
phaseSpaceExistingCoordinateNames[data_Association] := DeleteDuplicates@Join[
  DeleteCases[
    phaseSpaceMomentumName /@ Lookup[data, "IntegrationMomenta", {}],
    $Failed
  ],
  phaseSpaceExportedNames[{
    data["Expression"],
    Lookup[data, "Parameters", <||>],
    Lookup[data, "KinematicRules", {}]
  }]
];

phaseSpaceCoordinateNamesUniqueQ[records_List, existingNames_List] := Module[
  {coordinateNames},
  coordinateNames = phaseSpaceCoordinateNames[records];
  DuplicateFreeQ[coordinateNames] &&
    Intersection[coordinateNames, existingNames] === {}
];

phaseSpaceReplacement[record_Association, basis_Association] := Module[
  {
    momentum,
    mass,
    plus,
    transverse,
    space,
    transverseSquare,
    projectionDirection,
    conjugateDirection,
    normalization
  },
  momentum = record["Momentum"];
  mass = record["Mass"];
  plus = record["Plus"];
  transverse = record["TransverseMomentum"];
  space = momentum[[2]];
  projectionDirection = basis["ProjectionDirection"];
  conjugateDirection = basis["ConjugateDirection"];
  normalization = basis["Normalization"];
  transverseSquare = IRScalarProduct[
    space,
    transverse,
    transverse
  ];
  momentum -> IRSum[{
    IRProduct[{
      IRScalar[1/2],
      IRPower[plus, IRScalar[-1]],
      IRSum[{
        IRPower[mass, IRScalar[2]],
        IRProduct[{IRScalar[-1], transverseSquare}]
      }],
      projectionDirection
    }],
    IRProduct[{
      IRPower[normalization, IRScalar[-1]],
      plus,
      conjugateDirection
    }],
    transverse
  }]
];

(* The momentum chart composed with the solved coordinates, so a coordinate
   fixed to zero leaves no zero-vector products behind. *)
phaseSpaceSolvedReplacement[record_Association, basis_Association, coordinateRules_List] :=
  With[{rule = phaseSpaceReplacement[record, basis]},
    rule[[1]] -> canonicalizeIR[rule[[2]] /. coordinateRules]];

phaseSpaceProjectionReplacement[record_Association] := With[
  {
    momentum = record["Momentum"],
    transverseMomentum = record["TransverseMomentum"]
  },
  (IRTensor[
    "TransverseMomentumProjection",
    {},
    {projectedMomentum_},
    properties_Association
  ] /; SameQ[projectedMomentum, momentum]) :> IRTensor[
    "TransverseMomentumProjection",
    {},
    {transverseMomentum},
    properties
  ]
];

phaseSpaceRemovalRules[record_Association] := Module[{momentum},
  momentum = record["Momentum"];
  {
    IROnShellDelta[momentum, _] -> IRScalar[1],
    IRPositiveEnergyTheta[momentum] -> IRScalar[1],
    IRTensor[
      "DifferentialMomentumMeasure",
      {},
      {momentum},
      _Association
    ] -> IRScalar[1]
  }
];

phaseSpaceKinematicRules[record_Association, basis_Association] := Module[
  {transverse, space, projectionDirection, conjugateDirection, normalization},
  transverse = record["TransverseMomentum"];
  space = basis["MomentumSpace"];
  projectionDirection = basis["ProjectionDirection"];
  conjugateDirection = basis["ConjugateDirection"];
  normalization = basis["Normalization"];
  {
    IRScalarProduct[space, transverse, projectionDirection] -> IRScalar[0],
    IRScalarProduct[space, transverse, conjugateDirection] -> IRScalar[0],
    IRScalarProduct[space, projectionDirection, transverse] -> IRScalar[0],
    IRScalarProduct[space, conjugateDirection, transverse] -> IRScalar[0],
    IRScalarProduct[space, projectionDirection, projectionDirection] -> IRScalar[0],
    IRScalarProduct[space, conjugateDirection, conjugateDirection] -> IRScalar[0],
    IRScalarProduct[space, projectionDirection, conjugateDirection] -> normalization,
    IRScalarProduct[space, conjugateDirection, projectionDirection] -> normalization
  }
];

phaseSpaceVariablesForMomenta[
  integrationMomenta_List,
  records_List
] := Module[{recordByMomentum},
  recordByMomentum = Association[
    Function[record,
      record["Momentum"] -> record
    ] /@ records
  ];
  Flatten[Function[momentum,
    If[
      KeyExistsQ[recordByMomentum, momentum],
      With[{record = recordByMomentum[momentum]}, {
        IRIntegrationVariable[
          record["Plus"],
          IRScalar[1],
          "Positive"
        ],
        IRIntegrationVariable[
          record["TransverseMomentum"],
          IRSum[{record["Dimension"], IRScalar[-2]}],
          "Full"
        ]
      }],
      {IRIntegrationVariable[
        momentum,
        phaseSpaceMomentumDimension[momentum],
        "Full"
      ]}
    ]
  ] /@ integrationMomenta]
];

phaseSpaceOrderedRecords[integrationMomenta_List, records_List] := Module[
  {orderedMomenta},
  orderedMomenta = Join[
    Select[integrationMomenta, MemberQ[records[[All, "Momentum"]], #] &],
    records[[All, "Momentum"]]
  ];
  Function[momentum,
    First@Select[records, SameQ[#1["Momentum"], momentum] &]
  ] /@ DeleteDuplicates[orderedMomenta]
];

phaseSpaceConstraintDiagnostic[code_String, message_String, data_: <||>] :=
  Join[<|"Code" -> code, "Message" -> message|>, data];

phaseSpaceIRScale[0, _] := IRScalar[0];

phaseSpaceIRScale[1, expression_] := expression;

phaseSpaceIRScale[coefficient_, expression_] := canonicalizeIR[
  IRProduct[{IRScalar[coefficient], expression}]
];

phaseSpaceIRLinearCombination[coefficients_List, expressions_List] :=
  canonicalizeIR[IRSum@MapThread[phaseSpaceIRScale, {
    coefficients,
    expressions
  }]];

phaseSpaceAlgebraSpaceDimension[
  IRAlgebraSpace[_, properties_Association]
] := Lookup[properties, "Dimension", Missing["NotSpecified"]];

phaseSpaceAlgebraSpaceDimension[_] := Missing["NotSpecified"];

phaseSpaceDimensionEquivalentQ[space_, dimension_] := Module[
  {spaceDimension, left, right},
  spaceDimension = phaseSpaceAlgebraSpaceDimension[space];
  If[MissingQ[spaceDimension], Return[False]];
  left = coefficientDomainToOrdinary[spaceDimension];
  right = coefficientDomainToOrdinary[dimension];
  ! MissingQ[left] && ! MissingQ[right] &&
    TrueQ[Together[left - right] === 0]
];

phaseSpaceNumericConstraintCoefficient[value_Integer] := value;

phaseSpaceNumericConstraintCoefficient[value_Rational] := value;

phaseSpaceNumericConstraintCoefficient[IRScalar[value_Integer]] := value;

phaseSpaceNumericConstraintCoefficient[IRScalar[value_Rational]] := value;

phaseSpaceNumericConstraintCoefficient[_] := $Failed;

phaseSpaceLinearConstraintGroupReduce[
  constraints_List,
  variableRecords_List
] := Module[
  {
    rows, targets, sources, role, dimension, rank, leftNullSpace,
    compatibilityConditions, inconsistentConditionQ, reducedRows, pivots,
    freeColumns, pivotMatrix, determinant, inverse, freeVariables,
    rightHandSides, solutions, coordinateRules, jacobian, thetaFactors
  },
  rows = Lookup[constraints, "CoefficientRow", {}];
  targets = Lookup[constraints, "Target", IRScalar[0]];
  sources = Lookup[constraints, "Source", Missing["NotSpecified"]];
  role = Lookup[First[constraints], "Role", Missing["NotSpecified"]];
  dimension = Lookup[
    First[constraints],
    "CoordinateDimension",
    Missing["NotSpecified"]
  ];
  If[
    rows === {} || variableRecords === {} ||
      ! MatrixQ[rows, MatchQ[#, _Integer | _Rational] &] ||
      ! SameQ @@ (Length /@ rows) ||
      Length[First[rows]] =!= Length[variableRecords],
    Return[<|
      "Status" -> "Unreduced",
      "Role" -> role,
      "CoordinateDimension" -> dimension,
      "Rank" -> Missing["NotComputed"],
      "ConstraintCount" -> Length[constraints],
      "VariableCount" -> Length[variableRecords],
      "EliminatedConstraints" -> {},
      "ResidualConstraints" -> sources,
      "CoordinateRules" -> {},
      "EliminatedCoordinates" -> {},
      "JacobianFactors" -> {},
      "ThetaFactors" -> {},
      "Diagnostics" -> {phaseSpaceConstraintDiagnostic[
        "LinearConstraintMatrixUnavailable",
        "The constraint coefficients do not form an exact linear matrix with a known coordinate basis."
      ]}
    |>]
  ];
  rank = MatrixRank[rows];
  If[rank =!= Length[constraints],
    leftNullSpace = NullSpace[Transpose[rows]];
    compatibilityConditions = canonicalizeIR[
        phaseSpaceIRLinearCombination[#, targets]
      ] & /@ leftNullSpace;
    inconsistentConditionQ = AnyTrue[
      compatibilityConditions,
      MatchQ[#, IRScalar[value_?NumberQ] /; value =!= 0] &
    ];
    Return[<|
      "Status" -> "Unreduced",
      "Role" -> role,
      "CoordinateDimension" -> dimension,
      "Rank" -> rank,
      "ConstraintCount" -> Length[constraints],
      "VariableCount" -> Length[variableRecords],
      "CompatibilityConditions" -> compatibilityConditions,
      "EliminatedConstraints" -> {},
      "ResidualConstraints" -> sources,
      "CoordinateRules" -> {},
      "EliminatedCoordinates" -> {},
      "JacobianFactors" -> {},
      "ThetaFactors" -> {},
      "Diagnostics" -> {phaseSpaceConstraintDiagnostic[
        If[inconsistentConditionQ,
          "LinearConstraintSystemInconsistent",
          "LinearConstraintSystemRankDeficient"
        ],
        If[inconsistentConditionQ,
          "The coupled constraints have an established nonzero compatibility condition and were not eliminated.",
          "The coupled constraints are not independent; their distributional Jacobian is not inferred."
        ],
        <|"CompatibilityConditions" -> compatibilityConditions|>
      ]}
    |>]
  ];
  reducedRows = RowReduce[rows];
  pivots = (First@FirstPosition[
      #,
      value_?NumberQ /; value =!= 0,
      Missing["NotFound"],
      {1}
    ] &) /@ reducedRows;
  freeColumns = Complement[Range[Length[variableRecords]], pivots];
  pivotMatrix = rows[[All, pivots]];
  determinant = Det[pivotMatrix];
  If[! MatchQ[determinant, _Integer | _Rational] || determinant === 0,
    Return[<|
      "Status" -> "Unreduced",
      "Role" -> role,
      "CoordinateDimension" -> dimension,
      "Rank" -> rank,
      "ConstraintCount" -> Length[constraints],
      "VariableCount" -> Length[variableRecords],
      "EliminatedConstraints" -> {},
      "ResidualConstraints" -> sources,
      "CoordinateRules" -> {},
      "EliminatedCoordinates" -> {},
      "JacobianFactors" -> {},
      "ThetaFactors" -> {},
      "Diagnostics" -> {phaseSpaceConstraintDiagnostic[
        "LinearConstraintJacobianUnavailable",
        "The selected independent coordinates do not have an established exact nonzero Jacobian."
      ]}
    |>]
  ];
  inverse = Inverse[pivotMatrix];
  freeVariables = Lookup[variableRecords[[freeColumns]], "Variable", {}];
  rightHandSides = MapThread[
    phaseSpaceIRLinearCombination[
      Join[{1}, -#1],
      Join[{#2}, freeVariables]
    ] &,
    {rows[[All, freeColumns]], targets}
  ];
  solutions = phaseSpaceIRLinearCombination[#, rightHandSides] & /@ inverse;
  coordinateRules = Thread[
    Lookup[variableRecords[[pivots]], "Variable"] -> solutions
  ];
  jacobian = Which[
    determinant === 1 || determinant === -1,
      IRScalar[1],
    role === "Transverse" && ! MissingQ[dimension],
      canonicalizeIR[IRPower[
        IRAbs[IRScalar[determinant]],
        canonicalizeIR[IRProduct[{IRScalar[-1], dimension}]]
      ]],
    role === "Plus",
      canonicalizeIR[IRPower[
        IRAbs[IRScalar[determinant]],
        IRScalar[-1]
      ]],
    True,
      Missing["NotAvailable"]
  ];
  If[MissingQ[jacobian],
    Return[<|
      "Status" -> "Unreduced",
      "Role" -> role,
      "CoordinateDimension" -> dimension,
      "Rank" -> rank,
      "ConstraintCount" -> Length[constraints],
      "VariableCount" -> Length[variableRecords],
      "EliminatedConstraints" -> {},
      "ResidualConstraints" -> sources,
      "CoordinateRules" -> {},
      "EliminatedCoordinates" -> {},
      "JacobianFactors" -> {},
      "ThetaFactors" -> {},
      "Diagnostics" -> {phaseSpaceConstraintDiagnostic[
        "LinearConstraintJacobianUnavailable",
        "The coordinate role does not determine the power of the constraint Jacobian."
      ]}
    |>]
  ];
  thetaFactors = If[
    role === "Plus",
    IRTheta /@ solutions,
    {}
  ];
  <|
    "Status" -> "Accepted",
    "Role" -> role,
    "CoordinateDimension" -> dimension,
    "Rank" -> rank,
    "ConstraintCount" -> Length[constraints],
    "VariableCount" -> Length[variableRecords],
    "PivotColumns" -> pivots,
    "FreeColumns" -> freeColumns,
    "PivotDeterminant" -> determinant,
    "EliminatedConstraints" -> sources,
    "ResidualConstraints" -> {},
    "CoordinateRules" -> coordinateRules,
    "EliminatedCoordinates" -> First /@ coordinateRules,
    "JacobianFactors" -> {jacobian},
    "ThetaFactors" -> thetaFactors,
    "Diagnostics" -> {}
  |>
];

phaseSpaceResolveConstraintSystemOverlaps[systems_List] := Module[
  {acceptedCoordinates, repeatedCoordinates},
  acceptedCoordinates = Flatten@Lookup[
    Select[systems, Lookup[#, "Status", "Unreduced"] === "Accepted" &],
    "EliminatedCoordinates",
    {}
  ];
  repeatedCoordinates = DeleteDuplicates@Cases[
    Tally[acceptedCoordinates],
    {coordinate_, count_} /; count > 1 :> coordinate
  ];
  If[repeatedCoordinates === {}, Return[systems]];
  Function[system,
    If[
      Intersection[
        Lookup[system, "EliminatedCoordinates", {}],
        repeatedCoordinates
      ] === {},
      system,
      Join[
        KeyDrop[
          system,
          {
            "PivotColumns",
            "FreeColumns",
            "PivotDeterminant",
            "CompatibilityConditions"
          }
        ],
        <|
          "Status" -> "Unreduced",
          "EliminatedConstraints" -> {},
          "ResidualConstraints" -> Lookup[
            system,
            "EliminatedConstraints",
            {}
          ],
          "CoordinateRules" -> {},
          "EliminatedCoordinates" -> {},
          "JacobianFactors" -> {},
          "ThetaFactors" -> {},
          "Diagnostics" -> Join[
            Lookup[system, "Diagnostics", {}],
            {phaseSpaceConstraintDiagnostic[
              "OverlappingConstraintProjectionSystems",
              "Independent projection groups selected the same integration coordinate; no cross-group Jacobian is inferred.",
              <|"Coordinates" -> Intersection[
                Lookup[system, "EliminatedCoordinates", {}],
                repeatedCoordinates
              ]|>
            ]}
          ]
        |>
      ]
    ]
  ] /@ systems
];

phaseSpaceConstraintProjectionData[
  constraint : IRCutStateConstraintDelta[
    _,
    projection : CutStateLightConeProjection[direction_],
    target_,
    momenta_List
  ],
  records_List,
  basis_Association
] := Module[{variableRecords, targetExpression, targetDependencies},
  If[
    ! SameQ[direction, basis["ProjectionDirection"]],
    Return[Missing["Unsupported"]]
  ];
  variableRecords = (<|
      "Variable" -> #1["Plus"],
      "Role" -> "Plus",
      "CoordinateDimension" -> IRScalar[1],
      "SourceMomentum" -> #1["Momentum"]
    |> &) /@ records;
  If[
    momenta === {} ||
      ! AllTrue[momenta, MemberQ[records[[All, "Momentum"]], #] &],
    Return[Missing["Unsupported"]]
  ];
  targetExpression = cutStateTargetExpression[target];
  targetDependencies = Join[
    Lookup[records, "Plus", {}],
    Lookup[records, "TransverseMomentum", {}],
    Lookup[records, "Momentum", {}]
  ];
  If[
    AnyTrue[targetDependencies, ! FreeQ[targetExpression, #] &],
    Return[Missing["Unsupported"]]
  ];
  <|
    "Source" -> constraint,
    "Projection" -> projection,
    "GroupKey" -> {"Plus", direction},
    "Role" -> "Plus",
    "CoordinateDimension" -> IRScalar[1],
    "VariableRecords" -> variableRecords,
    "CoefficientRow" -> (Count[momenta, #1["Momentum"]] & /@ records),
    "Target" -> targetExpression
  |>
];

phaseSpaceConstraintProjectionData[
  constraint : IRCutStateConstraintDelta[
    _,
    projection : CutStateTransverseProjection[space_IRAlgebraSpace],
    target_,
    momenta_List
  ],
  records_List,
  basis_Association
] := Module[
  {variableRecords, dimension, targetExpression, targetDependencies},
  If[
    records === {} || momenta === {} ||
      ! AllTrue[momenta, MemberQ[records[[All, "Momentum"]], #] &] ||
      ! AllTrue[
        records,
        SameQ[Lookup[#, "Momentum"][[2]], basis["MomentumSpace"]] &
      ],
    Return[Missing["Unsupported"]]
  ];
  dimension = IRSum[{First[records]["Dimension"], IRScalar[-2]}];
  If[
    ! phaseSpaceDimensionEquivalentQ[space, dimension] ||
      ! SameQ @@ (Lookup[records, "Dimension", Missing["NotSpecified"]]),
    Return[Missing["Unsupported"]]
  ];
  variableRecords = (<|
      "Variable" -> #1["TransverseMomentum"],
      "Role" -> "Transverse",
      "CoordinateDimension" -> dimension,
      "SourceMomentum" -> #1["Momentum"]
    |> &) /@ records;
  targetExpression = cutStateTargetExpression[target];
  targetDependencies = Join[
    Lookup[records, "Plus", {}],
    Lookup[records, "TransverseMomentum", {}],
    Lookup[records, "Momentum", {}]
  ];
  If[
    AnyTrue[targetDependencies, ! FreeQ[targetExpression, #] &],
    Return[Missing["Unsupported"]]
  ];
  <|
    "Source" -> constraint,
    "Projection" -> projection,
    "GroupKey" -> {"Transverse", space},
    "Role" -> "Transverse",
    "CoordinateDimension" -> dimension,
    "VariableRecords" -> variableRecords,
    "CoefficientRow" -> (Count[momenta, #1["Momentum"]] & /@ records),
    "Target" -> targetExpression
  |>
];

phaseSpaceConstraintProjectionData[___] := Missing["Unsupported"];

phaseSpaceAdditiveTerms[IRSum[terms_List]] := terms;

phaseSpaceAdditiveTerms[expression_] := {expression};

phaseSpaceConstraintTermReduction[
  expression_,
  integrationMomenta_List,
  records_List,
  basis_Association
] := Module[
  {
    constraints, orderedRecords, projectionData, supportedData,
    unsupportedConstraints, groupedData, systems, eliminatedConstraints,
    residualConstraints, coordinateRules, eliminatedCoordinates,
    jacobianFactors, thetaFactors, expansionRules, diagnostics, status
  },
  constraints = Sort@Cases[
    expression,
    constraint_IRCutStateConstraintDelta :> constraint,
    Infinity
  ];
  orderedRecords = phaseSpaceOrderedRecords[integrationMomenta, records];
  projectionData = phaseSpaceConstraintProjectionData[
      #,
      orderedRecords,
      basis
    ] & /@ constraints;
  supportedData = DeleteCases[projectionData, _Missing];
  unsupportedConstraints = Pick[constraints, MissingQ /@ projectionData];
  groupedData = GatherBy[supportedData, Lookup[#, "GroupKey"] &];
  systems = Function[group,
      phaseSpaceLinearConstraintGroupReduce[
        group,
        Lookup[First[group], "VariableRecords", {}]
      ]
    ] /@ groupedData;
  systems = phaseSpaceResolveConstraintSystemOverlaps[systems];
  eliminatedConstraints = Flatten@Lookup[
    systems,
    "EliminatedConstraints",
    {}
  ];
  residualConstraints = Join[
    unsupportedConstraints,
    Flatten@Lookup[systems, "ResidualConstraints", {}]
  ];
  coordinateRules = Flatten@Lookup[systems, "CoordinateRules", {}];
  eliminatedCoordinates = Flatten@Lookup[
    systems,
    "EliminatedCoordinates",
    {}
  ];
  jacobianFactors = DeleteCases[
    Flatten@Lookup[systems, "JacobianFactors", {}],
    IRScalar[1]
  ];
  thetaFactors = Flatten@Lookup[systems, "ThetaFactors", {}];
  diagnostics = Join[
    Flatten@Lookup[systems, "Diagnostics", {}],
    If[unsupportedConstraints === {}, {}, {phaseSpaceConstraintDiagnostic[
      "UnsupportedCutStateConstraint",
      "At least one cut-state constraint does not match a known linear coordinate projection and remains explicit.",
      <|"Constraints" -> unsupportedConstraints|>
    ]}]
  ];
  status = Which[
    constraints === {}, "NotRequired",
    residualConstraints === {}, "Accepted",
    True, "Unreduced"
  ];
  expansionRules = Function[constraint,
    constraint -> If[
      MemberQ[eliminatedConstraints, constraint],
      IRScalar[1],
      cutStateConstraintDeltaExpression[constraint]
    ]
  ] /@ constraints;
  <|
    "Status" -> status,
    "OriginalConstraints" -> constraints,
    "EliminatedConstraints" -> eliminatedConstraints,
    "ResidualConstraints" -> residualConstraints,
    "ConstraintExpansionRules" -> expansionRules,
    "CoordinateRules" -> coordinateRules,
    "EliminatedCoordinates" -> eliminatedCoordinates,
    "JacobianFactors" -> jacobianFactors,
    "ThetaFactors" -> thetaFactors,
    "Systems" -> systems,
    "Diagnostics" -> diagnostics
  |>
];

phaseSpaceConstraintReductionSignature[reduction_Association] := KeyTake[
  reduction,
  {
    "Status",
    "OriginalConstraints",
    "EliminatedConstraints",
    "ResidualConstraints",
    "CoordinateRules",
    "EliminatedCoordinates",
    "JacobianFactors",
    "ThetaFactors"
  }
];

phaseSpaceConstraintReduction[
  expression_,
  integrationMomenta_List,
  records_List,
  basis_Association
] := Module[
  {
    terms, termReductions, signatures, commonReduction, constraints,
    expansionRules
  },
  terms = phaseSpaceAdditiveTerms[expression];
  termReductions = phaseSpaceConstraintTermReduction[
      #,
      integrationMomenta,
      records,
      basis
    ] & /@ terms;
  If[Length[termReductions] === 1, Return[Join[First[termReductions],
    <|"TopLevelTermCount" -> 1, "TermReductions" -> termReductions|>]]];
  signatures = phaseSpaceConstraintReductionSignature /@ termReductions;
  If[SameQ @@ signatures,
    commonReduction = First[termReductions];
    Return[Join[
      commonReduction,
      <|
        "TopLevelTermCount" -> Length[terms],
        "TermReductions" -> termReductions
      |>
    ]]
  ];
  constraints = Flatten@Lookup[termReductions, "OriginalConstraints", {}];
  expansionRules = Function[constraint,
      constraint -> cutStateConstraintDeltaExpression[constraint]
    ] /@ constraints;
  <|
    "Status" -> "Unreduced",
    "OriginalConstraints" -> constraints,
    "EliminatedConstraints" -> {},
    "ResidualConstraints" -> constraints,
    "ConstraintExpansionRules" -> expansionRules,
    "CoordinateRules" -> {},
    "EliminatedCoordinates" -> {},
    "JacobianFactors" -> {},
    "ThetaFactors" -> {},
    "Systems" -> {},
    "TopLevelTermCount" -> Length[terms],
    "TermReductions" -> termReductions,
    "Diagnostics" -> {phaseSpaceConstraintDiagnostic[
      "TopLevelConstraintSystemsDiffer",
      "Top-level additive terms require different constraint reductions; no shared coordinate substitution or distributional Jacobian is applied."
    ]}
  |>
];

phaseSpaceRemainingCutBasis[data_Association, records_List] := Module[
  {reducedMomenta},
  reducedMomenta = records[[All, "Momentum"]];
  DeleteCases[
    Lookup[data, "CutMomentumBasis", {}],
    MomentumBasisElement[_, momentum_] /; MemberQ[reducedMomenta, momentum]
  ]
];

phaseSpaceParameterizationData[
  record_Association,
  basis_Association,
  coordinateRules_List,
  eliminatedCoordinates_List
] := Module[
  {plus, transverse, momentumRule, jacobian},
  plus = record["Plus"];
  transverse = record["TransverseMomentum"];
  momentumRule = phaseSpaceSolvedReplacement[record, basis, coordinateRules];
  jacobian = IRProduct[{
    IRScalar[1/2],
    IRPower[plus, IRScalar[-1]]
  }] /. coordinateRules;
  <|
    "OriginalMomentum" -> record["Momentum"],
    "LightConeBasis" -> basis,
    "Mass" -> record["Mass"],
    "Dimension" -> record["Dimension"],
    "PlusVariable" -> plus,
    "PlusDomain" -> "Positive",
    "PlusEliminatedQ" -> MemberQ[eliminatedCoordinates, plus],
    "PlusSolution" -> (plus /. coordinateRules),
    "TransverseVariable" -> transverse,
    "TransverseDimension" -> IRSum[{
      record["Dimension"],
      IRScalar[-2]
    }],
    "TransverseDomain" -> "Full",
    "TransverseEliminatedQ" ->
      MemberQ[eliminatedCoordinates, transverse],
    "TransverseSolution" -> (transverse /. coordinateRules),
    "MomentumRule" -> momentumRule,
    "JacobianFactor" -> jacobian
  |>
];

(* An unchanged momentum domain is an explicit mathematical result. Missing
   cut coordinates or residual constraints are never interpreted as no work. *)
phaseSpaceUnparameterizedData[data_Association, diagnostics_List] := Module[
  {domain, constraints, support, status, basis, positiveDirections},
  domain = phaseSpaceDomainExpression[data["Expression"], data];
  constraints = DeleteDuplicates@Cases[domain,
    constraint_IRCutStateConstraintDelta :> constraint, {0, Infinity}];
  support = DeleteDuplicates@Join[
    cutStateConstraintDeltaExpression /@ constraints,
    Cases[domain, _IRTheta, {0, Infinity}]
  ];
  status = If[data["CutMomentumBasis"] === {} && constraints === {} && diagnostics === {},
    "NotRequired", "Unreduced"];
  basis = Lookup[data, "LightConeBasis", <||>];
  positiveDirections = If[
    AssociationQ[basis],
    Lookup[basis, "PositiveEnergyProjectionDirections", {}],
    {}
  ];
  Join[data, <|"OnShellPhaseSpaceReduction" -> <|
    "ReductionApplied" -> False,
    "Status" -> status,
    "OriginalConstraints" -> constraints,
    "EliminatedConstraints" -> {},
    "ResidualConstraints" -> constraints,
    "Parameterizations" -> {},
    "JacobianFactors" -> {},
    "ConstraintJacobianFactors" -> {},
    "SupportFactors" -> support,
    "ResidualConstraintFactors" -> (cutStateConstraintDeltaExpression /@ constraints),
    "CoordinateRules" -> {},
    "EliminatedCoordinates" -> {},
    "Systems" -> {},
    "TopLevelTermCount" -> Length[phaseSpaceAdditiveTerms[domain]],
    "TermReductions" -> {},
    "PositiveEnergyProjectionDirections" -> positiveDirections,
    "Diagnostics" -> diagnostics
  |> |>]
];

(* R1 measurement separation.  Every non-rational factor of an integrand
   (constraint delta, exponential, theta, non-integer power, other special
   function) depends on cut momenta only through linear combinations read from
   its actual arguments.  A single cut momentum in such a combination becomes an
   outer momentum; a sum S of several becomes a transfer momentum P_S, inserted
   exactly as 1 = Integral d^D P_S delta^D(P_S - sum S) and integrated against
   one unobserved member of S.  The remaining cut momenta stay covariant family
   lines.  Nothing is parameterized here. *)
(* A non-integer power of one propagator-like scalar (a single linear
   scalar product or denominator, up to a cut-free factor) is a family line
   with a symbolic base power; it does not by itself make a momentum outer. *)
(* v.x with one fixed vector v, or a sum of such terms with the same v. *)
phaseSpaceLinearScalarQ[expression_, cuts_List] := Module[{terms, vectors},
  terms = If[MatchQ[expression, IRSum[_List]], expression[[1]], {expression}];
  vectors = Map[Function[term, Module[{factors, products},
    factors = If[MatchQ[term, IRProduct[_List]], term[[1]], {term}];
    products = Cases[factors, _IRScalarProduct];
    If[Length[products] =!= 1 || ! FreeQ[DeleteCases[factors, First[products]], _IRMomentum],
      $Failed,
      With[{sides = List @@ Rest[First[products]]},
        If[Count[sides, side_ /; ! FreeQ[side, Alternatives @@ cuts]] === 1,
          SelectFirst[sides, FreeQ[#, Alternatives @@ cuts] &], $Failed]]]]], terms];
  FreeQ[vectors, $Failed] && SameQ @@ vectors
];

phaseSpacePropagatorPowerQ[IRPower[base_, _], cuts_List] := Module[{factors, dependent, inner},
  factors = If[MatchQ[base, IRProduct[_List]], base[[1]], {base}];
  dependent = Select[factors, ! FreeQ[#, Alternatives @@ cuts] &];
  If[Length[dependent] =!= 1, Return[False, Module]];
  inner = First[dependent] /. IRPower[x_, -1 | IRScalar[-1]] :> x;
  MatchQ[inner, _IRPropagatorDenominator | _IRScalarPropagatorDenominator |
      IRTensor[_, _List, _List, KeyValuePattern["AlgebraRole" -> ("LinearDenominator" | "ScalarDenominator")]]] ||
    phaseSpaceLinearScalarQ[inner, cuts]
];

phaseSpaceOuterFactors[expression_, cuts_List] := DeleteDuplicates@Cases[
  expression,
  factor : (_IRExp | _IRTheta | _IRCutStateConstraintDelta | _IRDelta | _IRAbs |
      _IRLog | _IRBesselJ | _IRBesselK |
      (power : IRPower[_, exponent_ /; ! IntegerQ[exponent] &&
        ! IntegerQ[coefficientDomainToOrdinary[exponent]]] /;
          ! phaseSpacePropagatorPowerQ[power, cuts])) /;
    ! FreeQ[factor, Alternatives @@ cuts],
  {0, Infinity}
];

(* The cut momenta of one momentum-valued argument; a combination with unequal
   coefficients is not a total momentum and is reported. *)
phaseSpaceOuterCombination[argument_, cuts_List] := Module[{terms, cutTerms},
  terms = loopScalarVectorTerms[argument, cuts];
  If[FailureQ[terms], Return[terms]];
  cutTerms = Select[terms, MemberQ[cuts, #[[1]]] &];
  Which[
    cutTerms === {}, Nothing,
    ! SameQ @@ cutTerms[[All, 2]],
      Failure["UnequalOuterMomentumCombination", <|"Argument" -> HoldForm[argument]|>],
    True, Sort[cutTerms[[All, 1]]]
  ]
];

(* In a sum, terms c_j v.x_j with one cut-free vector v form the single linear
   functional v.(sum c_j x_j); its momentum argument is read as one combination.
   Returns the combined arguments and the scalar products they consume. *)
phaseSpaceOuterLinearFunctionals[factor_, cuts_List] := Module[{parse, groups},
  parse[term_] := Module[{factors, products, product},
    factors = If[MatchQ[term, IRProduct[_List]], term[[1]], {term}];
    products = Cases[factors, _IRScalarProduct];
    If[Length[products] =!= 1 || ! FreeQ[DeleteCases[factors, First[products]], _IRMomentum],
      Return[Nothing, Module]];
    product = First[products];
    Which[
      FreeQ[product[[2]], Alternatives @@ cuts] && ! FreeQ[product[[3]], Alternatives @@ cuts],
        <|"Vector" -> product[[2]], "Product" -> product,
          "Term" -> IRProduct[Append[DeleteCases[factors, product], product[[3]]]]|>,
      FreeQ[product[[3]], Alternatives @@ cuts] && ! FreeQ[product[[2]], Alternatives @@ cuts],
        <|"Vector" -> product[[3]], "Product" -> product,
          "Term" -> IRProduct[Append[DeleteCases[factors, product], product[[2]]]]|>,
      True, Nothing]];
  groups = Flatten[Function[sum,
      Select[GatherBy[parse /@ sum[[1]], #["Vector"] &], Length[#] > 1 &]] /@
    Cases[factor, IRSum[_List], {0, Infinity}], 1];
  <|"Arguments" -> ({#[[1, "Vector"]], IRSum[Lookup[#, "Term"]]} &) /@ groups,
    "Consumed" -> Flatten[(Lookup[#, "Product"] &) /@ groups]|>
];

(* Arguments are {vector, momentum argument}; a constraint delta has no vector. *)
phaseSpaceOuterCombinations[expression_, cuts_List] := Module[
  {factors, plain, functionals, arguments, combinations, cutFreeSide},
  factors = phaseSpaceOuterFactors[expression, cuts];
  plain = factors /. _IRCutStateConstraintDelta -> IRScalar[1];
  functionals = phaseSpaceOuterLinearFunctionals[plain, cuts];
  cutFreeSide[left_, right_] := Which[
    FreeQ[left, Alternatives @@ cuts], {left, right},
    FreeQ[right, Alternatives @@ cuts], {right, left},
    True, Sequence @@ {{None, left}, {None, right}}];
  arguments = DeleteDuplicates@Join[
    Cases[factors, IRCutStateConstraintDelta[_, _, _, momenta_List] :> {None, IRSum[momenta]},
      {0, Infinity}],
    functionals["Arguments"],
    Cases[plain, product : IRScalarProduct[_, left_, right_] /;
        ! MemberQ[functionals["Consumed"], product] :> cutFreeSide[left, right], {0, Infinity}],
    Flatten[Cases[plain, IRTensor[_, _List, args_List, _Association] :>
      ({None, #} & /@ Select[args, ! FreeQ[#, _IRMomentum] &]), {0, Infinity}], 1]
  ];
  arguments = Select[arguments, ! FreeQ[#[[2]], Alternatives @@ cuts] &];
  combinations = phaseSpaceOuterCombination[#[[2]], cuts] & /@ arguments;
  (* On the support of a vanishing transverse-projection constraint over C, a
     transverse vector v gives v.(sum C) = 0: a combination read from such a
     v-functional that contains all of C (with its common coefficient) depends
     only on the rest.  The integrand itself is unchanged. *)
  combinations = MapThread[
    If[ListQ[#2], phaseSpaceSupportCombination[#1[[1]], #2, expression], #2] &,
    {arguments, combinations}];
  If[AnyTrue[combinations, FailureQ], SelectFirst[combinations, FailureQ],
    Sort@DeleteDuplicates[DeleteCases[combinations, Nothing]]]
];

phaseSpaceSupportCombination[vector_, combination_List, expression_] := Module[
  {transverseSets},
  If[! MatchQ[vector, IRExternalVector[_, IRAlgebraSpace[_, KeyValuePattern["OrthogonalTo" -> {_, _}]], _]],
    Return[combination]];
  transverseSets = Cases[expression,
    IRCutStateConstraintDelta[_, CutStateTransverseProjection[_], 0 | IRScalar[0], momenta_List] :>
      Sort[momenta], {0, Infinity}];
  Fold[If[SubsetQ[#1, #2] && Length[#1] > Length[#2], Complement[#1, #2], #1] &,
    combination, transverseSets]
];


(* Distribute sums that carry cut-dependent non-rational factors, so that each
   additive term has one outer structure. *)
phaseSpaceOuterTerms[expression_, cuts_List] := Module[{factors, position},
  Which[
    MatchQ[expression, IRSum[_List]],
      Flatten[phaseSpaceOuterTerms[#, cuts] & /@ expression[[1]], 1],
    MatchQ[expression, IRProduct[_List]],
      factors = expression[[1]];
      position = SelectFirst[Range[Length[factors]],
        MatchQ[factors[[#]], IRSum[_List]] &&
          phaseSpaceOuterFactors[factors[[#]], cuts] =!= {} &, None];
      If[position === None, {expression},
        Flatten[phaseSpaceOuterTerms[
          IRProduct[ReplacePart[factors, position -> #]], cuts] & /@
          factors[[position, 1]], 1]],
    True, {expression}
  ]
];

(* Insert the transfer momenta of one outer structure. *)
phaseSpaceInsertOuterMomenta[data_Association, expression_, combinations_List] := Module[
  {cuts, singles, totals, rules, measureRules, constraintRules, integrationMomenta, basis,
   transfers, eliminated, transfer, others, substituted, keys},
  cuts = phaseSpaceCutBasisMomenta[data];
  singles = Union[Cases[combinations, {momentum_} :> momentum]];
  totals = Select[combinations, Length[#] > 1 &];
  If[! DuplicateFreeQ[Flatten[totals]],
    Return[Failure["OverlappingTransferMomenta", <|"Combinations" -> combinations|>]]];
  transfers = {}; measureRules = {}; constraintRules = {}; rules = {};
  Do[
    With[{candidates = Select[cuts, MemberQ[total, #] && ! MemberQ[singles, #] &]},
      If[candidates =!= {},
        eliminated = Last[candidates];
        transfer = IRMomentum[IRDummyMomentum[{"Transfer", phaseSpaceMomentumName /@ total}],
          eliminated[[2]]];
        others = DeleteCases[total, eliminated];
        AppendTo[transfers, <|"Momentum" -> transfer, "Components" -> total,
          "Eliminated" -> eliminated|>];
        With[{e = eliminated, t = transfer, components = Sort[total]},
          AppendTo[measureRules,
            IRTensor["DifferentialMomentumMeasure", {}, {e}, measure_Association] :>
              IRTensor["DifferentialMomentumMeasure", {}, {t}, measure]];
          AppendTo[constraintRules,
            IRCutStateConstraintDelta[sector_, projection_, target_, momenta_List] /;
              Sort[momenta] === components :>
              IRCutStateConstraintDelta[sector, projection, target, {t}]]];
        AppendTo[rules, eliminated -> IRSum[Prepend[
          (IRProduct[{IRScalar[-1], #}] &) /@ others, transfer]]]
      ]
    ],
    {total, totals}];
  substituted[value_] := phaseSpaceCombineMomenta[
    canonicalizeIR[value /. measureRules /. constraintRules /. rules]];
  integrationMomenta = data["IntegrationMomenta"] /.
    ((#["Eliminated"] -> #["Momentum"]) & /@ transfers);
  basis = DeleteCases[data["CutMomentumBasis"],
    MomentumBasisElement[_, momentum_] /; MemberQ[Lookup[transfers, "Eliminated", {}], momentum]];
  keys = Select[{"Measure", "MeasurementExpression", "RapidityFactors", "KinematicRules",
    "EdgeMomentumMap", "SourceMomentumMap"}, KeyExistsQ[data, #] &];
  Join[data,
    AssociationThread[keys, substituted /@ Lookup[data, keys]],
    <|"Expression" -> substituted[expression],
      "IntegrationMomenta" -> integrationMomenta,
      "IntegrationVariables" -> phaseSpaceVariablesForMomenta[integrationMomenta, {}],
      "CutMomentumBasis" -> basis,
      "OuterMomenta" -> Join[Lookup[transfers, "Momentum", {}], singles],
      "TransferMomenta" -> transfers|>]
];

(* Collect like momenta in every sum that is a linear combination of momenta,
   so that eliminated momenta cancel literally as well as mathematically. *)
(* Linear momentum terms {momentum, coefficient} of a momentum combination. *)
phaseSpaceMomentumTerms[momentum_IRMomentum] := {{momentum, 1}};
phaseSpaceMomentumTerms[IRProduct[{IRScalar[c_], x_}]] :=
  With[{terms = phaseSpaceMomentumTerms[x]},
    If[terms === $Failed, $Failed, {#[[1]], c #[[2]]} & /@ terms]];
phaseSpaceMomentumTerms[IRSum[terms_List]] := With[{nested = phaseSpaceMomentumTerms /@ terms},
  If[MemberQ[nested, $Failed], $Failed, Flatten[nested, 1]]];
phaseSpaceMomentumTerms[_] := $Failed;

phaseSpaceMomentumCombination[terms_List] := Module[{combined},
  combined = DeleteCases[{#[[1, 1]], Together[Total[#[[All, 2]]]]} & /@ GatherBy[terms, First],
    {_, 0}];
  Switch[combined,
    {}, IRScalar[0],
    {{_, 1}}, combined[[1, 1]],
    _, IRSum[If[#[[2]] === 1, #[[1]], IRProduct[{IRScalar[#[[2]]], #[[1]]}]] & /@ combined]]
];

(* v.x with v an external vector or light-cone direction and x a momentum
   combination, as {space, v, coefficient, terms of x}. *)
phaseSpaceScalarProductTerm[term_] := Module[{coefficient, product, vector, other, momentumTerms},
  {coefficient, product} = Replace[term, {
    IRProduct[{IRScalar[c_], sp_IRScalarProduct}] :> {c, sp},
    sp_IRScalarProduct :> {1, sp}, _ -> {None, None}}];
  If[product === None, Return[None, Module]];
  {vector, other} = Which[
    MatchQ[product[[2]], _IRExternalVector | IRMomentum[_IRLightConeDirection, _]], {product[[2]], product[[3]]},
    MatchQ[product[[3]], _IRExternalVector | IRMomentum[_IRLightConeDirection, _]], {product[[3]], product[[2]]},
    True, {None, None}];
  If[vector === None, Return[None, Module]];
  momentumTerms = phaseSpaceMomentumTerms[other];
  If[momentumTerms === $Failed, None, {product[[1]], vector, coefficient, momentumTerms}]
];

phaseSpaceCombineMomenta[association_Association] := phaseSpaceCombineMomenta /@ association;
phaseSpaceCombineMomenta[IRSum[terms_List]] := Module[{flat, momentumTerms, parsed, linear, rest, merged},
  flat = Flatten[Replace[phaseSpaceCombineMomenta /@ terms, IRSum[inner_List] :> inner, {1}], 1];
  momentumTerms = phaseSpaceMomentumTerms[IRSum[flat]];
  If[momentumTerms =!= $Failed, Return[phaseSpaceMomentumCombination[momentumTerms], Module]];
  (* Merge scalar products sharing one vector into v.(combined momentum). *)
  parsed = phaseSpaceScalarProductTerm /@ flat;
  linear = Select[parsed, # =!= None &];
  rest = flat[[Select[Range[Length[flat]], parsed[[#]] === None &]]];
  merged = Map[Function[group, With[{x = phaseSpaceMomentumCombination[Flatten[
      Function[item, {#[[1]], item[[3]] #[[2]]} & /@ item[[4]]] /@ group, 1]]},
      If[x === IRScalar[0], Nothing, IRScalarProduct[group[[1, 1]], group[[1, 2]], x]]]],
    GatherBy[linear, #[[1 ;; 2]] &]];
  Replace[Join[rest, merged], {{} -> IRScalar[0], {single_} :> single, list_ :> IRSum[list]}]
];
phaseSpaceCombineMomenta[head_[arguments___]] := head @@ (phaseSpaceCombineMomenta /@ {arguments});
phaseSpaceCombineMomenta[atom_] := atom;

(* One data record per outer structure; an integrand without cut momenta or
   with a zero numerator keeps its unchanged domain. *)
phaseSpaceOuterMomentumData[data_Association] := Module[
  {cuts, expression, terms, combinations, groups, failure},
  cuts = phaseSpaceCutBasisMomenta[data];
  expression = data["Expression"];
  If[cuts === {} || expression === IRScalar[0],
    Return[{phaseSpaceUnparameterizedData[
      Join[data, <|"OuterMomenta" -> {}, "TransferMomenta" -> {}|>], {}]}]];
  terms = phaseSpaceOuterTerms[expression, cuts];
  combinations = phaseSpaceOuterCombinations[#, cuts] & /@ terms;
  failure = SelectFirst[combinations, FailureQ, None];
  If[FailureQ[failure], Return[failure]];
  groups = GatherBy[Transpose[{terms, combinations}], Last];
  Map[Function[group, Module[{inserted},
    inserted = phaseSpaceInsertOuterMomenta[data,
      If[Length[group] === 1, group[[1, 1]], IRSum[group[[All, 1]]]], group[[1, 2]]];
    If[FailureQ[inserted], inserted, phaseSpaceUnparameterizedData[inserted, {}]]]],
    groups]
];

phaseSpaceReduceData[
  data_Association,
  basis_Association
] := Module[
  {
    basisData,
    expression,
    domainExpression,
    existingNames,
    zeroNumeratorQ,
    records,
    removalRules,
    projectionReplacementRules,
    replacementRules,
    jacobians,
    kinematicRules,
    integrationVariables,
    integrationMomenta,
    constraintReduction,
    constraintExpansionRules,
    coordinateRules,
    eliminatedCoordinates,
    constraintJacobians,
    thetaFactors,
    explicitThetaFactors,
    residualConstraintFactors,
    parameterizations,
    reducedMeasure,
    remainingCutBasis,
    reducedFields,
    termCutRecords
  },
  basisData = phaseSpaceLightConeBasisData[basis];
  If[FailureQ[basisData], Return[basisData]];
  expression = data["Expression"];
  zeroNumeratorQ = expression === IRScalar[0];
  domainExpression = phaseSpaceDomainExpression[expression, data];
  existingNames = phaseSpaceExistingCoordinateNames[data];
  termCutRecords = phaseSpaceCutRecordsWithNames[#, data, existingNames] & /@
    phaseSpaceAdditiveTerms[domainExpression];
  If[
    Length[termCutRecords] > 1 && ! SameQ @@ termCutRecords,
    Return[phaseSpaceUnparameterizedData[data, {
      phaseSpaceConstraintDiagnostic[
        "TopLevelOnShellMeasuresDiffer",
        "Top-level additive terms do not share the same positive-energy on-shell cut measure; no common phase-space coordinates or Jacobian are applied."
      ]
    }]]
  ];
  records = phaseSpaceCutRecordsWithNames[expression, data, existingNames];
  If[records === {},
    If[data["CutMomentumBasis"] =!= {},
      Return[Failure["PhaseSpaceCutRecordsRequired", <|
        "CutMomentumBasis" -> data["CutMomentumBasis"]|>]]
    ];
    Return[phaseSpaceUnparameterizedData[data, {}]]
  ];
  integrationMomenta = data["IntegrationMomenta"];
  constraintReduction = phaseSpaceConstraintReduction[
    domainExpression,
    integrationMomenta,
    records,
    basisData
  ];
  constraintExpansionRules = constraintReduction["ConstraintExpansionRules"];
  coordinateRules = constraintReduction["CoordinateRules"];
  eliminatedCoordinates = constraintReduction["EliminatedCoordinates"];
  constraintJacobians = constraintReduction["JacobianFactors"];
  thetaFactors = constraintReduction["ThetaFactors"];
  removalRules = Flatten[phaseSpaceRemovalRules /@ records];
  projectionReplacementRules = phaseSpaceProjectionReplacement /@ records;
  replacementRules = phaseSpaceSolvedReplacement[#, basisData, coordinateRules] & /@ records;
  jacobians = IRProduct[{
      IRScalar[1/2],
      IRPower[#1["Plus"], IRScalar[-1]]
    }] & /@ records;
  residualConstraintFactors = DeleteCases[
    constraintExpansionRules[[All, 2]],
    IRScalar[1]
  ];
  expression = expression /. constraintExpansionRules;
  expression = expression /. removalRules;
  expression = expression /. projectionReplacementRules;
  expression = expression /. replacementRules;
  expression = expression /. coordinateRules;
  jacobians = jacobians /. coordinateRules;
  residualConstraintFactors = residualConstraintFactors /.
    projectionReplacementRules /. replacementRules /. coordinateRules;
  explicitThetaFactors = DeleteDuplicates@Cases[
    domainExpression /. constraintExpansionRules /. removalRules /.
      projectionReplacementRules /. replacementRules /. coordinateRules,
    _IRTheta,
    Infinity
  ];
  (* Each chart record keeps the cut edge whose momentum it parameterizes. *)
  parameterizations = Join[phaseSpaceParameterizationData[
      #,
      basisData,
      coordinateRules,
      eliminatedCoordinates
    ], <|"EdgeID" -> FirstCase[data["CutMomentumBasis"],
      MomentumBasisElement[edge_, momentum_] /; SameQ[momentum, #["Momentum"]] :> edge, None]|>] & /@ records;
  expression = If[zeroNumeratorQ, IRScalar[0], IRProduct@Join[
    {expression},
    jacobians,
    constraintJacobians,
    thetaFactors
  ]];
  kinematicRules = DeleteDuplicates@Join[
    (data["KinematicRules"] /.
      constraintExpansionRules /.
      projectionReplacementRules /. replacementRules /. coordinateRules),
    (Flatten[phaseSpaceKinematicRules[#, basisData] & /@ records] /.
      coordinateRules)
  ];
  integrationVariables = phaseSpaceVariablesForMomenta[
    integrationMomenta,
    records
  ];
  integrationVariables = Select[
    integrationVariables,
    ! MemberQ[eliminatedCoordinates, #[[1]]] &
  ];
  integrationMomenta = integrationVariables[[All, 1]];
  reducedMeasure = IRProduct@Join[
      {
        data["Measure"] /. constraintExpansionRules /. removalRules /.
          projectionReplacementRules /. replacementRules /. coordinateRules
      },
      jacobians,
      constraintJacobians,
      thetaFactors
  ];
  remainingCutBasis = phaseSpaceRemainingCutBasis[data, records];
  reducedFields = <|
    "Expression" -> expression,
    "IntegrationMomenta" -> integrationMomenta,
    "IntegrationVariables" -> integrationVariables,
    "KinematicRules" -> kinematicRules,
    "LightConeBasis" -> basisData,
    "CutMomentumBasis" -> remainingCutBasis,
    "OnShellPhaseSpaceReduction" -> <|
      "ReductionApplied" -> True,
      "Status" -> constraintReduction["Status"],
      "OriginalConstraints" -> constraintReduction["OriginalConstraints"],
      "EliminatedConstraints" ->
        constraintReduction["EliminatedConstraints"],
      "ResidualConstraints" -> constraintReduction["ResidualConstraints"],
      "Parameterizations" -> parameterizations,
      "JacobianFactors" -> jacobians,
      "ConstraintJacobianFactors" -> constraintJacobians,
      "SupportFactors" -> DeleteDuplicates@Join[
        residualConstraintFactors,
        thetaFactors,
        explicitThetaFactors
      ],
      "ResidualConstraintFactors" -> residualConstraintFactors,
      "CoordinateRules" -> coordinateRules,
      "EliminatedCoordinates" -> eliminatedCoordinates,
      "Systems" -> constraintReduction["Systems"],
      "TopLevelTermCount" -> constraintReduction["TopLevelTermCount"],
      "TermReductions" -> constraintReduction["TermReductions"],
      "PositiveEnergyProjectionDirections" -> Lookup[
        basisData,
        "PositiveEnergyProjectionDirections",
        {}
      ],
      "Diagnostics" -> constraintReduction["Diagnostics"]
    |>
  |>;
  reducedFields = Join[reducedFields, <|
    "Measure" -> reducedMeasure,
    "MeasurementExpression" -> (data["MeasurementExpression"] /.
      constraintExpansionRules /. removalRules /. projectionReplacementRules /.
      replacementRules /. coordinateRules),
    "RapidityFactors" -> (data["RapidityFactors"] /.
      constraintExpansionRules /. removalRules /. projectionReplacementRules /.
      replacementRules /. coordinateRules)
  |>];
  Join[data, reducedFields]
];

(* Generic post-parameterization constraint algebra.  These operations act on
   explicit mathematical phase-space data only; they do not select an EFT,
   region, detector, or integration backend. *)

phaseSpaceProduct[factors_List] := canonicalizeIR[
  IRProduct[DeleteCases[
    Flatten[Replace[factors, IRProduct[x_List] :> x, {1}], 1],
    IRScalar[1]
  ]]
];

phaseSpacePower[base_, exponent_] := canonicalizeIR[
  IRPower[base, exponent]
];

phaseSpaceNegative[expression_] := phaseSpaceProduct[{
  IRScalar[-1],
  expression
}];

phaseSpaceDataLightConeBasis[data_Association] := Module[{basis},
  basis = Lookup[data, "LightConeBasis", Missing["NotDeclared"]];
  If[! AssociationQ[basis], Return[Missing["NotAvailable"]]];
  phaseSpaceLightConeBasisData[basis]
];

phaseSpaceDataLightConeBasis[_] := Missing["NotAvailable"];

phaseSpaceScalarReduceWithBasis[
  expression_,
  transverseVariables_List,
  basis_
] := If[
  AssociationQ[basis],
  phaseSpaceScalarReduce[expression, transverseVariables, basis],
  phaseSpaceScalarReduce[expression, transverseVariables]
];

phaseSpaceTransverseCoefficient[expression_, transverse_] := Which[
  SameQ[expression, transverse],
    IRScalar[1],
  MatchQ[expression, IRMomentum[IRLightConeDirection[_, _, _], _]],
    IRScalar[0],
  SameQ[expression, IRScalar[0]],
    IRScalar[0],
  FreeQ[expression, transverse],
    IRScalar[0],
  Head[expression] === IRSum,
    Module[{coefficients},
      coefficients = phaseSpaceTransverseCoefficient[#, transverse] & /@
        expression[[1]];
      If[
        MemberQ[coefficients, $Failed],
        $Failed,
        canonicalizeIR[IRSum[coefficients]]
      ]
    ],
  Head[expression] === IRProduct,
    Module[{factors, vectorPositions, coefficient},
      factors = expression[[1]];
      If[
        AnyTrue[
          factors,
          MatchQ[#, IRMomentum[IRLightConeDirection[_, _, _], _]] &
        ],
        Return[IRScalar[0]]
      ];
      vectorPositions = Flatten@Position[
        factors,
        factor_ /; ! FreeQ[factor, transverse],
        {1}
      ];
      If[Length[vectorPositions] =!= 1, Return[$Failed]];
      coefficient = phaseSpaceTransverseCoefficient[
        factors[[First[vectorPositions]]],
        transverse
      ];
      If[
        coefficient === $Failed,
        $Failed,
        phaseSpaceProduct[{
          IRProduct[Delete[factors, First[vectorPositions]]],
          coefficient
        }]
      ]
    ],
  True,
    $Failed
];

phaseSpaceLinearCoefficient[expression_, variable_] := Which[
  SameQ[expression, variable],
    IRScalar[1],
  SameQ[expression, IRScalar[0]],
    IRScalar[0],
  FreeQ[expression, variable],
    IRScalar[0],
  Head[expression] === IRSum,
    Module[{coefficients},
      coefficients = phaseSpaceLinearCoefficient[#, variable] & /@
        expression[[1]];
      If[
        MemberQ[coefficients, $Failed],
        $Failed,
        canonicalizeIR[IRSum[coefficients]]
      ]
    ],
  Head[expression] === IRProduct,
    Module[{factors, positions, coefficient},
      factors = expression[[1]];
      positions = Flatten@Position[
        factors,
        factor_ /; ! FreeQ[factor, variable],
        {1}
      ];
      If[Length[positions] =!= 1, Return[$Failed]];
      coefficient = phaseSpaceLinearCoefficient[
        factors[[First[positions]]],
        variable
      ];
      If[
        coefficient === $Failed,
        $Failed,
        phaseSpaceProduct[{
          IRProduct[Delete[factors, First[positions]]],
          coefficient
        }]
      ]
    ],
  True,
    $Failed
];

phaseSpaceConstraintArgument[
  IRDelta[IRTensor[id_, {}, {argument_}, _Association]]
] /; phaseSpaceBasisTag[id] === "TransverseVectorDelta" :=
  argument /. IRTensor[projectionID_, {}, {vector_}, _Association] /;
      phaseSpaceBasisTag[projectionID] === "TransverseMomentumProjection" :>
        vector;

phaseSpaceConstraintArgument[IRDelta[argument_]] := argument;

phaseSpaceConstraintArgument[_] := Missing["NotConstraint"];

phaseSpaceTransverseConstraintFactorQ[
  IRDelta[IRTensor[id_, {}, {_}, _Association]]
] := phaseSpaceBasisTag[id] === "TransverseVectorDelta";

phaseSpaceTransverseConstraintFactorQ[_] := False;

phaseSpaceTransverseConstraintSpace[
  IRDelta[IRTensor[id_, {}, {_}, properties_Association]]
] /; phaseSpaceBasisTag[id] === "TransverseVectorDelta" := Lookup[
  properties,
  "Space",
  Missing["NotSpecified"]
];

phaseSpaceTransverseConstraintSpace[_] := Missing["NotSpecified"];

phaseSpaceVariableRecords[data_Association, role_String] := Select[
  Lookup[data, "PhaseSpaceVariables", {}],
  Lookup[#, "Role", ""] === role &
];

phaseSpaceEikonalScalarReduce[
  expression_,
  transverseVariables_List,
  basis_Association
] := expression /. tensor : IRTensor[
    "EikonalLinearDenominator",
    {},
    {
      direction_,
      momentum_,
      prescription_IRPolePrescription
    },
    metadata_Association
  ] /; MemberQ[
      {basis["ProjectionDirection"], basis["ConjugateDirection"]},
      direction
    ] :> With[{
    projection = phaseSpaceLightConeProjection[
      direction,
      momentum,
      transverseVariables,
      basis
    ]
  },
    If[
      projection === $Failed,
      tensor,
      IRTensor[
        "EikonalScalarDenominator",
        {},
        {projection, prescription},
        Join[metadata, <|"Space" -> basis["MomentumSpace"]|>]
      ]
    ]
  ];

phaseSpaceScalarReduce[expression_, transverseVariables_List] := Module[
  {reduced},
  reduced = expression /. {
    IRPower[IRProduct[factors_List], IRScalar[-1]] :>
      phaseSpaceProduct[
        phaseSpacePower[#, IRScalar[-1]] & /@ factors
      ],
    IRPower[IRPower[base_, power_], IRScalar[-1]] :>
      phaseSpacePower[base, phaseSpaceNegative[power]]
  };
  canonicalizeIR[reduced]
];

phaseSpaceScalarReduce[
  expression_,
  transverseVariables_List,
  basis_Association
] := Module[{reduced, projectionDirection, conjugateDirection},
  projectionDirection = basis["ProjectionDirection"];
  conjugateDirection = basis["ConjugateDirection"];
  reduced = phaseSpaceEikonalScalarReduce[
    expression,
    transverseVariables,
    basis
  ];
  reduced = reduced /. scalarProduct : IRScalarProduct[
      _,
      left_,
      right_
    ] /; MemberQ[
      {projectionDirection, conjugateDirection},
      left
    ] :> With[{
      projection = phaseSpaceLightConeProjection[
        left,
        right,
        transverseVariables,
        basis
      ]
    }, If[projection === $Failed, scalarProduct, projection]];
  reduced = reduced /. scalarProduct : IRScalarProduct[
      _,
      left_,
      right_
    ] /; MemberQ[
      {projectionDirection, conjugateDirection},
      right
    ] :> With[{
      projection = phaseSpaceLightConeProjection[
        right,
        left,
        transverseVariables,
        basis
      ]
    }, If[projection === $Failed, scalarProduct, projection]];
  phaseSpaceScalarReduce[reduced, transverseVariables]
];

phaseSpacePlusProjectionRules[data_Association] := Module[
  {basis, projectionDirection},
  basis = phaseSpaceDataLightConeBasis[data];
  If[! AssociationQ[basis], Return[{}]];
  projectionDirection = basis["ProjectionDirection"];
  Flatten@Map[
    Function[parameterization,
      Module[{momentumRule, momentumExpression, original, plus},
        momentumRule = Lookup[
          parameterization,
          "MomentumRule",
          Missing["NotSpecified"]
        ];
        original = Lookup[
          parameterization,
          "OriginalMomentum",
          Missing["NotSpecified"]
        ];
        plus = Lookup[
          parameterization,
          "PlusSolution",
          Missing["NotSpecified"]
        ];
        If[
          MissingQ[momentumRule] || MissingQ[original] || MissingQ[plus],
          {},
          momentumExpression = If[
            MatchQ[momentumRule, _Rule],
            Last[momentumRule],
            momentumRule
          ];
          With[{
            fixedDirection = projectionDirection,
            fixedOriginal = original,
            fixedExpression = momentumExpression,
            fixedPlus = plus
          }, {
            HoldPattern[
              IRScalarProduct[_, fixedDirection, fixedOriginal]
            ] -> fixedPlus,
            HoldPattern[
              IRScalarProduct[_, fixedOriginal, fixedDirection]
            ] -> fixedPlus,
            HoldPattern[
              IRScalarProduct[_, fixedDirection, fixedExpression]
            ] -> fixedPlus,
            HoldPattern[
              IRScalarProduct[_, fixedExpression, fixedDirection]
            ] -> fixedPlus
          }]
        ]
      ]
    ],
    Lookup[data, "OnShellParameterization", {}]
  ]
];

phaseSpaceConstraintSystemData[
  originalFactor_,
  reducedFactor_,
  plusRecords_List,
  transverseRecords_List
] := Module[
  {
    argument, plusVariables, transverseVariables, plusPresent,
    transversePresent, role, records, variables, coefficients,
    numericCoefficients, constant, target, dimension, constraintSpace
  },
  argument = phaseSpaceConstraintArgument[reducedFactor];
  If[MissingQ[argument], Return[Missing["NotConstraint"]]];
  plusVariables = Lookup[plusRecords, "Variable", {}];
  transverseVariables = Lookup[transverseRecords, "Variable", {}];
  plusPresent = Select[plusVariables, ! FreeQ[argument, #] &];
  transversePresent = Select[transverseVariables, ! FreeQ[argument, #] &];
  If[
    plusPresent =!= {} && transversePresent =!= {} ||
      plusPresent === {} && transversePresent === {},
    Return[If[
      plusPresent === {} && transversePresent === {},
      Missing["NotConstraint"],
      Missing["Unsupported"]
    ]]
  ];
  If[
    plusPresent =!= {},
    role = "Plus";
    records = plusRecords,
    role = "Transverse";
    records = transverseRecords
  ];
  If[
    role === "Transverse" &&
      ! phaseSpaceTransverseConstraintFactorQ[reducedFactor] ||
      role === "Plus" && phaseSpaceTransverseConstraintFactorQ[reducedFactor],
    Return[Missing["Unsupported"]]
  ];
  variables = Lookup[records, "Variable", {}];
  coefficients = If[
    role === "Plus",
    phaseSpaceLinearCoefficient[argument, #] & /@ variables,
    phaseSpaceTransverseCoefficient[argument, #] & /@ variables
  ];
  If[MemberQ[coefficients, $Failed], Return[Missing["Unsupported"]]];
  numericCoefficients = phaseSpaceNumericConstraintCoefficient /@ coefficients;
  If[MemberQ[numericCoefficients, $Failed],
    Return[Missing["Unsupported"]]
  ];
  constant = canonicalizeIR[
    argument /.
      Thread[variables -> ConstantArray[IRScalar[0], Length[variables]]]
  ];
  If[
    AnyTrue[
      Join[plusVariables, transverseVariables],
      ! FreeQ[constant, #] &
    ],
    Return[Missing["Unsupported"]]
  ];
  target = phaseSpaceNegative[constant];
  dimension = If[
    role === "Plus",
    IRScalar[1],
    Lookup[First[records], "Dimension", Missing["NotSpecified"]]
  ];
  If[
    role === "Transverse" &&
      ! SameQ @@ Lookup[records, "Dimension", Missing["NotSpecified"]],
    Return[Missing["Unsupported"]]
  ];
  If[role === "Transverse",
    constraintSpace = phaseSpaceTransverseConstraintSpace[reducedFactor];
    If[
      MissingQ[constraintSpace] ||
        ! AllTrue[
          records,
          phaseSpaceDimensionEquivalentQ[
            constraintSpace,
            Lookup[#, "Dimension", Missing["NotSpecified"]]
          ] &
        ],
      Return[Missing["Unsupported"]]
    ]
  ];
  If[role === "Transverse" && MissingQ[dimension],
    Return[Missing["Unsupported"]]
  ];
  <|
    "Source" -> originalFactor,
    "ReducedSource" -> reducedFactor,
    "GroupKey" -> {role, dimension},
    "Role" -> role,
    "CoordinateDimension" -> dimension,
    "VariableRecords" -> records,
    "CoefficientRow" -> numericCoefficients,
    "Target" -> target
  |>
];

phaseSpaceResolveConstraints[data_Association] := Module[
  {
    variables, plusRecords, transverseRecords, plusVariables,
    transverseVariables, support, originalSupport, constraintData,
    supportedData, unsupportedSupport, passiveSupport, groupedData, systems,
    eliminatedSupport, residualSupport, coordinateRules, jacobians,
    generatedSupport, diagnostics, effectiveExpression,
    effectiveMeasurement, effectiveRapidity, effectiveVariables, status,
    sourceConstraintReduction, lightConeBasis
  },
  variables = Lookup[data, "PhaseSpaceVariables", {}];
  plusRecords = phaseSpaceVariableRecords[data, "Plus"];
  transverseRecords = phaseSpaceVariableRecords[data, "Transverse"];
  plusVariables = Lookup[plusRecords, "Variable", {}];
  transverseVariables = Lookup[transverseRecords, "Variable", {}];
  lightConeBasis = phaseSpaceDataLightConeBasis[data];
  originalSupport = Lookup[data, "SupportFactors", {}];
  sourceConstraintReduction = Lookup[data, "ConstraintReduction", <||>];
  If[
    ! AssociationQ[sourceConstraintReduction] ||
      ! KeyExistsQ[sourceConstraintReduction, "Status"],
    Return[
      Failure[
        "ExplicitSourceConstraintReductionRequired",
        <|"ConstraintReduction" -> sourceConstraintReduction|>
      ],
      Module
    ]
  ];
  If[
    sourceConstraintReduction["Status"] === "Unreduced",
    Return[<|
      "Status" -> "Unreduced",
      "OriginalSupportFactors" -> originalSupport,
      "CoordinateRules" -> {},
      "JacobianFactors" -> {},
      "EliminatedSupportFactors" -> {},
      "ResidualSupportFactors" -> originalSupport,
      "EffectiveExpression" -> Lookup[
        data,
        "Expression",
        Missing["NotSpecified"]
      ],
      "EffectiveMeasurementFactors" -> Lookup[
        data,
        "MeasurementFactors",
        {}
      ],
      "EffectiveRapidityFactors" -> Lookup[data, "RapidityFactors", {}],
      "EffectivePhaseSpaceVariables" -> variables,
      "EliminatedPlusCoordinates" -> {},
      "EliminatedTransverseCoordinates" -> {},
      "Systems" -> {},
      "Diagnostics" -> Join[
        Lookup[sourceConstraintReduction, "Diagnostics", {}],
        {phaseSpaceConstraintDiagnostic[
          "SourceConstraintReductionUnreduced",
          "The source on-shell phase-space object retains an unresolved constraint system; the complete integral is carried forward symbolically."
        ]}
      ]
    |>]
  ];
  support = phaseSpaceScalarReduceWithBasis[
      # /. phaseSpacePlusProjectionRules[data] /.
        Lookup[data, "KinematicRules", {}],
      transverseVariables,
      lightConeBasis
    ] & /@ originalSupport;
  constraintData = MapThread[
    phaseSpaceConstraintSystemData[
      #1,
      #2,
      plusRecords,
      transverseRecords
    ] &,
    {originalSupport, support}
  ];
  supportedData = DeleteCases[constraintData, _Missing];
  unsupportedSupport = Pick[
    originalSupport,
    MatchQ[#, Missing["Unsupported"]] & /@ constraintData
  ];
  passiveSupport = Pick[
    originalSupport,
    MatchQ[#, Missing["NotConstraint"]] & /@ constraintData
  ];
  groupedData = GatherBy[supportedData, Lookup[#, "GroupKey"] &];
  systems = Function[group,
      phaseSpaceLinearConstraintGroupReduce[
        group,
        Lookup[First[group], "VariableRecords", {}]
      ]
    ] /@ groupedData;
  systems = phaseSpaceResolveConstraintSystemOverlaps[systems];
  eliminatedSupport = Flatten@Lookup[
    systems,
    "EliminatedConstraints",
    {}
  ];
  residualSupport = Join[
    passiveSupport,
    unsupportedSupport,
    Flatten@Lookup[systems, "ResidualConstraints", {}]
  ];
  coordinateRules = Flatten@Lookup[systems, "CoordinateRules", {}];
  jacobians = DeleteCases[
    Flatten@Lookup[systems, "JacobianFactors", {}],
    IRScalar[1]
  ];
  generatedSupport = Flatten@Lookup[systems, "ThetaFactors", {}];
  diagnostics = Join[
    Flatten@Lookup[systems, "Diagnostics", {}],
    If[
      unsupportedSupport === {},
      {},
      {phaseSpaceConstraintDiagnostic[
        "UnsupportedConstraintSystem",
        "At least one support factor is nonlinear, mixes coordinate roles, has a nonnumeric linear coefficient, or is not a recognized delta constraint."
      ]}
    ]
  ];
  status = Which[
    supportedData === {} && unsupportedSupport === {}, "NotRequired",
    unsupportedSupport === {} &&
      Flatten@Lookup[systems, "ResidualConstraints", {}] === {},
      "Accepted",
    True, "Unreduced"
  ];
  effectiveExpression = Lookup[
      data,
      "Expression",
      Missing["NotSpecified"]
    ] /. Thread[eliminatedSupport -> IRScalar[1]] /. coordinateRules;
  effectiveExpression = phaseSpaceProduct[Join[
    {effectiveExpression},
    jacobians
  ]];
  effectiveMeasurement = Lookup[data, "MeasurementFactors", {}] /.
    coordinateRules;
  effectiveRapidity = Lookup[data, "RapidityFactors", {}] /. coordinateRules;
  effectiveVariables = Select[
    variables,
    ! MemberQ[First /@ coordinateRules, Lookup[#, "Variable", None]] &
  ];
  <|
    "Status" -> status,
    "OriginalSupportFactors" -> originalSupport,
    "CoordinateRules" -> coordinateRules,
    "JacobianFactors" -> jacobians,
    "EliminatedSupportFactors" -> eliminatedSupport,
    "ResidualSupportFactors" -> Join[
      residualSupport /. coordinateRules,
      generatedSupport /. coordinateRules
    ],
    "EffectiveExpression" -> effectiveExpression,
    "EffectiveMeasurementFactors" -> effectiveMeasurement,
    "EffectiveRapidityFactors" -> effectiveRapidity,
    "EffectivePhaseSpaceVariables" -> effectiveVariables,
    "EliminatedPlusCoordinates" -> Cases[
      coordinateRules,
      Rule[variable_, value_] /; MemberQ[plusVariables, variable] :>
        <|"Variable" -> variable, "Value" -> value|>
    ],
    "EliminatedTransverseCoordinates" -> Cases[
      coordinateRules,
      Rule[variable_, value_] /; MemberQ[transverseVariables, variable] :>
        <|"Variable" -> variable, "Value" -> value|>
    ],
    "Systems" -> systems,
    "Diagnostics" -> diagnostics
  |>
];

ResolvePhaseSpaceConstraints[data_Association] :=
  phaseSpaceResolveConstraints[data];

PhaseSpacePlusProjectionRules[data_Association] :=
  phaseSpacePlusProjectionRules[data];

ReducePhaseSpaceScalar[expression_, transverseVariables_List] :=
  phaseSpaceScalarReduce[expression, transverseVariables];

PhaseSpaceLinearCoefficient[expression_, variable_] :=
  phaseSpaceLinearCoefficient[expression, variable];
