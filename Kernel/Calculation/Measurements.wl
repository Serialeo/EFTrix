ClearAll[
  measurementParticleData,
  measurementParticleViews,
  measurementEdgeMomentum,
  measurementPropertyValue,
  measurementParticleIndices,
  measurementResolveProperties,
  measurementEvaluatePredicate,
  measurementPredicateValue,
  measurementDomain,
  measurementElementKey,
  measurementDistinctTupleQ,
  measurementBind,
  measurementCompileExpression,
  measurementReduce,
  measurementStateVariables
];

measurementParticleData[
  CutParticleIR[_, data_Association]
] := data;

measurementParticleViews[CutGraphIR[_, data_Association]] := MapIndexed[
  measurementParticleView[First[#2], #1] &,
  data["CutParticles"]
];

measurementEdgeMomentum[
  MomentumRoutingIR[_, data_Association],
  edgeID_
] := First@Cases[
  data["EdgeMomentumMap"],
  EdgeMomentumAssignment[edgeID, assignment_Association] :>
    assignment["Momentum"]
];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_CutParticleIR],
  "Field",
  _MomentumRoutingIR
] := measurementParticleData[particle]["Field"];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_CutParticleIR],
  "Sector",
  _MomentumRoutingIR
] := measurementParticleData[particle]["Sector"];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_CutParticleIR],
  "Momentum",
  routing_MomentumRoutingIR
] := measurementEdgeMomentum[
  routing,
  measurementParticleData[particle]["EdgeID"]
];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_CutParticleIR],
  "Spin",
  _MomentumRoutingIR
] := measurementParticleData[particle]["Spin"];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_CutParticleIR],
  "SpinRepresentation",
  _MomentumRoutingIR
] := measurementParticleData[particle]["SpinRepresentation"];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_CutParticleIR],
  "StateVariable",
  _MomentumRoutingIR
] := measurementParticleData[particle]["StateVariable"];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_CutParticleIR],
  "StateDomain",
  _MomentumRoutingIR
] := measurementParticleData[particle]["StateDomain"];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_CutParticleIR],
  "QuantumNumbers",
  _MomentumRoutingIR
] := measurementParticleData[particle]["QuantumNumbers"];

measurementPropertyValue[
  view_measurementParticleView,
  {"QuantumNumber", name_},
  routing_MomentumRoutingIR
] := measurementPropertyValue[
  view,
  "QuantumNumbers",
  routing
][name];

measurementPropertyValue[
  measurementParticleView[
    ordinal_,
    particle : CutParticleIR[particleID_, _Association]
  ],
  "Indices",
  _MomentumRoutingIR
] := measurementParticleIndices[
  particleID,
  measurementParticleData[particle]["CutIndexSignature"]
];

measurementParticleIndices[
  particleID_,
  signature_Association
] := Association@KeyValueMap[
  Function[{branch, slots},
    branch -> MapIndexed[
      CutParticleIndex[
        particleID,
        branch,
        First[#2],
        #1["Space"],
        #1["Variance"]
      ] &,
      slots
    ]
  ],
  signature
];

measurementPropertyValue[
  measurementParticleView[ordinal_, _CutParticleIR],
  "Ordinal",
  _MomentumRoutingIR
] := ordinal;

measurementResolveProperties[
  expr_,
  routing_MomentumRoutingIR
] := expr /. {
  ParticleField[particle_measurementParticleView] :>
    measurementPropertyValue[particle, "Field", routing],
  ParticleSector[particle_measurementParticleView] :>
    measurementPropertyValue[particle, "Sector", routing],
  ParticleMomentum[particle_measurementParticleView] :>
    measurementPropertyValue[particle, "Momentum", routing],
  ParticleSpin[particle_measurementParticleView] :>
    measurementPropertyValue[particle, "Spin", routing],
  ParticleSpinRepresentation[particle_measurementParticleView] :>
    measurementPropertyValue[
      particle,
      "SpinRepresentation",
      routing
    ],
  ParticleStateVariable[particle_measurementParticleView] :>
    measurementPropertyValue[particle, "StateVariable", routing],
  ParticleStateDomain[particle_measurementParticleView] :>
    measurementPropertyValue[particle, "StateDomain", routing],
  ParticleQuantumNumbers[particle_measurementParticleView] :>
    measurementPropertyValue[particle, "QuantumNumbers", routing],
  ParticleQuantumNumber[particle_measurementParticleView, name_] :>
    measurementPropertyValue[
      particle,
      {"QuantumNumber", name},
      routing
    ],
  ParticleIndices[particle_measurementParticleView] :>
    measurementPropertyValue[particle, "Indices", routing],
  ParticleOrdinal[particle_measurementParticleView] :>
    measurementPropertyValue[particle, "Ordinal", routing],
  ParticleProperty[particle_measurementParticleView, property_] :>
    measurementPropertyValue[particle, property, routing]
};

measurementPredicateValue[
  predicate_,
  particle_measurementParticleView,
  routing_MomentumRoutingIR
] := Module[{resolved},
  resolved = measurementResolveProperties[
    predicate /. CandidateParticle -> particle,
    routing
  ];
  If[
    ! FreeQ[resolved, _Failure | $Failed | _UndefinedMeasurement],
    Return[resolved]
  ];
  measurementEvaluatePredicate[resolved]
];

measurementEvaluatePredicate[True] := True;
measurementEvaluatePredicate[False] := False;

measurementEvaluatePredicate[
  MeasurementEqual[left_, right_]
] := SameQ[left, right];

measurementEvaluatePredicate[
  MeasurementUnequal[left_, right_]
] := UnsameQ[left, right];

measurementEvaluatePredicate[
  MeasurementLess[left_, right_]
] := Less[left, right];

measurementEvaluatePredicate[
  MeasurementLessEqual[left_, right_]
] := LessEqual[left, right];

measurementEvaluatePredicate[
  MeasurementGreater[left_, right_]
] := Greater[left, right];

measurementEvaluatePredicate[
  MeasurementGreaterEqual[left_, right_]
] := GreaterEqual[left, right];

measurementEvaluatePredicate[
  MeasurementMember[element_, collection_]
] := MemberQ[collection, element];

measurementEvaluatePredicate[
  MeasurementAnd[predicates_List]
] := And @@ (measurementEvaluatePredicate /@ predicates);

measurementEvaluatePredicate[
  MeasurementOr[predicates_List]
] := Or @@ (measurementEvaluatePredicate /@ predicates);

measurementEvaluatePredicate[
  MeasurementNot[value_]
] := Not[measurementEvaluatePredicate[value]];

measurementEvaluatePredicate[predicate_] := UndefinedMeasurement[
  "UnsupportedMeasurementPredicate",
  <|"Predicate" -> HoldForm[predicate]|>
];

measurementDomain[
  AllParticles,
  particles_List,
  _MomentumRoutingIR
] := particles;

measurementDomain[
  ParticlesWhere[predicate_],
  particles_List,
  routing_MomentumRoutingIR
] := Module[{values},
  values = measurementPredicateValue[predicate, #, routing] & /@ particles;
  If[
    ! VectorQ[values, BooleanQ],
    Return[UndefinedMeasurement[
      "MeasurementPredicateDidNotResolve",
      <|"Predicate" -> HoldForm[predicate], "Values" -> values|>
    ]]
  ];
  Pick[particles, values, True]
];

measurementDomain[
  OrderedPairs[domain_],
  particles_List,
  routing_MomentumRoutingIR
] := Module[{base},
  base = measurementDomain[domain, particles, routing];
  If[! ListQ[base], Return[base]];
  Select[Tuples[base, 2], measurementDistinctTupleQ]
];

measurementDomain[
  UnorderedPairs[domain_],
  particles_List,
  routing_MomentumRoutingIR
] := Module[{base},
  base = measurementDomain[domain, particles, routing];
  If[! ListQ[base], Return[base]];
  Subsets[base, {2}]
];

measurementDomain[
  DistinctTuples[domain_, arity_Integer],
  particles_List,
  routing_MomentumRoutingIR
] := Module[{base},
  base = measurementDomain[domain, particles, routing];
  If[! ListQ[base], Return[base]];
  Select[Tuples[base, arity], measurementDistinctTupleQ]
];

measurementDomain[
  TuplesWithReplacement[domain_, arity_Integer],
  particles_List,
  routing_MomentumRoutingIR
] := Module[{base},
  base = measurementDomain[domain, particles, routing];
  If[! ListQ[base], Return[base]];
  Tuples[base, arity]
];

measurementDomain[
  ParticleSubsets[domain_, size_Integer],
  particles_List,
  routing_MomentumRoutingIR
] := Module[{base},
  base = measurementDomain[domain, particles, routing];
  If[! ListQ[base], Return[base]];
  Subsets[base, {size}]
];

measurementDomain[domain_, _List, _MomentumRoutingIR] := UndefinedMeasurement[
  "UnsupportedMeasurementDomain",
  <|"Domain" -> HoldForm[domain]|>
];

measurementElementKey[
  measurementParticleView[ordinal_, _CutParticleIR]
] := ordinal;

measurementDistinctTupleQ[elements_List] := DuplicateFreeQ[
  measurementElementKey /@ elements
];

measurementBind[
  expr_,
  binder_,
  element_List
] := (expr /. ParticleAt[binder, position_Integer] :> element[[position]]) /.
  binder -> element;

measurementBind[expr_, binder_, element_measurementParticleView] :=
  expr /. binder -> element;

measurementCompileExpression[
  ReduceOver[domain_, binder_, operation_, body_],
  particles_List,
  routing_MomentumRoutingIR
] := Module[{elements, terms},
  elements = measurementDomain[domain, particles, routing];
  If[! ListQ[elements], Return[elements]];
  terms = measurementCompileExpression[
      measurementBind[body, binder, #],
      particles,
      routing
    ] & /@ elements;
  If[
    ! FreeQ[terms, _Failure | $Failed | _UndefinedMeasurement],
    Return[UndefinedMeasurement[
      "MeasurementBodyCompilationFailed",
      <|"Domain" -> HoldForm[domain], "Terms" -> terms|>
    ]]
  ];
  measurementReduce[operation, terms, domain]
];

measurementCompileExpression[
  MeasurementTensor[tensorID_, arguments_List, definition_Function],
  particles_List,
  routing_MomentumRoutingIR
] := Module[{compiledArguments, compiledDefinition},
  compiledArguments =
    measurementCompileExpression[#, particles, routing] & /@ arguments;
  If[
    ! FreeQ[compiledArguments, _Failure | $Failed | _UndefinedMeasurement],
    Return[UndefinedMeasurement[
      "MeasurementTensorArgumentCompilationFailed",
      <|"TensorID" -> tensorID, "Arguments" -> compiledArguments|>
    ]]
  ];
  compiledDefinition = definition[compiledArguments];
  IRTensor[
    tensorID,
    {},
    compiledArguments,
    <|
      "Role" -> "Measurement",
      "Definition" -> compiledDefinition
    |>
  ]
];

measurementCompileExpression[
  MeasurementTensor[tensorID_, arguments_List],
  _List,
  _MomentumRoutingIR
] := UndefinedMeasurement[
  "MeasurementTensorDefinitionRequired",
  <|"TensorID" -> tensorID, "Arguments" -> arguments|>
];

measurementCompileExpression[
  expr_?AtomQ,
  _List,
  _MomentumRoutingIR
] := expr;

measurementCompileExpression[
  expr_Association,
  particles_List,
  routing_MomentumRoutingIR
] := Map[
  measurementCompileExpression[#, particles, routing] &,
  expr
];

measurementCompileExpression[
  expr_,
  particles_List,
  routing_MomentumRoutingIR
] := measurementResolveProperties[
  Map[
    measurementCompileExpression[#, particles, routing] &,
    expr
  ],
  routing
];

measurementReduce[MeasurementSum, {}, _] := IRScalar[0];

measurementReduce[MeasurementSum, terms_List, _] := IRSum[terms];

measurementReduce[MeasurementProduct, {}, _] := IRScalar[1];

measurementReduce[MeasurementProduct, terms_List, _] := IRProduct[terms];

measurementReduce[
  MeasurementMinimum,
  {},
  domain_
] := UndefinedMeasurement[MeasurementMinimum, domain];

measurementReduce[
  MeasurementMinimum,
  terms_List,
  _
] := IRTensor[
  "MeasurementMinimum",
  {},
  terms,
  <|"Role" -> "MeasurementReduction"|>
];

measurementReduce[
  MeasurementMaximum,
  {},
  domain_
] := UndefinedMeasurement[MeasurementMaximum, domain];

measurementReduce[
  MeasurementMaximum,
  terms_List,
  _
] := IRTensor[
  "MeasurementMaximum",
  {},
  terms,
  <|"Role" -> "MeasurementReduction"|>
];

measurementReduce[operation_, _List, domain_] := UndefinedMeasurement[
  "UnsupportedMeasurementReduction",
  <|
    "Operation" -> HoldForm[operation],
    "Domain" -> HoldForm[domain]
  |>
];

measurementStateVariables[expr_] := DeleteDuplicates@Cases[
  expr,
  state_CutStateVariable :> state,
  Infinity
];

CompileMeasurement[
  IdentityMeasurement[measurementID_],
  CutGraphIR[cutGraphID_, _Association],
  MomentumRoutingIR[routingID_, _Association]
] := CompiledMeasurementIR[
  measurementID,
  <|
    "MeasurementID" -> measurementID,
    "CutGraphID" -> cutGraphID,
    "MomentumRoutingID" -> routingID,
    "Expression" -> IRScalar[1],
    "StateVariables" -> {},
    "ParticleOrdinalsAreStructural" -> True,
    "Parameters" -> <||>
  |>
];

CompileMeasurement[
  MeasurementOperator[measurementID_, data_Association],
  cutGraph : CutGraphIR[cutGraphID_, _Association],
  routing : MomentumRoutingIR[routingID_, _Association]
] := Module[{particles, expression},
  If[
    ! KeyExistsQ[data, "Expression"],
    Return[Failure[
      "MeasurementExpressionRequired",
      <|"MeasurementID" -> measurementID|>
    ]]
  ];
  particles = measurementParticleViews[cutGraph];
  expression = measurementCompileExpression[
    data["Expression"],
    particles,
    routing
  ];
  If[
    ! FreeQ[expression, _Failure | $Failed | _UndefinedMeasurement],
    Return[Failure[
      "MeasurementCompilationFailed",
      <|"MeasurementID" -> measurementID, "Expression" -> expression|>
    ]]
  ];
  CompiledMeasurementIR[
    measurementID,
    <|
      "MeasurementID" -> measurementID,
      "CutGraphID" -> cutGraphID,
      "MomentumRoutingID" -> routingID,
      "Expression" -> expression,
      "StateVariables" -> measurementStateVariables[expression],
      "ParticleOrdinalsAreStructural" -> True,
      "Parameters" -> Lookup[data, "Parameters", <||>]
    |>
  ]
];
