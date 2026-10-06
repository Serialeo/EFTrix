ClearAll[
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
  measurementReduce,measurementValidateDeclaration,measurementCompileForCut
];

measurementValidateDeclaration[IdentityMeasurement[_],_List:{}] := {};
measurementValidateDeclaration[MeasurementOperator[id_,data_Association],known_List:{}] := Module[
  {parameters=Lookup[data,"Parameters",<||>],declarations,agreement},
  If[!KeyExistsQ[data,"Expression"],Return[Failure["MeasurementExpressionRequired",<|"MeasurementID"->id|>]]];
  If[!AssociationQ[parameters] || !AllTrue[Values[parameters],MatchQ[#,_IRScalarParameter|_IRExternalVector]&],
    Return[Failure["MeasurementParameterDeclarationsRequired",<|"MeasurementID"->id|>]]];
  declarations=irValidateParameterDeclarations[data,known];
  If[FailureQ[declarations],Return[declarations]];
  agreement=irParameterDeclarationsAgree[Join[known,declarations]];
  If[FailureQ[agreement],agreement,declarations]
];
measurementValidateDeclaration[measurement_,_List:{}] := Failure["MeasurementDeclarationRequired",<|"Measurement"->HoldForm[measurement]|>];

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
] := particle[[2]]["Field"];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_CutParticleIR],
  "Sector",
  _MomentumRoutingIR
] := particle[[2]]["Sector"];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_CutParticleIR],
  "Momentum",
  routing_MomentumRoutingIR
] := measurementEdgeMomentum[
  routing,
  particle[[2]]["EdgeID"]
];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_CutParticleIR],
  "Spin",
  _MomentumRoutingIR
] := particle[[2]]["Spin"];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_CutParticleIR],
  "SpinRepresentation",
  _MomentumRoutingIR
] := particle[[2]]["SpinRepresentation"];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_CutParticleIR],
  "StateVariable",
  _MomentumRoutingIR
] := particle[[2]]["StateVariable"];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_CutParticleIR],
  "StateDomain",
  _MomentumRoutingIR
] := particle[[2]]["StateDomain"];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_CutParticleIR],
  "QuantumNumbers",
  _MomentumRoutingIR
] := particle[[2]]["QuantumNumbers"];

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
  particle[[2]]["CutIndexSignature"]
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
    ! FreeQ[resolved, _Failure | $Failed],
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

measurementEvaluatePredicate[predicate_] := Failure[
  "InvalidMeasurementPredicate",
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
    Return[Failure[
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

measurementDomain[domain_, _List, _MomentumRoutingIR] := Failure[
  "InvalidMeasurementDomain",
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
    ! FreeQ[terms, _Failure | $Failed],
    Return[Failure[
      "MeasurementBodyCompilationFailed",
      <|"Domain" -> HoldForm[domain], "Terms" -> terms|>
    ]]
  ];
  measurementReduce[operation, terms]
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

measurementReduce[MeasurementSum, {}] := IRScalar[0];

measurementReduce[MeasurementSum, terms_List] := IRSum[terms];

measurementReduce[MeasurementProduct, {}] := IRScalar[1];

measurementReduce[MeasurementProduct, terms_List] := IRProduct[terms];

measurementReduce[operation_, _List] := Failure[
  "InvalidMeasurementReduction",
  <|
    "Operation" -> HoldForm[operation]
  |>
];

measurementCompileForCut[
  IdentityMeasurement[measurementID_],
  CutGraphIR[_, _Association],
  MomentumRoutingIR[_, _Association]
] := CompiledMeasurementIR[
  measurementID,
  <|
    "Expression" -> IRScalar[1],
    "Parameters" -> <||>
  |>
];

(* Compilation binds the declared operator to the cut particles. It preserves
   the exact measurement: an asymptotic operation on a complete integral cannot
   be replaced by selecting powers of its measurement factor in isolation. *)
measurementCompileForCut[
  MeasurementOperator[measurementID_, data_Association],
  cutGraph : CutGraphIR[_, _Association],
  routing : MomentumRoutingIR[_, _Association]
] := Module[{particles, expression},
  particles = measurementParticleViews[cutGraph];
  expression = measurementCompileExpression[
    data["Expression"],
    particles,
    routing
  ];
  If[
    ! FreeQ[expression, _Failure | $Failed],
    Return[Failure[
      "MeasurementCompilationFailed",
      <|"MeasurementID" -> measurementID, "Expression" -> expression|>
    ]]
  ];
  CompiledMeasurementIR[
    measurementID,
    <|
      "Expression" -> canonicalizeIR[expression],
      "Parameters" -> Lookup[data, "Parameters", <||>]
    |>
  ]
];

CompileMeasurement[measurement_,cut_CutGraphIR,routing_MomentumRoutingIR] := Module[{declarations},
  declarations=measurementValidateDeclaration[measurement];
  If[FailureQ[declarations],declarations,measurementCompileForCut[measurement,cut,routing]]
];
