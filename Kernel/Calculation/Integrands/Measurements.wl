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
  measurementDistinctTuples,
  measurementBind,
  measurementCompileExpression,
  measurementReduce,measurementValidateDeclaration,measurementCompileForCut
];

measurementValidateDeclaration[IdentityMeasurement[_],_List:{}] := {};
measurementValidateDeclaration[(KeyValuePattern[{"MeasurementID" -> id_, "Measurement" -> data_Association}]?(RecordQ["MeasurementOperator"])),known_List:{}] := Module[
  {parameters=Lookup[data,"Parameters",<||>],declarations,agreement},
  If[!KeyExistsQ[data,"Expression"],Return[Failure["MeasurementExpressionRequired",<|"MeasurementID"->id|>]]];
  If[!AssociationQ[parameters] || !AllTrue[Values[parameters],MatchQ[#,(_?(RecordQ["ScalarParameter"]))|(_?(RecordQ["ExternalVector"]))]&],
    Return[Failure["MeasurementParameterDeclarationsRequired",<|"MeasurementID"->id|>]]];
  declarations=irValidateParameterDeclarations[data,known];
  If[FailureQ[declarations],Return[declarations]];
  agreement=irParameterDeclarationsAgree[Join[known,declarations]];
  If[FailureQ[agreement],agreement,declarations]
];
measurementValidateDeclaration[measurement_,_List:{}] := Failure["MeasurementDeclarationRequired",<|"Measurement"->HoldForm[measurement]|>];

measurementParticleViews[(KeyValuePattern[{"CutID" -> _, "Selection" -> data_Association}]?(RecordQ["CutGraph"]))] := MapIndexed[
  measurementParticleView[FirstArgument[#2], #1] &,
  data["CutParticles"]
];

measurementEdgeMomentum[
  MomentumRoutingIR[_, data_Association],
  edgeID_
] := FirstArgument@Cases[
  data["EdgeMomentumMap"],
  EdgeMomentumAssignment[edgeID, assignment_Association] :>
    assignment["Momentum"]
];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_?(RecordQ["CutParticle"])],
  "Field",
  _MomentumRoutingIR
] := ObjectPart[particle, 2]["Field"];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_?(RecordQ["CutParticle"])],
  "Sector",
  _MomentumRoutingIR
] := ObjectPart[particle, 2]["Sector"];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_?(RecordQ["CutParticle"])],
  "Momentum",
  routing_MomentumRoutingIR
] := measurementEdgeMomentum[
  routing,
  ObjectPart[particle, 2]["EdgeID"]
];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_?(RecordQ["CutParticle"])],
  "Spin",
  _MomentumRoutingIR
] := ObjectPart[particle, 2]["Spin"];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_?(RecordQ["CutParticle"])],
  "SpinRepresentation",
  _MomentumRoutingIR
] := ObjectPart[particle, 2]["SpinRepresentation"];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_?(RecordQ["CutParticle"])],
  "StateVariable",
  _MomentumRoutingIR
] := ObjectPart[particle, 2]["StateVariable"];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_?(RecordQ["CutParticle"])],
  "StateDomain",
  _MomentumRoutingIR
] := ObjectPart[particle, 2]["StateDomain"];

measurementPropertyValue[
  measurementParticleView[ordinal_, particle_?(RecordQ["CutParticle"])],
  "QuantumNumbers",
  _MomentumRoutingIR
] := ObjectPart[particle, 2]["QuantumNumbers"];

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
    particle : (KeyValuePattern[{"ParticleID" -> particleID_, "State" -> _Association}]?(RecordQ["CutParticle"]))
  ],
  "Indices",
  _MomentumRoutingIR
] := measurementParticleIndices[
  particleID,
  ObjectPart[particle, 2]["CutIndexSignature"]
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
        FirstArgument[#2],
        #1["Space"],
        #1["Variance"]
      ] &,
      slots
    ]
  ],
  signature
];

measurementPropertyValue[
  measurementParticleView[ordinal_, (_?(RecordQ["CutParticle"]))],
  "Ordinal",
  _MomentumRoutingIR
] := ordinal;

measurementResolveProperties[
  expr_,
  routing_MomentumRoutingIR
] := expr /. {
  (KeyValuePattern[{"ParticleField" -> particle_measurementParticleView}]?(RecordQ["ParticleField"])) :>
    measurementPropertyValue[particle, "Field", routing],
  (KeyValuePattern[{"ParticleSector" -> particle_measurementParticleView}]?(RecordQ["ParticleSector"])) :>
    measurementPropertyValue[particle, "Sector", routing],
  (KeyValuePattern[{"ParticleMomentum" -> particle_measurementParticleView}]?(RecordQ["ParticleMomentum"])) :>
    measurementPropertyValue[particle, "Momentum", routing],
  (KeyValuePattern[{"ParticleSpin" -> particle_measurementParticleView}]?(RecordQ["ParticleSpin"])) :>
    measurementPropertyValue[particle, "Spin", routing],
  (KeyValuePattern[{"ParticleSpinRepresentation" -> particle_measurementParticleView}]?(RecordQ["ParticleSpinRepresentation"])) :>
    measurementPropertyValue[
      particle,
      "SpinRepresentation",
      routing
    ],
  ParticleStateVariable[particle_measurementParticleView] :>
    measurementPropertyValue[particle, "StateVariable", routing],
  (KeyValuePattern[{"ParticleStateDomain" -> particle_measurementParticleView}]?(RecordQ["ParticleStateDomain"])) :>
    measurementPropertyValue[particle, "StateDomain", routing],
  (KeyValuePattern[{"ParticleQuantumNumbers" -> particle_measurementParticleView}]?(RecordQ["ParticleQuantumNumbers"])) :>
    measurementPropertyValue[particle, "QuantumNumbers", routing],
  (KeyValuePattern[{"Particle" -> particle_measurementParticleView, "QuantumNumber" -> name_}]?(RecordQ["ParticleQuantumNumber"])) :>
    measurementPropertyValue[
      particle,
      {"QuantumNumber", name},
      routing
    ],
  (KeyValuePattern[{"ParticleIndices" -> particle_measurementParticleView}]?(RecordQ["ParticleIndices"])) :>
    measurementPropertyValue[particle, "Indices", routing],
  (KeyValuePattern[{"ParticleOrdinal" -> particle_measurementParticleView}]?(RecordQ["ParticleOrdinal"])) :>
    measurementPropertyValue[particle, "Ordinal", routing],
  (KeyValuePattern[{"Particle" -> particle_measurementParticleView, "Property" -> property_}]?(RecordQ["ParticleProperty"])) :>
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
  (KeyValuePattern[{"Observable" -> element_, "AllowedValues" -> collection_}]?(RecordQ["MeasurementMember"]))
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
  (KeyValuePattern[{"ParticleCondition" -> predicate_}]?(RecordQ["ParticlesWhere"])),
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
  measurementDistinctTuples[base, 2]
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
  measurementDistinctTuples[base, arity]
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
  measurementParticleView[ordinal_, (_?(RecordQ["CutParticle"]))]
] := ordinal;

(* The tuples of Tuples[base, arity] whose elements have distinct keys, in
   the same order, built by extending only distinct prefixes. *)
measurementDistinctTuples[base_List, arity_Integer] := Module[
  {keys = measurementElementKey /@ base, extend},
  If[arity > CountDistinct[keys], Return[{}]];
  extend[prefix_List, used_List, 0] := {prefix};
  extend[prefix_List, used_List, remaining_Integer] := Join @@ Table[
    If[MemberQ[used, keys[[i]]], {},
      extend[Append[prefix, base[[i]]], Append[used, keys[[i]]], remaining - 1]],
    {i, Length[base]}];
  extend[{}, {}, arity]
];

measurementBind[
  expr_,
  binder_,
  element_List
] := (expr /. (KeyValuePattern[{"ParticleCollection" -> binder, "ParticlePosition" -> position_Integer}]?(RecordQ["ParticleAt"])) :> ObjectPart[element, position]) /.
  binder -> element;

measurementBind[expr_, binder_, element_measurementParticleView] :=
  expr /. binder -> element;

measurementCompileExpression[
  (KeyValuePattern[{"Collection" -> domain_, "BoundParticle" -> binder_, "Reduction" -> operation_, "Integrand" -> body_}]?(RecordQ["ReduceOver"])),
  particles_List,
  routing_MomentumRoutingIR
] := Module[{elements, terms},
  elements = measurementDomain[domain, particles, routing];
  If[! ListQ[elements], Return[elements]];
  (* A body free of its binder has one value for every element. *)
  terms = If[FreeQ[body, binder],
    ConstantArray[measurementCompileExpression[body, particles, routing], Length[elements]],
    measurementCompileExpression[
      measurementBind[body, binder, #],
      particles,
      routing
    ] & /@ elements];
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
] := measurementResolveProperties[Map[
  measurementCompileExpression[#, particles, routing] &,
  expr
], routing];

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

measurementReduce[MeasurementSum, {}] := (0);

(* Equal summands are one term times their multiplicity. *)
measurementReduce[MeasurementSum, terms_List] := Inactive[Total][
  Replace[Tally[terms], {{term_, 1} :> term, {term_, n_} :> Inactive[Apply][Times, {n, term}]}, {1}]];

measurementReduce[MeasurementProduct, {}] := (1);

measurementReduce[MeasurementProduct, terms_List] := Inactive[Apply][Times, terms];

measurementReduce[operation_, _List] := Failure[
  "InvalidMeasurementReduction",
  <|
    "Operation" -> HoldForm[operation]
  |>
];

measurementCompileForCut[
  IdentityMeasurement[measurementID_],
  (KeyValuePattern[{"CutID" -> _, "Selection" -> _Association}]?(RecordQ["CutGraph"])),
  MomentumRoutingIR[_, _Association]
] := CompiledMeasurementIR[
  measurementID,
  <|
    "Expression" -> (1),
    "Parameters" -> <||>
  |>
];

(* Compilation binds the declared operator to the cut particles. It preserves
   the exact measurement: an asymptotic operation on a complete integral cannot
   be replaced by selecting powers of its measurement factor in isolation. *)
measurementCompileForCut[
  (KeyValuePattern[{"MeasurementID" -> measurementID_, "Measurement" -> data_Association}]?(RecordQ["MeasurementOperator"])),
  cutGraph : (KeyValuePattern[{"CutID" -> _, "Selection" -> _Association}]?(RecordQ["CutGraph"])),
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

