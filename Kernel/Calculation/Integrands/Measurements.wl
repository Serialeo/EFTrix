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

(* Measurements use ordinary operator records; Expression -> 1 is the
   identity measurement. Predicates and finite collection operations use
   inactive System heads so particle properties are bound before evaluation. *)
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
  <|"ParticleOrdinal" -> FirstArgument[#2], "CutParticle" -> #1|> &,
  data["CutParticles"]
];

measurementEdgeMomentum[
  (KeyValuePattern[{"RoutingID" -> _, "MomentumRouting" -> data_Association}]?(RecordQ["MomentumRouting"])),
  edgeID_
] := FirstArgument@Cases[
  data["EdgeMomentumMap"],
  (KeyValuePattern[{"EdgeID" -> edgeID, "MomentumAssignment" -> assignment_Association}]?(RecordQ["EdgeMomentumAssignment"])) :>
    assignment["Momentum"]
];

measurementPropertyValue[
  (KeyValuePattern[{"ParticleOrdinal" -> _, "CutParticle" -> particle_?(RecordQ["CutParticle"])}]?(RecordQ["MeasurementParticle"])),
  "Field",
  _?(RecordQ["MomentumRouting"])
] := ObjectPart[particle, 2]["Field"];

measurementPropertyValue[
  (KeyValuePattern[{"ParticleOrdinal" -> _, "CutParticle" -> particle_?(RecordQ["CutParticle"])}]?(RecordQ["MeasurementParticle"])),
  "Sector",
  _?(RecordQ["MomentumRouting"])
] := ObjectPart[particle, 2]["Sector"];

measurementPropertyValue[
  (KeyValuePattern[{"ParticleOrdinal" -> _, "CutParticle" -> particle_?(RecordQ["CutParticle"])}]?(RecordQ["MeasurementParticle"])),
  "Momentum",
  routing_?(RecordQ["MomentumRouting"])
] := measurementEdgeMomentum[
  routing,
  ObjectPart[particle, 2]["EdgeID"]
];

measurementPropertyValue[
  (KeyValuePattern[{"ParticleOrdinal" -> _, "CutParticle" -> particle_?(RecordQ["CutParticle"])}]?(RecordQ["MeasurementParticle"])),
  "Spin",
  _?(RecordQ["MomentumRouting"])
] := ObjectPart[particle, 2]["Spin"];

measurementPropertyValue[
  (KeyValuePattern[{"ParticleOrdinal" -> _, "CutParticle" -> particle_?(RecordQ["CutParticle"])}]?(RecordQ["MeasurementParticle"])),
  "SpinRepresentation",
  _?(RecordQ["MomentumRouting"])
] := ObjectPart[particle, 2]["SpinRepresentation"];

measurementPropertyValue[
  (KeyValuePattern[{"ParticleOrdinal" -> _, "CutParticle" -> particle_?(RecordQ["CutParticle"])}]?(RecordQ["MeasurementParticle"])),
  "StateVariable",
  _?(RecordQ["MomentumRouting"])
] := ObjectPart[particle, 2]["StateVariable"];

measurementPropertyValue[
  (KeyValuePattern[{"ParticleOrdinal" -> _, "CutParticle" -> particle_?(RecordQ["CutParticle"])}]?(RecordQ["MeasurementParticle"])),
  "StateDomain",
  _?(RecordQ["MomentumRouting"])
] := ObjectPart[particle, 2]["StateDomain"];

measurementPropertyValue[
  (KeyValuePattern[{"ParticleOrdinal" -> _, "CutParticle" -> particle_?(RecordQ["CutParticle"])}]?(RecordQ["MeasurementParticle"])),
  "QuantumNumbers",
  _?(RecordQ["MomentumRouting"])
] := ObjectPart[particle, 2]["QuantumNumbers"];

measurementPropertyValue[
  view_?(RecordQ["MeasurementParticle"]),
  {"QuantumNumber", name_},
  routing_?(RecordQ["MomentumRouting"])
] := measurementPropertyValue[
  view,
  "QuantumNumbers",
  routing
][name];

measurementPropertyValue[
  (KeyValuePattern[{"ParticleOrdinal" -> _, "CutParticle" ->
    particle : (KeyValuePattern[{"ParticleID" -> particleID_, "State" -> _Association}]?(RecordQ["CutParticle"]))
  }]?(RecordQ["MeasurementParticle"])),
  "Indices",
  _?(RecordQ["MomentumRouting"])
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
      <|"CutParticleID" -> particleID, "Contour" -> branch,
        "IndexSlot" -> FirstArgument[#2], "IndexSpace" -> #1["Space"],
        "Variance" -> #1["Variance"]|> &,
      slots
    ]
  ],
  signature
];

measurementPropertyValue[
  (KeyValuePattern[{"ParticleOrdinal" -> ordinal_, "CutParticle" -> _?(RecordQ["CutParticle"])}]?(RecordQ["MeasurementParticle"])),
  "Ordinal",
  _?(RecordQ["MomentumRouting"])
] := ordinal;

measurementResolveProperties[
  expr_,
  routing_?(RecordQ["MomentumRouting"])
] := expr /. {
  (KeyValuePattern[{"ParticleField" -> particle_?(RecordQ["MeasurementParticle"])}]?(RecordQ["ParticleField"])) :>
    measurementPropertyValue[particle, "Field", routing],
  (KeyValuePattern[{"ParticleSector" -> particle_?(RecordQ["MeasurementParticle"])}]?(RecordQ["ParticleSector"])) :>
    measurementPropertyValue[particle, "Sector", routing],
  (KeyValuePattern[{"ParticleMomentum" -> particle_?(RecordQ["MeasurementParticle"])}]?(RecordQ["ParticleMomentum"])) :>
    measurementPropertyValue[particle, "Momentum", routing],
  (KeyValuePattern[{"ParticleSpin" -> particle_?(RecordQ["MeasurementParticle"])}]?(RecordQ["ParticleSpin"])) :>
    measurementPropertyValue[particle, "Spin", routing],
  (KeyValuePattern[{"ParticleSpinRepresentation" -> particle_?(RecordQ["MeasurementParticle"])}]?(RecordQ["ParticleSpinRepresentation"])) :>
    measurementPropertyValue[
      particle,
      "SpinRepresentation",
      routing
    ],
  (KeyValuePattern[{"ParticleStateVariable" -> particle_?(RecordQ["MeasurementParticle"])}]?(RecordQ["ParticleStateVariable"])) :>
    measurementPropertyValue[particle, "StateVariable", routing],
  (KeyValuePattern[{"ParticleStateDomain" -> particle_?(RecordQ["MeasurementParticle"])}]?(RecordQ["ParticleStateDomain"])) :>
    measurementPropertyValue[particle, "StateDomain", routing],
  (KeyValuePattern[{"ParticleQuantumNumbers" -> particle_?(RecordQ["MeasurementParticle"])}]?(RecordQ["ParticleQuantumNumbers"])) :>
    measurementPropertyValue[particle, "QuantumNumbers", routing],
  (KeyValuePattern[{"Particle" -> particle_?(RecordQ["MeasurementParticle"]), "QuantumNumber" -> name_}]?(RecordQ["ParticleQuantumNumber"])) :>
    measurementPropertyValue[
      particle,
      {"QuantumNumber", name},
      routing
    ],
  (KeyValuePattern[{"ParticleIndices" -> particle_?(RecordQ["MeasurementParticle"])}]?(RecordQ["ParticleIndices"])) :>
    measurementPropertyValue[particle, "Indices", routing],
  (KeyValuePattern[{"ParticleOrdinal" -> particle_?(RecordQ["MeasurementParticle"])}]?(RecordQ["ParticleOrdinal"])) :>
    measurementPropertyValue[particle, "Ordinal", routing],
  (KeyValuePattern[{"Particle" -> particle_?(RecordQ["MeasurementParticle"]), "Property" -> property_}]?(RecordQ["ParticleProperty"])) :>
    measurementPropertyValue[particle, property, routing]
};

measurementPredicateValue[
  predicate_,
  particle_?(RecordQ["MeasurementParticle"]),
  routing_?(RecordQ["MomentumRouting"])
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
  Inactive[SameQ][left_, right_]
] := SameQ[left, right];

measurementEvaluatePredicate[
  Inactive[UnsameQ][left_, right_]
] := UnsameQ[left, right];

measurementEvaluatePredicate[
  Inactive[Less][left_, right_]
] := Less[left, right];

measurementEvaluatePredicate[
  Inactive[LessEqual][left_, right_]
] := LessEqual[left, right];

measurementEvaluatePredicate[
  Inactive[Greater][left_, right_]
] := Greater[left, right];

measurementEvaluatePredicate[
  Inactive[GreaterEqual][left_, right_]
] := GreaterEqual[left, right];

measurementEvaluatePredicate[
  (KeyValuePattern[{"Observable" -> element_, "AllowedValues" -> collection_}]?(RecordQ["MeasurementMember"]))
] := MemberQ[collection, element];

measurementEvaluatePredicate[
  Inactive[And][predicates___]
] := And @@ (measurementEvaluatePredicate /@ {predicates});

measurementEvaluatePredicate[
  Inactive[Or][predicates___]
] := Or @@ (measurementEvaluatePredicate /@ {predicates});

measurementEvaluatePredicate[
  Inactive[Not][value_]
] := Not[measurementEvaluatePredicate[value]];

measurementEvaluatePredicate[predicate_] := Failure[
  "InvalidMeasurementPredicate",
  <|"Predicate" -> HoldForm[predicate]|>
];

measurementDomain[
  AllParticles,
  particles_List,
  _?(RecordQ["MomentumRouting"])
] := particles;

measurementDomain[
  (KeyValuePattern[{"ParticleCondition" -> predicate_}]?(RecordQ["ParticlesWhere"])),
  particles_List,
  routing_?(RecordQ["MomentumRouting"])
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
  Inactive[Permutations][domain_, {arity_Integer}],
  particles_List,
  routing_?(RecordQ["MomentumRouting"])
] := Module[{base},
  base = measurementDomain[domain, particles, routing];
  If[! ListQ[base], Return[base]];
  measurementDistinctTuples[base, arity]
];

measurementDomain[
  Inactive[Tuples][domain_, arity_Integer],
  particles_List,
  routing_?(RecordQ["MomentumRouting"])
] := Module[{base},
  base = measurementDomain[domain, particles, routing];
  If[! ListQ[base], Return[base]];
  Tuples[base, arity]
];

measurementDomain[
  Inactive[Subsets][domain_, {size_Integer}],
  particles_List,
  routing_?(RecordQ["MomentumRouting"])
] := Module[{base},
  base = measurementDomain[domain, particles, routing];
  If[! ListQ[base], Return[base]];
  Subsets[base, {size}]
];

measurementDomain[domain_, _List, _?(RecordQ["MomentumRouting"])] := Failure[
  "InvalidMeasurementDomain",
  <|"Domain" -> HoldForm[domain]|>
];

measurementElementKey[
  (KeyValuePattern[{"ParticleOrdinal" -> ordinal_, "CutParticle" -> _?(RecordQ["CutParticle"])}]?(RecordQ["MeasurementParticle"]))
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

(* Substitution respects explicit reduction binders and the implicit
   CandidateParticle binder of a collection predicate. *)
measurementBind[expr_, binder_, element_] := Which[
  SameQ[expr,binder],element,
  AtomQ[expr] && !AssociationQ[expr],expr,
  RecordQ["ReduceOver"][expr],Join[expr,<|
    "Collection"->measurementBind[expr["Collection"],binder,element],
    "Integrand"->If[SameQ[expr["BoundParticle"],binder],expr["Integrand"],
      measurementBind[expr["Integrand"],binder,element]]|>],
  RecordQ["ParticlesWhere"][expr] && SameQ[binder,CandidateParticle],expr,
  RecordQ["ParticleAt"][expr] && SameQ[expr["ParticleCollection"],binder] && ListQ[element],
    ObjectPart[element,expr["ParticlePosition"]],
  True,Map[measurementBind[#,binder,element]&,expr]
];

measurementCompileExpression[
  (KeyValuePattern[{"Collection" -> domain_, "BoundParticle" -> binder_, "Reduction" -> operation_, "Integrand" -> body_}]?(RecordQ["ReduceOver"])),
  particles_List,
  routing_?(RecordQ["MomentumRouting"])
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
  expr_?(AtomQ[#] && !AssociationQ[#] &),
  _List,
  _?(RecordQ["MomentumRouting"])
] := expr;

measurementCompileExpression[
  expr_Association,
  particles_List,
  routing_?(RecordQ["MomentumRouting"])
] := measurementResolveProperties[Map[
  measurementCompileExpression[#, particles, routing] &,
  expr
], routing];

measurementCompileExpression[
  expr_,
  particles_List,
  routing_?(RecordQ["MomentumRouting"])
] := measurementResolveProperties[
  Map[
    measurementCompileExpression[#, particles, routing] &,
    expr
  ],
  routing
];

measurementReduce[Total, {}] := 0;

(* Equal summands are one term times their multiplicity. *)
measurementReduce[Total, terms_List] := Inactive[Total][
  Replace[Tally[terms], {{term_, 1} :> term, {term_, n_} :> Inactive[Apply][Times, {n, term}]}, {1}]];

measurementReduce[Times, {}] := 1;

measurementReduce[Times, terms_List] := Inactive[Apply][Times, terms];

measurementReduce[operation_, _List] := Failure[
  "InvalidMeasurementReduction",
  <|
    "Operation" -> HoldForm[operation]
  |>
];

(* Compilation binds the declared operator to the cut particles. It preserves
   the exact measurement: an asymptotic operation on a complete integral cannot
   be replaced by selecting powers of its measurement factor in isolation. *)
measurementCompileForCut[
  (KeyValuePattern[{"MeasurementID" -> measurementID_, "Measurement" -> data_Association}]?(RecordQ["MeasurementOperator"])),
  cutGraph : (KeyValuePattern[{"CutID" -> _, "Selection" -> _Association}]?(RecordQ["CutGraph"])),
  routing : (KeyValuePattern[{"RoutingID" -> _, "MomentumRouting" -> _Association}]?(RecordQ["MomentumRouting"]))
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
  <|"MeasurementID" -> measurementID, "CompiledMeasurement" -> <|
      "Expression" -> canonicalizeIR[expression],
      "Parameters" -> Lookup[data, "Parameters", <||>]
    |>|>
];

