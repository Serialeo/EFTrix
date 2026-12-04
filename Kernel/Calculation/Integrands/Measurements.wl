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
  measurementCompileExpression, measurementCompileNode,
  measurementReduce,measurementValidateDeclaration,measurementCompileForCut,
  measurementColorInsertion,measurementDirectionDelta,measurementDirectionWeight,measurementCelestialFarQ,measurementDot,
  measurementCelestialSquare,measurementCelestialDistance,measurementCelestialConstants,
  measurementCelestialReduced,measurementCelestialKernel,measurementCelestialRemainder,$measurementDirectionWeights
];

(* Measurements use ordinary operator records; Expression -> 1 is the
   identity measurement. Predicates and finite collection operations use
   inactive System heads so particle properties are bound before evaluation. *)
measurementValidateDeclaration[(KeyValuePattern[{"MeasurementID" -> id_, "Measurement" -> data_Association}]?(RecordQ["MeasurementOperator"])),known_List:{}] := Module[
  {parameters=Lookup[data,"Parameters",<||>],declarations,agreement},
  If[!KeyExistsQ[data,"Expression"],Return[Failure["MeasurementExpressionRequired",<|"MeasurementID"->id|>]]];
  If[!AssociationQ[parameters] || !AllTrue[Values[parameters],MatchQ[#,(_?(RecordQ["ScalarParameter"]))|(_?(RecordQ["ExternalVector"]))]&],
    Return[Failure["MeasurementParameterDeclarationsRequired",<|"MeasurementID"->id|>]]];
  (* A collection function is held until the cut supplies its arguments.
     Its external parameters are declared in Parameters, as for other measurements. *)
  declarations=irValidateParameterDeclarations[data /. Inactive[Apply][_Function, AllParticles] :> AllParticles,known];
  If[FailureQ[declarations],Return[declarations]];
  agreement=irParameterDeclarationsAgree[Join[known,declarations]];
  If[FailureQ[agreement],agreement,declarations]
];
measurementValidateDeclaration[measurement_,_List:{}] := Failure["MeasurementDeclarationRequired",<|"Measurement"->HoldForm[measurement]|>];

measurementParticleViews[(KeyValuePattern[{"CutID" -> _, "Cut" -> data_Association}]?(RecordQ["CutGraph"]))] := MapIndexed[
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
  (KeyValuePattern[{"ColorCharges" -> charges_List}]?(RecordQ["ParticleColorCharges"])) :>
    measurementColorInsertion[charges, routing],
  (KeyValuePattern[{"DirectionDelta" -> data_Association}]?(RecordQ["MeasurementDirectionDelta"])) :>
    measurementDirectionDelta[data],
  (KeyValuePattern[{"ParticleOrdinal" -> particle_?(RecordQ["MeasurementParticle"])}]?(RecordQ["ParticleOrdinal"])) :>
    measurementPropertyValue[particle, "Ordinal", routing],
  (KeyValuePattern[{"Particle" -> particle_?(RecordQ["MeasurementParticle"]), "Property" -> property_}]?(RecordQ["ParticleProperty"])) :>
    measurementPropertyValue[particle, property, routing]
};

(* <|"DirectionDelta" -> <|"Direction" -> n, "ConjugateDirection" -> nbar,
   "Vector" -> k|>|>, n.nbar = 2: the delta on the unit sphere of the frame
   (n + nbar)/2 between the direction of n and that of the massless momentum
   k, which integrates to 1 over the direction of n (DirectionDelta). *)
measurementDirectionDelta[data_Association] := Inactive[DiracDelta][<|"Tensor" -> "DirectionDelta", "Indices" -> {},
  "Arguments" -> {data["Direction"], data["ConjugateDirection"], data["Vector"]},
  "Properties" -> <|"MomentumSpace" -> data["Direction"]["VectorSpace"]|>|>];

(* Charges on one line keep their declared order; lines commute. *)
measurementColorInsertion[charges_List, routing_] := <|"ColorInsertionLines" -> Map[Function[line,
  With[{indices = measurementPropertyValue[First[line]["ChargedParticle"], "Indices", routing]},
    <|"LineIndices" -> Map[First[Select[indices[#], algebraSpaceKind[#["IndexSpace"]] === "LieColor" &]] &, {"T", "AntiT"}],
      "LineCharges" -> Lookup[line, "ChargeIndex"]|>]],
  GatherBy[charges, measurementElementKey[#["ChargedParticle"]] &]]|>;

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

measurementBind[
  expr_,
  binder_,
  element_List
] := (expr /. (KeyValuePattern[{"ParticleCollection" -> binder, "ParticlePosition" -> position_Integer}]?(RecordQ["ParticleAt"])) :> ObjectPart[element, position]) /.
  binder -> element;

measurementBind[expr_, binder_, element_?(RecordQ["MeasurementParticle"])] :=
  expr /. binder -> element;

(* Apply a declared pure function to the particles of the whole cut together.
   Its result uses the same particle properties and arithmetic as a reduction. *)
measurementCompileNode[
  Inactive[Apply][function_Function, AllParticles],
  particles_List, _, visit_
] := visit[Apply[function, particles]];

measurementCompileNode[
  (KeyValuePattern[{"Collection" -> domain_, "BoundParticle" -> binder_, "Reduction" -> operation_, "Integrand" -> body_}]?(RecordQ["ReduceOver"])),
  particles_List,
  routing_, visit_
] := Module[{elements, terms},
  elements = measurementDomain[domain, particles, routing];
  If[! ListQ[elements], Return[elements]];
  (* A body free of its binder has one value for every element. *)
  terms = If[FreeQ[body, binder],
    ConstantArray[visit[body], Length[elements]],
    visit[measurementBind[body, binder, #]] & /@ elements];
  If[
    ! FreeQ[terms, _Failure | $Failed],
    Return[Failure[
      "MeasurementBodyCompilationFailed",
      <|"Domain" -> HoldForm[domain], "Terms" -> terms|>
    ]]
  ];
  measurementReduce[operation, terms]
];

(* The direction y = p_T/(n.p) of a particle scales with the power of its
   mode; a point with y beyond the scale of the measured directions is far
   (Kernel/Mathematics/Integrals/CelestialKernels.wl), and so is a light-cone
   direction, at infinite y, where a graph of zero projective weight leaves no
   constant. *)
measurementDirectionWeight[(KeyValuePattern[{"ParticleOrdinal" -> _, "CutParticle" -> particle_?(RecordQ["CutParticle"])}]?(RecordQ["MeasurementParticle"]))] :=
  $measurementDirectionWeights[ObjectPart[particle, 2]["Mode"]];

measurementCelestialFarQ[point_, _] /; RecordQ["Momentum"][point] := True;
measurementCelestialFarQ[(KeyValuePattern[{"ParticleMomentum" -> particle_}]?(RecordQ["ParticleMomentum"])), scaling_] :=
  measurementDirectionWeight[particle] < scaling;

measurementDot[metric_, left_, right_] := <|"Metric" -> metric, "LeftVector" -> left, "RightVector" -> right|>;

(* y.y of a massless momentum, with n.nbar = 2. *)
measurementCelestialSquare[p_, {n_, nbar_}] := Inactive[Apply][Times, {
  measurementDot[ObjectPart[n, 2], nbar, p], Inactive[Power][measurementDot[ObjectPart[n, 2], n, p], (-1)]}];

measurementCelestialDistance[p_, q_, {n_, _}] := Inactive[Apply][Times, {
  2, measurementDot[ObjectPart[n, 2], p, q],
  Inactive[Power][measurementDot[ObjectPart[n, 2], n, p], -1],
  Inactive[Power][measurementDot[ObjectPart[n, 2], n, q], -1]}];

measurementCelestialConstants[constants_List, directions_List] := Map[
  Function[constant, Inactive[Power][
    If[ListQ[First[constant]], measurementCelestialDistance[Sequence @@ First[constant], directions],
      measurementCelestialSquare[First[constant], directions]], -Last[constant]]], constants];

(* Consume a graph in resolved momentum directions. Chain integration is
   shared with the scalar mathematics; any remaining graph stays explicit. *)
measurementCelestialReduced[kernel_, rows_List] := Module[
  {b = kernel["CelestialFourierVector"], scale = kernel["CelestialFourierScale"],
   directions = kernel["CelestialDirections"], fourier = kernel["CelestialFourierPoint"],
   d, reduced, edges, internal, coefficient, e, y, metric},
  d = algebraSpaceData[ObjectPart[b, 2]]["Dimension"];
  metric = ObjectPart[First[directions], 2];
  reduced = celestialChainReduce[kernel["CelestialPoints"], fourier, rows, d];
  If[reduced["Coefficient"] === 0, Return[0]];
  {edges, internal} = Lookup[reduced, {"Edges", "Internal"}];
  coefficient = Inactivate[reduced["Coefficient"], Gamma | Power | Times] /.
    Inactive[Times][factors___] :> Inactive[Apply][Times, {factors}];
  If[Length[internal] === 1 && Length[edges] === 1,
    e = Last[First[edges]];
    y = First[DeleteCases[Most[First[edges]], fourier]];
    Inactive[Apply][Times, {coefficient,
      Inactive[Power][Pi, d/2], Inactive[Power][2, d-2 e],
      Inactive[Gamma][d/2-e], Inactive[Power][Inactive[Gamma][e], -1],
      Inactive[Power][Inactive[Apply][Times, {-1, Inactive[Power][scale, 2], measurementDot[metric, b, b]}], e-d/2],
      Inactive[Exp][Inactive[Apply][Times, {I, scale, measurementDot[metric, b, y],
        Inactive[Power][measurementDot[metric, First[directions], y], -1]}]]}],
    Inactive[Apply][Times, {coefficient, Join[kernel, <|"CelestialPoints" -> internal,
      "CelestialEdges" -> Map[<|"EdgePoints" -> Most[#], "EdgeExponent" -> Last[#]|> &, edges]|>]}]]
];

(* The leading power of a kernel on one cut: far points leave its graph, an
   edge to a far point being a constant. A graph without an edge at the
   Fourier point has no value at nonzero b; one edge at a single internal
   point is a plane wave times Gamma functions. *)
measurementCelestialKernel[
  kernel : (KeyValuePattern[{"CelestialPoints" -> internal_List, "CelestialEdges" -> edges_List, "CelestialFourierPoint" -> fourier_,
    "CelestialFourierScale" -> scale_, "CelestialFourierVector" -> b_, "CelestialDirections" -> directions_List,
    "CelestialScaling" -> scaling_}]?(RecordQ["CelestialKernel"])),
  routing_
] := Module[{rows, points, resolved, infinity, far, reduced, constants},
  rows = Map[Append[#["EdgePoints"], #["EdgeExponent"]] &, edges];
  points = Complement[DeleteDuplicates[Flatten[Most /@ rows, 1]], internal];
  resolved = AssociationMap[measurementResolveProperties[#, routing] &, points];
  (* A projective point at infinity is taken before mode scaling. In
     particular a pair containing that point and a soft direction loses
     its infinity factors before the soft direction moves far away. *)
  infinity = Select[points, RecordQ["Momentum"]];
  rows = celestialFarPoints[rows, infinity]["Edges"];
  far = Select[Complement[points, infinity], measurementCelestialFarQ[#, scaling] &];
  reduced = celestialFarPoints[rows, far];
  constants = measurementCelestialConstants[reduced["Constants"] /. resolved, directions];
  Inactive[Apply][Times, Append[constants,
    measurementCelestialReduced[kernel, reduced["Edges"] /. resolved]]]
];

(* The kernel minus its local limits, in each of which one external point has
   left the graph: it vanishes when a point is far on this cut. *)
measurementCelestialRemainder[kernel_, routing_] :=
  If[AnyTrue[Complement[DeleteDuplicates[Flatten[Lookup[kernel["CelestialEdges"], "EdgePoints"], 1]], kernel["CelestialPoints"]],
      measurementCelestialFarQ[#, kernel["CelestialScaling"]] &], 0,
    measurementCelestialKernel[kernel, routing] /. value_?(RecordQ["CelestialKernel"]) :> <|"CelestialRemainderOf" -> value|>];

measurementCompileNode[
  (KeyValuePattern[{"CelestialRemainderOf" -> kernel_}]?(RecordQ["CelestialRemainder"])),
  _List,
  routing_, _
] := measurementCelestialRemainder[kernel, routing];

measurementCompileNode[
  kernel : (KeyValuePattern[{"CelestialPoints" -> _List, "CelestialEdges" -> _List}]?(RecordQ["CelestialKernel"])),
  _List,
  routing_, _
] := measurementCelestialKernel[kernel, routing];

measurementCompileNode[
  expr_?AtomQ,
  _List,
  _, _
] /; !AssociationQ[expr] := expr;

(* Bound particles are values. Property records in the containing expression
   read them without traversing the graph identifiers and field declarations. *)
measurementCompileNode[
  particle_?(RecordQ["MeasurementParticle"]), _List, _, _
] := particle;

measurementCompileNode[expr_, _List, routing_, visit_] :=
  measurementResolveProperties[Map[visit, expr], routing];

(* Repeated subexpressions of an operator on this cut bind to the same
   value. The table belongs to this one compilation and its momentum routing. *)
measurementCompileExpression[expr_, particles_List, routing_?(RecordQ["MomentumRouting"])] :=
  Module[{visit, values = <||>}, WithCleanup[
    visit[node_] := Lookup[values, Key[node],
      values[node] = measurementCompileNode[node, particles, routing, visit]];
    visit[expr], Clear[visit, values]]];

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
  cutGraph : (KeyValuePattern[{"CutID" -> _, "Cut" -> _Association}]?(RecordQ["CutGraph"])),
  routing : (KeyValuePattern[{"RoutingID" -> _, "MomentumRouting" -> _Association}]?(RecordQ["MomentumRouting"])),
  directionWeights_Association : <||>
] := Module[{particles, expression},
  particles = measurementParticleViews[cutGraph];
  expression = Block[{$measurementDirectionWeights = directionWeights},
    measurementCompileExpression[
      data["Expression"],
      particles,
      routing
    ]];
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

