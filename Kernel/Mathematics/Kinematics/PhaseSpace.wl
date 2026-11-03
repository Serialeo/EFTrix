ClearAll[
  phaseSpaceLightConeBasisData,
  phaseSpaceCutBasisMomenta,
  phaseSpaceMomentumName,
  phaseSpaceMomentumDimension,
  phaseSpaceDomainExpression,
  phaseSpaceVariablesForMomenta,
  phaseSpaceAlgebraSpaceDimension,
  phaseSpaceUnparameterizedData,
  phaseSpaceLinearScalarQ,
  phaseSpacePropagatorPowerQ,
  phaseSpaceOuterFactors,
  phaseSpaceOuterCombination,
  phaseSpaceOuterLinearFunctionals,
  phaseSpaceOuterCombinations,
  phaseSpaceSupportCombination,
  phaseSpaceProductFactors,
  phaseSpaceOuterTerms,
  phaseSpaceMomentumTerms,
  phaseSpaceMomentumCombination,
  phaseSpaceScalarProductTerm,
  phaseSpaceCombineMomenta,
  phaseSpaceInsertOuterMomenta,
  phaseSpaceOuterMomentumData
];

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
    ! MatchQ[projectionDirection, (KeyValuePattern[{"VectorLabel" -> _, "VectorSpace" -> _?(RecordQ["AlgebraSpace"])}]?(RecordQ["Momentum"]))] ||
      ! MatchQ[conjugateDirection, (KeyValuePattern[{"VectorLabel" -> _, "VectorSpace" -> _?(RecordQ["AlgebraSpace"])}]?(RecordQ["Momentum"]))] ||
      ! MatchQ[momentumSpace, (_?(RecordQ["AlgebraSpace"]))] ||
      ! SameQ[ObjectPart[projectionDirection, 2], momentumSpace] ||
      ! SameQ[ObjectPart[conjugateDirection, 2], momentumSpace] ||
      SameQ[projectionDirection, conjugateDirection] ||
      SameQ[normalization, 0] ||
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

phaseSpaceCutBasisMomenta[data_Association] := DeleteDuplicates@Cases[
  data["CutMomentumBasis"],
  (KeyValuePattern[{"BasisEdge" -> _, "BasisMomentum" -> momentum_}]?(RecordQ["MomentumBasisElement"])) :> momentum,
  Infinity
];

phaseSpaceMomentumName[(KeyValuePattern[{"VectorLabel" -> (KeyValuePattern[{"DummyMomentum" -> name_String}]?(RecordQ["DummyMomentum"])), "VectorSpace" -> _}]?(RecordQ["Momentum"]))] :=
  Last[StringSplit[name, "."]];

phaseSpaceMomentumName[(KeyValuePattern[{"VectorLabel" -> (KeyValuePattern[{"DummyMomentum" -> name_Integer}]?(RecordQ["DummyMomentum"])), "VectorSpace" -> _}]?(RecordQ["Momentum"]))] :=
  ToString[name];

phaseSpaceMomentumName[(KeyValuePattern[{"VectorLabel" -> (KeyValuePattern[{"DummyMomentum" -> name_List}]?(RecordQ["DummyMomentum"])), "VectorSpace" -> _}]?(RecordQ["Momentum"]))] :=
  StringJoin[ToString /@ Flatten[name]];

phaseSpaceMomentumDimension[
  (KeyValuePattern[{"VectorLabel" -> _, "VectorSpace" -> space_?(RecordQ["AlgebraSpace"])}]?(RecordQ["Momentum"]))
] := phaseSpaceAlgebraSpaceDimension[space];

(* A zero numerator does not erase the integration domain.  The current Bare
   object carries only the compact canonical domain expression needed for that
   case; no pre-reduction algebra tree is retained or reconstructed here. *)
phaseSpaceDomainExpression[0, data_Association] :=
  data["IntegrationDomainExpression"];
phaseSpaceDomainExpression[expression_, _Association] := expression;

phaseSpaceVariablesForMomenta[integrationMomenta_List] :=
  <|"Variable" -> #, "VariableSpace" -> phaseSpaceMomentumDimension[#], "Domain" -> "Full"|> & /@ integrationMomenta;

phaseSpaceAlgebraSpaceDimension[space_?(RecordQ["AlgebraSpace"])] :=
  Lookup[algebraSpaceData[space], "Dimension", Missing["NotSpecified"]];

phaseSpaceAlgebraSpaceDimension[_] := Missing["NotSpecified"];

phaseSpaceUnparameterizedData[data_Association] := Module[
  {domain, constraints, support, basis, positiveDirections},
  domain = phaseSpaceDomainExpression[data["Expression"], data];
  constraints = DeleteDuplicates@Cases[domain,
    constraint_?(RecordQ["CutStateConstraintDelta"]) :> constraint, {0, Infinity}];
  support = DeleteDuplicates@Join[
    cutStateConstraintDeltaExpression /@ constraints,
    Cases[domain, (_?(RecordQ["Theta"])), {0, Infinity}]
  ];
  basis = data["LightConeBasis"];
  positiveDirections = If[
    AssociationQ[basis],
    Lookup[basis, "PositiveEnergyProjectionDirections", {}],
    {}
  ];
  Join[data, <|"OnShellPhaseSpaceReduction" -> <|
    "ResidualConstraints" -> constraints,
    "SupportFactors" -> support,
    "PositiveEnergyProjectionDirections" -> positiveDirections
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
(* v.x with one fixed vector v, or a sum of such terms with the same v,
   plus cut-free constants: an affine linear propagator. *)
phaseSpaceLinearScalarQ[expression_, cuts_List] := Module[{terms, vectors},
  terms = Select[If[MatchQ[expression, Inactive[Total][_List]], ObjectPart[expression, 1], {expression}],
    ! FreeQ[#, Alternatives @@ cuts] &];
  If[terms === {}, Return[False, Module]];
  vectors = Map[Function[term, Module[{factors, products},
    factors = If[MatchQ[term, Inactive[Apply][Times, _List]], ObjectPart[term, 1], {term}];
    products = Cases[factors, (_?(RecordQ["ScalarProduct"]))];
    If[Length[products] =!= 1 || ! FreeQ[DeleteCases[factors, FirstArgument[products]], (_?(RecordQ["Momentum"]))],
      $Failed,
      With[{sides = ExpressionArguments[Rest[FirstArgument[products]]]},
        If[Count[sides, side_ /; ! FreeQ[side, Alternatives @@ cuts]] === 1,
          SelectFirst[sides, FreeQ[#, Alternatives @@ cuts] &], $Failed]]]]], terms];
  FreeQ[vectors, $Failed] && SameQ @@ vectors
];

phaseSpacePropagatorPowerQ[Inactive[Power][base_, _], cuts_List] := Module[{factors, dependent, inner},
  factors = If[MatchQ[base, Inactive[Apply][Times, _List]], ObjectPart[base, 1], {base}];
  dependent = Select[factors, ! FreeQ[#, Alternatives @@ cuts] &];
  If[Length[dependent] =!= 1, Return[False, Module]];
  inner = FirstArgument[dependent] /. Inactive[Power][x_, -1] :> x;
  MatchQ[inner, (_?(RecordQ["PropagatorDenominator"])) | (_?(RecordQ["ScalarPropagatorDenominator"])) |
      (KeyValuePattern[{"Tensor" -> _, "Indices" -> _List, "Arguments" -> _List, "Properties" -> KeyValuePattern["AlgebraRole" -> ("LinearDenominator" | "ScalarDenominator")]}]?(RecordQ["Tensor"]))] ||
    phaseSpaceLinearScalarQ[inner, cuts]
];

phaseSpaceOuterFactors[expression_, cuts_List] := DeleteDuplicates@Cases[
  expression,
  (* Match expression heads directly. Reconstructing RecordQ predicates for
     every node of a large rational numerator dominates this traversal. *)
  factor : (Inactive[Exp][___] | Inactive[HeavisideTheta][___] | Inactive[DiracDelta][___] |
      Inactive[Abs][___] | Inactive[Log][___] | Inactive[BesselJ][___] | Inactive[BesselK][___] |
      (a_Association /; MemberQ[{"CutStateConstraintDelta", "CelestialKernel", "CelestialRemainder"}, recordForm[a]]) |
      (power : Inactive[Power][_, exponent_ /; ! IntegerQ[exponent] &&
        ! IntegerQ[coefficientDomainToOrdinary[exponent]]] /;
          ! phaseSpacePropagatorPowerQ[power, cuts])) /;
    ! FreeQ[factor, Alternatives @@ cuts],
  {0, Infinity}
];

(* Equal coefficients allow one total momentum. For unequal coefficients,
   retain the participating cut momenta as independent outer variables; the
   original argument, including every coefficient, stays in the integrand. *)
phaseSpaceOuterCombination[argument_, cuts_List] := Module[{terms, cutTerms},
  terms = physicalVectorTerms[argument, cuts];
  If[FailureQ[terms], Return[terms]];
  cutTerms = Select[terms, MemberQ[cuts, ObjectPart[#, 1]] &];
  Which[
    cutTerms === {}, {},
    With[{first = ObjectPart[cutTerms, 1, 2]},
      ! AllTrue[ObjectPart[cutTerms, All, 2], SameQ[#, first] || Expand[# - first] === 0 &]],
      List /@ Sort[ObjectPart[cutTerms, All, 1]],
    True, {Sort[ObjectPart[cutTerms, All, 1]]}
  ]
];

(* In a sum, terms c_j v.x_j with one cut-free vector v form the single linear
   functional v.(sum c_j x_j); its momentum argument is read as one combination.
   Returns the combined arguments and the scalar products they consume. *)
phaseSpaceOuterLinearFunctionals[factor_, cuts_List] := Module[{parse, groups},
  parse[term_] := Module[{factors, products, product},
    factors = If[MatchQ[term, Inactive[Apply][Times, _List]], ObjectPart[term, 1], {term}];
    products = Cases[factors, (_?(RecordQ["ScalarProduct"]))];
    If[Length[products] =!= 1 || ! FreeQ[DeleteCases[factors, FirstArgument[products]], (_?(RecordQ["Momentum"]))],
      Return[Nothing, Module]];
    product = FirstArgument[products];
    Which[
      FreeQ[ObjectPart[product, 2], Alternatives @@ cuts] && ! FreeQ[ObjectPart[product, 3], Alternatives @@ cuts],
        <|"Vector" -> ObjectPart[product, 2], "Product" -> product,
          "Term" -> Inactive[Apply][Times, Append[DeleteCases[factors, product], ObjectPart[product, 3]]]|>,
      FreeQ[ObjectPart[product, 3], Alternatives @@ cuts] && ! FreeQ[ObjectPart[product, 2], Alternatives @@ cuts],
        <|"Vector" -> ObjectPart[product, 3], "Product" -> product,
          "Term" -> Inactive[Apply][Times, Append[DeleteCases[factors, product], ObjectPart[product, 2]]]|>,
      True, Nothing]];
  groups = Flatten[Function[sum,
      Select[GatherBy[parse /@ ObjectPart[sum, 1], #["Vector"] &], Length[#] > 1 &]] /@
    Cases[factor, Inactive[Total][_List], {0, Infinity}], 1];
  <|"Arguments" -> ({ObjectPart[#, 1, "Vector"], Inactive[Total][Lookup[#, "Term"]]} &) /@ groups,
    "Consumed" -> Flatten[(Lookup[#, "Product"] &) /@ groups]|>
];

(* Arguments are {vector, momentum argument}; a constraint delta has no vector. *)
phaseSpaceOuterCombinations[expression_, cuts_List] := Module[
  {factors, plain, functionals, arguments, combinations, cutFreeSide},
  factors = phaseSpaceOuterFactors[expression, cuts];
  plain = factors /. (_?(RecordQ["CutStateConstraintDelta"])) -> (1);
  functionals = phaseSpaceOuterLinearFunctionals[plain, cuts];
  cutFreeSide[left_, right_] := Which[
    FreeQ[left, Alternatives @@ cuts], {left, right},
    FreeQ[right, Alternatives @@ cuts], {right, left},
    True, Sequence @@ {{None, left}, {None, right}}];
  arguments = DeleteDuplicates@Join[
    Cases[factors, (KeyValuePattern[{"Mode" -> _, "Projection" -> _, "Target" -> _, "Momenta" -> momenta_List}]?(RecordQ["CutStateConstraintDelta"])) :> {None, Inactive[Total][momenta]},
      {0, Infinity}],
    functionals["Arguments"],
    Cases[plain, product : (KeyValuePattern[{"Metric" -> _, "LeftVector" -> left_, "RightVector" -> right_}]?(RecordQ["ScalarProduct"])) /;
        ! MemberQ[functionals["Consumed"], product] :> cutFreeSide[left, right], {0, Infinity}],
    Flatten[Cases[plain, (KeyValuePattern[{"Tensor" -> _, "Indices" -> _List, "Arguments" -> args_List, "Properties" -> _Association}]?(RecordQ["Tensor"])) :>
      ({None, #} & /@ Select[args, ! FreeQ[#, (_?(RecordQ["Momentum"]))] &]), {0, Infinity}], 1]
  ];
  arguments = Select[arguments, ! FreeQ[ObjectPart[#, 2], Alternatives @@ cuts] &];
  combinations = phaseSpaceOuterCombination[ObjectPart[#, 2], cuts] & /@ arguments;
  (* On the support of a vanishing transverse-projection constraint over C, a
     transverse vector v gives v.(sum C) = 0: a combination read from such a
     v-functional that contains all of C (with its common coefficient) depends
     only on the rest.  The integrand itself is unchanged. *)
  combinations = MapThread[Function[{argument, sets},
    If[ListQ[sets], phaseSpaceSupportCombination[ObjectPart[argument, 1], #, expression] & /@ sets, sets]],
    {arguments, combinations}];
  If[AnyTrue[combinations, FailureQ], SelectFirst[combinations, FailureQ],
    Sort@DeleteDuplicates[Flatten[combinations, 1]]]
];

phaseSpaceSupportCombination[vector_, combination_List, expression_] := Module[
  {transverseSets},
  If[! MatchQ[vector, (KeyValuePattern[{"ExternalVector" -> _, "VectorSpace" -> _?(RecordQ["AlgebraSpace"]), "Declaration" -> _}]?(RecordQ["ExternalVector"]))] ||
      ! MatchQ[Lookup[algebraSpaceData[ObjectPart[vector, 2]], "OrthogonalTo", None], {_, _}],
    Return[combination]];
  transverseSets = Cases[expression,
    (KeyValuePattern[{"Mode" -> _, "Projection" -> (KeyValuePattern[{"TransverseSpace" -> _}]?(RecordQ["CutStateTransverseProjection"])), "Target" -> 0, "Momenta" -> momenta_List}]?(RecordQ["CutStateConstraintDelta"])) :>
      Sort[momenta], {0, Infinity}];
  Fold[If[SubsetQ[#1, #2] && Length[#1] > Length[#2], Complement[#1, #2], #1] &,
    combination, transverseSets]
];

(* Distribute sums that carry cut-dependent non-rational factors, so that each
   additive term has one outer structure. *)
(* The factors of a product with nested products flattened. *)
phaseSpaceProductFactors[factors_List] := Join @@ Map[
  If[MatchQ[#, Inactive[Apply][Times, _List]], phaseSpaceProductFactors[ObjectPart[#, 1]], {#}] &, factors];

(* A sum with outer factors is distributed wherever it sits in a product,
   including inside nested products; otherwise the term keeps its form. *)
phaseSpaceOuterTerms[expression_, cuts_List] := Module[{factors, position},
  Which[
    MatchQ[expression, Inactive[Total][_List]],
      Flatten[phaseSpaceOuterTerms[#, cuts] & /@ ObjectPart[expression, 1], 1],
    MatchQ[expression, Inactive[Apply][Times, _List]],
      factors = phaseSpaceProductFactors[ObjectPart[expression, 1]];
      position = SelectFirst[Range[Length[factors]],
        MatchQ[ObjectPart[factors, #], Inactive[Total][_List]] &&
          phaseSpaceOuterFactors[ObjectPart[factors, #], cuts] =!= {} &, None];
      If[position === None, {expression},
        Flatten[phaseSpaceOuterTerms[
          Inactive[Apply][Times, ReplaceObjectPart[factors, position -> #]], cuts] & /@
          ObjectPart[factors, position, 1], 1]],
    True, {expression}
  ]
];

(* Insert the transfer momenta of one outer structure. *)
phaseSpaceInsertOuterMomenta[data_Association, expression_, combinations_List] := Module[
  {cuts, singles, totals, rules, measureRules, constraintRules, integrationMomenta, basis,
   transfers, eliminated, transfer, others, substituted, keys, overlapping},
  cuts = phaseSpaceCutBasisMomenta[data];
  singles = Union[Cases[combinations, {momentum_} :> momentum]];
  totals = Select[combinations, Length[#] > 1 &];
  overlapping = Select[totals, Function[total,
    AnyTrue[DeleteCases[totals, total], IntersectingQ[total, #] &]]];
  singles = Union[singles, Flatten[overlapping, 1]];
  totals = Complement[totals, overlapping];
  transfers = {}; measureRules = {}; constraintRules = {}; rules = {};
  Do[
    With[{candidates = Select[cuts, MemberQ[total, #] && ! MemberQ[singles, #] &]},
      If[candidates =!= {},
        eliminated = Last[candidates];
        transfer = <|"VectorLabel" -> <|"DummyMomentum" -> {"Transfer", ObjectPart[total, All, 1, 1]}|>, "VectorSpace" -> ObjectPart[eliminated, 2]|>;
        others = DeleteCases[total, eliminated];
        AppendTo[transfers, <|"Momentum" -> transfer, "Components" -> total,
          "Eliminated" -> eliminated|>];
        With[{e = eliminated, t = transfer, components = Sort[total]},
          AppendTo[measureRules,
            (KeyValuePattern[{"Tensor" -> "DifferentialMomentumMeasure", "Indices" -> {}, "Arguments" -> {e}, "Properties" -> measure_Association}]?(RecordQ["Tensor"])) :>
              <|"Tensor" -> "DifferentialMomentumMeasure", "Indices" -> {}, "Arguments" -> {t}, "Properties" -> measure|>];
          AppendTo[constraintRules,
            constraint:(KeyValuePattern[{"Mode" -> sector_, "Projection" -> projection_, "Target" -> target_, "Momenta" -> momenta_List}]?(RecordQ["CutStateConstraintDelta"])) /;
              Sort[constraint["Momenta"]] === components :>
              <|"Mode" -> sector, "Projection" -> projection, "Target" -> target, "Momenta" -> {t}|>]];
        AppendTo[rules, eliminated -> Inactive[Total][Prepend[
          (Inactive[Apply][Times, {(-1), #}] &) /@ others, transfer]]]
      ]
    ],
    {total, totals}];
  substituted[value_] := If[transfers === {}, value,
    phaseSpaceCombineMomenta[canonicalizeIR[value /. measureRules /. constraintRules /. rules]]];
  integrationMomenta = data["IntegrationMomenta"] /.
    ((#["Eliminated"] -> #["Momentum"]) & /@ transfers);
  basis = DeleteCases[data["CutMomentumBasis"],
    (KeyValuePattern[{"BasisEdge" -> _, "BasisMomentum" -> momentum_}]?(RecordQ["MomentumBasisElement"])) /; MemberQ[Lookup[transfers, "Eliminated", {}], momentum]];
  keys = {"Measure", "MeasurementExpression", "RapidityFactors", "SourceMomentumMap"};
  Join[data,
    AssociationThread[keys, substituted /@ Lookup[data, keys]],
    <|"Expression" -> substituted[expression],
      "IntegrationMomenta" -> integrationMomenta,
      "IntegrationVariables" -> phaseSpaceVariablesForMomenta[integrationMomenta],
      "CutMomentumBasis" -> basis,
      "OuterMomenta" -> Join[Lookup[transfers, "Momentum", {}], singles]|>]
];

(* Linear momentum terms {momentum, coefficient} of a momentum combination. *)
phaseSpaceMomentumTerms[momentum_?(RecordQ["Momentum"])] := {{momentum, 1}};
phaseSpaceMomentumTerms[Inactive[Apply][Times, {(c_?ordinaryCoefficientQ), x_}]] :=
  With[{terms = phaseSpaceMomentumTerms[x]},
    If[terms === $Failed, $Failed, {ObjectPart[#, 1], c ObjectPart[#, 2]} & /@ terms]];
phaseSpaceMomentumTerms[Inactive[Total][terms_List]] := With[{nested = phaseSpaceMomentumTerms /@ terms},
  If[MemberQ[nested, $Failed], $Failed, Flatten[nested, 1]]];
phaseSpaceMomentumTerms[_] := $Failed;

phaseSpaceMomentumCombination[terms_List] := Module[{combined},
  combined = DeleteCases[{ObjectPart[#, 1, 1], Together[Total[ObjectPart[#, All, 2]]]} & /@ GatherBy[terms, FirstArgument],
    {_, 0}];
  Switch[combined,
    {}, (0),
    {{_, 1}}, ObjectPart[combined, 1, 1],
    _, Inactive[Total][If[ObjectPart[#, 2] === 1, ObjectPart[#, 1], Inactive[Apply][Times, {(ObjectPart[#, 2]), ObjectPart[#, 1]}]] & /@ combined]]
];

(* v.x with v an external vector or light-cone direction and x a momentum
   combination, as {space, v, coefficient, terms of x}. *)
phaseSpaceScalarProductTerm[term_] := Module[{coefficient, product, vector, other, momentumTerms},
  {coefficient, product} = Replace[term, {
    Inactive[Apply][Times, {(c_?ordinaryCoefficientQ), sp_?(RecordQ["ScalarProduct"])}] :> {c, sp},
    sp_?(RecordQ["ScalarProduct"]) :> {1, sp}, _ -> {None, None}}];
  If[product === None, Return[None, Module]];
  {vector, other} = Which[
    MatchQ[ObjectPart[product, 2], (_?(RecordQ["ExternalVector"])) | (KeyValuePattern[{"VectorLabel" -> _?(RecordQ["LightConeDirection"]), "VectorSpace" -> _}]?(RecordQ["Momentum"]))], {ObjectPart[product, 2], ObjectPart[product, 3]},
    MatchQ[ObjectPart[product, 3], (_?(RecordQ["ExternalVector"])) | (KeyValuePattern[{"VectorLabel" -> _?(RecordQ["LightConeDirection"]), "VectorSpace" -> _}]?(RecordQ["Momentum"]))], {ObjectPart[product, 3], ObjectPart[product, 2]},
    True, {None, None}];
  If[vector === None, Return[None, Module]];
  momentumTerms = phaseSpaceMomentumTerms[other];
  If[momentumTerms === $Failed, None, {ObjectPart[product, 1], vector, coefficient, momentumTerms}]
];

phaseSpaceCombineMomenta[association_Association] := phaseSpaceCombineMomenta /@ association;
phaseSpaceCombineMomenta[Inactive[Total][terms_List]] := Module[{flat, momentumTerms, parsed, linear, rest, merged},
  flat = Flatten[Replace[phaseSpaceCombineMomenta /@ terms, Inactive[Total][inner_List] :> inner, {1}], 1];
  momentumTerms = phaseSpaceMomentumTerms[Inactive[Total][flat]];
  If[momentumTerms =!= $Failed, Return[phaseSpaceMomentumCombination[momentumTerms], Module]];
  (* Merge scalar products sharing one vector into v.(combined momentum). *)
  parsed = phaseSpaceScalarProductTerm /@ flat;
  linear = Select[parsed, # =!= None &];
  rest = ObjectPart[flat, Select[Range[Length[flat]], ObjectPart[parsed, #] === None &]];
  merged = Map[Function[group, With[{x = phaseSpaceMomentumCombination[Flatten[
      Function[item, {ObjectPart[#, 1], ObjectPart[item, 3] ObjectPart[#, 2]} & /@ ObjectPart[item, 4]] /@ group, 1]]},
      If[x === (0), Nothing, <|"Metric" -> ObjectPart[group, 1, 1], "LeftVector" -> ObjectPart[group, 1, 2], "RightVector" -> x|>]]],
    GatherBy[linear, ObjectPart[#, 1 ;; 2] &]];
  Replace[Join[rest, merged], {{} -> (0), {single_} :> single, list_ :> Inactive[Total][list]}]
];
phaseSpaceCombineMomenta[head_[arguments___]] := head @@ (phaseSpaceCombineMomenta /@ {arguments});
phaseSpaceCombineMomenta[atom_] := atom;

(* One data record per outer structure; an integrand without cut momenta or
   with a zero numerator keeps its unchanged domain. *)
phaseSpaceOuterMomentumData[data_Association] := Module[
  {cuts, expression, terms, combinations, groups, failure},
  cuts = phaseSpaceCutBasisMomenta[data];
  expression = data["Expression"];
  If[cuts === {} || expression === (0),
    Return[{phaseSpaceUnparameterizedData[
      Join[data, <|"OuterMomenta" -> {}|>]]}]];
  terms = phaseSpaceOuterTerms[expression, cuts];
  combinations = phaseSpaceOuterCombinations[#, cuts] & /@ terms;
  failure = SelectFirst[combinations, FailureQ, None];
  If[FailureQ[failure], Return[failure]];
  groups = GatherBy[Transpose[{terms, combinations}], Last];
  Map[Function[group, Module[{inserted},
    (* If every term has the same outer structure, retain the original
       factorization instead of distributing and then reassembling it. *)
    inserted = phaseSpaceInsertOuterMomenta[data,
      Which[Length[groups] === 1, expression, Length[group] === 1, ObjectPart[group, 1, 1],
        True, Inactive[Total][ObjectPart[group, All, 1]]], ObjectPart[group, 1, 2]];
    If[FailureQ[inserted], inserted, phaseSpaceUnparameterizedData[inserted]]]],
    groups]
];
