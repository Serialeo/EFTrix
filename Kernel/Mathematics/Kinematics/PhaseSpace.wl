ClearAll[
  phaseSpaceLightConeBasisData,
  phaseSpaceCutBasisMomenta,
  phaseSpaceMomentumName,
  phaseSpaceMomentumDimension,
  phaseSpaceDomainExpression,
  phaseSpaceVariablesForMomenta,
  phaseSpaceAlgebraSpaceDimension,
  phaseSpaceDimensionEquivalentQ,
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
  phaseSpaceProduct,
  phaseSpaceLinearCoefficient,
  PhaseSpaceLinearCoefficient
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

phaseSpaceCutBasisMomenta[data_Association] := DeleteDuplicates@Cases[
  data["CutMomentumBasis"],
  MomentumBasisElement[_, momentum_] :> momentum,
  Infinity
];

phaseSpaceMomentumName[IRMomentum[IRDummyMomentum[name_String], _]] :=
  Last[StringSplit[name, "."]];

phaseSpaceMomentumName[IRMomentum[IRDummyMomentum[name_Integer], _]] :=
  ToString[name];

phaseSpaceMomentumName[IRMomentum[IRDummyMomentum[name_List], _]] :=
  StringJoin[ToString /@ Flatten[name]];

phaseSpaceMomentumDimension[
  IRMomentum[_, space_IRAlgebraSpace]
] := phaseSpaceAlgebraSpaceDimension[space];

(* A zero numerator does not erase the integration domain.  The current Bare
   object carries only the compact canonical domain expression needed for that
   case; no pre-reduction algebra tree is retained or reconstructed here. *)
phaseSpaceDomainExpression[IRScalar[0], data_Association] :=
  data["IntegrationDomainExpression"];
phaseSpaceDomainExpression[expression_, _Association] := expression;

phaseSpaceVariablesForMomenta[integrationMomenta_List] :=
  IRIntegrationVariable[#, phaseSpaceMomentumDimension[#], "Full"] & /@ integrationMomenta;

phaseSpaceAlgebraSpaceDimension[space_IRAlgebraSpace] :=
  Lookup[algebraSpaceData[space], "Dimension", Missing["NotSpecified"]];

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

phaseSpaceUnparameterizedData[data_Association] := Module[
  {domain, constraints, support, status, basis, positiveDirections},
  domain = phaseSpaceDomainExpression[data["Expression"], data];
  constraints = DeleteDuplicates@Cases[domain,
    constraint_IRCutStateConstraintDelta :> constraint, {0, Infinity}];
  support = DeleteDuplicates@Join[
    cutStateConstraintDeltaExpression /@ constraints,
    Cases[domain, _IRTheta, {0, Infinity}]
  ];
  status = If[data["CutMomentumBasis"] === {} && constraints === {},
    "NotRequired", "Unreduced"];
  basis = data["LightConeBasis"];
  positiveDirections = If[
    AssociationQ[basis],
    Lookup[basis, "PositiveEnergyProjectionDirections", {}],
    {}
  ];
  Join[data, <|"OnShellPhaseSpaceReduction" -> <|
    "Status" -> status,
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
(* A non-integer power of one propagator-like scalar (a single linear
   scalar product or denominator, up to a cut-free factor) is a family line
   with a symbolic base power; it does not by itself make a momentum outer. *)
(* v.x with one fixed vector v, or a sum of such terms with the same v,
   plus cut-free constants: an affine linear propagator. *)
phaseSpaceLinearScalarQ[expression_, cuts_List] := Module[{terms, vectors},
  terms = Select[If[MatchQ[expression, IRSum[_List]], expression[[1]], {expression}],
    ! FreeQ[#, Alternatives @@ cuts] &];
  If[terms === {}, Return[False, Module]];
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
  If[! MatchQ[vector, IRExternalVector[_, _IRAlgebraSpace, _]] ||
      ! MatchQ[Lookup[algebraSpaceData[vector[[2]]], "OrthogonalTo", None], {_, _}],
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
        transfer = IRMomentum[IRDummyMomentum[{"Transfer", total[[All, 1, 1]]}],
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
  keys = {"Measure", "MeasurementExpression", "RapidityFactors", "SourceMomentumMap"};
  Join[data,
    AssociationThread[keys, substituted /@ Lookup[data, keys]],
    <|"Expression" -> substituted[expression],
      "IntegrationMomenta" -> integrationMomenta,
      "IntegrationVariables" -> phaseSpaceVariablesForMomenta[integrationMomenta],
      "CutMomentumBasis" -> basis,
      "OuterMomenta" -> Join[Lookup[transfers, "Momentum", {}], singles]|>]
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
      Join[data, <|"OuterMomenta" -> {}|>]]}]];
  terms = phaseSpaceOuterTerms[expression, cuts];
  combinations = phaseSpaceOuterCombinations[#, cuts] & /@ terms;
  failure = SelectFirst[combinations, FailureQ, None];
  If[FailureQ[failure], Return[failure]];
  groups = GatherBy[Transpose[{terms, combinations}], Last];
  Map[Function[group, Module[{inserted},
    inserted = phaseSpaceInsertOuterMomenta[data,
      If[Length[group] === 1, group[[1, 1]], IRSum[group[[All, 1]]]], group[[1, 2]]];
    If[FailureQ[inserted], inserted, phaseSpaceUnparameterizedData[inserted]]]],
    groups]
];

(* Extract coefficients of linear momentum expressions. *)

phaseSpaceProduct[factors_List] := canonicalizeIR[
  IRProduct[DeleteCases[
    Flatten[Replace[factors, IRProduct[x_List] :> x, {1}], 1],
    IRScalar[1]
  ]]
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

PhaseSpaceLinearCoefficient[expression_, variable_] :=
  phaseSpaceLinearCoefficient[expression, variable];
