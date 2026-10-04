(* Exact elimination of an outer momentum q fixed by one null light-cone
   projection delta(t - n.q), one vanishing transverse-vector constraint in the
   orthogonal D-2 space, and one massless positive-energy on-shell factor
   delta_+(p^2) with p = s(q - r), s = +-1 and r free of q. In light-cone
   coordinates q = alpha nbar + beta n + q_perp the constraints fix alpha = t/N
   (N = n.nbar) and q_perp = 0, and p^2 = 0 is linear in beta:
     beta = (2 alpha nbar.r - r^2) / (2 (t - n.r)),
     d^D q delta(t - n.q) delta(q_perp) delta_+(p^2) = theta(s (t - n.r)) / (2 s (t - n.r)).
   For r = 0 this is d^D k delta_+(k^2) = d k^+ d^(D-2)k_perp/(2 k^+). A positivity
   that the assumptions do not prove remains as a theta support. Other momentum
   and parameter integrals remain bound and are returned to the same router. *)

ClearAll[
  fullyConstrainedMasslessPhaseSpacePrepare,
  fullyConstrainedMasslessPhaseSpaceMomentum,
  fullyConstrainedMasslessPhaseSpaceEvaluate,
  fullyConstrainedMasslessPhaseSpaceNullQ,
  fullyConstrainedMasslessPhaseSpaceRationalNormalize
];



fullyConstrainedMasslessPhaseSpaceNullQ[space_, vector_] := SameQ[
  ReduceLorentzAlgebraIR[IRScalarProduct[space, vector, vector]],
  IRScalar[0]
];

(* If the completed value is entirely in the rational coefficient domain,
   combine inverse factors exactly.  Expressions with genuine IR functions
   retain their analytic IR form. *)
fullyConstrainedMasslessPhaseSpaceRationalNormalize[expression_] := Module[
  {ordinary = coefficientDomainToOrdinary[expression], normalized},
  If[MissingQ[ordinary], Return[expression, Module]];
  normalized = Cancel[Together[ordinary]];
  If[FailureQ[normalized] || normalized === $Failed || normalized === $Aborted,
    Return[Failure["RationalNormalizationFailed", <|"Cause" -> normalized|>], Module]];
  If[! FreeQ[normalized, _Real], expression, IRScalar[normalized]]
];

fullyConstrainedMasslessPhaseSpacePrepare[
  input_Association,
  _Association
] := Module[{value},
  Do[
    value = fullyConstrainedMasslessPhaseSpaceMomentum[input, record];
    If[value =!= None, Return[value, Module]],
    {record, Select[input["Integration"]["Variables"],
      Lookup[#, "Role", None] === "Outer" &]}];
  None
];

fullyConstrainedMasslessPhaseSpaceMomentum[
  input_Association,
  record_Association
] := Module[
  {
    integration, variables, momentum, momentumSpace, dimension, expression,
    constraints, longitudinal, transverse, direction, target,
    transverseSpace, orthogonal, basisDirections, conjugate, normalization,
    normalizationOrdinary, targetOrdinary, solution, reduced, assumptions,
    positiveDirections, constraintData, expectedDistributions, terms,
    reducedTerms, remaining, remainingVariables, remainingConstraints,
    support, eliminatedSupport, remainingSubintegrals, measures, momenta,
    shells, shell, shellTerms, sign, offsetTerms, offset, gap, beta, positivity, theta
  },
  integration = input["Integration"];
  variables = integration["Variables"];
  expression = canonicalizeIR[input["Expression"]];
  momentum = record["Variable"];
  dimension = integration["Dimension"];
  If[
    record["Role"] =!= "Outer" || record["Domain"] =!= "Full" ||
      ! SameQ[record["Dimension"], dimension] ||
      ! MatchQ[momentum, IRMomentum[_IRDummyMomentum, _IRAlgebraSpace]],
    Return[None, Module]
  ];
  momentumSpace = momentum[[2]];
  constraints = Select[input["ResidualConstraints"], ! FreeQ[#, momentum] &];
  If[Length[constraints] =!= 2, Return[None, Module]];
  constraintData = input["ConstraintReduction"];
  longitudinal = Cases[
    constraints,
    constraint : IRCutStateConstraintDelta[
      _, CutStateLightConeProjection[projectionDirection_], fixedTarget_,
      {fixedMomentum_}
    ] /; SameQ[fixedMomentum, momentum] :>
      <|
        "Constraint" -> constraint,
        "Direction" -> projectionDirection,
        "Target" -> fixedTarget
      |>
  ];
  transverse = Cases[
    constraints,
    constraint : IRCutStateConstraintDelta[
      _, CutStateTransverseProjection[space_], fixedTarget_,
      {fixedMomentum_}
    ] /; SameQ[fixedMomentum, momentum] &&
        MemberQ[{0, IRScalar[0]}, fixedTarget] :>
      <|"Constraint" -> constraint, "Space" -> space|>
  ];
  If[Length[longitudinal] =!= 1 || Length[transverse] =!= 1,
    Return[None, Module]
  ];
  direction = First[longitudinal]["Direction"];
  target = First[longitudinal]["Target"];
  transverseSpace = First[transverse]["Space"];
  If[
    ! MatchQ[direction, IRMomentum[_IRLightConeDirection, momentumSpace]] ||
      ! MatchQ[transverseSpace, _IRAlgebraSpace] ||
      ! SameQ[Lookup[algebraSpaceData[transverseSpace], "ParentSpace", None], momentumSpace] ||
      ! phaseSpaceDimensionEquivalentQ[
        transverseSpace,
        canonicalizeIRSum[{dimension, IRScalar[-2]}]
      ],
    Return[None, Module]
  ];
  orthogonal = Lookup[algebraSpaceData[transverseSpace], "OrthogonalTo", {}];
  basisDirections = IRMomentum[#, momentumSpace] & /@ orthogonal;
  If[
    Length[basisDirections] =!= 2 || ! MemberQ[basisDirections, direction],
    Return[None, Module]
  ];
  conjugate = First@DeleteCases[basisDirections, direction];
  positiveDirections = Lookup[
    input["ConstraintReduction"],
    "PositiveEnergyProjectionDirections",
    {}
  ];
  If[
    ! fullyConstrainedMasslessPhaseSpaceNullQ[momentumSpace, direction] ||
      ! fullyConstrainedMasslessPhaseSpaceNullQ[momentumSpace, conjugate] ||
      ! MemberQ[positiveDirections, direction],
    Return[None, Module]
  ];
  normalization = ReduceLorentzAlgebraIR[
    IRScalarProduct[momentumSpace, direction, conjugate]
  ];
  normalizationOrdinary = coefficientDomainToOrdinary[normalization];
  If[
    MissingQ[normalizationOrdinary] ||
      ! TrueQ[PossibleZeroQ[normalizationOrdinary] === False],
    Return[None, Module]
  ];
  targetOrdinary = coefficientDomainToOrdinary[target];
  assumptions = input["Assumptions"];
  If[MissingQ[targetOrdinary], Return[None, Module]];
  shells = DeleteDuplicates@Cases[expression,
    IROnShellDelta[shellMomentum_, IRScalar[0]] /; ! FreeQ[shellMomentum, momentum] :>
      shellMomentum, {0, Infinity}];
  If[Length[shells] =!= 1, Return[None, Module]];
  shell = First[shells];
  shellTerms = phaseSpaceMomentumTerms[shell];
  If[shellTerms === $Failed || Count[shellTerms[[All, 1]], momentum] =!= 1,
    Return[None, Module]];
  sign = First@Cases[shellTerms, {m_, c_} /; SameQ[m, momentum] :> c];
  If[! MemberQ[{1, -1}, sign], Return[None, Module]];
  offsetTerms = Cases[shellTerms, {m_, c_} /; ! SameQ[m, momentum] :>
    IRProduct[{IRScalar[-c/sign], m}]];
  If[! FreeQ[offsetTerms, momentum], Return[None, Module]];
  offset = If[offsetTerms === {}, None, canonicalizeIRSum[offsetTerms]];
  expectedDistributions = Join[
    constraints,
    {IROnShellDelta[shell, IRScalar[0]], IRPositiveEnergyTheta[shell]}
  ];
  terms = If[
    MatchQ[expression, IRSum[_List]],
    expression[[1]],
    {expression}
  ];
  If[
    terms === {} || ! AllTrue[
      terms,
      Function[term,
        AllTrue[constraints, Count[term, #, Infinity] === 1 &] &&
          Sort@Cases[
            term,
            factor : (_IRCutStateConstraintDelta | _IRDelta | _IRTheta |
              _IROnShellDelta | _IRPositiveEnergyTheta) /;
              ! FreeQ[factor, momentum] :> factor,
            Infinity
          ] === Sort[expectedDistributions] &&
          Length@Cases[
            term,
            IRTensor[
              "DifferentialMomentumMeasure", {}, {fixedMomentum_}, _Association
            ] /; SameQ[fixedMomentum, momentum],
            Infinity
          ] === 1
      ]
    ],
    Return[None, Module]
  ];
  (* With an offset the shell fixes the conjugate component of q as a rational
     function of the offset; every other occurrence of q would become a
     rational momentum that no polynomial family holds. Then only the linear
     constraints are solved, and the shell remains a cut line of the family. *)
  If[offset =!= None && ! AllTrue[terms, Function[term, FreeQ[
      term /. Thread[constraints -> IRScalar[1]] /. {
        IROnShellDelta[fixedMomentum_, IRScalar[0]] /; SameQ[fixedMomentum, shell] :> IRScalar[1],
        IRPositiveEnergyTheta[fixedMomentum_] /; SameQ[fixedMomentum, shell] :> IRScalar[1],
        IRTensor["DifferentialMomentumMeasure", {}, {fixedMomentum_}, _Association] /;
          SameQ[fixedMomentum, momentum] :> IRScalar[1]}, momentum]]],
    Return[None, Module]
  ];
  solution = canonicalizeIRProduct[{
    target,
    IRPower[normalization, IRScalar[-1]],
    conjugate
  }];
  gap = target;
  If[offset =!= None,
    gap = canonicalizeIRSum[{target, IRProduct[{IRScalar[-1],
      ReduceLorentzAlgebraIR[IRScalarProduct[momentumSpace, direction, offset]]}]}];
    beta = canonicalizeIRProduct[{
      IRScalar[1/2], IRPower[gap, IRScalar[-1]],
      canonicalizeIRSum[{
        IRProduct[{IRScalar[2], target, IRPower[normalization, IRScalar[-1]],
          ReduceLorentzAlgebraIR[IRScalarProduct[momentumSpace, conjugate, offset]]}],
        IRProduct[{IRScalar[-1],
          ReduceLorentzAlgebraIR[IRScalarProduct[momentumSpace, offset, offset]]}]}]}];
    solution = canonicalizeIRSum[{solution, canonicalizeIRProduct[{beta, direction}]}]];
  positivity = canonicalizeIRProduct[{IRScalar[sign], gap}];
  theta = If[TrueQ[FullSimplify[coefficientDomainToOrdinary[positivity] > 0,
      Assumptions -> assumptions]], None, IRTheta[positivity]];
  If[offset === None && theta =!= None, Return[None, Module]];
  reducedTerms = Map[
    Function[term,
      ReduceLorentzAlgebraIR[
        (term /.
          Thread[
            constraints -> ConstantArray[IRScalar[1], Length[constraints]]
          ] /. {
            IROnShellDelta[fixedMomentum_, IRScalar[0]] /;
                SameQ[fixedMomentum, shell] :> IRScalar[1],
            IRPositiveEnergyTheta[fixedMomentum_] /;
                SameQ[fixedMomentum, shell] :> IRScalar[1],
            IRTensor[
              "DifferentialMomentumMeasure", {},
              {fixedMomentum_}, _Association
            ] /; SameQ[fixedMomentum, momentum] :> IRScalar[1]
          }) /. momentum -> solution
      ]
    ],
    terms
  ];
  If[AnyTrue[reducedTerms, FailureQ],
    Return[SelectFirst[reducedTerms, FailureQ], Module]
  ];
  reduced = canonicalizeIRSum[reducedTerms];
  reduced = canonicalizeIRProduct[DeleteCases[{
    reduced,
    IRScalar[sign/2],
    IRPower[gap, IRScalar[-1]],
    theta
  }, None]];
  reduced = fullyConstrainedMasslessPhaseSpaceRationalNormalize[reduced];
  If[FailureQ[reduced], Return[reduced, Module]];
  remainingVariables = DeleteCases[variables, record];
  momenta = Lookup[remainingVariables, "Variable", {}];
  remainingConstraints = Complement[input["ResidualConstraints"], constraints];
  remainingSubintegrals = DeleteDuplicates@Cases[reduced, _IRDeclaredIntegral, {0, Infinity}];
  If[remainingVariables === {} && remainingSubintegrals === {} &&
      remainingConstraints === {}, Return[<|"Expression" -> reduced|>]];
  eliminatedSupport = cutStateConstraintDeltaExpression /@ constraints;
  support = Select[Lookup[integration, "SupportFactors", {}],
    ! MemberQ[Join[constraints, eliminatedSupport,
      {IROnShellDelta[shell, IRScalar[0]], IRPositiveEnergyTheta[shell]}], #] &];
  support = Join[ReduceLorentzAlgebraIR[# /. momentum -> solution] & /@ support,
    DeleteCases[{theta}, None]];
  measures = DeleteDuplicates@Cases[reduced,
    t : IRTensor[_, {}, {p_IRMomentum}, properties_Association] /;
      Lookup[properties, "AlgebraRole", None] === "MomentumMeasure" &&
        MemberQ[momenta, p] :> t, {0, Infinity}];
  remaining = Join[input, <|
    "Expression" -> reduced,
    "Integration" -> Join[integration, <|
      "Variables" -> remainingVariables,
      "DeclaredSubintegrals" -> remainingSubintegrals,
      "Measure" -> canonicalizeIRProduct[measures],
      "SupportFactors" -> DeleteCases[support, IRScalar[1]]|>],
    "CutCount" -> Length@DeleteDuplicates@Cases[reduced, _IROnShellDelta, {0, Infinity}],
    "ResidualConstraints" -> remainingConstraints,
    "MomentumBases" -> Map[Select[#, MemberQ[momenta, #[[2]]] &] &,
      input["MomentumBases"]],
    "MeasurementFactors" -> (ReduceLorentzAlgebraIR[# /. momentum -> solution] & /@
      input["MeasurementFactors"]),
    "SourceMomentumRouting" -> ReduceLorentzAlgebraIR[
      input["SourceMomentumRouting"] /. momentum -> solution],
    "ConstraintReduction" -> Join[constraintData, <|
      "ResidualConstraints" -> remainingConstraints|>]|>];
  <|"Remainder" -> remaining|>
];

fullyConstrainedMasslessPhaseSpaceEvaluate[data_Association] :=
  If[KeyExistsQ[data, "Remainder"], IntegralReductionRemainder[data["Remainder"], <||>],
    IntegralReductionValue[data["Expression"]]];
