(* Exact one-particle massless phase space when independent longitudinal and
   transverse delta constraints fix every on-shell coordinate.  Admission is
   purely structural: one positive-energy massless cut momentum, one null
   light-cone projection fixed to a proven positive target, and one vanishing
   transverse-vector constraint in the orthogonal D-2 space. *)

ClearAll[
  fullyConstrainedMasslessPhaseSpacePrepare,
  fullyConstrainedMasslessPhaseSpaceEvaluate,
  fullyConstrainedMasslessPhaseSpaceNullQ,
  fullyConstrainedMasslessPhaseSpaceRationalNormalize
];

DefineIntegralReduction["FullyConstrainedMasslessPhaseSpace", <|
  "Structure" -> <|"CoordinateRoles" -> {"Outer"}, "CutCount" -> 1|>,
  "Priority" -> 5,
  "Prepare" -> fullyConstrainedMasslessPhaseSpacePrepare,
  "Prepared" -> Association,
  "Evaluate" -> fullyConstrainedMasslessPhaseSpaceEvaluate
|>];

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
  normalized = Quiet@Check[Cancel[Together[ordinary]], $Failed];
  If[normalized === $Failed || ! FreeQ[normalized, _Real],
    expression,
    IRScalar[normalized]
  ]
];

fullyConstrainedMasslessPhaseSpacePrepare[
  input_Association,
  _Association
] := Module[
  {
    integration, variables, record, momentum, momentumSpace, dimension,
    constraints, longitudinal, transverse, direction, target,
    transverseSpace, orthogonal, basisDirections, conjugate, normalization,
    normalizationOrdinary, targetOrdinary, solution, reduced, assumptions,
    positiveDirections, constraintData, expectedDistributions, terms,
    reducedTerms
  },
  integration = input["Integration"];
  variables = integration["Variables"];
  If[
    Length[variables] =!= 1 || integration["DeclaredSubintegrals"] =!= {} ||
      Length[input["ResidualConstraints"]] =!= 2,
    Return[None, Module]
  ];
  record = First[variables];
  momentum = record["Variable"];
  dimension = integration["Dimension"];
  If[
    record["Role"] =!= "Outer" || record["Domain"] =!= "Full" ||
      ! SameQ[record["Dimension"], dimension] ||
      ! MatchQ[momentum, IRMomentum[_IRDummyMomentum, _IRAlgebraSpace]],
    Return[None, Module]
  ];
  momentumSpace = momentum[[2]];
  constraints = input["ResidualConstraints"];
  constraintData = input["ConstraintReduction"];
  If[
    Lookup[constraintData, "Status", None] =!= "Unreduced" ||
      Sort[Lookup[constraintData, "OriginalConstraints", {}]] =!=
        Sort[constraints] ||
      Lookup[constraintData, "EliminatedConstraints", {}] =!= {} ||
      Lookup[constraintData, "ConstraintJacobianFactors", {}] =!= {} ||
      Lookup[constraintData, "CoordinateRules", {}] =!= {},
    Return[None, Module]
  ];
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
      ! MatchQ[
        transverseSpace,
        IRAlgebraSpace[_, KeyValuePattern["ParentSpace" -> momentumSpace]]
      ] ||
      ! phaseSpaceDimensionEquivalentQ[
        transverseSpace,
        canonicalizeIRSum[{dimension, IRScalar[-2]}]
      ],
    Return[None, Module]
  ];
  orthogonal = Lookup[transverseSpace[[2]], "OrthogonalTo", {}];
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
  If[
    MissingQ[targetOrdinary] ||
      ! TrueQ[FullSimplify[targetOrdinary > 0, Assumptions -> assumptions]],
    Return[None, Module]
  ];
  expectedDistributions = Join[
    constraints,
    {IROnShellDelta[momentum, IRScalar[0]], IRPositiveEnergyTheta[momentum]}
  ];
  terms = If[
    MatchQ[input["Expression"], IRSum[_List]],
    input["Expression"][[1]],
    {input["Expression"]}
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
  solution = canonicalizeIRProduct[{
    target,
    IRPower[normalization, IRScalar[-1]],
    conjugate
  }];
  reducedTerms = Map[
    Function[term,
      ReduceLorentzAlgebraIR[
        (term /.
          Thread[
            constraints -> ConstantArray[IRScalar[1], Length[constraints]]
          ] /. {
            IROnShellDelta[fixedMomentum_, IRScalar[0]] /;
                SameQ[fixedMomentum, momentum] :> IRScalar[1],
            IRPositiveEnergyTheta[fixedMomentum_] /;
                SameQ[fixedMomentum, momentum] :> IRScalar[1],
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
  (* d^D k delta_+(k^2) = d k^+ d^(D-2)k_perp/(2 k^+). *)
  reduced = canonicalizeIRProduct[{
    reduced,
    IRScalar[1/2],
    IRPower[target, IRScalar[-1]]
  }];
  reduced = fullyConstrainedMasslessPhaseSpaceRationalNormalize[reduced];
  If[
    ! FreeQ[reduced, momentum | _IRCutStateConstraintDelta |
      _IROnShellDelta | _IRPositiveEnergyTheta |
      IRTensor["DifferentialMomentumMeasure", __]] ||
      ! analyticExpressionStructureQ[reduced],
    Return[Failure[
      "FullyConstrainedMasslessPhaseSpaceEvaluationIncomplete",
      <|"Expression" -> reduced|>
    ], Module]
  ];
  <|"Expression" -> reduced|>
];

fullyConstrainedMasslessPhaseSpaceEvaluate[data_Association] :=
  IntegralReductionValue[data["Expression"]];
