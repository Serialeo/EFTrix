(* Shared prescription-preserving scalarization for any declared set of
   transverse vectors. A scalar denominator may depend on every pairwise Gram
   product; no selected direction is assumed to be a spectator. *)
ClearAll[transverseScalarLocalLorentzValue, transverseScalarLocalLorentz,
  transverseScalarDependenceQ, transverseScalarNormalize];

transverseScalarLocalLorentzValue[expression_, rules_List] := Module[{result},
  result = ReduceLorentzAlgebraIR[expression /. rules];
  If[FailureQ[result], result, result /. rules]
];
transverseScalarLocalLorentz[expression_, rules_List] :=
  transverseScalarLocalLorentzValue[expression, rules];

(* This predicate concerns scalar denominators, not Fourier phases. Mixed Gram
   products remain explicit. The single-vector instance is exactly radial. *)
transverseScalarDependenceQ[expression_, vectors_List, parentSpace_] := FreeQ[
  expression /. (IRScalarProduct[space_, left_, right_] /;
    SameQ[space, parentSpace] && MemberQ[vectors, left] && MemberQ[vectors, right]) :>
      IRScalar[1],
  Alternatives @@ vectors
];

(* No outer distribution. The expression is the memo key and the complete
   orthogonality declaration is fixed for this invocation. Do not append that
   large constant declaration to every lookup. Block restores all definitions
   after success, Failure or abort; no entry crosses declaration scopes. *)
transverseScalarNormalize[
  expression_, transverses_List, directions_List, parentSpace_, rules_List
] := Block[{transverseScalarLocalLorentz},
  transverseScalarLocalLorentz[e_] :=
    transverseScalarLocalLorentz[e] = transverseScalarLocalLorentzValue[e, rules];
  Module[{normalize, result, failures, transverse},
  If[transverses === {} || ! DuplicateFreeQ[transverses] ||
      ! AllTrue[transverses, MatchQ[#, IRMomentum[_, parentSpace]] &],
    Return[Failure["InvalidTransverseScalarizationVariables", <||>], Module]];
  transverse = Alternatives @@ transverses;
  normalize[e_] /; FreeQ[e, transverse] := e;
  normalize[sp_IRScalarProduct] :=
    transverseScalarLocalLorentz[sp];
  normalize[
    tensor : IRTensor[
      "EikonalLinearDenominator", {},
      {direction_, momentum_, pole_IRPolePrescription}, metadata_Association
    ]
  ] := If[
    ! MemberQ[directions, direction],
    Failure[
      "TransverseDependentNonLongitudinalEikonal",
      <|"Tensor" -> HoldForm[tensor]|>
    ],
    Module[{projection},
      projection = transverseScalarLocalLorentz[
        IRScalarProduct[parentSpace, direction, momentum]
      ];
      If[
        FailureQ[projection] ||
          ! transverseScalarDependenceQ[projection, transverses, parentSpace],
        Failure[
          "TransverseEikonalScalarizationFailed",
          <|"Tensor" -> HoldForm[tensor], "Projection" -> HoldForm[projection]|>
        ],
        IRTensor[
          "EikonalScalarDenominator", {}, {projection, pole},
          Join[
            metadata,
            <|
              "AlgebraRole" -> "ScalarDenominator",
              "Space" -> parentSpace
            |>
          ]
        ]
      ]
    ]
  ];
  normalize[
    propagator : IRPropagatorDenominator[
      momentum_, mass_, power_Integer, pole_IRPolePrescription
    ]
  ] := Module[{momentumSquared, scalar},
    momentumSquared = transverseScalarLocalLorentz[
      IRScalarProduct[parentSpace, momentum, momentum]
    ];
    If[
      FailureQ[momentumSquared],
      momentumSquared,
      scalar = canonicalizeIR@canonicalizeIRSum[{
        momentumSquared,
        canonicalizeIRProduct[{IRScalar[-1], IRPower[mass, IRScalar[2]]}]
      }];
      If[
        ! transverseScalarDependenceQ[scalar, transverses, parentSpace],
        Failure[
          "TransversePropagatorScalarizationFailed",
          <|"Propagator" -> HoldForm[propagator], "Scalar" -> HoldForm[scalar]|>
        ],
        IRScalarPropagatorDenominator[scalar, power, pole]
      ]
    ]
  ];
  normalize[IRSum[terms_List]] := Module[{values = normalize /@ terms, failure},
    failure = SelectFirst[values, FailureQ, Missing["NotFound"]];
    If[FailureQ[failure], failure, canonicalizeIRSum[values]]
  ];
  normalize[IRProduct[factors_List]] := Module[{values = normalize /@ factors, failure},
    failure = SelectFirst[values, FailureQ, Missing["NotFound"]];
    If[FailureQ[failure], failure, canonicalizeIRProduct[values]]
  ];
  normalize[IRPower[base_, exponent_]] := Module[{newBase, newExponent},
    newBase = normalize[base];
    If[
      FailureQ[newBase],
      newBase,
      newExponent = normalize[exponent];
      If[
        FailureQ[newExponent],
        newExponent,
        canonicalizeIRPower[newBase, newExponent]
      ]
    ]
  ];
  normalize[IRTensor[id_, indices_List, arguments_List, metadata_Association]] :=
    Module[{values = normalize /@ arguments, failure},
      failure = SelectFirst[values, FailureQ, Missing["NotFound"]];
      If[
        FailureQ[failure],
        failure,
        IRTensor[id, indices, values, metadata]
      ]
    ];
  normalize[e_?AtomQ] := e;
  normalize[e_] := Module[{mapped},
    mapped = algebraMapChildren[normalize, e];
    If[FailureQ[mapped], mapped, canonicalizeIR[mapped]]
  ];
  result = normalize[expression];
  failures = Cases[result, _Failure, Infinity];
  If[failures === {}, result, First[failures]]
  ]
];
