(* Bilinear geometry and tensor contractions. All basis products and subspace
   embeddings are declared by the supplied algebra spaces. No component name
   has a built-in norm or normalization. No constraints are solved here. *)

ClearAll[
  ReduceLorentzAlgebraIR, lorentzVectorQ, lorentzVectorSpace,
  lorentzVectorTerms, lorentzVectorCompatibleQ, lorentzBasisProduct,
  lorentzOrthogonalQ, lorentzScalarProduct, lorentzScalarProductValue, lorentzMetricStep,
  lorentzVectorPairStep, lorentzPolarizationProjectorData,
  lorentzPolarizationProjectorVectorContraction,
  lorentzPolarizationProjectorTerms,
  lorentzPolarizationProjectorAppliedVectorTerms,
  lorentzPolarizationProjectorChainContraction,
  lorentzPolarizationProjectorPairContraction,
  lorentzPolarizationProjectorStep,
  lorentzValidateWires, lorentzReduceMonomial,
  lorentzPrepareExpression, lorentzAlgebraRelevantQ, lorentzReduceExpression
];

lorentzVectorQ[_IRMomentum | _IRExternalVector | _IRRayMomentum] := True;
lorentzVectorQ[IRPositionDifference[_, _]] := True;
lorentzVectorQ[IRSum[terms_List]] := Module[{nonzero=DeleteCases[terms,IRScalar[0]]},
  nonzero =!= {} && AllTrue[nonzero, lorentzVectorQ]
];
lorentzVectorQ[IRProduct[factors_List]] := Count[lorentzVectorQ /@ factors, True] === 1;
lorentzVectorQ[_] := False;
lorentzVectorSpace[IRMomentum[_, space_]] := space;
lorentzVectorSpace[IRExternalVector[_, space_, _Association]] := space;
lorentzVectorSpace[_IRRayMomentum] := None;

lorentzVectorCompatibleQ[IRSum[terms_List], space_] := With[
  {nonzero = DeleteCases[terms, IRScalar[0]]},
  nonzero =!= {} && AllTrue[nonzero, lorentzVectorCompatibleQ[#, space] &]
];
lorentzVectorCompatibleQ[IRProduct[factors_List], space_] := Module[
  {vectors = Select[factors, lorentzVectorQ], coefficients},
  coefficients = Select[factors, ! lorentzVectorQ[#] &];
  Length[vectors] === 1 && algebraIndices[coefficients] === {} &&
    lorentzVectorCompatibleQ[First[vectors], space]
];
lorentzVectorCompatibleQ[IRPositionDifference[left_, right_], space_] :=
  lorentzVectorCompatibleQ[left, space] && lorentzVectorCompatibleQ[right, space];
lorentzVectorCompatibleQ[vector_, space_] := Module[{native},
  native = lorentzVectorSpace[vector];
  native === None || SameQ[native, space] ||
    (MatchQ[native, _IRAlgebraSpace] &&
      SameQ[Lookup[algebraSpaceData[native], "ParentSpace", None], space])
];

(* Return coefficient/vector pairs, keeping scalar coefficients distinct from
   vectors even when those coefficients contain scalar products of momenta. *)
lorentzVectorTerms[IRScalar[0], _] := {};
lorentzVectorTerms[IRPositionDifference[left_, right_], space_] :=
  Join[lorentzVectorTerms[left, space],
    ({canonicalizeIRProduct[{IRScalar[-1], #[[1]]}], #[[2]]} & /@
      lorentzVectorTerms[right, space])];
lorentzVectorTerms[IRSum[terms_List], space_] :=
  Flatten[lorentzVectorTerms[#, space] & /@ terms, 1];
lorentzVectorTerms[IRProduct[factors_List], space_] := Module[{vectors, coefficient},
  vectors = Select[factors, lorentzVectorQ];
  coefficient = Select[factors, ! lorentzVectorQ[#] &];
  If[Length[vectors] =!= 1 || algebraIndices[coefficient] =!= {},
    algebraFail["InvalidLinearVectorExpression", <|"Factors" -> factors|>]];
  coefficient = canonicalizeIRProduct[coefficient];
  {canonicalizeIRProduct[{coefficient, #[[1]]}], #[[2]]} & /@
    lorentzVectorTerms[First[vectors], space]
];
lorentzVectorTerms[vector : (_IRMomentum | _IRExternalVector | _IRRayMomentum), space_] := (
  If[! lorentzVectorCompatibleQ[vector, space],
    algebraFail["VectorSpaceMismatch", <|"Vector" -> vector, "Space" -> space|>]];
  {{IRScalar[1], vector}}
);
lorentzVectorTerms[vector_, space_] :=
  algebraFail["InvalidAlgebraVector", <|"Vector" -> vector, "Space" -> space|>];

lorentzOrthogonalQ[IRExternalVector[_, native_IRAlgebraSpace, _Association],
  IRMomentum[label_, space_]] :=
  SameQ[Lookup[algebraSpaceData[native], "ParentSpace", None], space] &&
    MemberQ[Lookup[algebraSpaceData[native], "OrthogonalTo", {}], label];
lorentzOrthogonalQ[_, _] := False;

lorentzBasisProduct[space_, left_, right_] := Module[{declared, labels, matches, symmetric},
  If[lorentzOrthogonalQ[left, right] || lorentzOrthogonalQ[right, left], Return[IRScalar[0]]];
  symmetric = TrueQ[Lookup[algebraSpaceData[space], "Symmetric", False]];
  declared = Lookup[algebraSpaceData[space], "BasisScalarProducts", {}];
  If[! MatchQ[declared, {{_, _, _} ...}],
    algebraFail["InvalidBasisScalarProducts", <|"Space" -> space|>]];
  labels = {left, right} /. IRMomentum[label_, _] :> label;
  matches = Select[declared, SameQ[Take[#, 2], labels] ||
    (symmetric && SameQ[Reverse[Take[#, 2]], labels]) &];
  If[matches =!= {},
    If[! SameQ @@ (Last /@ matches),
      algebraFail["ConflictingBasisScalarProducts", <|"Products" -> matches|>]];
    Return[If[MatchQ[matches[[1, 3]], _IRScalar], matches[[1, 3]], IRScalar[matches[[1, 3]]]]]
  ];
  If[symmetric, IRScalarProduct[space, Sequence @@ Sort[{left, right}]],
    IRScalarProduct[space, left, right]]
];

lorentzScalarProduct[space_, left_, right_] :=
  lorentzScalarProductValue[space, left, right];

(* Pure bilinear evaluation. Its complete input includes the space declaration,
   so a call-local cache never reuses a value under different basis products. *)
lorentzScalarProductValue[space_, left_, right_] := Module[{l, r},
  If[algebraSpaceKind[space] =!= "Bilinear",
    algebraFail["BilinearSpaceRequired", <|"Space" -> space|>]];
  l = lorentzVectorTerms[left, space]; r = lorentzVectorTerms[right, space];
  canonicalizeIRSum[Flatten[Table[
    canonicalizeIRProduct[{lt[[1]], rt[[1]], lorentzBasisProduct[space, lt[[2]], rt[[2]]]}],
    {lt, l}, {rt, r}], 1]]
];

lorentzValidateWires[factors_List] := Module[{groups},
  groups = GatherBy[Select[algebraIndices[factors],
    algebraSpaceKind[#[[2]]] === "Bilinear" &], algebraIndexKey];
  If[AnyTrue[groups, Length[#] > 2 &],
    algebraFail["AmbiguousLorentzIndexMultiplicity",
      <|"Indices" -> Select[groups, Length[#] > 2 &]|>]];
  If[AnyTrue[groups, Length[#] === 2 && ! algebraIndexPairQ @@ # &],
    algebraFail["LorentzIndexVarianceMismatch", <|"Indices" -> groups|>]];
  True
];

lorentzMetricStep[factors_List] := Catch[Module[{space, next},
  Do[If[algebraTensorRole[factors[[position]]] === "Metric",
    space = algebraTensorSpace[factors[[position]]];
    If[algebraSpaceKind[space] =!= "Bilinear",
      algebraFail["MetricSpaceRequired", <|"Tensor" -> factors[[position]]|>]];
    next = algebraContractTwoIndexTensor[factors, position, space,
      Lookup[algebraSpaceData[space], "Dimension", Missing["NotDeclared"]]];
    If[! SameQ[next, factors], Throw[next, lorentzStepTag]]], {position, Length[factors]}];
  factors
], lorentzStepTag];

lorentzVectorPairStep[factors_List] := Catch[Module[{positions, left, right, space, index},
  positions = Select[Range[Length[factors]],
    algebraTensorRole[factors[[#]]] === "VectorComponent" &];
  Do[
    left = factors[[pair[[1]]]]; right = factors[[pair[[2]]]];
    If[! MatchQ[left[[2]], {_IRIndex}] || ! MatchQ[right[[2]], {_IRIndex}] ||
        Length[left[[3]]] =!= 1 || Length[right[[3]]] =!= 1,
      algebraFail["InvalidVectorComponentTensor", <|"Tensors" -> {left, right}|>]];
    If[! algebraSameIndexQ[left[[2, 1]], right[[2, 1]]], Continue[]];
    space = algebraTensorSpace[left]; index = left[[2, 1]];
    If[! SameQ[space, algebraTensorSpace[right]] || ! SameQ[space, index[[2]]] ||
        ! algebraIndexPairQ[index, right[[2, 1]]],
      algebraFail["VectorContractionSpaceMismatch", <|"Tensors" -> {left, right}|>]];
    Throw[Append[Delete[factors, List /@ Sort[pair]],
      lorentzScalarProduct[space, left[[3, 1]], right[[3, 1]]]], lorentzStepTag],
    {pair, Subsets[positions, {2}]}];
  factors
], lorentzStepTag];

(* Keep a physical polarization completeness tensor compact until its Lorentz
   wires are actually contracted.  Expanding each projector into metric and
   rank-one pieces before this point forms Cartesian products of independent
   cut-state alternatives.  The metadata below is model-independent: it is the
   standard massless physical projector with an explicit reference vector,

     P^{mu nu}(k,r) = -g^{mu nu}
       + (k^mu r^nu + r^mu k^nu)/(k.r)
       - r^2 k^mu k^nu/(k.r)^2 .

   No gauge choice is inferred here; k and r are the tensor's declared
   arguments and the exact contraction is performed only in its tensor space. *)
lorentzPolarizationProjectorData[
  tensor : IRTensor[_, indices_List, arguments_List, data_Association]
] := Module[{space, kind, momentumPosition, referencePosition, momentum, reference},
  If[algebraTensorRole[tensor] =!= "PolarizationProjector",
    algebraFail["PolarizationProjectorRoleRequired", <|"Tensor" -> tensor|>]];
  space = algebraTensorSpace[tensor];
  kind = Lookup[data, "ProjectorKind", Missing["NotDeclared"]];
  momentumPosition = Lookup[data, "MomentumArgument", Missing["NotDeclared"]];
  referencePosition = Lookup[data, "ReferenceArgument", Missing["NotDeclared"]];
  If[
    kind =!= "MasslessPhysical" ||
      algebraSpaceKind[space] =!= "Bilinear" ||
      ! TrueQ[Lookup[algebraSpaceData[space], "Symmetric", False]] ||
      ! MatchQ[indices, {_IRIndex, _IRIndex}] ||
      ! AllTrue[indices, SameQ[#[[2]], space] &] ||
      ! IntegerQ[momentumPosition] || ! IntegerQ[referencePosition] ||
      ! TrueQ[1 <= momentumPosition <= Length[arguments]] ||
      ! TrueQ[1 <= referencePosition <= Length[arguments]] ||
      momentumPosition === referencePosition,
    algebraFail["InvalidMasslessPhysicalPolarizationProjector", <|
      "Tensor" -> tensor, "ProjectorKind" -> kind
    |>]
  ];
  momentum = arguments[[momentumPosition]];
  reference = arguments[[referencePosition]];
  If[
    ! lorentzVectorQ[momentum] || ! lorentzVectorQ[reference],
    algebraFail["PolarizationProjectorVectorSpaceMismatch", <|
      "Tensor" -> tensor, "Momentum" -> momentum, "Reference" -> reference
    |>]
  ];
  (* lorentzVectorTerms validates every atomic vector in a linear combination
     against the declared parent space; this also admits references such as
     (n+nbar)/2 without guessing a native space for the composite expression. *)
  lorentzVectorTerms[momentum, space];
  lorentzVectorTerms[reference, space];
  (* The defining rational tensor requires k.r != 0. Reject a declared zero
     before trace or zero-factor simplification can erase its singularity.
     An undetermined product stays symbolic; no kinematic domain is guessed. *)
  If[SameQ[lorentzScalarProduct[space, momentum, reference], IRScalar[0]],
    algebraFail["SingularPolarizationReference", <|
      "Tensor" -> tensor, "Momentum" -> momentum, "Reference" -> reference
    |>]
  ];
  <|
    "Tensor" -> tensor,
    "Space" -> space,
    "Indices" -> indices,
    "Momentum" -> momentum,
    "Reference" -> reference
  |>
];

lorentzPolarizationProjectorVectorContraction[data_Association, left_, right_] :=
 Module[{space, momentum, reference, kr, rr, lk, lr, krd, rrght, lrght},
  space = data["Space"];
  momentum = data["Momentum"];
  reference = data["Reference"];
  kr = lorentzScalarProduct[space, momentum, reference];
  rr = lorentzScalarProduct[space, reference, reference];
  lk = lorentzScalarProduct[space, left, momentum];
  lr = lorentzScalarProduct[space, left, reference];
  krd = lorentzScalarProduct[space, momentum, right];
  rrght = lorentzScalarProduct[space, reference, right];
  lrght = lorentzScalarProduct[space, left, right];
  canonicalizeIRSum[{
    canonicalizeIRProduct[{IRScalar[-1], lrght}],
    canonicalizeIRProduct[{
      IRPower[kr, IRScalar[-1]],
      canonicalizeIRSum[{
        canonicalizeIRProduct[{lk, rrght}],
        canonicalizeIRProduct[{lr, krd}]
      }]
    }],
    canonicalizeIRProduct[{
      IRScalar[-1], rr, IRPower[kr, IRScalar[-2]], lk, krd
    }]
  }]
];

(* Scalar rank-two decomposition used only for projector-projector closure.
   Outer terms are kept as data, not IRTensor sums, so the 4x4 contraction is
   evaluated directly into scalar products without creating tensor branches. *)
lorentzPolarizationProjectorTerms[data_Association] := Module[
  {space, momentum, reference, kr, rr},
  space = data["Space"];
  momentum = data["Momentum"];
  reference = data["Reference"];
  kr = lorentzScalarProduct[space, momentum, reference];
  rr = lorentzScalarProduct[space, reference, reference];
  {
    <|"Kind" -> "Metric", "Coefficient" -> IRScalar[-1]|>,
    <|"Kind" -> "Outer", "Coefficient" -> IRPower[kr, IRScalar[-1]],
      "Left" -> momentum, "Right" -> reference|>,
    <|"Kind" -> "Outer", "Coefficient" -> IRPower[kr, IRScalar[-1]],
      "Left" -> reference, "Right" -> momentum|>,
    <|"Kind" -> "Outer", "Coefficient" -> canonicalizeIRProduct[{
        IRScalar[-1], rr, IRPower[kr, IRScalar[-2]]}],
      "Left" -> momentum, "Right" -> momentum|>
  }
];

(* Contract the free leg of a projector term with an external vector while
   leaving the shared leg as one exact vector.  The returned pairs are
   {scalar coefficient, shared-leg vector}; no indexed tensor sum is built. *)
lorentzPolarizationProjectorAppliedVectorTerms[
  data_Association,
  external_,
  sharedSlot_Integer
] := Module[{space, terms},
  If[! MemberQ[{1, 2}, sharedSlot],
    algebraFail["InvalidPolarizationProjectorSharedSlot", <|
      "SharedSlot" -> sharedSlot
    |>]
  ];
  space = data["Space"];
  terms = lorentzPolarizationProjectorTerms[data];
  Map[
    Function[term,
      Which[
        term["Kind"] === "Metric",
          {term["Coefficient"], external},
        term["Kind"] === "Outer" && sharedSlot === 1,
          {
            canonicalizeIRProduct[{
              term["Coefficient"],
              lorentzScalarProduct[space, term["Right"], external]
            }],
            term["Left"]
          },
        term["Kind"] === "Outer" && sharedSlot === 2,
          {
            canonicalizeIRProduct[{
              term["Coefficient"],
              lorentzScalarProduct[space, term["Left"], external]
            }],
            term["Right"]
          },
        True,
          algebraFail["InvalidPolarizationProjectorTerm", <|"Term" -> term|>]
      ]
    ],
    terms
  ]
];

(* Exact scalar closure of two symmetric physical projectors sharing one
   Lorentz wire, with each remaining leg contracted into an external vector:
   v.P1.P2.w.  This is evaluated as a finite scalar 4x4 decomposition rather
   than materializing a rank-two intermediate or a 3x3 polarization sum. *)
lorentzPolarizationProjectorChainContraction[
  leftData_Association,
  leftExternal_,
  leftSharedSlot_Integer,
  rightData_Association,
  rightExternal_,
  rightSharedSlot_Integer
] := Module[{space, leftTerms, rightTerms},
  space = leftData["Space"];
  If[! SameQ[space, rightData["Space"]],
    algebraFail["PolarizationProjectorSpaceMismatch", <|
      "Spaces" -> {space, rightData["Space"]}
    |>]
  ];
  leftTerms = lorentzPolarizationProjectorAppliedVectorTerms[
    leftData, leftExternal, leftSharedSlot
  ];
  rightTerms = lorentzPolarizationProjectorAppliedVectorTerms[
    rightData, rightExternal, rightSharedSlot
  ];
  canonicalizeIRSum[Flatten[
    Table[
      canonicalizeIRProduct[{
        left[[1]],
        right[[1]],
        lorentzScalarProduct[space, left[[2]], right[[2]]]
      }],
      {left, leftTerms}, {right, rightTerms}
    ],
    1
  ]]
];

lorentzPolarizationProjectorPairContraction[
  leftData_Association,
  rightData_Association
] := Module[{space, dimension, leftTerms, rightTerms, contraction},
  space = leftData["Space"];
  If[! SameQ[space, rightData["Space"]],
    algebraFail["PolarizationProjectorSpaceMismatch", <|
      "Spaces" -> {space, rightData["Space"]}
    |>]
  ];
  dimension = Lookup[algebraSpaceData[space], "Dimension", Missing["NotDeclared"]];
  If[MissingQ[dimension],
    algebraFail["AlgebraTraceDimensionRequired", <|"Space" -> space|>]];
  dimension = If[MatchQ[dimension, _IRScalar], dimension, IRScalar[dimension]];
  leftTerms = lorentzPolarizationProjectorTerms[leftData];
  rightTerms = lorentzPolarizationProjectorTerms[rightData];
  contraction[left_Association, right_Association] := canonicalizeIRProduct[{
    left["Coefficient"],
    right["Coefficient"],
    Which[
      left["Kind"] === "Metric" && right["Kind"] === "Metric",
        dimension,
      left["Kind"] === "Metric" && right["Kind"] === "Outer",
        lorentzScalarProduct[space, right["Left"], right["Right"]],
      left["Kind"] === "Outer" && right["Kind"] === "Metric",
        lorentzScalarProduct[space, left["Left"], left["Right"]],
      left["Kind"] === "Outer" && right["Kind"] === "Outer",
        canonicalizeIRProduct[{
          lorentzScalarProduct[space, left["Left"], right["Left"]],
          lorentzScalarProduct[space, left["Right"], right["Right"]]
        }],
      True,
        algebraFail["InvalidPolarizationProjectorTerm", <|
          "Terms" -> {left, right}
        |>]
    ]
  }];
  canonicalizeIRSum[Flatten[
    Table[contraction[left, right], {left, leftTerms}, {right, rightTerms}],
    1
  ]]
];

lorentzPolarizationProjectorStep[factors_List] := Catch[Module[
  {positions, tensor, data, indices, leftUses, rightUses, leftPosition,
   rightPosition, leftFactor, rightFactor, otherData, replacement,
   currentSharedSlot, currentFreeSlot, currentVectorPosition,
   currentVectorFactor, otherPosition, otherSharedSlots, otherSharedSlot,
   otherFreeSlot, otherFreeIndex, otherFreeUses, otherVectorPosition,
   otherVectorFactor, dimension, kr, rr, kk},
  positions = Select[
    Range[Length[factors]],
    algebraTensorRole[factors[[#]]] === "PolarizationProjector" &
  ];
  Do[
    tensor = factors[[position]];
    data = lorentzPolarizationProjectorData[tensor];
    indices = data["Indices"];
    If[algebraSameIndexQ @@ indices,
      dimension = Lookup[
        algebraSpaceData[data["Space"]],
        "Dimension",
        Missing["NotDeclared"]
      ];
      If[MissingQ[dimension],
        algebraFail["AlgebraTraceDimensionRequired", <|"Space" -> data["Space"]|>]];
      dimension = If[MatchQ[dimension, _IRScalar], dimension, IRScalar[dimension]];
      kr = lorentzScalarProduct[data["Space"], data["Momentum"], data["Reference"]];
      rr = lorentzScalarProduct[data["Space"], data["Reference"], data["Reference"]];
      kk = lorentzScalarProduct[data["Space"], data["Momentum"], data["Momentum"]];
      replacement = canonicalizeIRSum[{
        canonicalizeIRProduct[{IRScalar[-1], dimension}],
        IRScalar[2],
        canonicalizeIRProduct[{IRScalar[-1], rr, kk, IRPower[kr, IRScalar[-2]]}]
      }];
      Throw[Append[Delete[factors, position], replacement], lorentzStepTag]
    ];
    leftUses = Select[
      Delete[Range[Length[factors]], position],
      AnyTrue[algebraIndices[factors[[#]]], algebraSameIndexQ[#, indices[[1]]] &] &
    ];
    rightUses = Select[
      Delete[Range[Length[factors]], position],
      AnyTrue[algebraIndices[factors[[#]]], algebraSameIndexQ[#, indices[[2]]] &] &
    ];
    If[Length[leftUses] =!= 1 || Length[rightUses] =!= 1, Continue[]];
    leftPosition = First[leftUses];
    rightPosition = First[rightUses];
    leftFactor = factors[[leftPosition]];
    rightFactor = factors[[rightPosition]];
    (* One shared projector wire plus one vector on each remaining leg:
       v.P1.P2.w.  Close the whole chain as a scalar before either projector
       is expanded into polarization alternatives. *)
    If[
      leftPosition =!= rightPosition &&
        Sort[{
          algebraTensorRole[leftFactor],
          algebraTensorRole[rightFactor]
        }] === Sort[{"PolarizationProjector", "VectorComponent"}],
      currentSharedSlot = If[
        algebraTensorRole[leftFactor] === "PolarizationProjector",
        1,
        2
      ];
      currentFreeSlot = 3 - currentSharedSlot;
      otherPosition = If[currentSharedSlot === 1, leftPosition, rightPosition];
      currentVectorPosition = If[currentSharedSlot === 1, rightPosition, leftPosition];
      currentVectorFactor = factors[[currentVectorPosition]];
      otherData = lorentzPolarizationProjectorData[factors[[otherPosition]]];
      otherSharedSlots = Select[
        {1, 2},
        algebraSameIndexQ[
          otherData["Indices"][[#]],
          indices[[currentSharedSlot]]
        ] &
      ];
      If[Length[otherSharedSlots] === 1,
        otherSharedSlot = First[otherSharedSlots];
        otherFreeSlot = 3 - otherSharedSlot;
        otherFreeIndex = otherData["Indices"][[otherFreeSlot]];
        otherFreeUses = Select[
          Delete[Range[Length[factors]], {{position}, {otherPosition}}],
          AnyTrue[
            algebraIndices[factors[[#]]],
            algebraSameIndexQ[#, otherFreeIndex] &
          ] &
        ];
        If[
          Length[otherFreeUses] === 1 &&
            MatchQ[currentVectorFactor, _IRTensor] &&
            algebraTensorRole[currentVectorFactor] === "VectorComponent" &&
            MatchQ[currentVectorFactor[[2]], {_IRIndex}] &&
            Length[currentVectorFactor[[3]]] === 1 &&
            algebraIndexPairQ[
              indices[[currentFreeSlot]],
              currentVectorFactor[[2, 1]]
            ] &&
            algebraIndexPairQ[
              indices[[currentSharedSlot]],
              otherData["Indices"][[otherSharedSlot]]
            ],
          otherVectorPosition = First[otherFreeUses];
          otherVectorFactor = factors[[otherVectorPosition]];
          If[
            MatchQ[otherVectorFactor, _IRTensor] &&
              algebraTensorRole[otherVectorFactor] === "VectorComponent" &&
              MatchQ[otherVectorFactor[[2]], {_IRIndex}] &&
              Length[otherVectorFactor[[3]]] === 1 &&
              algebraIndexPairQ[otherFreeIndex, otherVectorFactor[[2, 1]]],
            replacement = lorentzPolarizationProjectorChainContraction[
              data,
              currentVectorFactor[[3, 1]],
              currentSharedSlot,
              otherData,
              otherVectorFactor[[3, 1]],
              otherSharedSlot
            ];
            Throw[
              Append[
                Delete[
                  factors,
                  List /@ Sort[{
                    position,
                    otherPosition,
                    currentVectorPosition,
                    otherVectorPosition
                  }]
                ],
                replacement
              ],
              lorentzStepTag
            ]
          ]
        ]
      ]
    ];
    If[
      leftPosition =!= rightPosition &&
        algebraTensorRole[leftFactor] === "VectorComponent" &&
        algebraTensorRole[rightFactor] === "VectorComponent" &&
        MatchQ[leftFactor[[2]], {_IRIndex}] &&
        MatchQ[rightFactor[[2]], {_IRIndex}] &&
        Length[leftFactor[[3]]] === 1 && Length[rightFactor[[3]]] === 1 &&
        algebraIndexPairQ[indices[[1]], leftFactor[[2, 1]]] &&
        algebraIndexPairQ[indices[[2]], rightFactor[[2, 1]]],
      replacement = lorentzPolarizationProjectorVectorContraction[
        data, leftFactor[[3, 1]], rightFactor[[3, 1]]
      ];
      Throw[
        Append[
          Delete[factors, List /@ Sort[{position, leftPosition, rightPosition}]],
          replacement
        ],
        lorentzStepTag
      ]
    ];
    If[
      leftPosition === rightPosition &&
        algebraTensorRole[leftFactor] === "PolarizationProjector",
      otherData = lorentzPolarizationProjectorData[leftFactor];
      If[
        (algebraIndexPairQ[indices[[1]], otherData["Indices"][[1]]] &&
          algebraIndexPairQ[indices[[2]], otherData["Indices"][[2]]]) ||
        (algebraIndexPairQ[indices[[1]], otherData["Indices"][[2]]] &&
          algebraIndexPairQ[indices[[2]], otherData["Indices"][[1]]]),
        replacement = lorentzPolarizationProjectorPairContraction[data, otherData];
        Throw[
          Append[Delete[factors, List /@ Sort[{position, leftPosition}]], replacement],
          lorentzStepTag
        ]
      ]
    ],
    {position, positions}
  ];
  factors
], lorentzStepTag];

lorentzReduceMonomial[factors_List] := Module[{current, next, expanded},
  current = flattenIRProductFactors[factors];
  While[True,
    (* A distributed outer alternative may still contain a factored indexed
       sum. Its index occurrences are alternatives, not simultaneous wires.
       Open only such sums before monomial validation; scalar spectators stay
       factored. Repeat after contractions that expose another product/sum. *)
    expanded = algebraProductTermsSelective[current, lorentzAlgebraRelevantQ];
    If[! SameQ[expanded, {current}],
      Return[canonicalizeIRSum[lorentzReduceMonomial /@ expanded], Module]];
    lorentzValidateWires[current];
    next = lorentzMetricStep[current];
    If[SameQ[next, current], next = lorentzPolarizationProjectorStep[current]];
    If[SameQ[next, current], next = lorentzVectorPairStep[current]];
    If[SameQ[next, current], Break[]];
    current = flattenIRProductFactors[next]
  ];
  canonicalizeIRProduct[current]
];

lorentzPrepareExpression[IRScalarProduct[space_, left_, right_]] :=
  lorentzScalarProduct[space, left, right];
lorentzPrepareExpression[t_IRTensor] /; algebraTensorRole[t] === "VectorComponent" :=
 Module[{space, terms},
  space = algebraTensorSpace[t];
  If[! MatchQ[t[[2]], {_IRIndex}] || Length[t[[3]]] =!= 1 ||
      ! SameQ[t[[2, 1, 2]], space],
    algebraFail["InvalidVectorComponentTensor", <|"Tensor" -> t|>]];
  terms = lorentzVectorTerms[t[[3, 1]], space];
  canonicalizeIRSum[canonicalizeIRProduct[{#[[1]],
    IRTensor[t[[1]], t[[2]], {#[[2]]}, t[[4]]]}] & /@ terms]
];
lorentzPrepareExpression[e_] := algebraMapChildren[lorentzPrepareExpression, e];

lorentzAlgebraRelevantQ[expression_] :=
  AnyTrue[
    algebraIndices[expression],
    algebraSpaceKind[#[[2]]] === "Bilinear" &
  ] ||
  ! FreeQ[
    expression,
    tensor_IRTensor /; MemberQ[
      {"Metric", "VectorComponent", "PolarizationProjector"},
      algebraTensorRole[tensor]
    ]
  ];

lorentzReduceExpression[IRProduct[factors_List]] := canonicalizeIRSum[
  lorentzReduceMonomial /@ algebraProductTermsSelective[
    flattenIRProductFactors[factors],
    lorentzAlgebraRelevantQ
  ]
];
lorentzReduceExpression[IRSum[terms_List]] := canonicalizeIRSum[lorentzReduceExpression /@ terms];
lorentzReduceExpression[t_IRTensor] /; algebraTensorRole[t] === "Metric" :=
  lorentzReduceMonomial[{t}];
lorentzReduceExpression[t_IRTensor] /;
    algebraTensorRole[t] === "PolarizationProjector" :=
  lorentzReduceMonomial[{t}];
lorentzReduceExpression[e_] := algebraMapChildren[lorentzReduceExpression, e];

(* Identical bilinear products recur in different trace/polarization terms.
   Memoize only during this one reduction, keeping the full exact arguments
   as the key. Block restores the uncached definition on success, Failure or
   abort; no global memo table, cross-call state or persistent data is kept. *)
ReduceLorentzAlgebraIR[expression_] := Block[{lorentzScalarProduct},
  lorentzScalarProduct[space_, left_, right_] :=
    lorentzScalarProduct[space, left, right] =
      lorentzScalarProductValue[space, left, right];
  Catch[Module[{current, next},
  current = algebraCheck[resolveAlgebraIRBindings[expression]];
  While[True,
    next = lorentzReduceExpression[lorentzPrepareExpression[current]];
    next = canonicalizeIR[next];
    If[SameQ[next, current], Break[]];
    current = next
  ];
  next
  ], algebraFailureTag]
];
