(* Bilinear geometry and tensor contractions. All basis products and subspace
   embeddings are declared by the supplied algebra spaces. No component name
   has a built-in norm or normalization. No constraints are solved here. *)

ClearAll[
  ReduceLorentzAlgebraIR, lorentzVectorQ, lorentzVectorSpace,
  lorentzVectorTerms, lorentzVectorCompatibleQ, lorentzBasisProduct,
  lorentzOrthogonalQ, lorentzScalarProduct, lorentzScalarProductValue, lorentzMetricStep,
  lorentzVectorPairStep, lorentzPolarizationProjectorData,
  lorentzReferenceAnnihilatesProductQ, lorentzReferenceAnnihilatesFamilyQ,
  lorentzNullReferenceAnnihilatedLegs, lorentzNullReferencePairAnnihilatesFamilyQ,
  lorentzPolarizationProjectorVectorContraction,
  lorentzPolarizationProjectorTerms, lorentzPolarizationProjectorTensor,
  lorentzPolarizationProjectorAppliedVectorTerms,
  lorentzPolarizationProjectorChainContraction,
  lorentzPolarizationProjectorPairContraction,
  lorentzPolarizationProjectorStep,
  lorentzReducePrepared, lorentzPrepareScalars, lorentzReduceMonomial,
  lorentzMergeTerms, lorentzDistributeTerms, lorentzNetworkSplit, lorentzNetworkReduced,
  lorentzNetworkCollect, lorentzNetworkNode, lorentzNetworkWires,
  lorentzNetworkMerge, lorentzReduceNetwork,
  lorentzNetworkComponent, lorentzNetworkComponentValue,
  lorentzCoefficientAtom, lorentzCoefficientAtomID, lorentzCoefficientAtomValue,
  lorentzCoefficientToken, lorentzCoefficientCollect, lorentzCoefficientTimes,
  lorentzCoefficientPolynomial, lorentzCoefficientFactors,
  lorentzPrepareExpression, lorentzNeedsPrepareQ, lorentzAlgebraRelevantQ, lorentzAlgebraRelevantQValue, lorentzReduceExpression
];

lorentzVectorQ[(_?(RecordQ["Momentum"])) | (_?(RecordQ["ExternalVector"])) | (_?(RecordQ["RayMomentum"]))] := True;
lorentzVectorQ[(KeyValuePattern[{"LeftPosition" -> _, "RightPosition" -> _}]?(RecordQ["PositionDifference"]))] := True;
lorentzVectorQ[Inactive[Total][terms_List]] := Module[{nonzero=DeleteCases[terms,0]},
  nonzero =!= {} && AllTrue[nonzero, lorentzVectorQ]
];
lorentzVectorQ[Inactive[Apply][Times, factors_List]] := Count[lorentzVectorQ /@ factors, True] === 1;
lorentzVectorQ[_] := False;
lorentzVectorSpace[(KeyValuePattern[{"VectorLabel" -> _, "VectorSpace" -> space_}]?(RecordQ["Momentum"]))] := space;
lorentzVectorSpace[(KeyValuePattern[{"ExternalVector" -> _, "VectorSpace" -> space_, "Declaration" -> _Association}]?(RecordQ["ExternalVector"]))] := space;
lorentzVectorSpace[(_?(RecordQ["RayMomentum"]))] := None;

lorentzVectorCompatibleQ[Inactive[Total][terms_List], space_] := With[
  {nonzero = DeleteCases[terms, 0]},
  nonzero =!= {} && AllTrue[nonzero, lorentzVectorCompatibleQ[#, space] &]
];
lorentzVectorCompatibleQ[Inactive[Apply][Times, factors_List], space_] := Module[
  {vectors = Select[factors, lorentzVectorQ], coefficients},
  coefficients = Select[factors, ! lorentzVectorQ[#] &];
  Length[vectors] === 1 && algebraIndices[coefficients] === {} &&
    lorentzVectorCompatibleQ[FirstArgument[vectors], space]
];
lorentzVectorCompatibleQ[(KeyValuePattern[{"LeftPosition" -> left_, "RightPosition" -> right_}]?(RecordQ["PositionDifference"])), space_] :=
  lorentzVectorCompatibleQ[left, space] && lorentzVectorCompatibleQ[right, space];
lorentzVectorCompatibleQ[vector_, space_] := Module[{native},
  native = lorentzVectorSpace[vector];
  native === None || SameQ[native, space] ||
    (MatchQ[native, (_?(RecordQ["AlgebraSpace"]))] &&
      SameQ[Lookup[algebraSpaceData[native], "ParentSpace", None], space])
];

(* Return coefficient/vector pairs, keeping scalar coefficients distinct from
   vectors even when those coefficients contain scalar products of momenta. *)
lorentzVectorTerms[0, _] := {};
lorentzVectorTerms[(KeyValuePattern[{"LeftPosition" -> left_, "RightPosition" -> right_}]?(RecordQ["PositionDifference"])), space_] :=
  Join[lorentzVectorTerms[left, space],
    ({canonicalizeIRProduct[{(-1), ObjectPart[#, 1]}], ObjectPart[#, 2]} & /@
      lorentzVectorTerms[right, space])];
lorentzVectorTerms[Inactive[Total][terms_List], space_] :=
  Flatten[lorentzVectorTerms[#, space] & /@ terms, 1];
lorentzVectorTerms[Inactive[Apply][Times, factors_List], space_] := Module[{vectors, coefficient},
  vectors = Select[factors, lorentzVectorQ];
  coefficient = Select[factors, ! lorentzVectorQ[#] &];
  If[Length[vectors] =!= 1 || algebraIndices[coefficient] =!= {},
    algebraFail["InvalidLinearVectorExpression", <|"Factors" -> factors|>]];
  coefficient = canonicalizeIRProduct[coefficient];
  {canonicalizeIRProduct[{coefficient, ObjectPart[#, 1]}], ObjectPart[#, 2]} & /@
    lorentzVectorTerms[FirstArgument[vectors], space]
];
lorentzVectorTerms[vector : ((_?(RecordQ["Momentum"])) | (_?(RecordQ["ExternalVector"])) | (_?(RecordQ["RayMomentum"]))), space_] := (
  If[! lorentzVectorCompatibleQ[vector, space],
    algebraFail["VectorSpaceMismatch", <|"Vector" -> vector, "Space" -> space|>]];
  {{(1), vector}}
);
lorentzVectorTerms[vector_, space_] :=
  algebraFail["InvalidAlgebraVector", <|"Vector" -> vector, "Space" -> space|>];

lorentzOrthogonalQ[(KeyValuePattern[{"ExternalVector" -> _, "VectorSpace" -> native_?(RecordQ["AlgebraSpace"]), "Declaration" -> _Association}]?(RecordQ["ExternalVector"])),
  (KeyValuePattern[{"VectorLabel" -> label_, "VectorSpace" -> space_}]?(RecordQ["Momentum"]))] :=
  SameQ[Lookup[algebraSpaceData[native], "ParentSpace", None], space] &&
    MemberQ[Lookup[algebraSpaceData[native], "OrthogonalTo", {}], label];
lorentzOrthogonalQ[_, _] := False;

lorentzBasisProduct[space_, left_, right_] := Module[{declared, labels, matches, symmetric},
  If[lorentzOrthogonalQ[left, right] || lorentzOrthogonalQ[right, left], Return[(0)]];
  symmetric = TrueQ[Lookup[algebraSpaceData[space], "Symmetric", False]];
  declared = Lookup[algebraSpaceData[space], "BasisScalarProducts", {}];
  If[! MatchQ[declared, {{_, _, _} ...}],
    algebraFail["InvalidBasisScalarProducts", <|"Space" -> space|>]];
  labels = {left, right} /. (KeyValuePattern[{"VectorLabel" -> label_, "VectorSpace" -> _}]?(RecordQ["Momentum"])) :> label;
  matches = Select[declared, SameQ[Take[#, 2], labels] ||
    (symmetric && SameQ[Reverse[Take[#, 2]], labels]) &];
  If[matches =!= {},
    If[! SameQ @@ (Last /@ matches),
      algebraFail["ConflictingBasisScalarProducts", <|"Products" -> matches|>]];
    Return[ObjectPart[matches, 1, 3]]
  ];
  If[symmetric, With[{vectors = Sort[{left, right}]}, <|"Metric" -> space, "LeftVector" -> vectors[[1]], "RightVector" -> vectors[[2]]|>],
    <|"Metric" -> space, "LeftVector" -> left, "RightVector" -> right|>]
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
    canonicalizeIRProduct[{ObjectPart[lt, 1], ObjectPart[rt, 1], lorentzBasisProduct[space, ObjectPart[lt, 2], ObjectPart[rt, 2]]}],
    {lt, l}, {rt, r}], 1]]
];

lorentzMetricStep[factors_List] := Catch[Module[{space, next},
  Do[If[algebraTensorRole[ObjectPart[factors, position]] === "Metric",
    space = algebraTensorSpace[ObjectPart[factors, position]];
    If[algebraSpaceKind[space] =!= "Bilinear",
      algebraFail["MetricSpaceRequired", <|"Tensor" -> ObjectPart[factors, position]|>]];
    next = algebraContractTwoIndexTensor[factors, position, space,
      Lookup[algebraSpaceData[space], "Dimension", Missing["NotDeclared"]]];
    If[! SameQ[next, factors], Throw[next, lorentzStepTag]]], {position, Length[factors]}];
  factors
], lorentzStepTag];

lorentzVectorPairStep[factors_List] := Catch[Module[{positions, left, right, space, index},
  positions = Select[Range[Length[factors]],
    algebraTensorRole[ObjectPart[factors, #]] === "VectorComponent" &];
  Do[
    left = ObjectPart[factors, ObjectPart[pair, 1]]; right = ObjectPart[factors, ObjectPart[pair, 2]];
    If[! MatchQ[ObjectPart[left, 2], {(_?(RecordQ["Index"]))}] || ! MatchQ[ObjectPart[right, 2], {(_?(RecordQ["Index"]))}] ||
        Length[ObjectPart[left, 3]] =!= 1 || Length[ObjectPart[right, 3]] =!= 1,
      algebraFail["InvalidVectorComponentTensor", <|"Tensors" -> {left, right}|>]];
    If[! algebraSameIndexQ[ObjectPart[left, 2, 1], ObjectPart[right, 2, 1]], Continue[]];
    space = algebraTensorSpace[left]; index = ObjectPart[left, 2, 1];
    If[! SameQ[space, algebraTensorSpace[right]] || ! SameQ[space, ObjectPart[index, 2]] ||
        ! algebraIndexPairQ[index, ObjectPart[right, 2, 1]],
      algebraFail["VectorContractionSpaceMismatch", <|"Tensors" -> {left, right}|>]];
    Throw[Append[Delete[factors, List /@ Sort[pair]],
      lorentzScalarProduct[space, ObjectPart[left, 3, 1], ObjectPart[right, 3, 1]]], lorentzStepTag],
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
  tensor : (KeyValuePattern[{"Tensor" -> _, "Indices" -> indices_List, "Arguments" -> arguments_List, "Properties" -> data_Association}]?(RecordQ["Tensor"]))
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
      ! MatchQ[indices, {(_?(RecordQ["Index"])), (_?(RecordQ["Index"]))}] ||
      ! AllTrue[indices, SameQ[ObjectPart[#, 2], space] &] ||
      ! IntegerQ[momentumPosition] || ! IntegerQ[referencePosition] ||
      ! TrueQ[1 <= momentumPosition <= Length[arguments]] ||
      ! TrueQ[1 <= referencePosition <= Length[arguments]] ||
      momentumPosition === referencePosition,
    algebraFail["InvalidMasslessPhysicalPolarizationProjector", <|
      "Tensor" -> tensor, "ProjectorKind" -> kind
    |>]
  ];
  momentum = ObjectPart[arguments, momentumPosition];
  reference = ObjectPart[arguments, referencePosition];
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
  If[SameQ[lorentzScalarProduct[space, momentum, reference], (0)],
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

(* In the symmetric massless polarization sum P(k,r), the two terms
   proportional to r and the two proportional to k cancel in P(k,r).r.
   The projector data checks the defining denominator k.r. Only direct
   factors of a product count; a vector within a sum is not a factor. *)
lorentzReferenceAnnihilatesProductQ[expressions_List, outsideIndices_List] := Module[
  {bound, factors, projectors, vectors, uses},
  (* Resolve aliases on both ends of the product's wires. Every index that
     another choice can touch, including its binding endpoints, is counted
     once as an outside use; a contraction must be isolated from all of them. *)
  bound = resolveAlgebraIRBindings[{expressions, outsideIndices}];
  If[FailureQ[bound], Return[False]];
  factors = flattenIRProductFactors[First[bound]];
  vectors = Select[factors, algebraTensorRole[#] === "VectorComponent" &&
    MatchQ[#["Indices"], {_?(RecordQ["Index"])}] && Length[#["Arguments"]] === 1 &];
  If[vectors === {}, Return[False]];
  projectors = lorentzPolarizationProjectorData /@
    Select[factors, algebraTensorRole[#] === "PolarizationProjector" &];
  uses = Counts[algebraIndexKey /@ Join[Flatten[algebraIndices /@ factors, 1], Last[bound]]];
  AnyTrue[projectors, Function[p, AnyTrue[vectors, Function[v,
    First[v["Arguments"]] === p["Reference"] && algebraTensorSpace[v] === p["Space"] &&
      Lookup[uses, Key[algebraIndexKey[First[v["Indices"]]]], 0] === 2 &&
      AnyTrue[p["Indices"], algebraIndexPairQ[#, First[v["Indices"]]] &]]]]]
];

(* A product of independently chosen factors vanishes for all choices if one
   group is annihilated term by term by the fixed factors. Unresolved or
   singular partial products leave the full reduction in charge. *)
lorentzReferenceAnnihilatesFamilyQ[fixed_List, alternatives_List, spectators_List] := Module[
  {groupIndices, spectatorIndices},
  If[FreeQ[fixed, t_Association /; algebraTensorRole[t] === "PolarizationProjector"], Return[False]];
  groupIndices = DeleteDuplicates[Cases[#, _?(RecordQ["Index"]), Infinity]] & /@ alternatives;
  spectatorIndices = DeleteDuplicates[Cases[spectators, _?(RecordQ["Index"]), Infinity]];
  TrueQ[Catch[AnyTrue[Range[Length[alternatives]], Function[i,
    With[{group = alternatives[[i]],
          outside = DeleteDuplicates[Join[spectatorIndices, Flatten[Delete[groupIndices, i], 1]]]},
      group =!= {} && AllTrue[group, lorentzReferenceAnnihilatesProductQ[Append[fixed, #], outside] &]]]],
    algebraFailureTag]]
];

lorentzNullReferenceAnnihilatedLegs[fixed_List, choice_, outsideIndices_List] := Module[
  {bound, fixedFactors, factors, vectors, projectors, uses},
  bound = resolveAlgebraIRBindings[{Append[fixed, choice], outsideIndices}];
  If[FailureQ[bound], Return[{}]];
  fixedFactors = flattenIRProductFactors[Most[First[bound]]];
  factors = Join[fixedFactors, flattenIRProductFactors[{Last[First[bound]]}]];
  vectors = Select[factors, algebraTensorRole[#] === "VectorComponent" &&
    MatchQ[#["Indices"], {_?(RecordQ["Index"])}] && Length[#["Arguments"]] === 1 &];
  If[vectors === {}, Return[{}]];
  projectors = lorentzPolarizationProjectorData /@
    Select[fixedFactors, algebraTensorRole[#] === "PolarizationProjector" &];
  uses = Counts[algebraIndexKey /@ Join[Flatten[algebraIndices /@ factors, 1], Last[bound]]];
  DeleteDuplicates[Flatten[MapIndexed[Function[{p, pos},
    If[lorentzScalarProduct[p["Space"], p["Reference"], p["Reference"]] =!= 0, {},
      ({First[pos], #} &) /@ Select[{1, 2}, Function[slot,
        AnyTrue[vectors, Function[v,
          First[v["Arguments"]] === p["Reference"] && algebraTensorSpace[v] === p["Space"] &&
            Lookup[uses, Key[algebraIndexKey[First[v["Indices"]]]], 0] === 2 &&
            algebraIndexPairQ[p["Indices"][[slot]], First[v["Indices"]]]]]]]]],
    projectors], 1]]
];

(* Stronger check when exact empty-support region records must be preserved:
   a massless projector P(k,r) with r.r = 0 contracted with r on both legs
   reduces directly to literal 0 term-by-term without algebraic cancellation. *)
lorentzNullReferencePairAnnihilatesFamilyQ[fixed_List, alternatives_List, spectators_List] := Module[
  {groupIndices, spectatorIndices, guaranteedLegs},
  If[FreeQ[fixed, t_Association /; algebraTensorRole[t] === "PolarizationProjector"], Return[False]];
  groupIndices = DeleteDuplicates[Cases[#, _?(RecordQ["Index"]), Infinity]] & /@ alternatives;
  spectatorIndices = DeleteDuplicates[Cases[spectators, _?(RecordQ["Index"]), Infinity]];
  TrueQ[Catch[
    guaranteedLegs = Union @@ Table[
      With[{group = alternatives[[i]],
            outside = DeleteDuplicates[Join[spectatorIndices, Flatten[Delete[groupIndices, i], 1]]]},
        If[group === {}, {},
          Intersection @@ (lorentzNullReferenceAnnihilatedLegs[fixed, #, outside] & /@ group)]],
      {i, Length[alternatives]}];
    AnyTrue[GatherBy[guaranteedLegs, First], Length[#] === 2 &],
    algebraFailureTag]]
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
    canonicalizeIRProduct[{(-1), lrght}],
    canonicalizeIRProduct[{
      Inactive[Power][kr, (-1)],
      canonicalizeIRSum[{
        canonicalizeIRProduct[{lk, rrght}],
        canonicalizeIRProduct[{lr, krd}]
      }]
    }],
    canonicalizeIRProduct[{
      (-1), rr, Inactive[Power][kr, (-2)], lk, krd
    }]
  }]
];

(* The defining rank-two tensor on the projector's own indices. *)
lorentzPolarizationProjectorTensor[data_Association] := Module[
  {space, momentum, reference, left, right, kr, rr, vector},
  space = data["Space"];
  momentum = data["Momentum"];
  reference = data["Reference"];
  {left, right} = data["Indices"];
  kr = lorentzScalarProduct[space, momentum, reference];
  rr = lorentzScalarProduct[space, reference, reference];
  vector[v_, index_] := algebraVectorTensor[space, v, index];
  canonicalizeIRSum[{
    canonicalizeIRProduct[{(-1), algebraMetricTensor[space, left, right]}],
    canonicalizeIRProduct[{Inactive[Power][kr, (-1)], vector[momentum, left], vector[reference, right]}],
    canonicalizeIRProduct[{Inactive[Power][kr, (-1)], vector[reference, left], vector[momentum, right]}],
    canonicalizeIRProduct[{(-1), rr, Inactive[Power][kr, (-2)], vector[momentum, left], vector[momentum, right]}]
  }]
];

(* Scalar rank-two decomposition used only for projector-projector closure.
   Outer terms are kept as data, separately from tensor sums, so the 4x4 contraction is
   evaluated directly into scalar products without creating tensor branches. *)
lorentzPolarizationProjectorTerms[data_Association] := Module[
  {space, momentum, reference, kr, rr},
  space = data["Space"];
  momentum = data["Momentum"];
  reference = data["Reference"];
  kr = lorentzScalarProduct[space, momentum, reference];
  rr = lorentzScalarProduct[space, reference, reference];
  {
    <|"Kind" -> "Metric", "Coefficient" -> (-1)|>,
    <|"Kind" -> "Outer", "Coefficient" -> Inactive[Power][kr, (-1)],
      "Left" -> momentum, "Right" -> reference|>,
    <|"Kind" -> "Outer", "Coefficient" -> Inactive[Power][kr, (-1)],
      "Left" -> reference, "Right" -> momentum|>,
    <|"Kind" -> "Outer", "Coefficient" -> canonicalizeIRProduct[{
        (-1), rr, Inactive[Power][kr, (-2)]}],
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
          }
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
        ObjectPart[left, 1],
        ObjectPart[right, 1],
        lorentzScalarProduct[space, ObjectPart[left, 2], ObjectPart[right, 2]]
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
        }]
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
   otherVectorFactor, dimension, kr, rr, kk, factorKeys},
  positions = Select[
    Range[Length[factors]],
    algebraTensorRole[ObjectPart[factors, #]] === "PolarizationProjector" &
  ];
  (* The wire keys of every factor, formed once for all projectors. *)
  factorKeys = If[positions === {}, {}, (algebraIndexKey /@ algebraIndices[#]) & /@ factors];
  Do[
    tensor = ObjectPart[factors, position];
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
      kr = lorentzScalarProduct[data["Space"], data["Momentum"], data["Reference"]];
      rr = lorentzScalarProduct[data["Space"], data["Reference"], data["Reference"]];
      kk = lorentzScalarProduct[data["Space"], data["Momentum"], data["Momentum"]];
      replacement = canonicalizeIRSum[{
        canonicalizeIRProduct[{(-1), dimension}],
        (2),
        canonicalizeIRProduct[{(-1), rr, kk, Inactive[Power][kr, (-2)]}]
      }];
      Throw[Append[Delete[factors, position], replacement], lorentzStepTag]
    ];
    leftUses = With[{key = algebraIndexKey[ObjectPart[indices, 1]]}, Select[
      Delete[Range[Length[factors]], position], MemberQ[ObjectPart[factorKeys, #], key] &]];
    rightUses = With[{key = algebraIndexKey[ObjectPart[indices, 2]]}, Select[
      Delete[Range[Length[factors]], position], MemberQ[ObjectPart[factorKeys, #], key] &]];
    If[Length[leftUses] =!= 1 || Length[rightUses] =!= 1, Continue[]];
    leftPosition = FirstArgument[leftUses];
    rightPosition = FirstArgument[rightUses];
    leftFactor = ObjectPart[factors, leftPosition];
    rightFactor = ObjectPart[factors, rightPosition];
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
      currentVectorFactor = ObjectPart[factors, currentVectorPosition];
      otherData = lorentzPolarizationProjectorData[ObjectPart[factors, otherPosition]];
      otherSharedSlots = Select[
        {1, 2},
        algebraSameIndexQ[
          ObjectPart[otherData["Indices"], #],
          ObjectPart[indices, currentSharedSlot]
        ] &
      ];
      If[Length[otherSharedSlots] === 1,
        otherSharedSlot = FirstArgument[otherSharedSlots];
        otherFreeSlot = 3 - otherSharedSlot;
        otherFreeIndex = ObjectPart[otherData["Indices"], otherFreeSlot];
        otherFreeUses = With[{key = algebraIndexKey[otherFreeIndex]}, Select[
          Delete[Range[Length[factors]], {{position}, {otherPosition}}],
          MemberQ[ObjectPart[factorKeys, #], key] &]];
        If[
          Length[otherFreeUses] === 1 &&
            MatchQ[currentVectorFactor, (_?(RecordQ["Tensor"]))] &&
            algebraTensorRole[currentVectorFactor] === "VectorComponent" &&
            MatchQ[ObjectPart[currentVectorFactor, 2], {(_?(RecordQ["Index"]))}] &&
            Length[ObjectPart[currentVectorFactor, 3]] === 1 &&
            algebraIndexPairQ[
              ObjectPart[indices, currentFreeSlot],
              ObjectPart[currentVectorFactor, 2, 1]
            ] &&
            algebraIndexPairQ[
              ObjectPart[indices, currentSharedSlot],
              ObjectPart[otherData["Indices"], otherSharedSlot]
            ],
          otherVectorPosition = FirstArgument[otherFreeUses];
          otherVectorFactor = ObjectPart[factors, otherVectorPosition];
          If[
            MatchQ[otherVectorFactor, (_?(RecordQ["Tensor"]))] &&
              algebraTensorRole[otherVectorFactor] === "VectorComponent" &&
              MatchQ[ObjectPart[otherVectorFactor, 2], {(_?(RecordQ["Index"]))}] &&
              Length[ObjectPart[otherVectorFactor, 3]] === 1 &&
              algebraIndexPairQ[otherFreeIndex, ObjectPart[otherVectorFactor, 2, 1]],
            replacement = lorentzPolarizationProjectorChainContraction[
              data,
              ObjectPart[currentVectorFactor, 3, 1],
              currentSharedSlot,
              otherData,
              ObjectPart[otherVectorFactor, 3, 1],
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
        MatchQ[ObjectPart[leftFactor, 2], {(_?(RecordQ["Index"]))}] &&
        MatchQ[ObjectPart[rightFactor, 2], {(_?(RecordQ["Index"]))}] &&
        Length[ObjectPart[leftFactor, 3]] === 1 && Length[ObjectPart[rightFactor, 3]] === 1 &&
        algebraIndexPairQ[ObjectPart[indices, 1], ObjectPart[leftFactor, 2, 1]] &&
        algebraIndexPairQ[ObjectPart[indices, 2], ObjectPart[rightFactor, 2, 1]],
      replacement = lorentzPolarizationProjectorVectorContraction[
        data, ObjectPart[leftFactor, 3, 1], ObjectPart[rightFactor, 3, 1]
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
        (algebraIndexPairQ[ObjectPart[indices, 1], ObjectPart[otherData["Indices"], 1]] &&
          algebraIndexPairQ[ObjectPart[indices, 2], ObjectPart[otherData["Indices"], 2]]) ||
        (algebraIndexPairQ[ObjectPart[indices, 1], ObjectPart[otherData["Indices"], 2]] &&
          algebraIndexPairQ[ObjectPart[indices, 2], ObjectPart[otherData["Indices"], 1]]),
        replacement = lorentzPolarizationProjectorPairContraction[data, otherData];
        Throw[
          Append[Delete[factors, List /@ Sort[{position, leftPosition}]], replacement],
          lorentzStepTag
        ]
      ]
    ];
    (* A projector whose legs end on two different projectors closes neither
       as a vector chain nor as a pair. Its defining tensor joins the two
       neighbors through the metric term and ends them on vectors otherwise. *)
    If[
      leftPosition =!= rightPosition &&
        algebraTensorRole[leftFactor] === "PolarizationProjector" &&
        algebraTensorRole[rightFactor] === "PolarizationProjector",
      Throw[
        Append[Delete[factors, position], lorentzPolarizationProjectorTensor[data]],
        lorentzStepTag
      ]
    ],
    {position, positions}
  ];
  factors
], lorentzStepTag];

lorentzReduceMonomial[factors_List] := Module[{current, next, expanded},
  current = flattenIRProductFactors[factors];
  expanded = algebraProductTermsSelective[current, lorentzAlgebraRelevantQ];
  If[! SameQ[expanded, {current}],
    Return[canonicalizeIRSum[lorentzReduceMonomial /@ expanded], Module]];
  While[True,
    next = lorentzMetricStep[current];
    If[SameQ[next, current], next = lorentzPolarizationProjectorStep[current]];
    If[SameQ[next, current], next = lorentzVectorPairStep[current]];
    If[SameQ[next, current], Break[]];
    current = flattenIRProductFactors[next];
    expanded = algebraProductTermsSelective[current, lorentzAlgebraRelevantQ];
    If[! SameQ[expanded, {current}],
      Return[canonicalizeIRSum[lorentzReduceMonomial /@ expanded], Module]]
  ];
  canonicalizeIRProduct[current]
];

(* A connected block containing Lorentz sums is contracted as a tensor network.
   Distributing every sum of the block first would form the Cartesian product
   of all its sums before any wire is contracted. Here a node is the list of
   its alternatives {scalar coefficient, structural factors}. Two nodes that
   share a wire are multiplied, each product of alternatives is reduced as a
   monomial, and alternatives with the same remaining structure are collected.
   Coefficients stay fully distributed and merged, so the value does not
   depend on the order in which nodes are contracted.
   A coefficient is held as a list {ordinary coefficient, monomial} over the
   scalar factors of its canonical terms. Each factor is interned once per
   reduction; a mergeable base keeps its positive and negative powers apart,
   and a factor that is not mergeable keeps its occurrences, exactly as
   canonicalizeIRProduct does. Products and like terms then use ordinary
   multiplication, and terms are rebuilt in canonical form at the end. *)
lorentzCoefficientToken[x_] := With[{power = algebraPowerData[x]},
  If[power === None, lorentzCoefficientAtom[lorentzCoefficientAtomID[x], 0],
    lorentzCoefficientAtom[lorentzCoefficientAtomID[ObjectPart[power, 1]], Sign[ObjectPart[power, 2]]]^
      Abs[ObjectPart[power, 2]]]];
lorentzCoefficientCollect[terms_List] := DeleteCases[
  {algebraCoefficientSum[ObjectPart[#, All, 1]], ObjectPart[#, 1, 2]} & /@ GatherBy[terms, Last], {0, _}];
lorentzCoefficientTimes[left_List, right_List] := lorentzCoefficientCollect[Flatten[Outer[
  {ObjectPart[#1, 1] ObjectPart[#2, 1], ObjectPart[#1, 2] ObjectPart[#2, 2]} &, left, right, 1], 1]];
lorentzCoefficientPolynomial[Inactive[Total][terms_List]] :=
  lorentzCoefficientCollect[Flatten[lorentzCoefficientPolynomial /@ terms, 1]];
lorentzCoefficientPolynomial[Inactive[Apply][Times, factors_List]] :=
  Fold[lorentzCoefficientTimes, {{1, 1}}, lorentzCoefficientPolynomial /@ factors];
lorentzCoefficientPolynomial[x_?ordinaryCoefficientQ] := If[x === 0, {}, {{x, 1}}];
lorentzCoefficientPolynomial[x_] := {{1, lorentzCoefficientToken[x]}};
lorentzCoefficientFactors[monomial_] := Flatten[Replace[
  If[Head[monomial] === Times, List @@ monomial, {monomial}],
  {1 -> {},
   lorentzCoefficientAtom[i_, 0]^k_. :> ConstantArray[lorentzCoefficientAtomValue[i], k],
   lorentzCoefficientAtom[i_, sign_]^k_. :> {canonicalizeIRPower[lorentzCoefficientAtomValue[i], sign k]}},
  {1}], 1];

lorentzMergeTerms[terms_List] := With[{sum = canonicalizeIRSum[terms]},
  Which[sum === 0, {}, MatchQ[sum, Inactive[Total][_List]], ObjectPart[sum, 1], True, {sum}]];
lorentzDistributeTerms[Inactive[Total][terms_List]] :=
  lorentzMergeTerms[Flatten[lorentzDistributeTerms /@ terms, 1]];
lorentzDistributeTerms[Inactive[Apply][Times, factors_List]] := Fold[
  lorentzMergeTerms[Flatten[Outer[canonicalizeIRProduct[{#1, #2}] &, #1, lorentzDistributeTerms[#2], 1], 1]] &,
  {1}, factors];
lorentzDistributeTerms[e_] := {e};

lorentzNetworkSplit[term_] := Module[{factors, structural},
  factors = flattenIRProductFactors[{term}];
  structural = (algebraIndices[#] =!= {} || lorentzAlgebraRelevantQ[#]) & /@ factors;
  {lorentzCoefficientPolynomial[Inactive[Apply][Times, Pick[factors, structural, False]]],
    Sort[Pick[factors, structural, True]]}
];
lorentzNetworkCollect[pairs_List] := DeleteCases[
  {lorentzCoefficientCollect[Flatten[ObjectPart[#, All, 1], 1]], ObjectPart[#, 1, 2]} & /@ GatherBy[pairs, Last],
  {{}, _}];
(* The reduced alternatives of one product of factors. Factors sharing no
   index reduce independently, and the same component recurs across the
   pairs of one merge, so each component is reduced once per reduction. *)
lorentzNetworkComponentValue[block_List] := With[{reduced = lorentzReduceMonomial[block]},
  lorentzNetworkSplit /@ If[MatchQ[reduced, Inactive[Total][_List]], ObjectPart[reduced, 1], {reduced}]];
lorentzNetworkReduced[factors_List] := Fold[
  Flatten[Outer[{lorentzCoefficientTimes[ObjectPart[#1, 1], ObjectPart[#2, 1]],
    Sort[Join[ObjectPart[#1, 2], ObjectPart[#2, 2]]]} &, #1, #2, 1], 1] &,
  {{{{1, 1}}, {}}},
  lorentzNetworkComponent[Sort[ObjectPart[factors, #]]] & /@ algebraProductIndexComponents[factors]];
(* Each alternative of a sum is reduced on its own first, itself as a network,
   so contractions inside one term are done once and a block of a single sum
   is complete. *)
lorentzNetworkNode[factor_] := If[
  MatchQ[factor, Inactive[Total][_List]] && lorentzAlgebraRelevantQ[factor],
  lorentzNetworkCollect[Flatten[
    (lorentzNetworkSplit /@ lorentzDistributeTerms[lorentzReduceExpression[#]]) & /@ ObjectPart[factor, 1], 1]],
  {lorentzNetworkSplit[factor]}];
(* Open wires of a node: the alternatives of a sum share their free indices. *)
lorentzNetworkWires[node_List] := DeleteDuplicates[Flatten[Map[
  Cases[Tally[algebraIndexKey /@ algebraIndices[ObjectPart[#, 2]]], {key_, 1} :> key] &, node], 1]];
lorentzNetworkMerge[left_List, right_List] := lorentzNetworkCollect[Flatten[Table[
  With[{coefficient = lorentzCoefficientTimes[ObjectPart[a, 1], ObjectPart[b, 1]]},
    {lorentzCoefficientTimes[coefficient, ObjectPart[#, 1]], ObjectPart[#, 2]} & /@
      lorentzNetworkReduced[Join[ObjectPart[a, 2], ObjectPart[b, 2]]]],
  {a, left}, {b, right}], 2]];
(* Contract the cheapest pair of nodes sharing a wire, preferring more shared wires. *)
lorentzReduceNetwork[block_List] := Module[{nodes, wires, pairs, best},
  nodes = lorentzNetworkNode /@ block;
  While[Length[nodes] > 1,
    wires = lorentzNetworkWires /@ nodes;
    pairs = Select[Subsets[Range[Length[nodes]], {2}], Intersection @@ ObjectPart[wires, #] =!= {} &];
    If[pairs === {}, pairs = Subsets[Range[Length[nodes]], {2}]];
    best = First[SortBy[pairs, {Length[ObjectPart[nodes, ObjectPart[#, 1]]] Length[ObjectPart[nodes, ObjectPart[#, 2]]] &,
      -Length[Intersection @@ ObjectPart[wires, #]] &}]];
    nodes = Append[Delete[nodes, List /@ best],
      lorentzNetworkMerge[ObjectPart[nodes, ObjectPart[best, 1]], ObjectPart[nodes, ObjectPart[best, 2]]]]
  ];
  canonicalizeIRSum[Flatten[Function[alternative, canonicalizeIRProduct[Join[{ObjectPart[#, 1]},
      lorentzCoefficientFactors[ObjectPart[#, 2]], ObjectPart[alternative, 2]]] & /@ ObjectPart[alternative, 1]] /@
    FirstArgument[nodes], 1]]
];

lorentzPrepareExpression[(KeyValuePattern[{"Metric" -> space_, "LeftVector" -> left_, "RightVector" -> right_}]?(RecordQ["ScalarProduct"]))] :=
  lorentzScalarProduct[space, left, right];
lorentzPrepareExpression[t_?(RecordQ["Tensor"])] /; algebraTensorRole[t] === "VectorComponent" :=
 Module[{space, terms},
  space = algebraTensorSpace[t];
  If[! MatchQ[ObjectPart[t, 2], {(_?(RecordQ["Index"]))}] || Length[ObjectPart[t, 3]] =!= 1 ||
      ! SameQ[ObjectPart[t, 2, 1, 2], space],
    algebraFail["InvalidVectorComponentTensor", <|"Tensor" -> t|>]];
  terms = lorentzVectorTerms[ObjectPart[t, 3, 1], space];
  canonicalizeIRSum[canonicalizeIRProduct[{ObjectPart[#, 1],
    <|"Tensor" -> ObjectPart[t, 1], "Indices" -> ObjectPart[t, 2], "Arguments" -> {ObjectPart[#, 2]}, "Properties" -> ObjectPart[t, 4]|>}] & /@ terms]
];
lorentzPrepareExpression[e_] := algebraMapChildren[lorentzPrepareExpression, e];

lorentzNeedsPrepareQ[expression_] :=
  (! FreeQ[expression, "VectorComponent"]) ||
  AnyTrue[
    DeleteDuplicates[Cases[expression, a_Association /; Length[a] === 3 && KeyExistsQ[a, "Metric"] && RecordQ["ScalarProduct"][a], {0, Infinity}]],
    lorentzScalarProduct[ObjectPart[#, 1], ObjectPart[#, 2], ObjectPart[#, 3]] =!= # &];

lorentzAlgebraRelevantQ[expression_] := lorentzAlgebraRelevantQValue[expression];
lorentzAlgebraRelevantQValue[expression_] :=
  (! FreeQ[expression, KeyValuePattern["IndexLabel" -> _]] && AnyTrue[
    algebraIndices[expression],
    algebraSpaceKind[ObjectPart[#, 2]] === "Bilinear" &
  ]) ||
  (! FreeQ[expression, "Metric" | "VectorComponent" | "PolarizationProjector"] && ! FreeQ[
    expression,
    tensor_?(RecordQ["Tensor"]) /; MemberQ[
      {"Metric", "VectorComponent", "PolarizationProjector"},
      algebraTensorRole[tensor]
    ]
  ]);

(* Factors that share no index wire reduce independently, then the components
   multiply. A component with Lorentz sums is contracted as a network. *)
lorentzReduceExpression[e_] /; ! lorentzAlgebraRelevantQ[e] := e;
lorentzReduceExpression[Inactive[Apply][Times, factors_List]] := Module[{flat},
  flat = flattenIRProductFactors[factors];
  canonicalizeIRProduct[Map[Function[positions, With[{block = ObjectPart[flat, positions]},
    Which[
      ! AnyTrue[block, lorentzAlgebraRelevantQ], canonicalizeIRProduct[block],
      AnyTrue[block, MatchQ[#, Inactive[Total][_List]] && lorentzAlgebraRelevantQ[#] &],
        lorentzReduceNetwork[block],
      True, canonicalizeIRSum[{lorentzReduceMonomial[block]}]]]], algebraProductIndexComponents[flat]]]
];
lorentzReduceExpression[Inactive[Total][terms_List]] := canonicalizeIRSum[lorentzReduceExpression /@ terms];
lorentzReduceExpression[t_?(RecordQ["Tensor"])] /; algebraTensorRole[t] === "Metric" :=
  lorentzReduceMonomial[{t}];
lorentzReduceExpression[t_?(RecordQ["Tensor"])] /;
    algebraTensorRole[t] === "PolarizationProjector" :=
  lorentzReduceMonomial[{t}];
lorentzReduceExpression[e_] := algebraMapChildren[lorentzReduceExpression, e];

(* Identical bilinear products recur in different trace/polarization terms,
   and identical index components recur across the pairs of a network merge.
   Memoize only during this one reduction, keeping the full exact arguments
   as the key; coefficient factors are interned for the same span. Block restores the uncached definition on success, Failure or
   abort; no global memo table, cross-call state or persistent data is kept. *)
lorentzReducePrepared[expression_] := Block[{lorentzScalarProduct, lorentzNetworkComponent,
    lorentzCoefficientAtomID, lorentzCoefficientAtomValue},
  Module[{current=expression,next,atoms=0,iter=0,changed,sps},
  lorentzScalarProduct[space_, left_, right_] :=
    lorentzScalarProduct[space, left, right] =
      lorentzScalarProductValue[space, left, right];
  lorentzNetworkComponent[block_List] :=
    lorentzNetworkComponent[block] = lorentzNetworkComponentValue[block];
  lorentzCoefficientAtomID[x_] := lorentzCoefficientAtomID[x] =
    With[{id = ++atoms}, lorentzCoefficientAtomValue[id] = x; id];
  While[True,
    iter++; changed = False;
    If[! FreeQ[current, "VectorComponent"],
      next = lorentzPrepareExpression[current]; changed = ! SameQ[next, current],
      sps = DeleteDuplicates[Cases[current, a_Association /; Length[a] === 3 && KeyExistsQ[a, "Metric"] && RecordQ["ScalarProduct"][a], {0, Infinity}]];
      If[AnyTrue[sps, lorentzScalarProduct[ObjectPart[#, 1], ObjectPart[#, 2], ObjectPart[#, 3]] =!= # &],
        next = lorentzPrepareExpression[current]; changed = ! SameQ[next, current],
        next = current]];
    If[lorentzAlgebraRelevantQ[next], next = lorentzReduceExpression[next]; changed = True];
    If[iter === 1 || changed, next = canonicalizeIR[next]];
    If[SameQ[next, current], Break[]];
    current = next
  ];
  next
  ]
];

(* Preparation of a scalar expression outside a reduction: its bilinear
   products recur across terms and are memoized for this call only. *)
lorentzPrepareScalars[expression_] := Block[{lorentzScalarProduct},
  lorentzScalarProduct[space_, left_, right_] :=
    lorentzScalarProduct[space, left, right] =
      lorentzScalarProductValue[space, left, right];
  lorentzPrepareExpression[expression]
];

ReduceLorentzAlgebraIR[expression_] := Catch[Module[{prepared},
  prepared=algebraCheck[resolveAlgebraIRBindings[expression]];
  algebraIndexSignature[prepared];
  lorentzReducePrepared[prepared]
],algebraFailureTag];
