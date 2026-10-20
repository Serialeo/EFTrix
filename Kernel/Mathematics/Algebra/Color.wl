(* Lie-algebra contractions use declared roles, slots and representation
   invariants. No tensor ID, model name or graph identity participates. *)

ClearAll[
  colorTensorQ, colorGeneratorData, colorGeneratorTensor,
  colorExpandGeneratorChain, colorValidateTensor, colorReducePrepared,
  colorPrepareExpression, colorIdentityStep,
  colorGeneratorPairStep, colorStructureConstantPairStep,
  colorStructureGeneratorStep, colorGeneratorSandwichStep,
  colorGeneratorTraceStep, colorAlgebraRelevantQ,
  colorReduceMonomial, colorReduceExpression
];

colorTensorQ[t_?(RecordQ["Tensor"])] := Module[{role = algebraTensorRole[t], space},
  If[! MemberQ[{"IdentityTensor", "LieGenerator", "LieGeneratorChain",
      "StructureConstant"}, role], Return[False]];
  space = algebraTensorSpace[t];
  If[role =!= "IdentityTensor" && algebraSpaceKind[space] =!= "LieColor",
    algebraFail["LieAlgebraSpaceRequired", <|"Tensor" -> t|>]];
  algebraSpaceKind[space] === "LieColor"
];
colorTensorQ[_] := False;

colorGeneratorData[t_?(RecordQ["Tensor"])] := Module[{data, indices, slots, adjointSlot, space, adjointSpace},
  data = ObjectPart[t, 4]; indices = ObjectPart[t, 2];
  slots = Lookup[data, "MatrixSlots", None];
  adjointSlot = Lookup[data, "GeneratorSlot", None];
  space = algebraTensorSpace[t];
  adjointSpace = Lookup[data, "AdjointSpace", None];
  If[! MatchQ[slots, {_Integer, _Integer}] || ! IntegerQ[adjointSlot] ||
      Sort[Join[slots, {adjointSlot}]] =!= {1, 2, 3} ||
      ! MatchQ[indices, {(_?(RecordQ["Index"])), (_?(RecordQ["Index"])), (_?(RecordQ["Index"]))}] ||
      algebraSpaceKind[space] =!= "LieColor" ||
      algebraSpaceKind[adjointSpace] =!= "LieColor",
    algebraFail["InvalidLieGenerator", <|"Tensor" -> t|>]];
  If[! AllTrue[ObjectPart[indices, slots], SameQ[ObjectPart[#, 2], space] &] ||
      ! SameQ[ObjectPart[indices, adjointSlot, 2], adjointSpace],
    algebraFail["LieGeneratorIndexSpaceMismatch", <|"Tensor" -> t|>]];
  <|"Space" -> space, "AdjointSpace" -> adjointSpace,
    "Adjoint" -> ObjectPart[indices, adjointSlot],
    "Left" -> ObjectPart[indices, ObjectPart[slots, 1]], "Right" -> ObjectPart[indices, ObjectPart[slots, 2]]|>
];

colorGeneratorTensor[space_, adjointSpace_, adjoint_, left_, right_] := <|"Tensor" -> "LieGenerator", "Indices" -> {adjoint, left, right}, "Arguments" -> {}, "Properties" -> <|"AlgebraRole" -> "LieGenerator", "AlgebraSpace" -> space,
    "AdjointSpace" -> adjointSpace, "GeneratorSlot" -> 1, "MatrixSlots" -> {2, 3}|>|>;

colorExpandGeneratorChain[t_?(RecordQ["Tensor"])] := Module[
  {data, space, adjointSpace, slots, argument, generators, ends, innerUp, innerDown, owner, count},
  data = ObjectPart[t, 4]; space = algebraTensorSpace[t];
  adjointSpace = Lookup[data, "AdjointSpace", None];
  slots = Lookup[data, "MatrixSlots", None];
  argument = Lookup[data, "GeneratorIndicesArgument", None];
  If[! MatchQ[slots, {_Integer, _Integer}] || Sort[slots] =!= {1, 2} ||
      ! MatchQ[ObjectPart[t, 2], {(_?(RecordQ["Index"])), (_?(RecordQ["Index"]))}] || ! IntegerQ[argument] ||
      ! TrueQ[1 <= argument <= Length[ObjectPart[t, 3]]] ||
      algebraSpaceKind[adjointSpace] =!= "LieColor",
    algebraFail["InvalidLieGeneratorChain", <|"Tensor" -> t|>]];
  generators = ObjectPart[t, 3, argument]; ends = ObjectPart[t, 2, slots];
  If[! ListQ[generators] || ! AllTrue[generators, MatchQ[#, (_?(RecordQ["Index"]))] &&
      SameQ[ObjectPart[#, 2], adjointSpace] &] ||
      ! AllTrue[ends, SameQ[ObjectPart[#, 2], space] &],
    algebraFail["LieGeneratorChainIndexSpaceMismatch", <|"Tensor" -> t|>]];
  count = Length[generators];
  If[count === 0, Return[algebraIdentityTensor[space, ObjectPart[ends, 1], ObjectPart[ends, 2]]]];
  owner = <|"LocalScope" -> executionSymbol["LieChain",{}]|>;
  innerUp = Table[<|"IndexLabel" -> position, "IndexSpace" -> space, "Variance" -> "Up", "Scope" -> owner|>, {position, count - 1}];
  innerDown = innerUp /. (KeyValuePattern[{"IndexLabel" -> id_, "IndexSpace" -> s_, "Variance" -> _, "Scope" -> o_}]?(RecordQ["Index"])) :> <|"IndexLabel" -> id, "IndexSpace" -> s, "Variance" -> "Down", "Scope" -> o|>;
  Inactive[Apply][Times, Table[colorGeneratorTensor[space, adjointSpace, ObjectPart[generators, position],
    If[position === 1, ObjectPart[ends, 1], ObjectPart[innerUp, position - 1]],
    If[position === count, ObjectPart[ends, 2], ObjectPart[innerDown, position]]], {position, count}]]
];

colorValidateTensor[t_?(RecordQ["Tensor"])] := Module[{space, slots},
  If[! colorTensorQ[t], Return[True]];
  space = algebraTensorSpace[t];
  Switch[algebraTensorRole[t],
    "LieGenerator", colorGeneratorData[t],
    "IdentityTensor",
      If[! MatchQ[ObjectPart[t, 2], {(_?(RecordQ["Index"])), (_?(RecordQ["Index"]))}] ||
          ! AllTrue[ObjectPart[t, 2], SameQ[ObjectPart[#, 2], space] &],
        algebraFail["ColorIdentityIndexSpaceMismatch", <|"Tensor" -> t|>]],
    "StructureConstant",
      slots = Lookup[ObjectPart[t, 4], "AlternatingSlots", None];
      If[slots =!= {1, 2, 3} || ! MatchQ[ObjectPart[t, 2], {(_?(RecordQ["Index"])), (_?(RecordQ["Index"])), (_?(RecordQ["Index"]))}] ||
          ! AllTrue[ObjectPart[t, 2], SameQ[ObjectPart[#, 2], space] &],
        algebraFail["InvalidStructureConstant", <|"Tensor" -> t|>]],
    _, Null
  ];
  True
];
colorValidateTensor[_] := True;

colorPrepareExpression[t_?(RecordQ["Tensor"])] := If[
  algebraTensorRole[t] === "LieGeneratorChain",
  colorPrepareExpression[colorExpandGeneratorChain[t]],
  algebraMapChildren[colorPrepareExpression, t]
];
colorPrepareExpression[e_] := algebraMapChildren[colorPrepareExpression, e];

colorIdentityStep[factors_List] := Catch[Module[{space, next},
  Do[If[colorTensorQ[ObjectPart[factors, position]] &&
      algebraTensorRole[ObjectPart[factors, position]] === "IdentityTensor",
    space = algebraTensorSpace[ObjectPart[factors, position]];
    next = algebraContractTwoIndexTensor[factors, position, space,
      Lookup[algebraSpaceData[space], "Dimension", Missing["NotDeclared"]]];
    If[! SameQ[next, factors], Throw[next, colorStepTag]]], {position, Length[factors]}];
  factors
], colorStepTag];

colorGeneratorPairStep[factors_List] := Catch[Module[
  {positions, left, right, casimir, remaining},
  positions = Select[Range[Length[factors]],
    algebraTensorRole[ObjectPart[factors, #]] === "LieGenerator" &];
  Do[If[first === second, Continue[]];
    left = colorGeneratorData[ObjectPart[factors, first]];
    right = colorGeneratorData[ObjectPart[factors, second]];
    If[! SameQ[left["Space"], right["Space"]] ||
        ! SameQ[left["AdjointSpace"], right["AdjointSpace"]] ||
        ! algebraSameIndexQ[left["Adjoint"], right["Adjoint"]] ||
        ! algebraSameIndexQ[left["Right"], right["Left"]], Continue[]];
    If[algebraIndexCount[factors, left["Adjoint"]] =!= 2 ||
        algebraIndexCount[factors, left["Right"]] =!= 2,
      algebraFail["AmbiguousLieGeneratorContraction",
        <|"Generators" -> ObjectPart[factors, {first, second}]|>]];
    If[! algebraIndexPairQ[left["Adjoint"], right["Adjoint"]] ||
        ! algebraIndexPairQ[left["Right"], right["Left"]],
      algebraFail["LieGeneratorVarianceMismatch",
        <|"Generators" -> ObjectPart[factors, {first, second}]|>]];
    casimir = Lookup[algebraSpaceData[left["Space"]], "QuadraticCasimir", Missing["NotDeclared"]];
    If[MissingQ[casimir], algebraFail["QuadraticCasimirRequired", <|"Space" -> left["Space"]|>]];
    remaining = Delete[factors, List /@ Sort[{first, second}]];
    Throw[Join[remaining, {casimir,
      algebraIdentityTensor[left["Space"], left["Left"], right["Right"]]}], colorStepTag],
    {first, positions}, {second, positions}];
  factors
], colorStepTag];

(* Exact contraction of two totally antisymmetric adjoint structure constants.
   If they share two unambiguous color wires, permute both tensors to the same
   shared-index order and use f^(a b c) f^(a b d) = C_A delta^(c d).  The
   adjoint Casimir is taken from the declared Lie-color space, so this rule does
   not depend on an SU(N) name, graph identity or process-specific tensor ID. *)
colorStructureConstantPairStep[factors_List] := Catch[Module[
  {positions, left, right, leftIndices, rightIndices, leftKeys, rightKeys,
   sharedKeys, leftShared, rightShared, leftRemaining, rightRemaining,
   leftOrder, rightOrder, sign, casimir, scalar, remaining},
  positions = Select[
    Range[Length[factors]],
    MatchQ[ObjectPart[factors, #], (_?(RecordQ["Tensor"]))] &&
      algebraTensorRole[ObjectPart[factors, #]] === "StructureConstant" &
  ];
  Do[
    If[first >= second, Continue[]];
    left = ObjectPart[factors, first];
    right = ObjectPart[factors, second];
    If[! SameQ[algebraTensorSpace[left], algebraTensorSpace[right]], Continue[]];
    leftIndices = ObjectPart[left, 2];
    rightIndices = ObjectPart[right, 2];
    If[Length[leftIndices] =!= 3 || Length[rightIndices] =!= 3, Continue[]];
    leftKeys = algebraIndexKey /@ leftIndices;
    rightKeys = algebraIndexKey /@ rightIndices;
    sharedKeys = Select[leftKeys, MemberQ[rightKeys, #] &];
    If[!MemberQ[{2,3},Length[sharedKeys]] || ! DuplicateFreeQ[sharedKeys], Continue[]];
    leftShared = Map[
      Function[key,
        SelectFirst[leftIndices, SameQ[algebraIndexKey[#], key] &]
      ],
      sharedKeys
    ];
    rightShared = Map[
      Function[key,
        SelectFirst[rightIndices, SameQ[algebraIndexKey[#], key] &]
      ],
      sharedKeys
    ];
    If[
      ! And @@ MapThread[algebraIndexPairQ, {leftShared, rightShared}],
      Continue[]
    ];
    If[
      ! AllTrue[
        sharedKeys,
        Function[key,
          Count[algebraIndexKey /@ algebraIndices[factors], key] === 2
        ]
      ],
      Continue[]
    ];
    (* Contract two wires first; a third shared wire closes the resulting
       identity tensor and is reduced by colorIdentityStep. *)
    sharedKeys=Take[sharedKeys,2];
    leftRemaining = SelectFirst[
      leftIndices,
      ! MemberQ[sharedKeys, algebraIndexKey[#]] &,
      Missing["NotFound"]
    ];
    rightRemaining = SelectFirst[
      rightIndices,
      ! MemberQ[sharedKeys, algebraIndexKey[#]] &,
      Missing["NotFound"]
    ];
    If[MissingQ[leftRemaining] || MissingQ[rightRemaining], Continue[]];
    leftOrder = FirstPosition[leftKeys, #, Missing["NotFound"]] & /@
      Join[sharedKeys, {algebraIndexKey[leftRemaining]}];
    rightOrder = FirstPosition[rightKeys, #, Missing["NotFound"]] & /@
      Join[sharedKeys, {algebraIndexKey[rightRemaining]}];
    If[AnyTrue[Join[leftOrder, rightOrder], MissingQ], Continue[]];
    sign = Signature[FirstArgument /@ leftOrder] Signature[FirstArgument /@ rightOrder];
    casimir = Lookup[
      algebraSpaceData[algebraTensorSpace[left]],
      "QuadraticCasimir",
      Missing["NotDeclared"]
    ];
    If[MissingQ[casimir],
      algebraFail[
        "QuadraticCasimirRequired",
        <|"Space" -> algebraTensorSpace[left]|>
      ]
    ];
    scalar = sign casimir;
    remaining = Delete[factors, List /@ Sort[{first, second}]];
    Throw[
      Join[
        remaining,
        {
          scalar,
          algebraIdentityTensor[
            algebraTensorSpace[left],
            leftRemaining,
            rightRemaining
          ]
        }
      ],
      colorStepTag
    ],
    {first, positions}, {second, positions}
  ];
  factors
], colorStepTag];

(* For the explicitly declared [T^a,T^b] = kappa f^(a b c) T^c,
   antisymmetry and f^(a b c) f^(a b d) = C_A delta^(c d) give
   f^(a b c) T^a T^b = kappa C_A T^c/2. Matrix adjacency is proved
   by a right-to-left wire, never by cyclically permuting an open chain.
   All consumed wires must occur exactly twice in the complete monomial. *)
colorStructureGeneratorStep[factors_List] := Catch[Module[
  {structures, generators, tensor, keys, left, right, a, b, c, order,
   coefficient, casimir, consumed, remaining, scalar},
  structures = Select[Range[Length[factors]],
    algebraTensorRole[ObjectPart[factors, #]] === "StructureConstant" &];
  generators = Select[Range[Length[factors]],
    algebraTensorRole[ObjectPart[factors, #]] === "LieGenerator" &];
  Do[
    If[first === second, Continue[]];
    tensor = ObjectPart[factors, f]; keys = algebraIndexKey /@ ObjectPart[tensor, 2];
    left = colorGeneratorData[ObjectPart[factors, first]];
    right = colorGeneratorData[ObjectPart[factors, second]];
    If[left["Space"] =!= right["Space"] ||
        left["AdjointSpace"] =!= right["AdjointSpace"] ||
        left["AdjointSpace"] =!= algebraTensorSpace[tensor] ||
        ! algebraSameIndexQ[left["Right"], right["Left"]], Continue[]];
    a = FirstPosition[keys, algebraIndexKey[left["Adjoint"]], None];
    b = FirstPosition[keys, algebraIndexKey[right["Adjoint"]], None];
    If[a === None || b === None || a === b, Continue[]];
    a = FirstArgument[a]; b = FirstArgument[b]; c = FirstArgument[Complement[Range[3], {a, b}]];
    consumed = {left["Adjoint"], right["Adjoint"], left["Right"]};
    If[! AllTrue[consumed, algebraIndexCount[factors, #] === 2 &] ||
        ! algebraIndexPairQ[ObjectPart[tensor, 2, a], left["Adjoint"]] ||
        ! algebraIndexPairQ[ObjectPart[tensor, 2, b], right["Adjoint"]] ||
        ! algebraIndexPairQ[left["Right"], right["Left"]],
      algebraFail["InvalidStructureGeneratorContraction", <|"Factors" -> ObjectPart[factors, {f, first, second}]|>]];
    coefficient = Lookup[algebraSpaceData[left["Space"]],
      "GeneratorCommutatorCoefficient", Missing["NotDeclared"]];
    casimir = Lookup[algebraSpaceData[left["AdjointSpace"]],
      "QuadraticCasimir", Missing["NotDeclared"]];
    If[MissingQ[coefficient] || MissingQ[casimir],
      algebraFail["LieCommutatorAndAdjointCasimirRequired", <|"Space" -> left["Space"]|>]];
    order = Signature[{a, b, c}];
    scalar = canonicalizeIRProduct[{(order/2),
      coefficient,
      casimir}];
    remaining = Delete[factors, List /@ Sort[{f, first, second}]];
    Throw[Join[remaining, {scalar,
      colorGeneratorTensor[left["Space"], left["AdjointSpace"], ObjectPart[tensor, 2, c],
        left["Left"], right["Right"]]}], colorStepTag],
    {f, structures}, {first, generators}, {second, generators}];
  factors
], colorStepTag];

(* The double commutator gives sum_a T^a T^b T^a =
   (C_R + kappa^2 C_A/2) T^b. This is an ordered, open-matrix identity;
   it requires both adjacency wires and the repeated adjoint wire.
   Candidates come from these wires: the middle generator starts where the
   left one ends, the right one repeats its adjoint index. Each generator's
   data is read once; positions keep their order in every candidate list. *)
colorGeneratorSandwichStep[factors_List] := Catch[Module[
  {positions, data, wire, byLeft, byAdjoint, left, middle, right, consumed,
   coefficient, casimir, adjointCasimir, scalar},
  positions = Select[Range[Length[factors]],
    algebraTensorRole[ObjectPart[factors, #]] === "LieGenerator" &];
  data = AssociationMap[colorGeneratorData[ObjectPart[factors, #]] &, positions];
  wire[index_?(RecordQ["Index"])] := algebraIndexKey[index];
  wire[_] := Missing["NotIndex"];
  byLeft = GroupBy[positions, wire[data[#]["Left"]] &];
  byAdjoint = GroupBy[positions, wire[data[#]["Adjoint"]] &];
  Do[
    If[! DuplicateFreeQ[{first, second, third}], Continue[]];
    left = data[first]; middle = data[second]; right = data[third];
    If[Length[DeleteDuplicates[Lookup[{left, middle, right}, "Space"]]] =!= 1 ||
        Length[DeleteDuplicates[Lookup[{left, middle, right}, "AdjointSpace"]]] =!= 1 ||
        ! algebraSameIndexQ[left["Adjoint"], right["Adjoint"]] ||
        ! algebraSameIndexQ[left["Right"], middle["Left"]] ||
        ! algebraSameIndexQ[middle["Right"], right["Left"]], Continue[]];
    consumed = {left["Adjoint"], left["Right"], middle["Right"]};
    If[! AllTrue[consumed, algebraIndexCount[factors, #] === 2 &] ||
        ! algebraIndexPairQ[left["Adjoint"], right["Adjoint"]] ||
        ! algebraIndexPairQ[left["Right"], middle["Left"]] ||
        ! algebraIndexPairQ[middle["Right"], right["Left"]],
      algebraFail["InvalidLieGeneratorSandwich", <|"Generators" -> ObjectPart[factors, {first, second, third}]|>]];
    coefficient = Lookup[algebraSpaceData[left["Space"]],
      "GeneratorCommutatorCoefficient", Missing["NotDeclared"]];
    casimir = Lookup[algebraSpaceData[left["Space"]], "QuadraticCasimir", Missing["NotDeclared"]];
    adjointCasimir = Lookup[algebraSpaceData[left["AdjointSpace"]], "QuadraticCasimir", Missing["NotDeclared"]];
    If[AnyTrue[{coefficient, casimir, adjointCasimir}, MissingQ],
      algebraFail["LieCommutatorAndCasimirsRequired", <|"Space" -> left["Space"]|>]];
    {coefficient, casimir, adjointCasimir} =
      Replace[{coefficient, casimir, adjointCasimir}, (x_?ordinaryCoefficientQ) :> x, {1}];
    scalar = (casimir + coefficient^2 adjointCasimir/2);
    Throw[Join[Delete[factors, List /@ Sort[{first, second, third}]],
      {scalar, colorGeneratorTensor[left["Space"], left["AdjointSpace"],
        middle["Adjoint"], left["Left"], right["Right"]]}], colorStepTag],
    {first, positions},
    {second, If[MissingQ[wire[data[first]["Right"]]], {}, Lookup[byLeft, Key[wire[data[first]["Right"]]], {}]]},
    {third, If[MissingQ[wire[data[first]["Adjoint"]]], {}, Lookup[byAdjoint, Key[wire[data[first]["Adjoint"]]], {}]]}];
  factors
], colorStepTag];

(* Tr_R(T^a T^b) = T_R delta^(a b), with T_R explicitly declared.
   Both representation wires must close; one adjacency alone is not a trace. *)
colorGeneratorTraceStep[factors_List] := Catch[Module[
  {positions, left, right, normalization},
  positions = Select[Range[Length[factors]],
    algebraTensorRole[ObjectPart[factors, #]] === "LieGenerator" &];
  Do[
    If[first >= second, Continue[]];
    left = colorGeneratorData[ObjectPart[factors, first]];
    right = colorGeneratorData[ObjectPart[factors, second]];
    If[left["Space"] =!= right["Space"] ||
        left["AdjointSpace"] =!= right["AdjointSpace"] ||
        ! algebraSameIndexQ[left["Right"], right["Left"]] ||
        ! algebraSameIndexQ[right["Right"], left["Left"]], Continue[]];
    If[! AllTrue[{left["Right"], left["Left"]}, algebraIndexCount[factors, #] === 2 &] ||
        ! algebraIndexPairQ[left["Right"], right["Left"]] ||
        ! algebraIndexPairQ[right["Right"], left["Left"]],
      algebraFail["InvalidLieGeneratorTrace", <|"Generators" -> ObjectPart[factors, {first, second}]|>]];
    normalization = Lookup[algebraSpaceData[left["Space"]],
      "GeneratorTraceNormalization", Missing["NotDeclared"]];
    If[MissingQ[normalization], algebraFail["LieGeneratorTraceNormalizationRequired",
      <|"Space" -> left["Space"]|>]];
    Throw[Join[Delete[factors, List /@ {first, second}],
      {normalization,
       algebraIdentityTensor[left["AdjointSpace"], left["Adjoint"], right["Adjoint"]]}], colorStepTag],
    {first, positions}, {second, positions}];
  factors
], colorStepTag];

colorAlgebraRelevantQ[expression_] :=
  AnyTrue[
    algebraIndices[expression],
    algebraSpaceKind[ObjectPart[#, 2]] === "LieColor" &
  ] ||
  ! FreeQ[
    expression,
    tensor_?(RecordQ["Tensor"]) /; MemberQ[
      {"IdentityTensor", "LieGenerator", "LieGeneratorChain", "StructureConstant"},
      algebraTensorRole[tensor]
    ]
  ];

colorReduceMonomial[factors_List] := Module[{current, next, repeated, generator},
  current = flattenIRProductFactors[factors];
  While[True,
    repeated = Select[current, algebraTensorRole[#] === "StructureConstant" &&
      ! DuplicateFreeQ[algebraIndexKey /@ ObjectPart[#, 2]] &];
    If[repeated =!= {}, current = {(0)}; Break[]];
    repeated = Select[current, Function[t,
      If[algebraTensorRole[t] =!= "LieGenerator", False,
        generator = colorGeneratorData[t];
        algebraIndexPairQ[generator["Left"], generator["Right"]] &&
          TrueQ[Lookup[algebraSpaceData[generator["Space"]], "GeneratorsTraceless", False]]]
    ]];
    If[repeated =!= {}, current = {(0)}; Break[]];
    next = colorIdentityStep[current];
    If[SameQ[next, current], next = colorStructureConstantPairStep[current]];
    If[SameQ[next, current], next = colorStructureGeneratorStep[current]];
    If[SameQ[next, current], next = colorGeneratorPairStep[current]];
    If[SameQ[next, current], next = colorGeneratorSandwichStep[current]];
    If[SameQ[next, current], next = colorGeneratorTraceStep[current]];
    If[SameQ[next, current], Break[]];
    current = next
  ];
  canonicalizeIRProduct[current]
];

(* Factors that share no index wire reduce independently: only the sums of
   one connected component are distributed, then the components multiply. *)
colorReduceExpression[Inactive[Apply][Times, factors_List]] := Module[{flat},
  flat = flattenIRProductFactors[factors];
  canonicalizeIRProduct[Map[Function[positions, With[{block = ObjectPart[flat, positions]},
    If[AnyTrue[block, colorAlgebraRelevantQ],
      canonicalizeIRSum[colorReduceMonomial /@ algebraProductTermsSelective[block, colorAlgebraRelevantQ]],
      canonicalizeIRProduct[block]]]], algebraProductIndexComponents[flat]]]
];
colorReduceExpression[Inactive[Total][terms_List]] := canonicalizeIRSum[colorReduceExpression /@ terms];
colorReduceExpression[t_?(RecordQ["Tensor"])] := Which[
  ! colorTensorQ[t], algebraMapChildren[colorReduceExpression, t],
  algebraTensorRole[t] === "LieGeneratorChain",
    colorReduceExpression[colorExpandGeneratorChain[t]],
  True, colorReduceMonomial[{t}]
];
colorReduceExpression[e_] := algebraMapChildren[colorReduceExpression, e];

colorReducePrepared[expression_] :=
  canonicalizeIR[colorReduceExpression[colorPrepareExpression[expression]]];

