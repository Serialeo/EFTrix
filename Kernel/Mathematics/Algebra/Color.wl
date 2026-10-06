(* Lie-algebra contractions use declared roles, slots and representation
   invariants. No tensor ID, model name or graph identity participates. *)

ClearAll[
  ReduceColorAlgebraIR, colorTensorQ, colorGeneratorData, colorGeneratorTensor,
  colorExpandGeneratorChain, colorValidateTensor, colorValidateWires,
  colorPrepareExpression, colorIdentityStep,
  colorGeneratorPairStep, colorStructureConstantPairStep,
  colorStructureGeneratorStep, colorGeneratorSandwichStep,
  colorGeneratorTraceStep, colorAlgebraRelevantQ,
  colorReduceMonomial, colorReduceExpression
];

colorTensorQ[t_IRTensor] := Module[{role = algebraTensorRole[t], space},
  If[! MemberQ[{"IdentityTensor", "LieGenerator", "LieGeneratorChain",
      "StructureConstant"}, role], Return[False]];
  space = algebraTensorSpace[t];
  If[role =!= "IdentityTensor" && algebraSpaceKind[space] =!= "LieColor",
    algebraFail["LieAlgebraSpaceRequired", <|"Tensor" -> t|>]];
  algebraSpaceKind[space] === "LieColor"
];
colorTensorQ[_] := False;

colorGeneratorData[t_IRTensor] := Module[{data, indices, slots, adjointSlot, space, adjointSpace},
  data = t[[4]]; indices = t[[2]];
  slots = Lookup[data, "MatrixSlots", None];
  adjointSlot = Lookup[data, "GeneratorSlot", None];
  space = algebraTensorSpace[t];
  adjointSpace = Lookup[data, "AdjointSpace", None];
  If[! MatchQ[slots, {_Integer, _Integer}] || ! IntegerQ[adjointSlot] ||
      Sort[Join[slots, {adjointSlot}]] =!= {1, 2, 3} ||
      ! MatchQ[indices, {_IRIndex, _IRIndex, _IRIndex}] ||
      algebraSpaceKind[space] =!= "LieColor" ||
      algebraSpaceKind[adjointSpace] =!= "LieColor",
    algebraFail["InvalidLieGenerator", <|"Tensor" -> t|>]];
  If[! AllTrue[indices[[slots]], SameQ[#[[2]], space] &] ||
      ! SameQ[indices[[adjointSlot, 2]], adjointSpace],
    algebraFail["LieGeneratorIndexSpaceMismatch", <|"Tensor" -> t|>]];
  <|"Space" -> space, "AdjointSpace" -> adjointSpace,
    "Adjoint" -> indices[[adjointSlot]],
    "Left" -> indices[[slots[[1]]]], "Right" -> indices[[slots[[2]]]]|>
];

colorGeneratorTensor[space_, adjointSpace_, adjoint_, left_, right_] := IRTensor[
  "LieGenerator", {adjoint, left, right}, {},
  <|"AlgebraRole" -> "LieGenerator", "AlgebraSpace" -> space,
    "AdjointSpace" -> adjointSpace, "GeneratorSlot" -> 1, "MatrixSlots" -> {2, 3}|>
];

colorExpandGeneratorChain[t_IRTensor] := Module[
  {data, space, adjointSpace, slots, argument, generators, ends, innerUp, innerDown, owner, count},
  data = t[[4]]; space = algebraTensorSpace[t];
  adjointSpace = Lookup[data, "AdjointSpace", None];
  slots = Lookup[data, "MatrixSlots", None];
  argument = Lookup[data, "GeneratorIndicesArgument", None];
  If[! MatchQ[slots, {_Integer, _Integer}] || Sort[slots] =!= {1, 2} ||
      ! MatchQ[t[[2]], {_IRIndex, _IRIndex}] || ! IntegerQ[argument] ||
      ! TrueQ[1 <= argument <= Length[t[[3]]]] ||
      algebraSpaceKind[adjointSpace] =!= "LieColor",
    algebraFail["InvalidLieGeneratorChain", <|"Tensor" -> t|>]];
  generators = t[[3, argument]]; ends = t[[2, slots]];
  If[! ListQ[generators] || ! AllTrue[generators, MatchQ[#, _IRIndex] &&
      SameQ[#[[2]], adjointSpace] &] ||
      ! AllTrue[ends, SameQ[#[[2]], space] &],
    algebraFail["LieGeneratorChainIndexSpaceMismatch", <|"Tensor" -> t|>]];
  count = Length[generators];
  If[count === 0, Return[algebraIdentityTensor[space, ends[[1]], ends[[2]]]]];
  owner = IRLocalIndexOwner[executionSymbol["LieChain",{}]];
  innerUp = Table[IRIndex[position, space, "Up", owner], {position, count - 1}];
  innerDown = innerUp /. IRIndex[id_, s_, _, o_] :> IRIndex[id, s, "Down", o];
  IRProduct@Table[colorGeneratorTensor[space, adjointSpace, generators[[position]],
    If[position === 1, ends[[1]], innerUp[[position - 1]]],
    If[position === count, ends[[2]], innerDown[[position]]]], {position, count}]
];

colorValidateTensor[t_IRTensor] := Module[{space, slots},
  If[! colorTensorQ[t], Return[True]];
  space = algebraTensorSpace[t];
  Switch[algebraTensorRole[t],
    "LieGenerator", colorGeneratorData[t],
    "IdentityTensor",
      If[! MatchQ[t[[2]], {_IRIndex, _IRIndex}] ||
          ! AllTrue[t[[2]], SameQ[#[[2]], space] &],
        algebraFail["ColorIdentityIndexSpaceMismatch", <|"Tensor" -> t|>]],
    "StructureConstant",
      slots = Lookup[t[[4]], "AlternatingSlots", None];
      If[slots =!= {1, 2, 3} || ! MatchQ[t[[2]], {_IRIndex, _IRIndex, _IRIndex}] ||
          ! AllTrue[t[[2]], SameQ[#[[2]], space] &],
        algebraFail["InvalidStructureConstant", <|"Tensor" -> t|>]],
    _, Null
  ];
  True
];
colorValidateTensor[_] := True;

colorValidateWires[expression_] := Module[{groups},
  groups = GatherBy[Select[algebraIndices[expression],
    algebraSpaceKind[#[[2]]] === "LieColor" &], algebraIndexKey];
  If[AnyTrue[groups, Length[#] > 2 &],
    algebraFail["AmbiguousColorIndexMultiplicity",
      <|"Indices" -> Select[groups, Length[#] > 2 &]|>]];
  True
];

colorPrepareExpression[t_IRTensor] := If[
  algebraTensorRole[t] === "LieGeneratorChain",
  colorPrepareExpression[colorExpandGeneratorChain[t]],
  algebraMapChildren[colorPrepareExpression, t]
];
colorPrepareExpression[e_] := algebraMapChildren[colorPrepareExpression, e];

colorIdentityStep[factors_List] := Catch[Module[{space, next},
  Do[If[colorTensorQ[factors[[position]]] &&
      algebraTensorRole[factors[[position]]] === "IdentityTensor",
    space = algebraTensorSpace[factors[[position]]];
    next = algebraContractTwoIndexTensor[factors, position, space,
      Lookup[algebraSpaceData[space], "Dimension", Missing["NotDeclared"]]];
    If[! SameQ[next, factors], Throw[next, colorStepTag]]], {position, Length[factors]}];
  factors
], colorStepTag];

colorGeneratorPairStep[factors_List] := Catch[Module[
  {positions, left, right, casimir, remaining},
  positions = Select[Range[Length[factors]],
    algebraTensorRole[factors[[#]]] === "LieGenerator" &];
  Do[If[first === second, Continue[]];
    left = colorGeneratorData[factors[[first]]];
    right = colorGeneratorData[factors[[second]]];
    If[! SameQ[left["Space"], right["Space"]] ||
        ! SameQ[left["AdjointSpace"], right["AdjointSpace"]] ||
        ! algebraSameIndexQ[left["Adjoint"], right["Adjoint"]] ||
        ! algebraSameIndexQ[left["Right"], right["Left"]], Continue[]];
    If[algebraIndexCount[factors, left["Adjoint"]] =!= 2 ||
        algebraIndexCount[factors, left["Right"]] =!= 2,
      algebraFail["AmbiguousLieGeneratorContraction",
        <|"Generators" -> factors[[{first, second}]]|>]];
    If[! algebraIndexPairQ[left["Adjoint"], right["Adjoint"]] ||
        ! algebraIndexPairQ[left["Right"], right["Left"]],
      algebraFail["LieGeneratorVarianceMismatch",
        <|"Generators" -> factors[[{first, second}]]|>]];
    casimir = Lookup[algebraSpaceData[left["Space"]], "QuadraticCasimir", Missing["NotDeclared"]];
    If[MissingQ[casimir], algebraFail["QuadraticCasimirRequired", <|"Space" -> left["Space"]|>]];
    remaining = Delete[factors, List /@ Sort[{first, second}]];
    Throw[Join[remaining, {If[MatchQ[casimir, _IRScalar], casimir, IRScalar[casimir]],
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
    MatchQ[factors[[#]], _IRTensor] &&
      algebraTensorRole[factors[[#]]] === "StructureConstant" &
  ];
  Do[
    If[first >= second, Continue[]];
    left = factors[[first]];
    right = factors[[second]];
    If[! SameQ[algebraTensorSpace[left], algebraTensorSpace[right]], Continue[]];
    leftIndices = left[[2]];
    rightIndices = right[[2]];
    If[Length[leftIndices] =!= 3 || Length[rightIndices] =!= 3, Continue[]];
    leftKeys = algebraIndexKey /@ leftIndices;
    rightKeys = algebraIndexKey /@ rightIndices;
    sharedKeys = Select[leftKeys, MemberQ[rightKeys, #] &];
    If[Length[sharedKeys] =!= 2 || ! DuplicateFreeQ[sharedKeys], Continue[]];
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
    sign = Signature[First /@ leftOrder] Signature[First /@ rightOrder];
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
    scalar = If[
      MatchQ[casimir, IRScalar[_]],
      IRScalar[sign casimir[[1]]],
      IRScalar[sign casimir]
    ];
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
    algebraTensorRole[factors[[#]]] === "StructureConstant" &];
  generators = Select[Range[Length[factors]],
    algebraTensorRole[factors[[#]]] === "LieGenerator" &];
  Do[
    If[first === second, Continue[]];
    tensor = factors[[f]]; keys = algebraIndexKey /@ tensor[[2]];
    left = colorGeneratorData[factors[[first]]];
    right = colorGeneratorData[factors[[second]]];
    If[left["Space"] =!= right["Space"] ||
        left["AdjointSpace"] =!= right["AdjointSpace"] ||
        left["AdjointSpace"] =!= algebraTensorSpace[tensor] ||
        ! algebraSameIndexQ[left["Right"], right["Left"]], Continue[]];
    a = FirstPosition[keys, algebraIndexKey[left["Adjoint"]], None];
    b = FirstPosition[keys, algebraIndexKey[right["Adjoint"]], None];
    If[a === None || b === None || a === b, Continue[]];
    a = First[a]; b = First[b]; c = First[Complement[Range[3], {a, b}]];
    consumed = {left["Adjoint"], right["Adjoint"], left["Right"]};
    If[! AllTrue[consumed, algebraIndexCount[factors, #] === 2 &] ||
        ! algebraIndexPairQ[tensor[[2, a]], left["Adjoint"]] ||
        ! algebraIndexPairQ[tensor[[2, b]], right["Adjoint"]] ||
        ! algebraIndexPairQ[left["Right"], right["Left"]],
      algebraFail["InvalidStructureGeneratorContraction", <|"Factors" -> factors[[{f, first, second}]]|>]];
    coefficient = Lookup[algebraSpaceData[left["Space"]],
      "GeneratorCommutatorCoefficient", Missing["NotDeclared"]];
    casimir = Lookup[algebraSpaceData[left["AdjointSpace"]],
      "QuadraticCasimir", Missing["NotDeclared"]];
    If[MissingQ[coefficient] || MissingQ[casimir],
      algebraFail["LieCommutatorAndAdjointCasimirRequired", <|"Space" -> left["Space"]|>]];
    order = Signature[{a, b, c}];
    scalar = canonicalizeIRProduct[{IRScalar[order/2],
      If[MatchQ[coefficient, _IRScalar], coefficient, IRScalar[coefficient]],
      If[MatchQ[casimir, _IRScalar], casimir, IRScalar[casimir]]}];
    remaining = Delete[factors, List /@ Sort[{f, first, second}]];
    Throw[Join[remaining, {scalar,
      colorGeneratorTensor[left["Space"], left["AdjointSpace"], tensor[[2, c]],
        left["Left"], right["Right"]]}], colorStepTag],
    {f, structures}, {first, generators}, {second, generators}];
  factors
], colorStepTag];

(* The double commutator gives sum_a T^a T^b T^a =
   (C_R + kappa^2 C_A/2) T^b. This is an ordered, open-matrix identity;
   it requires both adjacency wires and the repeated adjoint wire. *)
colorGeneratorSandwichStep[factors_List] := Catch[Module[
  {positions, left, middle, right, consumed, coefficient, casimir, adjointCasimir, scalar},
  positions = Select[Range[Length[factors]],
    algebraTensorRole[factors[[#]]] === "LieGenerator" &];
  Do[
    If[! DuplicateFreeQ[{first, second, third}], Continue[]];
    left = colorGeneratorData[factors[[first]]];
    middle = colorGeneratorData[factors[[second]]];
    right = colorGeneratorData[factors[[third]]];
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
      algebraFail["InvalidLieGeneratorSandwich", <|"Generators" -> factors[[{first, second, third}]]|>]];
    coefficient = Lookup[algebraSpaceData[left["Space"]],
      "GeneratorCommutatorCoefficient", Missing["NotDeclared"]];
    casimir = Lookup[algebraSpaceData[left["Space"]], "QuadraticCasimir", Missing["NotDeclared"]];
    adjointCasimir = Lookup[algebraSpaceData[left["AdjointSpace"]], "QuadraticCasimir", Missing["NotDeclared"]];
    If[AnyTrue[{coefficient, casimir, adjointCasimir}, MissingQ],
      algebraFail["LieCommutatorAndCasimirsRequired", <|"Space" -> left["Space"]|>]];
    {coefficient, casimir, adjointCasimir} =
      Replace[{coefficient, casimir, adjointCasimir}, IRScalar[x_] :> x, {1}];
    scalar = IRScalar[casimir + coefficient^2 adjointCasimir/2];
    Throw[Join[Delete[factors, List /@ Sort[{first, second, third}]],
      {scalar, colorGeneratorTensor[left["Space"], left["AdjointSpace"],
        middle["Adjoint"], left["Left"], right["Right"]]}], colorStepTag],
    {first, positions}, {second, positions}, {third, positions}];
  factors
], colorStepTag];

(* Tr_R(T^a T^b) = T_R delta^(a b), with T_R explicitly declared.
   Both representation wires must close; one adjacency alone is not a trace. *)
colorGeneratorTraceStep[factors_List] := Catch[Module[
  {positions, left, right, normalization},
  positions = Select[Range[Length[factors]],
    algebraTensorRole[factors[[#]]] === "LieGenerator" &];
  Do[
    If[first >= second, Continue[]];
    left = colorGeneratorData[factors[[first]]];
    right = colorGeneratorData[factors[[second]]];
    If[left["Space"] =!= right["Space"] ||
        left["AdjointSpace"] =!= right["AdjointSpace"] ||
        ! algebraSameIndexQ[left["Right"], right["Left"]] ||
        ! algebraSameIndexQ[right["Right"], left["Left"]], Continue[]];
    If[! AllTrue[{left["Right"], left["Left"]}, algebraIndexCount[factors, #] === 2 &] ||
        ! algebraIndexPairQ[left["Right"], right["Left"]] ||
        ! algebraIndexPairQ[right["Right"], left["Left"]],
      algebraFail["InvalidLieGeneratorTrace", <|"Generators" -> factors[[{first, second}]]|>]];
    normalization = Lookup[algebraSpaceData[left["Space"]],
      "GeneratorTraceNormalization", Missing["NotDeclared"]];
    If[MissingQ[normalization], algebraFail["LieGeneratorTraceNormalizationRequired",
      <|"Space" -> left["Space"]|>]];
    Throw[Join[Delete[factors, List /@ {first, second}],
      {If[MatchQ[normalization, _IRScalar], normalization, IRScalar[normalization]],
       algebraIdentityTensor[left["AdjointSpace"], left["Adjoint"], right["Adjoint"]]}], colorStepTag],
    {first, positions}, {second, positions}];
  factors
], colorStepTag];

colorAlgebraRelevantQ[expression_] :=
  AnyTrue[
    algebraIndices[expression],
    algebraSpaceKind[#[[2]]] === "LieColor" &
  ] ||
  ! FreeQ[
    expression,
    tensor_IRTensor /; MemberQ[
      {"IdentityTensor", "LieGenerator", "LieGeneratorChain", "StructureConstant"},
      algebraTensorRole[tensor]
    ]
  ];

colorReduceMonomial[factors_List] := Module[{current, next, repeated, generator},
  current = flattenIRProductFactors[factors];
  While[True,
    colorValidateWires[current];
    Scan[colorValidateTensor, current];
    repeated = Select[current, algebraTensorRole[#] === "StructureConstant" &&
      ! DuplicateFreeQ[algebraIndexKey /@ #[[2]]] &];
    If[repeated =!= {}, current = {IRScalar[0]}; Break[]];
    repeated = Select[current, Function[t,
      If[algebraTensorRole[t] =!= "LieGenerator", False,
        generator = colorGeneratorData[t];
        algebraIndexPairQ[generator["Left"], generator["Right"]] &&
          TrueQ[Lookup[algebraSpaceData[generator["Space"]], "GeneratorsTraceless", False]]]
    ]];
    If[repeated =!= {}, current = {IRScalar[0]}; Break[]];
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

colorReduceExpression[IRProduct[factors_List]] := canonicalizeIRSum[
  colorReduceMonomial /@ algebraProductTermsSelective[
    flattenIRProductFactors[factors],
    colorAlgebraRelevantQ
  ]
];
colorReduceExpression[IRSum[terms_List]] := canonicalizeIRSum[colorReduceExpression /@ terms];
colorReduceExpression[t_IRTensor] := Which[
  ! colorTensorQ[t], algebraMapChildren[colorReduceExpression, t],
  algebraTensorRole[t] === "LieGeneratorChain",
    colorReduceExpression[colorExpandGeneratorChain[t]],
  True, colorReduceMonomial[{t}]
];
colorReduceExpression[e_] := algebraMapChildren[colorReduceExpression, e];

ReduceColorAlgebraIR[expression_] := Catch[
  algebraCheck[expression];
  canonicalizeIR[colorReduceExpression[
    colorPrepareExpression[algebraCheck[resolveAlgebraIRBindings[expression]]]]],
  algebraFailureTag
];
