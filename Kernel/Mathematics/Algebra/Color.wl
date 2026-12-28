(* Lie-algebra contractions use declared roles, slots and representation
   invariants. No tensor ID, model name or graph identity participates. *)

ClearAll[
  colorChargeMatrix, colorCompletenessTerms, colorTraceCanonical, colorTraceValue, colorTraceExpansion, colorClosedGraph,
  colorTensorQ, colorGeneratorData, colorGeneratorDataValue, colorGeneratorTensor,
  colorExpandGeneratorChain, colorValidateTensor, colorReducePrepared,
  colorPrepareExpression, colorIdentityStep,
  colorGeneratorPairStep, colorStructureConstantPairStep,
  colorStructureGeneratorStep, colorGeneratorSandwichStep,
  colorGeneratorTraceStep, colorAlgebraRelevantQ, colorAlgebraRelevantQValue,
  colorReduceMonomial, colorProductComponents, colorReduceExpression
];

$colorTraceValues = <||>;

colorTensorQ[t_?(RecordQ["Tensor"])] := Module[{role = algebraTensorRole[t], space},
  If[! MemberQ[{"IdentityTensor", "LieGenerator", "LieGeneratorChain",
      "StructureConstant"}, role], Return[False]];
  space = algebraTensorSpace[t];
  If[role =!= "IdentityTensor" && algebraSpaceKind[space] =!= "LieColor",
    algebraFail["LieAlgebraSpaceRequired", <|"Tensor" -> t|>]];
  algebraSpaceKind[space] === "LieColor"
];
colorTensorQ[_] := False;

colorGeneratorData[t_?(RecordQ["Tensor"])] := colorGeneratorDataValue[t];
colorGeneratorDataValue[t_?(RecordQ["Tensor"])] := Module[{data, indices, slots, adjointSlot, space, adjointSpace},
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

(* The matrix element between the conjugate index c and the state index s of
   an ordered product of color charges on one cut line, the leftmost charge
   acting last: <c|T^a1 ... T^an|s>. A state in the adjoint has
   <b|T^a|s> = I f^(s b a). The state index of a fundamental particle has the
   variance of an antiparticle operator; for it <c|T^a|s> = t^a_cs, and for an
   antiparticle <c|T^a|s> = -t^a_sc. The matrix order follows the conjugate
   amplitude into the amplitude; an antiparticle reverses it. *)
colorChargeMatrix[s_?(RecordQ["Index"]), c_?(RecordQ["Index"]), charges_List] := Module[
  {space = ObjectPart[s, 2], adjointSpace = ObjectPart[First[charges], 2], count = Length[charges], owner, up, down, step},
  owner = <|"LocalScope" -> executionSymbol["ColorCharge", {}]|>;
  up = Table[<|"IndexLabel" -> k, "IndexSpace" -> space, "Variance" -> "Up", "Scope" -> owner|>, {k, count - 1}];
  down = up /. "Up" -> "Down";
  Which[
    space === adjointSpace,
      step[k_] := With[{left = If[k === 1, c, down[[k - 1]]], right = If[k === count, s, up[[k]]]},
        Inactive[Apply][Times, {I, <|"Tensor" -> "ColorStructureConstant",
          "Indices" -> {right, left, charges[[k]]}, "Arguments" -> {}, "Properties" -> <|
            "AlgebraRole" -> "StructureConstant", "AlgebraSpace" -> space, "AlternatingSlots" -> {1, 2, 3}|>|>}]],
    ObjectPart[s, 3] === "Down",
      step[k_] := colorGeneratorTensor[space, adjointSpace, charges[[k]],
        If[k === 1, c, up[[k - 1]]], If[k === count, s, down[[k]]]],
    True,
      step[k_] := Inactive[Apply][Times, {-1, colorGeneratorTensor[space, adjointSpace, charges[[k]],
        If[k === count, s, up[[k]]], If[k === 1, c, down[[k - 1]]]]}]];
  Inactive[Apply][Times, Table[step[k], {k, count}]]
];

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

(* Contract the identity tensors in position order in one pass. A contraction
   only moves a wire occurrence onto the factor that carried the other one, so
   an identity whose wires occur nowhere else stays uncontractible, and the
   pass need not return to earlier positions after each contraction. *)
colorIdentityStep[factors_List] := Module[{current = factors, position = 1, factor, space, next},
  While[position <= Length[current],
    factor = ObjectPart[current, position];
    If[colorTensorQ[factor] && algebraTensorRole[factor] === "IdentityTensor",
      space = algebraTensorSpace[factor];
      next = algebraContractTwoIndexTensor[current, position, space,
        Lookup[algebraSpaceData[space], "Dimension", Missing["NotDeclared"]]];
      If[! SameQ[next, current], current = next; Continue[]]];
    position++];
  current
];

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

(* A closed color graph the local rules leave is a sum of Kronecker deltas.
   Where the generators of a representation span its traceless matrices,
     T^a_ij T^a_kl = T_R delta_il delta_jk - (T_R/d_R) delta_ij delta_kl,
   with T_R/d_R = T_R d_R - C_R, so no inverse dimension enters; and with
   [T^a, T^b] = kappa f^(a b c) T^c,
     f^(a b c) = (Tr[T^a T^b T^c] - Tr[T^b T^a T^c])/(kappa T_R).
   Each step removes one adjoint wire; the terms are returned, or None when
   neither identity is declared for what remains. *)
colorCompletenessTerms[factors_List] := Module[
  {roles = If[RecordQ["Tensor"][#], algebraTensorRole[#], None] & /@ factors, structure, tensor, adjoint, data, space,
   kappa, normalization, owner, i, j, k, trace, rest, positions, generators, pair, left, right},
  structure = SelectFirst[Flatten[Position[roles, "StructureConstant"]],
    KeyExistsQ[algebraSpaceData[algebraTensorSpace[factors[[#]]]], "TraceRepresentation"] &, None];
  If[structure =!= None,
    tensor = factors[[structure]];
    adjoint = algebraTensorSpace[tensor];
    space = algebraSpaceData[adjoint]["TraceRepresentation"];
    data = algebraSpaceData[space];
    kappa = data["GeneratorCommutatorCoefficient"];
    normalization = data["GeneratorTraceNormalization"];
    owner = <|"LocalScope" -> executionSymbol["ColorTrace", {}]|>;
    {i, j, k} = Table[<|"IndexLabel" -> n, "IndexSpace" -> space, "Variance" -> "Up", "Scope" -> owner|>, {n, 3}];
    trace[{a_, b_, c_}] := {colorGeneratorTensor[space, adjoint, a, i, j],
      colorGeneratorTensor[space, adjoint, b, j, k], colorGeneratorTensor[space, adjoint, c, k, i]};
    rest = Delete[factors, structure];
    With[{indices = ObjectPart[tensor, 2]},
      Return[{Join[rest, {1/(kappa normalization)}, trace[indices]],
        Join[rest, {-1/(kappa normalization)}, trace[indices[[{2, 1, 3}]]]]}, Module]]];
  positions = Flatten[Position[roles, "LieGenerator"]];
  generators = colorGeneratorData[factors[[#]]] & /@ positions;
  pair = SelectFirst[Subsets[Range[Length[positions]], {2}], Function[p,
    algebraSameIndexQ[generators[[p[[1]], "Adjoint"]], generators[[p[[2]], "Adjoint"]]] &&
    generators[[p[[1]], "Space"]] === generators[[p[[2]], "Space"]] &&
    TrueQ[Lookup[algebraSpaceData[generators[[p[[1]], "Space"]]], "GeneratorsComplete", False]]], None];
  If[pair === None, Return[None]];
  {left, right} = generators[[pair]];
  space = left["Space"];
  data = algebraSpaceData[space];
  normalization = data["GeneratorTraceNormalization"];
  rest = Delete[factors, List /@ positions[[pair]]];
  {Join[rest, {normalization, algebraIdentityTensor[space, left["Left"], right["Right"]],
      algebraIdentityTensor[space, left["Right"], right["Left"]]}],
   Join[rest, {data["QuadraticCasimir"] - normalization data["Dimension"], algebraIdentityTensor[space, left["Left"], left["Right"]],
      algebraIdentityTensor[space, right["Left"], right["Right"]]}]}
];

(* A closed graph of generators and structure constants in one representation
   is a sum of products of traces, cyclic words of adjoint labels each occurring
   twice. The same identities act on the words:
     Tr[a B a C] = T_R Tr[B] Tr[C] - rho Tr[B C],
     Tr[a B] Tr[a D] = T_R Tr[B D] - rho Tr[B] Tr[D],   rho = T_R/d_R,
   with Tr[] = d_R and Tr[a] = 0. The value of a product of words depends on
   their labels only through its canonical form and is computed once. *)
colorTraceCanonical[words_List] := Module[{rotate, sorted, labels},
  rotate[{}] := {};
  rotate[word_List] := First@Sort[Table[RotateLeft[word, k], {k, 0, Length[word] - 1}]];
  sorted = SortBy[rotate /@ words, {Length, Identity}];
  labels = AssociationThread[#, Range[Length[#]]] &[DeleteDuplicates[Flatten[sorted]]];
  SortBy[rotate /@ (sorted /. labels), {Length, Identity}]
];

colorTraceValue[words_List, parameters_List] := With[{key = {colorTraceCanonical[words], parameters}},
  Lookup[$colorTraceValues, Key[key], $colorTraceValues[key] = colorTraceExpansion[First[key], parameters]]];

colorTraceExpansion[words_List, {dimension_, normalization_, rho_}] := Module[
  {empty = Count[words, {}], rest = DeleteCases[words, {}], word, others, letter, position, other, b, c, d},
  If[rest === {}, Return[dimension^empty]];
  If[MemberQ[rest, {_}], Return[0]];
  word = First[rest]; others = Rest[rest]; letter = First[word];
  position = FirstPosition[Rest[word], letter, None];
  dimension^empty Expand@If[position =!= None,
    b = Take[word, {2, First[position]}]; c = Drop[word, First[position] + 1];
    normalization colorTraceValue[Join[{b, c}, others], {dimension, normalization, rho}] -
      rho colorTraceValue[Join[{Join[b, c]}, others], {dimension, normalization, rho}],
    other = SelectFirst[Range[Length[others]], MemberQ[others[[#]], letter] &];
    d = With[{v = others[[other]]}, Rest[RotateLeft[v, First[FirstPosition[v, letter]] - 1]]];
    b = Rest[word];
    normalization colorTraceValue[Join[{Join[b, d]}, Delete[others, other]], {dimension, normalization, rho}] -
      rho colorTraceValue[Join[{b, d}, Delete[others, other]], {dimension, normalization, rho}]]
];

(* The value of the closed graph in the factors, with its other factors, or
   None when the color tensors are not such a graph. *)
colorClosedGraph[factors_List] := Module[
  {roles = If[RecordQ["Tensor"][#], algebraTensorRole[#], None] & /@ factors, generators, structures, identities, data,
   space, adjoint, spaceData, keys, labels, next, seen = <||>, words = {}, start, word, current, rho, kappa, normalization, traces},
  generators = Flatten[Position[roles, "LieGenerator"]];
  structures = Flatten[Position[roles, "StructureConstant"]];
  identities = Select[Flatten[Position[roles, "IdentityTensor"]], colorTensorQ[factors[[#]]] &];
  If[generators === {} && structures === {} || identities =!= {}, Return[None]];
  data = colorGeneratorData[factors[[#]]] & /@ generators;
  adjoint = If[structures =!= {}, algebraTensorSpace[factors[[First[structures]]]], First[data]["AdjointSpace"]];
  space = If[data =!= {}, First[data]["Space"], Lookup[algebraSpaceData[adjoint], "TraceRepresentation", None]];
  If[space === None || !TrueQ[Lookup[algebraSpaceData[space], "GeneratorsComplete", False]] ||
      !AllTrue[data, #["Space"] === space && #["AdjointSpace"] === adjoint &] ||
      !AllTrue[structures, algebraTensorSpace[factors[[#]]] === adjoint &], Return[None]];
  keys = Join[algebraIndexKey[#["Adjoint"]] & /@ data, Flatten[algebraIndexKey /@ ObjectPart[factors[[#]], 2] & /@ structures, 1]];
  If[!AllTrue[Tally[keys], #[[2]] === 2 &], Return[None]];
  labels = AssociationThread[DeleteDuplicates[keys], Range[Length[DeleteDuplicates[keys]]]];
  next = Association[MapIndexed[algebraIndexKey[#1["Left"]] -> First[#2] &, data]];
  If[Length[next] =!= Length[data] || Sort[Keys[next]] =!= Sort[algebraIndexKey[#["Right"]] & /@ data], Return[None]];
  Do[If[!KeyExistsQ[seen, k],
      word = {}; current = k;
      While[!KeyExistsQ[seen, current], seen[current] = True; AppendTo[word, labels[algebraIndexKey[data[[current, "Adjoint"]]]]];
        current = next[algebraIndexKey[data[[current, "Right"]]]]];
      AppendTo[words, word]], {k, Length[data]}];
  spaceData = algebraSpaceData[space];
  normalization = spaceData["GeneratorTraceNormalization"];
  kappa = spaceData["GeneratorCommutatorCoefficient"];
  rho = normalization spaceData["Dimension"] - spaceData["QuadraticCasimir"];
  traces = Tuples[Map[Function[position, With[{l = Lookup[labels, algebraIndexKey /@ ObjectPart[factors[[position]], 2]]},
    {{1, l}, {-1, l[[{2, 1, 3}]]}}]], structures]];
  Append[Delete[factors, List /@ Join[generators, structures]],
    Expand[Total[Function[choice, (Times @@ choice[[All, 1]]) colorTraceValue[Join[words, choice[[All, 2]]],
      {spaceData["Dimension"], normalization, rho}]] /@ traces]]/(kappa normalization)^Length[structures]]
];

colorAlgebraRelevantQ[expression_] := colorAlgebraRelevantQValue[expression];
colorAlgebraRelevantQValue[expression_] := Module[{colorSpaces},
  colorSpaces = Keys[Select[$algebraSpaceDeclarations, Lookup[#, "AlgebraKind", None] === "LieColor" &]];
  If[FreeQ[expression, Alternatives @@ Join[colorSpaces, {"IdentityTensor", "LieGenerator", "LieGeneratorChain", "StructureConstant"}]],
    Return[False]];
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
    If[SameQ[next, current],
      next = colorClosedGraph[current];
      If[next =!= None, current = next; Break[]];
      next = colorCompletenessTerms[current];
      If[next === None, Break[]];
      Return[canonicalizeIRSum[colorReduceMonomial /@ next], Module]];
    current = next
  ];
  canonicalizeIRProduct[current]
];

(* Color steps act on color wires only. Colorless factors stay outside the
   color blocks, and color factors that share no color wire reduce
   independently: only the sums of one block are distributed. *)
colorProductComponents[factors_List] := Module[{incidences, edges},
  incidences = Flatten[MapIndexed[Function[{factor, position},
    ({#, FirstArgument[position]} &) /@ DeleteDuplicates[algebraIndexKey /@
      Select[algebraIndices[factor], algebraSpaceKind[ObjectPart[#, 2]] === "LieColor" &]]], factors], 1];
  edges = Flatten[Map[Function[wire, With[{positions = DeleteDuplicates[Last /@ wire]},
    (UndirectedEdge[FirstArgument[positions], #] &) /@ Rest[positions]]], GatherBy[incidences, FirstArgument]], 1];
  SortBy[Sort /@ ConnectedComponents[Graph[Range[Length[factors]], edges]], FirstArgument]
];
colorReduceExpression[e_] /; ! colorAlgebraRelevantQ[e] := e;
colorReduceExpression[Inactive[Apply][Times, factors_List]] := Module[{flat, relevant, colored},
  flat = flattenIRProductFactors[factors];
  relevant = colorAlgebraRelevantQ /@ flat;
  colored = Pick[flat, relevant, True];
  canonicalizeIRProduct[Join[Pick[flat, relevant, False],
    Map[Function[positions, With[{block = ObjectPart[colored, positions]},
      canonicalizeIRSum[colorReduceMonomial /@ algebraProductTermsSelective[block, colorAlgebraRelevantQ]]]],
      colorProductComponents[colored]]]]
];
colorReduceExpression[Inactive[Total][terms_List]] := canonicalizeIRSum[colorReduceExpression /@ terms];
colorReduceExpression[t_?(RecordQ["Tensor"])] := Which[
  ! colorTensorQ[t], algebraMapChildren[colorReduceExpression, t],
  algebraTensorRole[t] === "LieGeneratorChain",
    colorReduceExpression[colorExpandGeneratorChain[t]],
  True, colorReduceMonomial[{t}]
];
colorReduceExpression[e_] := algebraMapChildren[colorReduceExpression, e];

(* Each generator's immutable slots and wires are consumed many times by
   the local contractions. Resolve them once within this reduction only. *)
colorReducePrepared[expression_] := Block[{colorGeneratorData},
  colorGeneratorData[t_?(RecordQ["Tensor"])] := colorGeneratorData[t] = colorGeneratorDataValue[t];
  If[! colorAlgebraRelevantQ[expression], Return[canonicalizeIR[expression]]];
  With[{prepared = If[FreeQ[expression, "LieGeneratorChain"] || FreeQ[expression, t_?(RecordQ["Tensor"]) /; algebraTensorRole[t] === "LieGeneratorChain"],
      expression, colorPrepareExpression[expression]]},
    canonicalizeIR[colorReduceExpression[prepared]]]
];

