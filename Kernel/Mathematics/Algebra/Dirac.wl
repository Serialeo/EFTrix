(* Clifford algebra without chirality operators. Tensor metadata specifies the
   Clifford space, vector argument/index and optional matrix endpoint slots.
   Matrix contractions follow directed index connectivity, never factor order
   in a commutative product. Traces use the anticommutator recursively.
   Open words are put into a PBW normal form by adjacent swaps: every recursion
   lowers word length or its inversion count. No persistent memoization. *)

ClearAll[
  cliffordSpaceData, cliffordGamma, cliffordSlash,
  cliffordPair, cliffordContainsQ, cliffordPolynomial, cliffordCollect,
  cliffordMultiply, cliffordScale, cliffordTensorPolynomial,
  cliffordNormalWord, cliffordNormalPolynomial, cliffordNormalBody, cliffordWordExpression,
  cliffordPolynomialExpression, cliffordTraceWord, cliffordTrace,
  cliffordTraceEvaluateWord, cliffordTraceScaledWord, cliffordTraceRepeatedPair,
  diracEarlyMetricStep, diracReduceProductComponents,
  diracPrepareExpression, diracPrepareTensor, diracMatrixEndpoints,
  diracValidateMatrixElement,
  diracMatrixElement, diracCloseMatrixStep, diracJoinMatrixStep, diracVectorGammaStep,
  diracClosedMatrixNetwork, diracReduceFORMProductComponents,
  diracReducePrepared, diracAlgebraRelevantQ, diracAlgebraRelevantQValue,
  diracReduceMonomial, diracReduceExpression
];

cliffordSpaceData[space_] := Module[{data},
  data = algebraSpaceData[space];
  If[Lookup[data, "AlgebraKind", None] =!= "Clifford" ||
      algebraSpaceKind[Lookup[data, "VectorSpace", None]] =!= "Bilinear" ||
      MissingQ[Lookup[data, "TraceIdentity", Missing["NotDeclared"]]],
    algebraFail["InvalidCliffordSpace", <|"Space" -> space|>]];
  data
];

cliffordGamma[space_, index_] := <|"Tensor" -> "CliffordGamma", "Indices" -> {index}, "Arguments" -> {}, "Properties" -> <|"AlgebraRole" -> "Gamma", "AlgebraSpace" -> space, "VectorIndexSlot" -> 1|>|>;
cliffordSlash[space_, vector_] := <|"Tensor" -> "CliffordSlash", "Indices" -> {}, "Arguments" -> {vector}, "Properties" -> <|"AlgebraRole" -> "Slash", "AlgebraSpace" -> space, "VectorArgument" -> 1|>|>;

cliffordPair[space_, left_?(RecordQ["Index"]), right_?(RecordQ["Index"])] :=
  algebraMetricTensor[cliffordSpaceData[space]["VectorSpace"], left, right];
cliffordPair[space_, left_?(RecordQ["Index"]), right_] :=
  algebraVectorTensor[cliffordSpaceData[space]["VectorSpace"], right, left];
cliffordPair[space_, left_, right_?(RecordQ["Index"])] := cliffordPair[space, right, left];
cliffordPair[space_, left_, right_] :=
  lorentzScalarProduct[cliffordSpaceData[space]["VectorSpace"], left, right];

cliffordContainsQ[t_?(RecordQ["Tensor"]), space_] := SameQ[algebraTensorSpace[t], space];
cliffordContainsQ[(KeyValuePattern[{"AlgebraSpace" -> space_, "OrderedFactors" -> _List}]?(RecordQ["NCProduct"])), space_] := True;
cliffordContainsQ[(KeyValuePattern[{"MatrixSpace" -> space_, "Indices" -> _List, "Matrix" -> _}]?(RecordQ["MatrixElement"])), space_] := True;
cliffordContainsQ[(_?(RecordQ["Trace"])) | (_?(RecordQ["Scalar"])) | (_?(RecordQ["ScalarProduct"])) | (_?(RecordQ["AlgebraSpace"])) |
  (_?(RecordQ["Index"])) | (_?(RecordQ["Momentum"])) | (_?(RecordQ["ExternalVector"])), _] := False;
cliffordContainsQ[_?AtomQ, _] := False;
cliffordContainsQ[e_, space_] := AnyTrue[ExpressionArguments[e], cliffordContainsQ[#, space] &];

cliffordCollect[terms_List] := Module[{result},
  result = Map[{canonicalizeIRSum[ObjectPart[#, All, 1]], ObjectPart[#, 1, 2]} &, GatherBy[terms, Last]];
  Select[result, ObjectPart[#, 1] =!= (0) &]
];
cliffordScale[coefficient_, terms_List] :=
  {canonicalizeIRProduct[{coefficient, ObjectPart[#, 1]}], ObjectPart[#, 2]} & /@ terms;
cliffordMultiply[left_List, right_List] := cliffordCollect[Flatten[Table[
  {canonicalizeIRProduct[{ObjectPart[l, 1], ObjectPart[r, 1]}], Join[ObjectPart[l, 2], ObjectPart[r, 2]]},
  {l, left}, {r, right}], 1]];

cliffordTensorPolynomial[t_?(RecordQ["Tensor"]), space_] := Module[{data, vectorSpace, position, token, terms},
  data = ObjectPart[t, 4]; vectorSpace = cliffordSpaceData[space]["VectorSpace"];
  If[KeyExistsQ[data, "MatrixSlots"],
    algebraFail["IndexedCliffordTensorInWord", <|"Tensor" -> t|>]];
  Switch[algebraTensorRole[t],
    "Gamma",
      position = Lookup[data, "VectorIndexSlot", None];
      If[! IntegerQ[position] || ! TrueQ[1 <= position <= Length[ObjectPart[t, 2]]],
        algebraFail["InvalidGammaIndexSlot", <|"Tensor" -> t|>]];
      token = ObjectPart[t, 2, position];
      If[! MatchQ[token, (_?(RecordQ["Index"]))] || ! SameQ[ObjectPart[token, 2], vectorSpace],
        algebraFail["GammaVectorSpaceMismatch", <|"Tensor" -> t|>]];
      {{(1), {token}}},
    "Slash",
      position = Lookup[data, "VectorArgument", None];
      If[! IntegerQ[position] || ! TrueQ[1 <= position <= Length[ObjectPart[t, 3]]],
        algebraFail["InvalidSlashVectorArgument", <|"Tensor" -> t|>]];
      terms = lorentzVectorTerms[ObjectPart[t, 3, position], vectorSpace];
      If[TrueQ[$cliffordPreserveSlashSums],
        If[terms === {}, {}, {{(1), {ObjectPart[t, 3, position]}}}],
        {ObjectPart[#, 1], {ObjectPart[#, 2]}} & /@ terms
      ],
    _, algebraFail["UnsupportedCliffordElement", <|"Tensor" -> t|>]
  ]
];

cliffordPolynomial[Inactive[Total][terms_List], space_] :=
  cliffordCollect[Flatten[cliffordPolynomial[#, space] & /@ terms, 1]];
(* In normal-form mode each partial product is reduced before the next
   factor, so repeated compound slashes never form all raw words first. *)
cliffordPolynomial[(KeyValuePattern[{"AlgebraSpace" -> space_, "OrderedFactors" -> factors_List}]?(RecordQ["NCProduct"])), space_] :=
  Fold[If[TrueQ[$cliffordNormalizeProducts],
      cliffordNormalPolynomial[cliffordMultiply[#1, #2], space], cliffordMultiply[#1, #2]] &,
    {{(1), {}}}, cliffordPolynomial[#, space] & /@ factors];
cliffordPolynomial[Inactive[Apply][Times, factors_List], space_] := Module[{elements, coefficients},
  elements = Select[factors, cliffordContainsQ[#, space] &];
  coefficients = Select[factors, ! cliffordContainsQ[#, space] &];
  If[Length[elements] > 1,
    algebraFail["UnorderedCliffordProduct", <|"Factors" -> factors, "Space" -> space|>]];
  If[elements === {}, {{canonicalizeIRProduct[coefficients], {}}},
    cliffordScale[canonicalizeIRProduct[coefficients], cliffordPolynomial[FirstArgument[elements], space]]]
];
cliffordPolynomial[t_?(RecordQ["Tensor"]), space_] /; SameQ[algebraTensorSpace[t], space] :=
  cliffordTensorPolynomial[t, space];
cliffordPolynomial[e_, space_] := If[cliffordContainsQ[e, space],
  algebraFail["UnsupportedCliffordWord", <|"Expression" -> e, "Space" -> space|>],
  {{e, {}}}
];

cliffordNormalWord[space_, word_List] := Module[{position, left, right, rest, swapped, pair},
  position = SelectFirst[Range[Length[word] - 1],
    SameQ[ObjectPart[word, #], ObjectPart[word, # + 1]] ||
      (MatchQ[ObjectPart[word, #], (_?(RecordQ["Index"]))] && MatchQ[ObjectPart[word, # + 1], (_?(RecordQ["Index"]))] &&
        algebraIndexPairQ[ObjectPart[word, #], ObjectPart[word, # + 1]]) ||
      ! OrderedQ[{ObjectPart[word, #], ObjectPart[word, # + 1]}] &, None];
  If[position === None, Return[{{(1), word}}]];
  left = ObjectPart[word, position]; right = ObjectPart[word, position + 1];
  rest = Delete[word, {{position}, {position + 1}}];
  pair = cliffordPair[space, left, right];
  If[SameQ[left, right] || (MatchQ[left, (_?(RecordQ["Index"]))] && MatchQ[right, (_?(RecordQ["Index"]))] &&
      algebraIndexPairQ[left, right]),
    Return[If[pair === (0), {}, cliffordScale[pair, cliffordNormalWord[space, rest]]]]];
  swapped = ReplaceObjectPart[word, {position -> right, position + 1 -> left}];
  (* A vanishing anticommutator leaves only the swap; the shortened word
     would be multiplied by zero, so it is never reduced. *)
  If[pair === (0), Return[cliffordScale[(-1), cliffordNormalWord[space, swapped]]]];
  cliffordCollect[Join[
    cliffordScale[(-1), cliffordNormalWord[space, swapped]],
    cliffordScale[canonicalizeIRProduct[{(2), pair}], cliffordNormalWord[space, rest]]]]
];
cliffordNormalPolynomial[terms_List, space_] := cliffordCollect[Flatten[
  cliffordScale[ObjectPart[#, 1], cliffordNormalWord[space, ObjectPart[#, 2]]] & /@ terms, 1]];
cliffordNormalBody[body_, space_] := Block[{$cliffordNormalizeProducts = True},
  cliffordNormalPolynomial[cliffordPolynomial[body, space], space]];
cliffordWordExpression[space_, word_List] := <|"AlgebraSpace" -> space, "OrderedFactors" -> (If[MatchQ[#, (_?(RecordQ["Index"]))], cliffordGamma[space, #], cliffordSlash[space, #]] & /@ word)|>;
cliffordPolynomialExpression[terms_List, space_] := canonicalizeIRSum[
  canonicalizeIRProduct[{ObjectPart[#, 1], cliffordWordExpression[space, ObjectPart[#, 2]]}] & /@ terms];

(* tr(gamma_1 ... gamma_2m) = sum_j (-1)^j (1.j) tr(rest).
   The unit trace is representation metadata, not a dimensional guess. *)
(* Only cache pure trace subexpressions inside one reducer invocation. New
   physical projectors reuse the same Dirac words with different central
   Lorentz factors; recomputing those traces is unnecessary. No cache survives
   the call, and neither formulas nor index identities are changed. *)
Clear[$cliffordTraceCache, $cliffordPreserveSlashSums, $cliffordNormalizeProducts];

(* A contracted pair is eliminated before generating Wick pairings. For a
   trace, cyclicity lets us use the shorter arc between equal tokens. The
   dimension and index convention come from the declared vector space. *)
cliffordTraceRepeatedPair[word_List, blockedKeys_List] := Module[
  {pairs, n = Length[word], kind},
  pairs = ObjectPart[Reap[Do[
    kind = Which[
      algebraIndexPairQ[ObjectPart[word, i], ObjectPart[word, j]] &&
        ! MemberQ[blockedKeys, algebraIndexKey[ObjectPart[word, i]]] &&
        algebraIndexCount[word, ObjectPart[word, i]] === 2, "Index",
      ! MatchQ[ObjectPart[word, i], (_?(RecordQ["Index"]))] && SameQ[ObjectPart[word, i], ObjectPart[word, j]], "Vector",
      True, None
    ];
    If[kind =!= None,
      If[j - i <= n - j + i,
        Sow[{j - i - 1, i, j - i + 1, kind}],
        Sow[{n - j + i - 1, j, n - j + i + 1, kind}]
      ]
    ],
    {i, n - 1}, {j, i + 1, n}
  ]], 2];
  If[pairs === {}, None, FirstArgument@SortBy[FirstArgument[pairs], FirstArgument]]
];

cliffordTraceScaledWord[space_, coefficient_, word_List, blockedKeys_List] :=
  If[coefficient === (0), (0),
    canonicalizeIRProduct[{coefficient, cliffordTraceWord[space, word,
      Union[blockedKeys, algebraIndexKey /@ algebraIndices[coefficient]]]}]
  ];

cliffordTraceEvaluateWord[space_, word_List, blockedKeys_List] := Module[
  {pair, rotated, middle, tail, k, token, square, terms, dimension},
  If[word === {}, Return[With[{v = cliffordSpaceData[space]["TraceIdentity"]},
    v], Module]];
  If[OddQ[Length[word]], Return[(0), Module]];
  pair = cliffordTraceRepeatedPair[word, blockedKeys];
  If[pair =!= None,
    rotated = RotateLeft[word, ObjectPart[pair, 2] - 1];
    k = ObjectPart[pair, 1]; token = FirstArgument[rotated];
    middle = Take[Rest[rotated], k];
    tail = Drop[rotated, ObjectPart[pair, 3]];
    If[ObjectPart[pair, 4] === "Index",
      dimension = Lookup[algebraSpaceData[cliffordSpaceData[space]["VectorSpace"]],
        "Dimension", Missing["NotDeclared"]];
      If[MissingQ[dimension], algebraFail["AlgebraTraceDimensionRequired", <|"Space" -> space|>]];
      square = dimension;
      (* gamma_mu A1...Ak gamma^mu = (-1)^k D A1...Ak
         + 2 Sum_j (-1)^(j-1) A1...omit(Aj)...Ak Aj. *)
      terms = Prepend[Table[
        {(2 (-1)^(j - 1)), Join[Delete[middle, j], {ObjectPart[middle, j]}, tail]},
        {j, k}], {canonicalizeIRProduct[{((-1)^k), square}], Join[middle, tail]}],
      square = cliffordPair[space, token, token];
      (* The same anticommutator for repeated slashes keeps each scalar
         product factored, including an exactly null vector's zero square. *)
      terms = Prepend[Table[
        {canonicalizeIRProduct[{(2 (-1)^(j - 1)),
            cliffordPair[space, token, ObjectPart[middle, j]]}],
          Join[Delete[middle, j], {token}, tail]}, {j, k}],
        {canonicalizeIRProduct[{((-1)^k), square}], Join[middle, tail]}]
    ];
    terms = cliffordCollect[terms];
    Return[canonicalizeIRSum[
      cliffordTraceScaledWord[space, ObjectPart[#, 1], ObjectPart[#, 2], blockedKeys] & /@ terms
    ], Module]
  ];
  (* Only irreducible words reach the general trace recurrence. Each edge
     lowers the word length by two; the call-local cache shares subwords. *)
  canonicalizeIRSum[Table[
    cliffordTraceScaledWord[space,
      canonicalizeIRProduct[{((-1)^position),
        cliffordPair[space, FirstArgument[word], ObjectPart[word, position]]}],
      Delete[word, {{1}, {position}}], blockedKeys],
    {position, 2, Length[word]}]]
];

cliffordTraceWord[space_, word_List, blockedKeys_List : {}] := Module[{key, value},
  key = {"Word", space, word, blockedKeys};
  If[AssociationQ[$cliffordTraceCache] && KeyExistsQ[$cliffordTraceCache, key],
    Return[$cliffordTraceCache[key]]];
  value = cliffordTraceEvaluateWord[space, word, blockedKeys];
  If[AssociationQ[$cliffordTraceCache], AssociateTo[$cliffordTraceCache, key -> value]];
  value
];
cliffordTrace[space_, body_, spectators_List : {}] := Module[{key, value, blockedKeys, terms},
  blockedKeys = Union[algebraIndexKey /@ algebraIndices[spectators]];
  key = {"Trace", space, body, blockedKeys};
  If[AssociationQ[$cliffordTraceCache] && KeyExistsQ[$cliffordTraceCache, key],
    Return[$cliffordTraceCache[key]]];
  cliffordSpaceData[space];
  terms = Block[{$cliffordPreserveSlashSums = True}, cliffordPolynomial[body, space]];
  value = canonicalizeIRSum[
    cliffordTraceScaledWord[space, ObjectPart[#, 1], ObjectPart[#, 2], blockedKeys] & /@ terms];
  If[AssociationQ[$cliffordTraceCache], AssociateTo[$cliffordTraceCache, key -> value]];
  value
];

diracMatrixEndpoints[t_?(RecordQ["Tensor"]), space_] := Module[{slots, indices},
  slots = Lookup[ObjectPart[t, 4], "MatrixSlots", {}];
  If[slots === {}, Return[{}]];
  If[! MatchQ[slots, {_Integer, _Integer}] || ! DuplicateFreeQ[slots] ||
      ! AllTrue[slots, 1 <= # <= Length[ObjectPart[t, 2]] &],
    algebraFail["InvalidCliffordMatrixSlots", <|"Tensor" -> t|>]];
  indices = ObjectPart[t, 2, slots];
  If[! MatchQ[indices, {(_?(RecordQ["Index"])), (_?(RecordQ["Index"]))}] || ! AllTrue[indices, SameQ[ObjectPart[#, 2], space] &],
    algebraFail["CliffordMatrixSpaceMismatch", <|"Tensor" -> t|>]];
  indices
];

diracPrepareTensor[t_?(RecordQ["Tensor"]), ancestors_List] := Module[{space, role, ends, body, position},
  space = algebraTensorSpace[t]; role = algebraTensorRole[t];
  If[algebraSpaceKind[space] =!= "Clifford", Return[algebraMapChildren[
    diracPrepareExpression[#, ancestors] &, t]]];
  cliffordSpaceData[space]; ends = diracMatrixEndpoints[t, space];
  body = Switch[role,
    "DefinedAlgebraElement",
      If[MemberQ[ancestors, t] || ! KeyExistsQ[ObjectPart[t, 4], "Definition"],
        algebraFail["InvalidRecursiveCliffordDefinition", <|"Tensor" -> t|>]];
      diracPrepareExpression[ObjectPart[t, 4, "Definition"], Append[ancestors, t]],
    "Gamma",
      position = Lookup[ObjectPart[t, 4], "VectorIndexSlot", None];
      If[! IntegerQ[position] || ! TrueQ[1 <= position <= Length[ObjectPart[t, 2]]],
        algebraFail["InvalidGammaIndexSlot", <|"Tensor" -> t|>]];
      cliffordGamma[space, ObjectPart[t, 2, position]],
    "Slash",
      position = Lookup[ObjectPart[t, 4], "VectorArgument", None];
      If[! IntegerQ[position] || ! TrueQ[1 <= position <= Length[ObjectPart[t, 3]]],
        algebraFail["InvalidSlashVectorArgument", <|"Tensor" -> t|>]];
      cliffordSlash[space, ObjectPart[t, 3, position]],
    "IdentityTensor", <|"AlgebraSpace" -> space, "OrderedFactors" -> {}|>,
    _, algebraFail["UnsupportedCliffordTensor", <|"Tensor" -> t|>]
  ];
  If[ends === {}, body, <|"MatrixSpace" -> space, "Indices" -> ends, "Matrix" -> body|>]
];
diracValidateMatrixElement[space_, indices_] := (
  cliffordSpaceData[space];
  If[! MatchQ[indices, {(_?(RecordQ["Index"])), (_?(RecordQ["Index"]))}] ||
      ! AllTrue[indices, SameQ[ObjectPart[#, 2], space] &],
    algebraFail["InvalidCliffordMatrixElement", <|"Space" -> space, "Indices" -> indices|>]];
  True
);

(* Explicit matrix elements and tensors compiled into matrix elements obey
   the same endpoint contract before any connectivity step reads their slots. *)
diracPrepareExpression[(KeyValuePattern[{"MatrixSpace" -> space_, "Indices" -> indices_, "Matrix" -> body_}]?(RecordQ["MatrixElement"])), ancestors_List : {}] := (
  diracValidateMatrixElement[space, indices];
  <|"MatrixSpace" -> space, "Indices" -> indices, "Matrix" -> diracPrepareExpression[body, ancestors]|>
);
diracPrepareExpression[element_?(RecordQ["MatrixElement"]), _List : {}] :=
  algebraFail["InvalidCliffordMatrixElement", <|"Element" -> element|>];
diracPrepareExpression[t_?(RecordQ["Tensor"]), ancestors_List : {}] := diracPrepareTensor[t, ancestors];
diracPrepareExpression[e_, ancestors_List : {}] :=
  algebraMapChildren[diracPrepareExpression[#, ancestors] &, e];

(* Distribute central coefficients outside a matrix element. This makes its
   endpoint incidence explicit in every monomial before joining the matrices. *)
diracMatrixElement[space_, indices_List, body_] := Module[{terms},
  terms = cliffordNormalBody[body, space];
  canonicalizeIRSum[canonicalizeIRProduct[{ObjectPart[#, 1],
    <|"MatrixSpace" -> space, "Indices" -> indices, "Matrix" -> cliffordWordExpression[space, ObjectPart[#, 2]]|>}] & /@ terms]
];

diracEarlyMetricStep[factors_List] := Catch[Module[{tensor, indices, rest, space, next},
  Do[
    tensor = ObjectPart[factors, position];
    If[algebraTensorRole[tensor] =!= "Metric", Continue[]];
    indices = ObjectPart[tensor, 2]; space = algebraTensorSpace[tensor];
    If[! MatchQ[indices, {(_?(RecordQ["Index"])), (_?(RecordQ["Index"]))}] ||
        algebraSpaceKind[space] =!= "Bilinear", Continue[]];
    rest = Delete[factors, position];
    (* An index repeated across alternatives in an unexpanded matrix body
       is not a unique wire yet. Leave it to the ordinary later reduction. *)
    If[! AllTrue[indices, algebraIndexCount[rest, #] <= 1 &], Continue[]];
    next = algebraContractTwoIndexTensor[factors, position, space,
      Lookup[algebraSpaceData[space], "Dimension", Missing["NotDeclared"]]];
    If[! SameQ[next, factors], Throw[next, diracStepTag]],
    {position, Length[factors]}
  ];
  factors
], diracStepTag];

(* Closing endpoint-connected matrices is independent of the trace engine.
   In particular it must not expand an open partial word or distribute sums. *)
diracCloseMatrixStep[factors_List] := Catch[Module[{positions, left, right, replacement},
  positions = Select[Range[Length[factors]], MatchQ[ObjectPart[factors, #], (_?(RecordQ["MatrixElement"]))] &];
  Do[
    left = ObjectPart[factors, first];
    If[algebraIndexPairQ[ObjectPart[left, 2, 1], ObjectPart[left, 2, 2]],
      replacement = <|"TraceSpace" -> ObjectPart[left, 1], "Trace" -> ObjectPart[left, 3]|>;
      Throw[Append[Delete[factors, first], replacement], diracStepTag]];
    Do[If[first === second, Continue[]]; right = ObjectPart[factors, second];
      If[SameQ[ObjectPart[left, 1], ObjectPart[right, 1]] && algebraIndexPairQ[ObjectPart[left, 2, 2], ObjectPart[right, 2, 1]],
        replacement = <|"MatrixSpace" -> ObjectPart[left, 1], "Indices" -> {ObjectPart[left, 2, 1], ObjectPart[right, 2, 2]}, "Matrix" -> <|"AlgebraSpace" -> ObjectPart[left, 1], "OrderedFactors" -> {ObjectPart[left, 3], ObjectPart[right, 3]}|>|>;
        Throw[Append[Delete[factors, List /@ Sort[{first, second}]], replacement], diracStepTag]],
      {second, positions}], {first, positions}];
  factors
], diracStepTag];

diracJoinMatrixStep[factors_List] := Catch[Module[{trace, replacement},
  Do[If[MatchQ[ObjectPart[factors, position], (_?(RecordQ["Trace"]))],
    trace = ObjectPart[factors, position];
    replacement = cliffordTrace[ObjectPart[trace, 1], ObjectPart[trace, 2], Delete[factors, position]];
    Throw[Append[Delete[factors, position], replacement], diracStepTag]
  ], {position, Length[factors]}];
  diracCloseMatrixStep[factors]
], diracStepTag];

diracClosedMatrixNetwork[factors_List] := Module[{current, next, terms},
  current = flattenIRProductFactors[factors];
  (* Expose alternative endpoint networks, not sums inside ordered words. *)
  terms = algebraProductTermsSelective[current,
    Function[term, ! FreeQ[term, (_?(RecordQ["MatrixElement"]))]]];
  If[terms =!= {current},
    Return[canonicalizeIRSum[diracClosedMatrixNetwork /@ terms]]];
  While[True,
    next = diracCloseMatrixStep[current];
    If[SameQ[next, current], Break[]]; current = next
  ];
  If[! FreeQ[current, (_?(RecordQ["MatrixElement"]))],
    algebraFail["FORMCliffordMatrixNetworkNotClosed", <||>]];
  Inactive[Apply][Times, current]
];

(* A closed network depends only on its own component; equal networks of one
   reducer invocation share a single FORM run through the call-local cache. *)
diracReduceFORMProductComponents[factors_List] := Module[{flat, components, network},
  flat = flattenIRProductFactors[factors];
  If[! AnyTrue[flat, diracAlgebraRelevantQ], Return[canonicalizeIRProduct[flat]]];
  components = algebraProductIndexComponents[flat];
  network[block_] := Module[{key, value},
    key = {"FORMNetwork", diracClosedMatrixNetwork[block], $cliffordBackend};
    If[AssociationQ[$cliffordTraceCache] && KeyExistsQ[$cliffordTraceCache, key],
      Return[$cliffordTraceCache[key], Module]];
    value = algebraCheck[formReduceClosedCliffordNetwork[key[[2]], $cliffordBackend]];
    If[AssociationQ[$cliffordTraceCache], AssociateTo[$cliffordTraceCache, key -> value]];
    value];
  canonicalizeIRProduct[Map[Function[positions, With[{block = ObjectPart[flat, positions]},
    If[! FreeQ[block, (_?(RecordQ["MatrixElement"])) | (_?(RecordQ["Trace"]))],
      network[block],
      If[AnyTrue[block, diracAlgebraRelevantQ],
        canonicalizeIRProduct[diracReduceExpression /@ block],
        canonicalizeIRProduct[block]]]
  ]], components]]
];

(* Contract a vector component with a single gamma occurrence. Replacing only
   the matching tensor, rather than its index, preserves the gamma schema. *)
diracVectorGammaStep[factors_List] := Catch[Module[{vector, index, rest, matches, target, space},
  Do[vector = ObjectPart[factors, position];
    If[algebraTensorRole[vector] =!= "VectorComponent", Continue[]];
    If[! MatchQ[ObjectPart[vector, 2], {(_?(RecordQ["Index"]))}] || Length[ObjectPart[vector, 3]] =!= 1,
      algebraFail["InvalidVectorComponentTensor", <|"Tensor" -> vector|>]];
    index = ObjectPart[vector, 2, 1]; rest = Delete[factors, position];
    matches = Cases[rest,
      t_?(RecordQ["Tensor"]) /; algebraTensorRole[t] === "Gamma" &&
        ! KeyExistsQ[ObjectPart[t, 4], "MatrixSlots"] &&
        Length[ObjectPart[t, 2]] === 1 && algebraSameIndexQ[ObjectPart[t, 2, 1], index] :> t, Infinity];
    If[Length[matches] =!= 1 || algebraIndexCount[rest, index] =!= 1, Continue[]];
    target = FirstArgument[matches]; space = algebraTensorSpace[target];
    If[! algebraIndexPairQ[index, ObjectPart[target, 2, 1]] ||
        ! SameQ[algebraTensorSpace[vector], cliffordSpaceData[space]["VectorSpace"]],
      algebraFail["GammaVectorContractionMismatch", <|"Tensors" -> {vector, target}|>]];
    Throw[rest /. target -> cliffordSlash[space, ObjectPart[vector, 3, 1]], diracStepTag],
    {position, Length[factors]}];
  factors
], diracStepTag];

diracAlgebraRelevantQ[e_] := diracAlgebraRelevantQValue[e];
diracAlgebraRelevantQValue[e_] := Module[{cliffordSpaces},
  cliffordSpaces = Keys[Select[$algebraSpaceDeclarations, Lookup[#, "AlgebraKind", None] === "Clifford" &]];
  If[FreeQ[e, Alternatives @@ Append[cliffordSpaces, "VectorComponent"]], False,
    diracAlgebraRelevantQRec[e]]
];
diracAlgebraRelevantQRec[t_?(RecordQ["Tensor"])] :=
  algebraSpaceKind[algebraTensorSpace[t]] === "Clifford" ||
    algebraTensorRole[t] === "VectorComponent" ||
    AnyTrue[ObjectPart[t, 3], diracAlgebraRelevantQRec];
diracAlgebraRelevantQRec[(KeyValuePattern[{"AlgebraSpace" -> space_, "OrderedFactors" -> factors_List}]?(RecordQ["NCProduct"]))] :=
  algebraSpaceKind[space] === "Clifford" ||
    AnyTrue[factors, diracAlgebraRelevantQRec];
diracAlgebraRelevantQRec[(KeyValuePattern[{"TraceSpace" -> space_, "Trace" -> body_}]?(RecordQ["Trace"]))] :=
  algebraSpaceKind[space] === "Clifford" || diracAlgebraRelevantQRec[body];
diracAlgebraRelevantQRec[(KeyValuePattern[{"MatrixSpace" -> space_, "Indices" -> _List, "Matrix" -> body_}]?(RecordQ["MatrixElement"]))] :=
  algebraSpaceKind[space] === "Clifford" || diracAlgebraRelevantQRec[body];
diracAlgebraRelevantQRec[
  (_?(RecordQ["AlgebraSpace"])) | (_?(RecordQ["Index"])) | (_?(RecordQ["Momentum"])) | (_?(RecordQ["ExternalVector"])) |
    (_?(RecordQ["ScalarParameter"])) | (_?(RecordQ["Scalar"])) | (_?(RecordQ["PolePrescription"]))
] := False;
diracAlgebraRelevantQRec[e_Association] := AnyTrue[Values[e], diracAlgebraRelevantQRec];
diracAlgebraRelevantQRec[_?AtomQ] := False;
diracAlgebraRelevantQRec[e_] := AnyTrue[ExpressionArguments[e], diracAlgebraRelevantQRec];

diracReduceMonomial[factors_List] := Module[{current, next, expanded},
  current = flattenIRProductFactors[factors];
  While[True,
    next = diracEarlyMetricStep[current];
    If[SameQ[next, current], next = diracVectorGammaStep[current]];
    If[SameQ[next, current], next = diracJoinMatrixStep[current]];
    If[SameQ[next, current], Break[]];
    current = flattenIRProductFactors[next];
    expanded = algebraProductTermsSelective[current, diracAlgebraRelevantQ];
    If[
      ! SameQ[expanded, {current}],
      Return[canonicalizeIRSum[diracReduceMonomial /@ expanded]]
    ]
  ];
  (* Join endpoint-connected matrices before putting genuinely open words in
     PBW form. Closed chains should go directly to the trace recursion, rather
     than exponentially expanding each partial matrix product first. *)
  current = Replace[current, (KeyValuePattern[{"MatrixSpace" -> space_, "Indices" -> indices_, "Matrix" -> body_}]?(RecordQ["MatrixElement"])) :>
    diracMatrixElement[space, indices, body], {1}];
  expanded = algebraProductTermsSelective[current, diracAlgebraRelevantQ];
  If[
    SameQ[expanded, {current}],
    canonicalizeIRProduct[current],
    canonicalizeIRSum[diracReduceMonomial /@ expanded]
  ]
];

diracReduceExpression[e_] /; ! diracAlgebraRelevantQ[e] := e;
diracReduceExpression[trace : (KeyValuePattern[{"TraceSpace" -> space_, "Trace" -> body_}]?(RecordQ["Trace"]))] :=
  If[MatchQ[$cliffordBackend, _Association],
    algebraCheck[formReduceClosedCliffordNetwork[trace, $cliffordBackend]],
    cliffordTrace[space, body]];
diracReduceExpression[(KeyValuePattern[{"MatrixSpace" -> space_, "Indices" -> indices_List, "Matrix" -> body_}]?(RecordQ["MatrixElement"]))] :=
  If[MatchQ[$cliffordBackend, _Association],
    diracReduceFORMProductComponents[{<|"MatrixSpace" -> space, "Indices" -> indices, "Matrix" -> body|>}],
    diracMatrixElement[space, indices, body]];
diracReduceExpression[word:(KeyValuePattern[{"AlgebraSpace" -> space_, "OrderedFactors" -> factors_List}]?(RecordQ["NCProduct"]))] /;
    algebraSpaceKind[word["AlgebraSpace"]] === "Clifford" :=
  cliffordPolynomialExpression[cliffordNormalBody[
    <|"AlgebraSpace" -> space, "OrderedFactors" -> factors|>, space], space];
diracReduceProductComponents[factors_List] := Module[{flat, components, reduced},
  If[MatchQ[$cliffordBackend, _Association],
    Return[diracReduceFORMProductComponents[factors]]];
  flat = flattenIRProductFactors[factors];
  flat = flattenIRProductFactors[
    (If[MatchQ[#, (_?(RecordQ["MatrixElement"])) | (_?(RecordQ["Trace"]))], #, diracReduceExpression[#]] &) /@ flat
  ];
  components = algebraProductIndexComponents[flat];
  reduced = Map[Function[positions, With[{block = ObjectPart[flat, positions]},
    If[AnyTrue[block, diracAlgebraRelevantQ],
      (* Distribute and contract only this connected index network. Close
         its newly generated Lorentz contractions BEFORE restoring scalar
         denominators, measures and independent contraction components. *)
      algebraCheck[lorentzReducePrepared[canonicalizeIRSum[
        diracReduceMonomial /@ algebraProductTermsSelective[block,
          Function[term, diracAlgebraRelevantQ[term] || algebraIndices[term] =!= {}]]
      ]]],
      canonicalizeIRProduct[block]
    ]
  ]], components];
  canonicalizeIRProduct[reduced]
];
diracReduceExpression[Inactive[Apply][Times, factors_List]] := diracReduceProductComponents[factors];
diracReduceExpression[Inactive[Total][terms_List]] := canonicalizeIRSum[diracReduceExpression /@ terms];
diracReduceExpression[t_?(RecordQ["Tensor"])] /; algebraSpaceKind[algebraTensorSpace[t]] === "Clifford" :=
  cliffordPolynomialExpression[cliffordPolynomial[t, algebraTensorSpace[t]], algebraTensorSpace[t]];
diracReduceExpression[e_] := algebraMapChildren[diracReduceExpression, e];

diracReducePrepared[prepared_,backend_] := Block[
 {$cliffordTraceCache=<||>,$cliffordBackend=backend},Module[{reduced},
  If[! diracAlgebraRelevantQ[prepared], Return[canonicalizeIR[prepared]]];
  reduced=diracReduceExpression[prepared];
  (* Matrix words are already in normal form, with central coefficients outside. *)
  If[MatchQ[reduced,(_?(RecordQ["MatrixElement"]))],
    reduced=If[MatchQ[backend,_Association],
      diracReduceFORMProductComponents[{reduced}],diracReduceMonomial[{reduced}]]];
  If[MatchQ[backend,_Association] && MatchQ[prepared, Inactive[Apply][Times, _List] | (_?(RecordQ["Trace"])) | (_?(RecordQ["MatrixElement"]))],
    reduced,
    canonicalizeIR[reduced]]
]];

