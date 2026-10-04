(* Clifford algebra without chirality operators. Tensor metadata specifies the
   Clifford space, vector argument/index and optional matrix endpoint slots.
   Matrix contractions follow directed index connectivity, never factor order
   in a commutative product. Traces use the anticommutator recursively.
   Open words are put into a PBW normal form by adjacent swaps: every recursion
   lowers word length or its inversion count. No persistent memoization. *)

ClearAll[
  ReduceDiracAlgebraIR, cliffordSpaceData, cliffordGamma, cliffordSlash,
  cliffordPair, cliffordContainsQ, cliffordPolynomial, cliffordCollect,
  cliffordMultiply, cliffordScale, cliffordTensorPolynomial,
  cliffordNormalWord, cliffordNormalPolynomial, cliffordWordExpression,
  cliffordPolynomialExpression, cliffordTraceWord, cliffordTrace,
  cliffordTraceEvaluateWord, cliffordTraceScaledWord, cliffordTraceRepeatedPair,
  diracEarlyMetricStep, diracReduceProductComponents,
  diracPrepareExpression, diracPrepareTensor, diracMatrixEndpoints,
  diracValidateMatrixElement,
  diracMatrixElement, diracCloseMatrixStep, diracJoinMatrixStep, diracVectorGammaStep,
  diracClosedMatrixNetwork, diracReduceFORMProductComponents,
  diracValidateMatrixWires, diracAlgebraRelevantQ,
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

cliffordGamma[space_, index_] := IRTensor["CliffordGamma", {index}, {},
  <|"AlgebraRole" -> "Gamma", "AlgebraSpace" -> space, "VectorIndexSlot" -> 1|>];
cliffordSlash[space_, vector_] := IRTensor["CliffordSlash", {}, {vector},
  <|"AlgebraRole" -> "Slash", "AlgebraSpace" -> space, "VectorArgument" -> 1|>];

cliffordPair[space_, left_IRIndex, right_IRIndex] :=
  algebraMetricTensor[cliffordSpaceData[space]["VectorSpace"], left, right];
cliffordPair[space_, left_IRIndex, right_] :=
  algebraVectorTensor[cliffordSpaceData[space]["VectorSpace"], right, left];
cliffordPair[space_, left_, right_IRIndex] := cliffordPair[space, right, left];
cliffordPair[space_, left_, right_] :=
  lorentzScalarProduct[cliffordSpaceData[space]["VectorSpace"], left, right];

cliffordContainsQ[t_IRTensor, space_] := SameQ[algebraTensorSpace[t], space];
cliffordContainsQ[IRNCProduct[space_, _List], space_] := True;
cliffordContainsQ[IRMatrixElement[space_, _List, _], space_] := True;
cliffordContainsQ[_IRTrace | _IRScalar | _IRScalarProduct | _IRAlgebraSpace |
  _IRIndex | _IRMomentum | _IRExternalVector, _] := False;
cliffordContainsQ[e_?AtomQ, _] := False;
cliffordContainsQ[e_, space_] := AnyTrue[List @@ e, cliffordContainsQ[#, space] &];

cliffordCollect[terms_List] := Module[{result},
  result = Map[{canonicalizeIRSum[#[[All, 1]]], #[[1, 2]]} &, GatherBy[terms, Last]];
  Select[result, #[[1]] =!= IRScalar[0] &]
];
cliffordScale[coefficient_, terms_List] :=
  {canonicalizeIRProduct[{coefficient, #[[1]]}], #[[2]]} & /@ terms;
cliffordMultiply[left_List, right_List] := cliffordCollect[Flatten[Table[
  {canonicalizeIRProduct[{l[[1]], r[[1]]}], Join[l[[2]], r[[2]]]},
  {l, left}, {r, right}], 1]];

cliffordTensorPolynomial[t_IRTensor, space_] := Module[{data, vectorSpace, position, token, terms},
  data = t[[4]]; vectorSpace = cliffordSpaceData[space]["VectorSpace"];
  If[KeyExistsQ[data, "MatrixSlots"],
    algebraFail["IndexedCliffordTensorInWord", <|"Tensor" -> t|>]];
  Switch[algebraTensorRole[t],
    "Gamma",
      position = Lookup[data, "VectorIndexSlot", None];
      If[! IntegerQ[position] || ! TrueQ[1 <= position <= Length[t[[2]]]],
        algebraFail["InvalidGammaIndexSlot", <|"Tensor" -> t|>]];
      token = t[[2, position]];
      If[! MatchQ[token, _IRIndex] || ! SameQ[token[[2]], vectorSpace],
        algebraFail["GammaVectorSpaceMismatch", <|"Tensor" -> t|>]];
      {{IRScalar[1], {token}}},
    "Slash",
      position = Lookup[data, "VectorArgument", None];
      If[! IntegerQ[position] || ! TrueQ[1 <= position <= Length[t[[3]]]],
        algebraFail["InvalidSlashVectorArgument", <|"Tensor" -> t|>]];
      terms = lorentzVectorTerms[t[[3, position]], vectorSpace];
      If[TrueQ[$cliffordPreserveSlashSums],
        If[terms === {}, {}, {{IRScalar[1], {t[[3, position]]}}}],
        {#[[1]], {#[[2]]}} & /@ terms
      ],
    _, algebraFail["UnsupportedCliffordElement", <|"Tensor" -> t|>]
  ]
];

cliffordPolynomial[IRSum[terms_List], space_] :=
  cliffordCollect[Flatten[cliffordPolynomial[#, space] & /@ terms, 1]];
cliffordPolynomial[IRNCProduct[space_, factors_List], space_] :=
  Fold[cliffordMultiply, {{IRScalar[1], {}}}, cliffordPolynomial[#, space] & /@ factors];
cliffordPolynomial[IRProduct[factors_List], space_] := Module[{elements, coefficients},
  elements = Select[factors, cliffordContainsQ[#, space] &];
  coefficients = Select[factors, ! cliffordContainsQ[#, space] &];
  If[Length[elements] > 1,
    algebraFail["UnorderedCliffordProduct", <|"Factors" -> factors, "Space" -> space|>]];
  If[elements === {}, {{canonicalizeIRProduct[coefficients], {}}},
    cliffordScale[canonicalizeIRProduct[coefficients], cliffordPolynomial[First[elements], space]]]
];
cliffordPolynomial[t_IRTensor, space_] /; SameQ[algebraTensorSpace[t], space] :=
  cliffordTensorPolynomial[t, space];
cliffordPolynomial[e_, space_] := If[cliffordContainsQ[e, space],
  algebraFail["UnsupportedCliffordWord", <|"Expression" -> e, "Space" -> space|>],
  {{e, {}}}
];

cliffordNormalWord[space_, word_List] := Module[{position, left, right, rest, swapped, pair},
  position = SelectFirst[Range[Length[word] - 1],
    SameQ[word[[#]], word[[# + 1]]] ||
      (MatchQ[word[[#]], _IRIndex] && MatchQ[word[[# + 1]], _IRIndex] &&
        algebraIndexPairQ[word[[#]], word[[# + 1]]]) ||
      ! OrderedQ[{word[[#]], word[[# + 1]]}] &, None];
  If[position === None, Return[{{IRScalar[1], word}}]];
  left = word[[position]]; right = word[[position + 1]];
  rest = Delete[word, {{position}, {position + 1}}];
  pair = cliffordPair[space, left, right];
  If[SameQ[left, right] || (MatchQ[left, _IRIndex] && MatchQ[right, _IRIndex] &&
      algebraIndexPairQ[left, right]),
    Return[cliffordScale[pair, cliffordNormalWord[space, rest]]]];
  swapped = ReplacePart[word, {position -> right, position + 1 -> left}];
  cliffordCollect[Join[
    cliffordScale[IRScalar[-1], cliffordNormalWord[space, swapped]],
    cliffordScale[canonicalizeIRProduct[{IRScalar[2], pair}], cliffordNormalWord[space, rest]]]]
];
cliffordNormalPolynomial[terms_List, space_] := cliffordCollect[Flatten[
  cliffordScale[#[[1]], cliffordNormalWord[space, #[[2]]]] & /@ terms, 1]];
cliffordWordExpression[space_, word_List] := IRNCProduct[space,
  If[MatchQ[#, _IRIndex], cliffordGamma[space, #], cliffordSlash[space, #]] & /@ word];
cliffordPolynomialExpression[terms_List, space_] := canonicalizeIRSum[
  canonicalizeIRProduct[{#[[1]], cliffordWordExpression[space, #[[2]]]}] & /@ terms];

(* tr(gamma_1 ... gamma_2m) = sum_j (-1)^j (1.j) tr(rest).
   The unit trace is representation metadata, not a dimensional guess. *)
(* Only cache pure trace subexpressions inside one reducer invocation. New
   physical projectors reuse the same Dirac words with different central
   Lorentz factors; recomputing those traces is unnecessary. No cache survives
   the call, and neither formulas nor index identities are changed. *)
Clear[$cliffordTraceCache, $cliffordPreserveSlashSums];

(* A contracted pair is eliminated before generating Wick pairings. For a
   trace, cyclicity lets us use the shorter arc between equal tokens. The
   dimension and index convention come from the declared vector space. *)
cliffordTraceRepeatedPair[word_List, blockedKeys_List] := Module[
  {pairs, n = Length[word], kind},
  pairs = Reap[Do[
    kind = Which[
      algebraIndexPairQ[word[[i]], word[[j]]] &&
        ! MemberQ[blockedKeys, algebraIndexKey[word[[i]]]] &&
        algebraIndexCount[word, word[[i]]] === 2, "Index",
      ! MatchQ[word[[i]], _IRIndex] && SameQ[word[[i]], word[[j]]], "Vector",
      True, None
    ];
    If[kind =!= None,
      If[j - i <= n - j + i,
        Sow[{j - i - 1, i, j - i + 1, kind}],
        Sow[{n - j + i - 1, j, n - j + i + 1, kind}]
      ]
    ],
    {i, n - 1}, {j, i + 1, n}
  ]][[2]];
  If[pairs === {}, None, First@SortBy[First[pairs], First]]
];

cliffordTraceScaledWord[space_, coefficient_, word_List, blockedKeys_List] :=
  If[coefficient === IRScalar[0], IRScalar[0],
    canonicalizeIRProduct[{coefficient, cliffordTraceWord[space, word,
      Union[blockedKeys, algebraIndexKey /@ algebraIndices[coefficient]]]}]
  ];

cliffordTraceEvaluateWord[space_, word_List, blockedKeys_List] := Module[
  {pair, rotated, middle, tail, k, token, square, terms, dimension},
  If[word === {}, Return[With[{v = cliffordSpaceData[space]["TraceIdentity"]},
    If[MatchQ[v, _IRScalar], v, IRScalar[v]]], Module]];
  If[OddQ[Length[word]], Return[IRScalar[0], Module]];
  pair = cliffordTraceRepeatedPair[word, blockedKeys];
  If[pair =!= None,
    rotated = RotateLeft[word, pair[[2]] - 1];
    k = pair[[1]]; token = First[rotated];
    middle = Take[Rest[rotated], k];
    tail = Drop[rotated, pair[[3]]];
    If[pair[[4]] === "Index",
      dimension = Lookup[algebraSpaceData[cliffordSpaceData[space]["VectorSpace"]],
        "Dimension", Missing["NotDeclared"]];
      If[MissingQ[dimension], algebraFail["AlgebraTraceDimensionRequired", <|"Space" -> space|>]];
      square = If[MatchQ[dimension, _IRScalar], dimension, IRScalar[dimension]];
      (* gamma_mu A1...Ak gamma^mu = (-1)^k D A1...Ak
         + 2 Sum_j (-1)^(j-1) A1...omit(Aj)...Ak Aj. *)
      terms = Prepend[Table[
        {IRScalar[2 (-1)^(j - 1)], Join[Delete[middle, j], {middle[[j]]}, tail]},
        {j, k}], {canonicalizeIRProduct[{IRScalar[(-1)^k], square}], Join[middle, tail]}],
      square = cliffordPair[space, token, token];
      (* The same anticommutator for repeated slashes keeps each scalar
         product factored, including an exactly null vector's zero square. *)
      terms = Prepend[Table[
        {canonicalizeIRProduct[{IRScalar[2 (-1)^(j - 1)],
            cliffordPair[space, token, middle[[j]]]}],
          Join[Delete[middle, j], {token}, tail]}, {j, k}],
        {canonicalizeIRProduct[{IRScalar[(-1)^k], square}], Join[middle, tail]}]
    ];
    terms = cliffordCollect[terms];
    Return[canonicalizeIRSum[
      cliffordTraceScaledWord[space, #[[1]], #[[2]], blockedKeys] & /@ terms
    ], Module]
  ];
  (* Only irreducible words reach the general trace recurrence. Each edge
     lowers the word length by two; the call-local cache shares subwords. *)
  canonicalizeIRSum[Table[
    cliffordTraceScaledWord[space,
      canonicalizeIRProduct[{IRScalar[(-1)^position],
        cliffordPair[space, First[word], word[[position]]]}],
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
  Scan[lorentzValidateWires[#[[2]]] &, terms];
  value = canonicalizeIRSum[
    cliffordTraceScaledWord[space, #[[1]], #[[2]], blockedKeys] & /@ terms];
  If[AssociationQ[$cliffordTraceCache], AssociateTo[$cliffordTraceCache, key -> value]];
  value
];

diracMatrixEndpoints[t_IRTensor, space_] := Module[{slots, indices},
  slots = Lookup[t[[4]], "MatrixSlots", {}];
  If[slots === {}, Return[{}]];
  If[! MatchQ[slots, {_Integer, _Integer}] || ! DuplicateFreeQ[slots] ||
      ! AllTrue[slots, 1 <= # <= Length[t[[2]]] &],
    algebraFail["InvalidCliffordMatrixSlots", <|"Tensor" -> t|>]];
  indices = t[[2, slots]];
  If[! MatchQ[indices, {_IRIndex, _IRIndex}] || ! AllTrue[indices, SameQ[#[[2]], space] &],
    algebraFail["CliffordMatrixSpaceMismatch", <|"Tensor" -> t|>]];
  indices
];

diracPrepareTensor[t_IRTensor, ancestors_List] := Module[{space, role, ends, body, position},
  space = algebraTensorSpace[t]; role = algebraTensorRole[t];
  If[algebraSpaceKind[space] =!= "Clifford", Return[algebraMapChildren[
    diracPrepareExpression[#, ancestors] &, t]]];
  cliffordSpaceData[space]; ends = diracMatrixEndpoints[t, space];
  body = Switch[role,
    "DefinedAlgebraElement",
      If[MemberQ[ancestors, t] || ! KeyExistsQ[t[[4]], "Definition"],
        algebraFail["InvalidRecursiveCliffordDefinition", <|"Tensor" -> t|>]];
      diracPrepareExpression[t[[4, "Definition"]], Append[ancestors, t]],
    "Gamma",
      position = Lookup[t[[4]], "VectorIndexSlot", None];
      If[! IntegerQ[position] || ! TrueQ[1 <= position <= Length[t[[2]]]],
        algebraFail["InvalidGammaIndexSlot", <|"Tensor" -> t|>]];
      cliffordGamma[space, t[[2, position]]],
    "Slash",
      position = Lookup[t[[4]], "VectorArgument", None];
      If[! IntegerQ[position] || ! TrueQ[1 <= position <= Length[t[[3]]]],
        algebraFail["InvalidSlashVectorArgument", <|"Tensor" -> t|>]];
      cliffordSlash[space, t[[3, position]]],
    "IdentityTensor", IRNCProduct[space, {}],
    _, algebraFail["UnsupportedCliffordTensor", <|"Tensor" -> t|>]
  ];
  If[ends === {}, body, IRMatrixElement[space, ends, body]]
];
diracValidateMatrixElement[space_, indices_] := (
  cliffordSpaceData[space];
  If[! MatchQ[indices, {_IRIndex, _IRIndex}] ||
      ! AllTrue[indices, SameQ[#[[2]], space] &],
    algebraFail["InvalidCliffordMatrixElement", <|"Space" -> space, "Indices" -> indices|>]];
  True
);

(* Explicit matrix elements and tensors compiled into matrix elements obey
   the same endpoint contract before any connectivity step reads their slots. *)
diracPrepareExpression[IRMatrixElement[space_, indices_, body_], ancestors_List : {}] := (
  diracValidateMatrixElement[space, indices];
  IRMatrixElement[space, indices, diracPrepareExpression[body, ancestors]]
);
diracPrepareExpression[element_IRMatrixElement, ancestors_List : {}] :=
  algebraFail["InvalidCliffordMatrixElement", <|"Element" -> element|>];
diracPrepareExpression[t_IRTensor, ancestors_List : {}] := diracPrepareTensor[t, ancestors];
diracPrepareExpression[e_, ancestors_List : {}] :=
  algebraMapChildren[diracPrepareExpression[#, ancestors] &, e];

(* Distribute central coefficients outside a matrix element. This makes its
   endpoint incidence explicit in every monomial before joining the matrices. *)
diracMatrixElement[space_, indices_List, body_] := Module[{terms},
  diracValidateMatrixElement[space, indices];
  terms = cliffordNormalPolynomial[cliffordPolynomial[body, space], space];
  canonicalizeIRSum[canonicalizeIRProduct[{#[[1]],
    IRMatrixElement[space, indices, cliffordWordExpression[space, #[[2]]]]}] & /@ terms]
];

diracValidateMatrixWires[factors_List] := Module[{groups},
  groups = GatherBy[Select[algebraIndices[factors],
    algebraSpaceKind[#[[2]]] === "Clifford" &], algebraIndexKey];
  If[AnyTrue[groups, Length[#] > 2 &],
    algebraFail["AmbiguousCliffordIndexMultiplicity", <|"Indices" -> groups|>]];
  If[AnyTrue[groups, Length[#] === 2 && ! algebraIndexPairQ @@ # &],
    algebraFail["CliffordIndexVarianceMismatch", <|"Indices" -> groups|>]];
  True
];

diracEarlyMetricStep[factors_List] := Catch[Module[{tensor, indices, rest, space, next},
  Do[
    tensor = factors[[position]];
    If[algebraTensorRole[tensor] =!= "Metric", Continue[]];
    indices = tensor[[2]]; space = algebraTensorSpace[tensor];
    If[! MatchQ[indices, {_IRIndex, _IRIndex}] ||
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
  positions = Select[Range[Length[factors]], MatchQ[factors[[#]], _IRMatrixElement] &];
  Do[
    left = factors[[first]];
    If[algebraIndexPairQ[left[[2, 1]], left[[2, 2]]],
      replacement = IRTrace[left[[1]], left[[3]]];
      Throw[Append[Delete[factors, first], replacement], diracStepTag]];
    Do[If[first === second, Continue[]]; right = factors[[second]];
      If[SameQ[left[[1]], right[[1]]] && algebraIndexPairQ[left[[2, 2]], right[[2, 1]]],
        replacement = IRMatrixElement[left[[1]], {left[[2, 1]], right[[2, 2]]},
          IRNCProduct[left[[1]], {left[[3]], right[[3]]}]];
        Throw[Append[Delete[factors, List /@ Sort[{first, second}]], replacement], diracStepTag]],
      {second, positions}], {first, positions}];
  factors
], diracStepTag];

diracJoinMatrixStep[factors_List] := Catch[Module[{trace, replacement},
  Do[If[MatchQ[factors[[position]], _IRTrace],
    trace = factors[[position]];
    replacement = cliffordTrace[trace[[1]], trace[[2]], Delete[factors, position]];
    Throw[Append[Delete[factors, position], replacement], diracStepTag]
  ], {position, Length[factors]}];
  diracCloseMatrixStep[factors]
], diracStepTag];

diracClosedMatrixNetwork[factors_List] := Module[{current, next},
  current = flattenIRProductFactors[factors];
  While[True,
    diracValidateMatrixWires[current];
    next = diracCloseMatrixStep[current];
    If[SameQ[next, current], Break[]]; current = next
  ];
  If[! FreeQ[current, _IRMatrixElement],
    algebraFail["FORMCliffordMatrixNetworkNotClosed", <||>]];
  IRProduct[current]
];

diracReduceFORMProductComponents[factors_List] := Module[{flat, components},
  flat = flattenIRProductFactors[factors];
  components = algebraProductIndexComponents[flat];
  canonicalizeIRProduct[Map[Function[positions, With[{block = flat[[positions]]},
    If[! FreeQ[block, _IRMatrixElement | _IRTrace],
      algebraCheck[formReduceClosedCliffordNetwork[
        diracClosedMatrixNetwork[block], $cliffordBackend]],
      canonicalizeIRProduct[diracReduceExpression /@ block]]
  ]], components]]
];

(* Contract a vector component with a single gamma occurrence. Replacing only
   the matching tensor, rather than its IRIndex, preserves the gamma schema. *)
diracVectorGammaStep[factors_List] := Catch[Module[{vector, index, rest, matches, target, space},
  Do[vector = factors[[position]];
    If[algebraTensorRole[vector] =!= "VectorComponent", Continue[]];
    If[! MatchQ[vector[[2]], {_IRIndex}] || Length[vector[[3]]] =!= 1,
      algebraFail["InvalidVectorComponentTensor", <|"Tensor" -> vector|>]];
    index = vector[[2, 1]]; rest = Delete[factors, position];
    matches = Cases[rest,
      t_IRTensor /; algebraTensorRole[t] === "Gamma" &&
        ! KeyExistsQ[t[[4]], "MatrixSlots"] &&
        Length[t[[2]]] === 1 && algebraSameIndexQ[t[[2, 1]], index] :> t, Infinity];
    If[Length[matches] =!= 1 || algebraIndexCount[rest, index] =!= 1, Continue[]];
    target = First[matches]; space = algebraTensorSpace[target];
    If[! algebraIndexPairQ[index, target[[2, 1]]] ||
        ! SameQ[algebraTensorSpace[vector], cliffordSpaceData[space]["VectorSpace"]],
      algebraFail["GammaVectorContractionMismatch", <|"Tensors" -> {vector, target}|>]];
    Throw[rest /. target -> cliffordSlash[space, vector[[3, 1]]], diracStepTag],
    {position, Length[factors]}];
  factors
], diracStepTag];

diracAlgebraRelevantQ[t_IRTensor] :=
  algebraSpaceKind[algebraTensorSpace[t]] === "Clifford" ||
    algebraTensorRole[t] === "VectorComponent" ||
    AnyTrue[t[[3]], diracAlgebraRelevantQ];
diracAlgebraRelevantQ[IRNCProduct[space_, factors_List]] :=
  algebraSpaceKind[space] === "Clifford" ||
    AnyTrue[factors, diracAlgebraRelevantQ];
diracAlgebraRelevantQ[IRTrace[space_, body_]] :=
  algebraSpaceKind[space] === "Clifford" || diracAlgebraRelevantQ[body];
diracAlgebraRelevantQ[IRMatrixElement[space_, _List, body_]] :=
  algebraSpaceKind[space] === "Clifford" || diracAlgebraRelevantQ[body];
diracAlgebraRelevantQ[
  _IRAlgebraSpace | _IRIndex | _IRMomentum | _IRExternalVector |
    _IRScalarParameter | _IRScalar | _IRPolePrescription
] := False;
diracAlgebraRelevantQ[e_Association] := AnyTrue[Values[e], diracAlgebraRelevantQ];
diracAlgebraRelevantQ[e_?AtomQ] := False;
diracAlgebraRelevantQ[e_] := AnyTrue[List @@ e, diracAlgebraRelevantQ];

diracReduceMonomial[factors_List] := Module[{current, next, expanded},
  current = flattenIRProductFactors[factors];
  While[True,
    diracValidateMatrixWires[current];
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
  current = Replace[current, IRMatrixElement[space_, indices_, body_] :>
    diracMatrixElement[space, indices, body], {1}];
  expanded = algebraProductTermsSelective[current, diracAlgebraRelevantQ];
  If[
    SameQ[expanded, {current}],
    canonicalizeIRProduct[current],
    canonicalizeIRSum[diracReduceMonomial /@ expanded]
  ]
];

diracReduceExpression[trace : IRTrace[space_, body_]] :=
  If[MatchQ[$cliffordBackend, _FORMBackend],
    algebraCheck[formReduceClosedCliffordNetwork[trace, $cliffordBackend]],
    cliffordTrace[space, body]];
diracReduceExpression[IRMatrixElement[space_, indices_List, body_]] :=
  If[MatchQ[$cliffordBackend, _FORMBackend],
    diracReduceFORMProductComponents[{IRMatrixElement[space, indices, body]}],
    diracMatrixElement[space, indices, body]];
diracReduceExpression[IRNCProduct[space_, factors_List]] /;
    algebraSpaceKind[space] === "Clifford" :=
  cliffordPolynomialExpression[cliffordNormalPolynomial[
    cliffordPolynomial[IRNCProduct[space, factors], space], space], space];
diracReduceProductComponents[factors_List] := Module[{flat, components, reduced},
  If[MatchQ[$cliffordBackend, _FORMBackend],
    Return[diracReduceFORMProductComponents[factors]]];
  flat = flattenIRProductFactors[factors];
  flat = flattenIRProductFactors[
    (If[MatchQ[#, _IRMatrixElement | _IRTrace], #, diracReduceExpression[#]] &) /@ flat
  ];
  components = algebraProductIndexComponents[flat];
  reduced = Map[Function[positions, With[{block = flat[[positions]]},
    If[AnyTrue[block, diracAlgebraRelevantQ],
      (* Distribute and contract only this connected index network. Close
         its newly generated Lorentz contractions BEFORE restoring scalar
         denominators, measures and independent contraction components. *)
      algebraCheck[ReduceLorentzAlgebraIR[canonicalizeIRSum[
        diracReduceMonomial /@ algebraProductTermsSelective[block,
          Function[term, diracAlgebraRelevantQ[term] || algebraIndices[term] =!= {}]]
      ]]],
      canonicalizeIRProduct[block]
    ]
  ]], components];
  canonicalizeIRProduct[reduced]
];
diracReduceExpression[IRProduct[factors_List]] := diracReduceProductComponents[factors];
diracReduceExpression[IRSum[terms_List]] := canonicalizeIRSum[diracReduceExpression /@ terms];
diracReduceExpression[t_IRTensor] /; algebraSpaceKind[algebraTensorSpace[t]] === "Clifford" :=
  cliffordPolynomialExpression[cliffordPolynomial[t, algebraTensorSpace[t]], algebraTensorSpace[t]];
diracReduceExpression[e_] := algebraMapChildren[diracReduceExpression, e];

Options[ReduceDiracAlgebraIR] = {"CliffordBackend" -> None};
ReduceDiracAlgebraIR[expression_, OptionsPattern[]] := Catch[Block[
 {$cliffordTraceCache = <||>, $cliffordBackend = OptionValue["CliffordBackend"]},
 Module[{prepared, reduced},
  If[$cliffordBackend =!= None, algebraCheck[formBackendValidation[$cliffordBackend]]];
  prepared = diracPrepareExpression[algebraCheck[resolveAlgebraIRBindings[expression]]];
  (* Validate the complete factored type before splitting independent networks.
     Validating each trace alone would accept a sum of incompatible free-index
     types. This check neither distributes alternatives nor evaluates traces. *)
  If[MatchQ[$cliffordBackend, _FORMBackend], algebraIndexSignature[prepared]];
  reduced = diracReduceExpression[prepared];
  (* diracMatrixElement already returns PBW-normal words with scalar
     coefficients distributed outside the matrix element. Do not re-embed an
     algebraic sum into one matrix body: that would mix alternative monomials
     and make their free-index occurrences appear simultaneous downstream. *)
  If[MatchQ[reduced, _IRMatrixElement],
    reduced = If[MatchQ[$cliffordBackend, _FORMBackend],
      diracReduceFORMProductComponents[{reduced}], diracReduceMonomial[{reduced}]]];
  canonicalizeIR[reduced]
]], algebraFailureTag];
