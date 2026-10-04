(* Shared algebra infrastructure. Mathematical expressions and declaration
   metadata are distinct: a reducer must not recurse through an algebra-space
   declaration as though its metadata were extra tensor factors. *)

ClearAll[
  algebraFail, algebraCheck, algebraSpaceData, algebraSpaceKind,
  algebraTensorRole, algebraTensorSpace, algebraMapChildren, algebraIndices,
  algebraIndexKey, algebraSameIndexQ, algebraIndexPairQ, algebraIndexCount,
  algebraReplaceIndex, algebraContractTwoIndexTensor,
  algebraIdentityTensor, algebraMetricTensor,
  algebraVectorTensor, algebraTermData, algebraPowerData,
  algebraMergeableScalarQ, algebraProductTerms, algebraProductTermsSelective,
  algebraExpandProducts, algebraProductIndexComponents,
  algebraFreeIndexSignature, algebraIndexSignature, algebraIndexProductSignature,
  flattenIRSumTerms, flattenIRProductFactors, flattenIRNCFactors,
  canonicalizeIR, canonicalizeIRSum, canonicalizeIRProduct, canonicalizeIRProductValue,
  canonicalizeIRNCProduct, canonicalizeIRPower, alphaRenameAlgebraIR,
  algebraBindingRules, resolveAlgebraIRBindings, CanonicalizeAlgebraIR,
  ReduceAlgebraIR
];

algebraFail[tag_, data_Association] := Throw[Failure[tag, data], algebraFailureTag];
algebraCheck[expression_] := Module[{failure},
  If[FreeQ[expression, _Failure | $Failed], Return[expression]];
  failure = FirstCase[expression, f_Failure :> f, None, {0, Infinity}];
  If[FailureQ[failure], Throw[failure, algebraFailureTag]];
  If[! FreeQ[expression, $Failed],
    algebraFail["FailedAlgebraInput", <|"Expression" -> expression|>]];
  expression
];
(* An algebra space is referenced by its name. The declaring model registers
   its declaration once; expressions never carry a copy of it. *)
$algebraSpaceDeclarations = <||>;
DeclareAlgebraSpace[name_String, data_Association] := Which[
  ! KeyExistsQ[$algebraSpaceDeclarations, name],
    AssociateTo[$algebraSpaceDeclarations, name -> data]; IRAlgebraSpace[name],
  $algebraSpaceDeclarations[name] === data, IRAlgebraSpace[name],
  True, Failure["ConflictingAlgebraSpaceDeclaration", <|"Space" -> name|>]];
DeclareAlgebraSpace[___] := Failure["AlgebraSpaceNameAndDeclarationRequired", <||>];
algebraSpaceData[IRAlgebraSpace[name_String]] /; KeyExistsQ[$algebraSpaceDeclarations, name] :=
  $algebraSpaceDeclarations[name];
algebraSpaceData[space_] := algebraFail["UndeclaredAlgebraSpace", <|"Space" -> space|>];
algebraSpaceKind[space_IRAlgebraSpace] := Lookup[algebraSpaceData[space], "AlgebraKind", None];
algebraSpaceKind[_] := None;
algebraTensorRole[IRTensor[_, _List, _List, data_Association]] :=
  Lookup[data, "AlgebraRole", None];
algebraTensorRole[_] := None;
algebraTensorSpace[IRTensor[_, _List, _List, data_Association]] :=
  Lookup[data, "AlgebraSpace", Lookup[data, "TensorSpace", None]];

algebraMapChildren[_, e : (_IRAlgebraSpace | _IRIndex | _IRMomentum |
    _IRExternalVector | _IRScalarParameter | _IRScalar | _IRPolePrescription)] := e;
algebraMapChildren[f_, IRTensor[id_, indices_List, arguments_List, data_Association]] :=
  IRTensor[id, indices, f /@ arguments, data];
algebraMapChildren[f_, IRNCProduct[space_, factors_List]] := IRNCProduct[space, f /@ factors];
algebraMapChildren[f_, IRTrace[space_, body_]] := IRTrace[space, f[body]];
algebraMapChildren[f_, IRMatrixElement[space_, indices_List, body_]] :=
  IRMatrixElement[space, indices, f[body]];
algebraMapChildren[_, e_?AtomQ] := e;
algebraMapChildren[f_, e_Association] := Map[f, e];
algebraMapChildren[f_, e_] := Map[f, e];

(* Indices occurring in the expression, not copies in tensor definitions or
   representation metadata. Variance remains separate from wire identity. *)
algebraIndices[index_IRIndex] := {index};
algebraIndices[_IRAlgebraSpace | _IRMomentum | _IRExternalVector |
  _IRScalarParameter | _IRScalar | _IRPolePrescription] := {};
algebraIndices[IRTensor[_, indices_List, arguments_List, _Association]] :=
  Join[indices, Flatten[algebraIndices /@ arguments, 1]];
algebraIndices[IRBoundExpression[body_, _List]] := algebraIndices[body];
algebraIndices[IRNCProduct[_, factors_List]] := Flatten[algebraIndices /@ factors, 1];
algebraIndices[IRTrace[_, body_]] := algebraIndices[body];
algebraIndices[IRMatrixElement[_, indices_List, body_]] := Join[indices, algebraIndices[body]];
algebraIndices[e_?AtomQ] := {};
algebraIndices[e_Association] := Flatten[algebraIndices /@ Values[e], 1];
algebraIndices[e_] := Flatten[algebraIndices /@ (List @@ e), 1];
algebraIndexKey[IRIndex[id_, space_, _, owner_]] := {id, space, owner};
algebraSameIndexQ[a_IRIndex, b_IRIndex] := SameQ[algebraIndexKey[a], algebraIndexKey[b]];
algebraSameIndexQ[_, _] := False;
algebraIndexPairQ[a_IRIndex, b_IRIndex] := algebraSameIndexQ[a, b] &&
  (Lookup[algebraSpaceData[a[[2]]], "IndexConvention", "Variance"] === "ComponentLabels" ||
    MemberQ[{{"Up", "Down"}, {"Down", "Up"}}, {a[[3]], b[[3]]}]);
algebraIndexPairQ[_, _] := False;
algebraIndexCount[expression_, index_IRIndex] :=
  Count[algebraIndices[expression], other_IRIndex /; algebraSameIndexQ[other, index]];
algebraReplaceIndex[expression_, from_IRIndex, to_IRIndex] :=
  expression /. index_IRIndex /; algebraSameIndexQ[index, from] :>
    IRIndex[to[[1]], to[[2]], index[[3]], to[[4]]];

algebraIdentityTensor[space_, left_, right_] := IRTensor[
  "IdentityTensor", {left, right}, {},
  <|"AlgebraRole" -> "IdentityTensor", "AlgebraSpace" -> space,
    "MatrixSlots" -> {1, 2}|>
];
algebraMetricTensor[space_, left_, right_] := IRTensor[
  "MetricTensor", {left, right}, {},
  <|"AlgebraRole" -> "Metric", "TensorSpace" -> space|>
];
algebraVectorTensor[space_, vector_, index_] := IRTensor[
  "VectorComponent", {index}, {vector},
  <|"AlgebraRole" -> "VectorComponent", "TensorSpace" -> space,
    "ArgumentStructure" -> {"Linear"}|>
];

(* Contract an explicitly declared metric/identity, rejecting ambiguous wires.
   Removing one tensor is the strictly decreasing measure of this step. *)
algebraContractTwoIndexTensor[factors_List, position_Integer, space_, traceValue_] :=
 Module[{indices, rest, left, right, leftUses, rightUses, from, to, uses},
  indices = factors[[position, 2]];
  If[! MatchQ[indices, {_IRIndex, _IRIndex}] ||
      ! AllTrue[indices, SameQ[#[[2]], space] &],
    algebraFail["InvalidTwoIndexTensor", <|"Tensor" -> factors[[position]]|>]];
  {left, right} = indices;
  rest = Delete[factors, position];
  leftUses = Select[algebraIndices[rest], algebraSameIndexQ[#, left] &];
  rightUses = Select[algebraIndices[rest], algebraSameIndexQ[#, right] &];
  If[algebraSameIndexQ[left, right],
    If[leftUses =!= {} || ! algebraIndexPairQ[left, right],
      algebraFail["InvalidIndexTrace", <|"Indices" -> indices|>]];
    If[MissingQ[traceValue],
      algebraFail["AlgebraTraceDimensionRequired", <|"Space" -> space|>]];
    Return[Append[rest, If[MatchQ[traceValue, _IRScalar], traceValue, IRScalar[traceValue]]]]
  ];
  If[Length[leftUses] > 1 || Length[rightUses] > 1,
    algebraFail["AmbiguousIndexContraction", <|"Indices" -> indices,
      "OccurrenceCounts" -> {Length[leftUses] + 1, Length[rightUses] + 1}|>]];
  If[leftUses === {} && rightUses === {}, Return[factors]];
  {from, to, uses} = If[leftUses =!= {}, {left, right, leftUses}, {right, left, rightUses}];
  If[! algebraIndexPairQ[from, First[uses]],
    algebraFail["IndexVarianceMismatch", <|"Indices" -> {from, First[uses]}|>]];
  (* A metric/identity contraction is not a binding alias. The surviving
     occurrence inherits the other tensor leg's variance, e.g.
     g_(mu nu) gamma^mu = gamma_nu. Binding resolution separately preserves
     occurrence variance because it does not insert a metric. *)
  rest /. index_IRIndex /; algebraSameIndexQ[index, from] :>
    IRIndex[to[[1]], to[[2]], to[[3]], to[[4]]]
];

flattenIRSumTerms[terms_List] := FixedPoint[
  Flatten[Replace[#, IRSum[nested_List] :> nested, {1}], 1] &, terms];
flattenIRProductFactors[factors_List] := FixedPoint[
  Flatten[Replace[#, IRProduct[nested_List] :> nested, {1}], 1] &, factors];
flattenIRNCFactors[space_, factors_List] := FixedPoint[
  Flatten[Replace[#, IRNCProduct[space, nested_List] :> nested, {1}], 1] &, factors];

algebraTermData[IRScalar[value_]] := {value, IRScalar[1]};
algebraTermData[IRProduct[factors_List]] := {
  Times @@ Cases[factors, IRScalar[value_] :> value],
  canonicalizeIRProduct[DeleteCases[factors, _IRScalar]]
};
algebraTermData[term_] := {1, term};

canonicalizeIRSum[terms_List] := Module[{data, combined},
  algebraCheck[terms];
  data = algebraTermData /@ flattenIRSumTerms[terms];
  combined = Map[
    (* A singleton group is not an addition. Expanding its coefficient
       would undo selective distribution even in a color-free product. *)
    canonicalizeIRProduct[{IRScalar[If[Length[#] === 1,
      #[[1, 1]], Expand[Total[#[[All, 1]]]]]], #[[1, 2]]}] &,
    GatherBy[data, Last]];
  combined = Sort[DeleteCases[combined, IRScalar[0]]];
  Switch[Length[combined], 0, IRScalar[0], 1, First[combined], _, IRSum[combined]]
];

(* Combine integer powers of scalar algebra only. Measures, distributions,
   indexed tensors and matrix factors must retain their occurrences. *)
algebraMergeableScalarQ[_IRScalarProduct | _IRPropagatorDenominator |
  _IRScalarPropagatorDenominator] := True;
algebraMergeableScalarQ[t_IRTensor] :=
  t[[2]] === {} && MemberQ[{"LinearDenominator", "ScalarDenominator"}, algebraTensorRole[t]];
algebraMergeableScalarQ[_] := False;
algebraPowerData[IRPower[base_, exponent_]] := With[
  {n = Replace[exponent, IRScalar[value_] :> value]},
  If[IntegerQ[n] && algebraMergeableScalarQ[base], {base, n}, None]
];
algebraPowerData[base_] := If[algebraMergeableScalarQ[base], {base, 1}, None];

canonicalizeIRProduct[factors_List] := canonicalizeIRProductValue[factors];

canonicalizeIRProductValue[factors_List] := Module[
  {flat, coefficient, others, powers, remaining, combined},
  algebraCheck[factors];
  flat = flattenIRProductFactors[factors];
  Scan[If[MatchQ[#, IRPower[IRScalar[0], _]],
    canonicalizeIRPower[#[[1]], #[[2]]]] &, flat];
  coefficient = Times @@ Cases[flat, IRScalar[value_] :> value];
  If[coefficient === 0, Return[IRScalar[0]]];
  others = DeleteCases[flat, _IRScalar];
  powers = DeleteCases[algebraPowerData /@ others, None];
  remaining = Select[others, algebraPowerData[#] === None &];
  (* A positive and a negative power may cancel only after the base has been
     shown nonzero.  In particular a declared null scalar product must reach
     Lorentz reduction before its inverse can be diagnosed as undefined. *)
  combined = Join[remaining, Flatten[
    Function[group,
      With[{base = group[[1, 1]], exponents = group[[All, 2]]},
        If[Min[exponents] < 0 && Max[exponents] > 0,
          {canonicalizeIRPower[base, Total[Select[exponents, # > 0 &]]],
            canonicalizeIRPower[base, Total[Select[exponents, # < 0 &]]]},
          {canonicalizeIRPower[base, Total[exponents]]}]
      ]
    ] /@ GatherBy[powers, First], 1]];
  combined = DeleteCases[combined, IRScalar[1]];
  combined = Join[If[coefficient === 1, {}, {IRScalar[coefficient]}], Sort[combined]];
  Switch[Length[combined], 0, IRScalar[1], 1, First[combined], _, IRProduct[combined]]
];

canonicalizeIRPower[base_, exponent_] := Module[{n},
  algebraCheck[{base, exponent}];
  n = Replace[exponent, IRScalar[value_] :> value];
  Which[
    base === IRScalar[0] && NumberQ[n] && TrueQ[n <= 0],
      algebraFail["UndefinedIRPower", <|"Base" -> base, "Exponent" -> exponent|>],
    n === 0, IRScalar[1],
    n === 1, base,
    MatchQ[base, IRScalar[_]] && (IntegerQ[n] || MatchQ[exponent, _IRScalar]),
      IRScalar[base[[1]]^n],
    True, IRPower[base, If[IntegerQ[n], n, exponent]]
  ]
];

canonicalizeIRNCProduct[space_, factors_List] := Module[{flat, coefficient, word},
  algebraCheck[factors];
  flat = flattenIRNCFactors[space, factors];
  coefficient = Times @@ Cases[flat, IRScalar[value_] :> value];
  If[coefficient === 0, Return[IRScalar[0]]];
  word = DeleteCases[flat, _IRScalar];
  If[coefficient === 1, IRNCProduct[space, word],
    canonicalizeIRProduct[{IRScalar[coefficient], IRNCProduct[space, word]}]]
];

canonicalizeIR[IRSum[terms_List]] := canonicalizeIRSum[canonicalizeIR /@ terms];
canonicalizeIR[IRProduct[factors_List]] := canonicalizeIRProduct[canonicalizeIR /@ factors];
canonicalizeIR[IRNCProduct[space_, factors_List]] :=
  canonicalizeIRNCProduct[space, canonicalizeIR /@ factors];
canonicalizeIR[IRPower[base_, exponent_]] :=
  canonicalizeIRPower[canonicalizeIR[base], canonicalizeIR[exponent]];
canonicalizeIR[IRExp[argument_]] := With[{value = canonicalizeIR[argument]},
  If[MatchQ[value, _IRScalar], IRScalar[Exp[value[[1]]]], IRExp[value]]];
canonicalizeIR[IRScalar[value_]] := IRScalar[value];
canonicalizeIR[integral_IRDeclaredIntegral] := With[
  {value = algebraMapChildren[canonicalizeIR, integral]},
  If[value[[3]] === IRScalar[0], IRScalar[0], value]];
(* IRScalar[0] also stands for the zero vector (an empty momentum sum or a
   transverse component fixed to zero); a bilinear form vanishes on it. *)
canonicalizeIR[IRScalarProduct[space_, left_, right_]] := With[
  {l = canonicalizeIR[left], r = canonicalizeIR[right]},
  If[l === IRScalar[0] || r === IRScalar[0], IRScalar[0], IRScalarProduct[space, l, r]]];
canonicalizeIR[e_] := algebraMapChildren[canonicalizeIR, e];

(* Distributivity within one mathematical expression. This is never used to
   identify or combine distinct assembly realizations. *)
algebraProductTerms[factors_List] := Fold[
  Function[{prefixes, factor},
    If[MatchQ[factor, IRSum[_List]],
      Flatten[Map[Function[prefix, Append[prefix, #] & /@ factor[[1]]], prefixes], 1],
      Append[#, factor] & /@ prefixes]],
  {{}}, factors
];

(* Distribute only sums that can participate in the current algebraic
   subsystem.  Sums certified irrelevant by expandQ remain factored, so an
   unrelated scalar/additive structure does not acquire a Cartesian product
   merely because another factor carries color, Clifford or Lorentz data. *)
algebraProductTermsSelective[factors_List, expandQ_] := Fold[
  Function[{prefixes, factor},
    If[
      MatchQ[factor, IRSum[_List]] && TrueQ[expandQ[factor]],
      Flatten[
        Map[
          Function[prefix, Append[prefix, #] & /@ factor[[1]]],
          prefixes
        ],
        1
      ],
      Append[#, factor] & /@ prefixes
    ]
  ],
  {{}},
  factors
];
algebraExpandProducts[IRProduct[factors_List]] := canonicalizeIRSum[
  canonicalizeIRProduct /@ algebraProductTerms[algebraExpandProducts /@ factors]];
algebraExpandProducts[IRSum[terms_List]] := canonicalizeIRSum[algebraExpandProducts /@ terms];
algebraExpandProducts[e_] := algebraMapChildren[algebraExpandProducts, e];

(* Connected components of the actual index-incidence graph. A factor is a
   vertex, and occurrences of the same (label, space, owner) wire link factors.
   Star edges suffice; no clique or distributive term product is built.
   Components share no contraction index, so their reductions can be factored. *)
algebraProductIndexComponents[factors_List] := Module[{incidences, wires, edges},
  If[factors === {}, Return[{}, Module]];
  incidences = Flatten[MapIndexed[Function[{factor, position},
    ({#, First[position]} &) /@
      DeleteDuplicates[algebraIndexKey /@ algebraIndices[factor]]
  ], factors], 1];
  wires = GatherBy[incidences, First];
  edges = Flatten[Map[Function[wire,
    With[{positions = DeleteDuplicates[Last /@ wire]},
      (UndirectedEdge[First[positions], #] &) /@ Rest[positions]
    ]
  ], wires], 1];
  SortBy[Sort /@ ConnectedComponents[Graph[Range[Length[factors]], edges]], First]
];

(* A factored expression has a free-index type even when its alternatives
   contain different dummy contractions. Check that type recursively, without
   forming the Cartesian product of sums. Bound wires may be reused between
   alternatives, but not between simultaneously multiplied factors. This is
   needed before sending an Einstein-index expression to an external algebra
   engine: such engines cannot diagnose a third or fourth use of a wire for us. *)
algebraFreeIndexSignature[indices_List] := Sort[Map[Function[index,
  {algebraIndexKey[index], If[
    Lookup[algebraSpaceData[index[[2]]], "IndexConvention", "Variance"] ===
      "ComponentLabels", None, index[[3]]]}], indices]];

algebraIndexProductSignature[parts_List] := Module[
  {free, bound, groups, pairs, freeKeys},
  free = Flatten[Lookup[parts, "Free", {}], 1];
  bound = Flatten[Lookup[parts, "Bound", {}], 1];
  freeKeys = algebraIndexKey /@ free;
  If[! DuplicateFreeQ[bound] || Intersection[bound, freeKeys] =!= {},
    algebraFail["RepeatedBoundIndexScope", <|"BoundIndices" -> bound,
      "FreeIndices" -> freeKeys|>]];
  groups = GatherBy[free, algebraIndexKey];
  If[AnyTrue[groups, Length[#] > 2 &],
    algebraFail["AmbiguousFactoredIndexContraction", <|
      "OccurrenceCounts" -> ({algebraIndexKey[First[#]], Length[#]} & /@ groups)|>]];
  pairs = Select[groups, Length[#] === 2 &];
  If[! AllTrue[pairs, algebraIndexPairQ[#[[1]], #[[2]]] &],
    algebraFail["FactoredIndexVarianceMismatch", <|"Indices" -> pairs|>]];
  <|"Free" -> Flatten[Select[groups, Length[#] === 1 &], 1],
    "Bound" -> Join[bound, algebraIndexKey[First[#]] & /@ pairs],
    "Zero" -> AnyTrue[parts, TrueQ[#["Zero"]] &]|>
];

algebraIndexSignature[index_IRIndex] :=
  <|"Free" -> {index}, "Bound" -> {}, "Zero" -> False|>;
algebraIndexSignature[IRScalar[value_]] :=
  <|"Free" -> {}, "Bound" -> {}, "Zero" -> SameQ[value, 0]|>;
algebraIndexSignature[_IRAlgebraSpace | _IRMomentum | _IRExternalVector |
    _IRScalarParameter | _IRPolePrescription] :=
  <|"Free" -> {}, "Bound" -> {}, "Zero" -> False|>;
algebraIndexSignature[IRSum[terms_List]] := Module[{parts, nonzero, signatures},
  parts = algebraIndexSignature /@ terms;
  nonzero = Select[parts, ! TrueQ[#["Zero"]] &];
  signatures = DeleteDuplicates[algebraFreeIndexSignature[#["Free"]] & /@ nonzero];
  If[Length[signatures] > 1,
    algebraFail["InconsistentAdditiveIndexSignature", <|"Signatures" -> signatures|>]];
  <|"Free" -> If[nonzero === {}, {}, First[nonzero]["Free"]],
    "Bound" -> DeleteDuplicates[Flatten[Lookup[parts, "Bound", {}], 1]],
    "Zero" -> (nonzero === {})|>
];
algebraIndexSignature[IRProduct[factors_List]] :=
  algebraIndexProductSignature[algebraIndexSignature /@ factors];
algebraIndexSignature[IRNCProduct[_, factors_List]] :=
  algebraIndexProductSignature[algebraIndexSignature /@ factors];
algebraIndexSignature[IRTrace[_, body_]] := algebraIndexSignature[body];
algebraIndexSignature[IRMatrixElement[_, indices_List, body_]] :=
  algebraIndexProductSignature[algebraIndexSignature /@ Append[indices, body]];
algebraIndexSignature[IRTensor[_, indices_List, arguments_List, _Association]] :=
  algebraIndexProductSignature[algebraIndexSignature /@ Join[indices, arguments]];
algebraIndexSignature[IRPower[base_, exponent_]] := Module[{signature},
  signature = algebraIndexSignature[base];
  If[signature["Free"] =!= {} || signature["Bound"] =!= {},
    algebraFail["IndexedPowerRequiresExplicitScopes", <|"Base" -> base|>]];
  <|"Free" -> {}, "Bound" -> {}, "Zero" ->
    (TrueQ[signature["Zero"]] && TrueQ[Replace[exponent, IRScalar[n_] :> n] > 0])|>
];
algebraIndexSignature[expression_] := Module[{indices},
  indices = algebraIndices[expression];
  If[indices =!= {},
    algebraFail["UnsupportedFactoredIndexStructure", <|"Head" -> Head[expression]|>]];
  <|"Free" -> {}, "Bound" -> {}, "Zero" -> False|>
];

(* Bindings explicitly identify wires. They may not identify different spaces.
   Preserve each occurrence's variance; an alias is not a metric contraction. *)
algebraBindingRules[expression_] := Module[
  {groups, bindings, pairs, components, representatives, indices, key, representative},
  groups = Cases[expression, IRBoundExpression[_, b_] :> b, {0, Infinity}];
  If[! AllTrue[groups, ListQ], algebraFail["InvalidIndexBindings", <|"Bindings" -> groups|>]];
  bindings = Flatten[groups, 1];
  If[! AllTrue[bindings, MatchQ[#, IRIndexBinding[_IRIndex, _IRIndex]] &],
    algebraFail["InvalidIndexBinding", <|"Bindings" -> bindings|>]];
  pairs = bindings /. IRIndexBinding[left_, right_] :> {left, right};
  If[! AllTrue[pairs, SameQ[#[[1, 2]], #[[2, 2]]] &],
    algebraFail["IndexBindingSpaceMismatch", <|"Pairs" -> pairs|>]];
  If[pairs === {}, Return[{}]];
  components = ConnectedComponents[Graph[
    UndirectedEdge @@@ Map[algebraIndexKey, pairs, {2}]]];
  representatives = Map[Function[component,
    With[{chosen = First@SortBy[component,
        If[MatchQ[#[[3]], _IRFreeIndexOwner], 0, 1] &]},
      (# -> chosen) & /@ component]], components];
  representatives = Association[Flatten[representatives, 1]];
  indices = DeleteDuplicates@Cases[expression, _IRIndex, {0, Infinity}];
  Map[Function[index,
    key = algebraIndexKey[index];
    If[KeyExistsQ[representatives, key],
      representative = representatives[key];
      index -> IRIndex[representative[[1]], index[[2]], index[[3]], representative[[3]]],
      Nothing]], indices]
];

resolveAlgebraIRBindings[expression_] := Catch[Module[{rules, resolved},
  algebraCheck[expression];
  rules = algebraBindingRules[expression];
  resolved = expression /. rules;
  resolved //. IRBoundExpression[body_, _List] :> body
], algebraFailureTag];

(* Rename a complete coupled scope, not its expression and measure separately.
   Variance variants of the same wire receive the same new label. *)
alphaRenameAlgebraIR[expression_] := Module[
  {indices, keys, owners, momenta, keyMap, ownerMap, indexRules, momentumRules},
  indices = DeleteDuplicates@Cases[expression,
    IRIndex[_, _, _, _IRLocalIndexOwner], {0, Infinity}];
  keys = DeleteDuplicates[algebraIndexKey /@ indices];
  owners = DeleteDuplicates[#[[3]] & /@ keys];
  keyMap = Association@MapIndexed[#1 -> First[#2] &, keys];
  ownerMap = Association@MapIndexed[#1 -> IRLocalIndexOwner[First[#2]] &, owners];
  momenta = DeleteDuplicates@Cases[expression,
    IRMomentum[_IRDummyMomentum, _], {0, Infinity}];
  momentumRules = MapIndexed[
    #1 -> IRMomentum[IRDummyMomentum[First[#2]], #1[[2]]] &, momenta];
  (* Build concrete rules before traversing Associations. ReplaceAll may leave
     a delayed RHS unevaluated inside an Association value; such a RHS must not
     retain lookups into this Module's renaming tables. *)
  indexRules = Map[Function[index,
    index -> IRIndex[keyMap[algebraIndexKey[index]], index[[2]], index[[3]],
      ownerMap[index[[4]]]]], indices];
  expression /. Join[indexRules, momentumRules]
];

CanonicalizeAlgebraIR[expression_] := Catch[
  algebraCheck[expression];
  canonicalizeIR[alphaRenameAlgebraIR[canonicalizeIR[expression]]], algebraFailureTag
];

(* Local rewrites may expose contractions in another subsystem, including
   inside explicitly defined elements. Keep the global fixed point; reduce
   intermediate size rather than assuming a model-independent one-pass DAG.
   Dummy names remain scoped by the caller's coupled canonicalization. *)
Options[ReduceAlgebraIR] = {"CliffordBackend" -> None};
ReduceAlgebraIR[expression_, OptionsPattern[]] := Catch[Block[{canonicalizeIRProduct},
  (* Color, Clifford and Lorentz reduction repeatedly encounter the same
     products. Their canonical form depends on the complete factor list,
     including all space declarations. Share it only during this reduction;
     Block restores the ordinary definition on return, Failure or abort. *)
  canonicalizeIRProduct[factors_List] := canonicalizeIRProduct[factors] =
    canonicalizeIRProductValue[factors];
  Module[
    {current, next, backend = OptionValue["CliffordBackend"]},
    If[backend =!= None, algebraCheck[formBackendValidation[backend]]];
    current = algebraCheck[resolveAlgebraIRBindings[expression]];
    While[True,
      next = algebraCheck[ReduceColorAlgebraIR[current]];
      next = algebraCheck[ReduceDiracAlgebraIR[next, "CliffordBackend" -> backend]];
      next = algebraCheck[ReduceLorentzAlgebraIR[next]];
      next = canonicalizeIR[next];
      If[SameQ[current, next], Break[]];
      current = next
    ];
    next
  ]
], algebraFailureTag];
