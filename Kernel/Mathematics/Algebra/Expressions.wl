(* Shared algebra infrastructure. Mathematical expressions and declaration
   metadata are distinct: a reducer must not recurse through an algebra-space
   declaration as though its metadata were extra tensor factors. *)

ClearAll[
  algebraFail, algebraCheck, algebraSpaceData, algebraSpaceKind,
  algebraTensorRole, algebraTensorSpace, algebraMapChildren, algebraIndices, algebraIndicesValue,
  algebraIndexKey, algebraSameIndexQ, algebraIndexPairQ, algebraIndexCount,
  algebraContractTwoIndexTensor,
  algebraIdentityTensor, algebraMetricTensor,
  algebraVectorTensor, algebraTermData, algebraPowerData,
  algebraMergeableScalarQ, algebraProductTermsSelective,
   algebraProductIndexComponents,
  algebraFreeIndexSignature, algebraIndexSignature, algebraIndexProductSignature,
  flattenIRSumTerms, flattenIRProductFactors, flattenIRNCFactors,
  canonicalizeIR, algebraNumericPart, algebraCoefficientSum, canonicalizeIRSum, canonicalizeIRProduct, canonicalizeIRProductValue,
  algebraCanonicalTermData, algebraCanonicalTerm, canonicalizeIRCanonicalSum,
  canonicalizeIRNCProduct, canonicalizeIRPower, alphaRenameAlgebraIR,
  algebraBindingRules, resolveAlgebraIRBindings, CanonicalizeAlgebraIR,
  algebraReducePreparedLoop,
  algebraReduceCachedComponent, algebraReduceProductComponents,
  ReduceAlgebraIR, algebraReduceWeightedSum
];

$algebraComponentReductionCache = None;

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
    AssociateTo[$algebraSpaceDeclarations, name -> data]; <|"SpaceName" -> name|>,
  $algebraSpaceDeclarations[name] === data, <|"SpaceName" -> name|>,
  True, Failure["ConflictingAlgebraSpaceDeclaration", <|"Space" -> name|>]];
DeclareAlgebraSpace[___] := Failure["AlgebraSpaceNameAndDeclarationRequired", <||>];
algebraSpaceData[space:(KeyValuePattern[{"SpaceName" -> name_String}]?(RecordQ["AlgebraSpace"]))] /; KeyExistsQ[$algebraSpaceDeclarations, space["SpaceName"]] :=
  $algebraSpaceDeclarations[name];
algebraSpaceData[space_] := algebraFail["UndeclaredAlgebraSpace", <|"Space" -> space|>];
algebraSpaceKind[space_?(RecordQ["AlgebraSpace"])] := Lookup[algebraSpaceData[space], "AlgebraKind", None];
algebraSpaceKind[_] := None;
algebraTensorRole[(KeyValuePattern[{"Tensor" -> _, "Indices" -> _List, "Arguments" -> _List, "Properties" -> data_Association}]?(RecordQ["Tensor"]))] :=
  Lookup[data, "AlgebraRole", None];
algebraTensorRole[_] := None;
algebraTensorSpace[(KeyValuePattern[{"Tensor" -> _, "Indices" -> _List, "Arguments" -> _List, "Properties" -> data_Association}]?(RecordQ["Tensor"]))] :=
  Lookup[data, "AlgebraSpace", Lookup[data, "TensorSpace", None]];

algebraMapChildren[_, e : ((_?(RecordQ["AlgebraSpace"])) | (_?(RecordQ["Index"])) | (_?(RecordQ["Momentum"])) |
    (_?(RecordQ["ExternalVector"])) | (_?(RecordQ["ScalarParameter"])) | (_?(RecordQ["Scalar"])) | (_?(RecordQ["PolePrescription"])))] := e;
algebraMapChildren[f_, (KeyValuePattern[{"Tensor" -> id_, "Indices" -> indices_List, "Arguments" -> arguments_List, "Properties" -> data_Association}]?(RecordQ["Tensor"]))] :=
  <|"Tensor" -> id, "Indices" -> indices, "Arguments" -> f /@ arguments, "Properties" -> data|>;
algebraMapChildren[f_, (KeyValuePattern[{"AlgebraSpace" -> space_, "OrderedFactors" -> factors_List}]?(RecordQ["NCProduct"]))] := <|"AlgebraSpace" -> space, "OrderedFactors" -> f /@ factors|>;
algebraMapChildren[f_, (KeyValuePattern[{"TraceSpace" -> space_, "Trace" -> body_}]?(RecordQ["Trace"]))] := <|"TraceSpace" -> space, "Trace" -> f[body]|>;
algebraMapChildren[f_, (KeyValuePattern[{"MatrixSpace" -> space_, "Indices" -> indices_List, "Matrix" -> body_}]?(RecordQ["MatrixElement"]))] :=
  <|"MatrixSpace" -> space, "Indices" -> indices, "Matrix" -> f[body]|>;
algebraMapChildren[_, e_?AtomQ] := e;
algebraMapChildren[f_, e_] := Map[f, e];

(* Indices occurring in the expression, not copies in tensor definitions or
   representation metadata. Variance remains separate from wire identity.
   ReduceAlgebraIR temporarily memoizes algebraIndices over this value. *)
algebraIndices[expression_] := algebraIndicesValue[expression];
algebraIndicesValue[index_?(RecordQ["Index"])] := {index};
algebraIndicesValue[(_?(RecordQ["AlgebraSpace"])) | (_?(RecordQ["Momentum"])) | (_?(RecordQ["ExternalVector"])) |
  (_?(RecordQ["ScalarParameter"])) | (_?(RecordQ["Scalar"])) | (_?(RecordQ["PolePrescription"]))] := {};
algebraIndicesValue[(KeyValuePattern[{"Tensor" -> _, "Indices" -> indices_List, "Arguments" -> arguments_List, "Properties" -> _Association}]?(RecordQ["Tensor"]))] :=
  Join[indices, Flatten[algebraIndices /@ arguments, 1]];
algebraIndicesValue[(KeyValuePattern[{"Expression" -> body_, "Bindings" -> _List}]?(RecordQ["BoundExpression"]))] := algebraIndices[body];
algebraIndicesValue[(KeyValuePattern[{"AlgebraSpace" -> _, "OrderedFactors" -> factors_List}]?(RecordQ["NCProduct"]))] := Flatten[algebraIndices /@ factors, 1];
algebraIndicesValue[(KeyValuePattern[{"TraceSpace" -> _, "Trace" -> body_}]?(RecordQ["Trace"]))] := algebraIndices[body];
algebraIndicesValue[(KeyValuePattern[{"MatrixSpace" -> _, "Indices" -> indices_List, "Matrix" -> body_}]?(RecordQ["MatrixElement"]))] := Join[indices, algebraIndices[body]];
algebraIndicesValue[_?AtomQ] := {};
algebraIndicesValue[e_Association] := Flatten[algebraIndices /@ Values[e], 1];
algebraIndicesValue[e_] := Flatten[algebraIndices /@ (ExpressionArguments[e]), 1];
algebraIndexKey[(KeyValuePattern[{"IndexLabel" -> id_, "IndexSpace" -> space_, "Variance" -> _, "Scope" -> owner_}]?(RecordQ["Index"]))] := {id, space, owner};
algebraSameIndexQ[a_?(RecordQ["Index"]), b_?(RecordQ["Index"])] := SameQ[algebraIndexKey[a], algebraIndexKey[b]];
algebraSameIndexQ[_, _] := False;
algebraIndexPairQ[a_?(RecordQ["Index"]), b_?(RecordQ["Index"])] := algebraSameIndexQ[a, b] &&
  (Lookup[algebraSpaceData[ObjectPart[a, 2]], "IndexConvention", "Variance"] === "ComponentLabels" ||
    MemberQ[{{"Up", "Down"}, {"Down", "Up"}}, {ObjectPart[a, 3], ObjectPart[b, 3]}]);
algebraIndexPairQ[_, _] := False;
algebraIndexCount[expression_, index_?(RecordQ["Index"])] :=
  Count[algebraIndices[expression], other_?(RecordQ["Index"]) /; algebraSameIndexQ[other, index]];

algebraIdentityTensor[space_, left_, right_] := <|"Tensor" -> "IdentityTensor", "Indices" -> {left, right}, "Arguments" -> {}, "Properties" -> <|"AlgebraRole" -> "IdentityTensor", "AlgebraSpace" -> space,
    "MatrixSlots" -> {1, 2}|>|>;
algebraMetricTensor[space_, left_, right_] := <|"Tensor" -> "MetricTensor", "Indices" -> {left, right}, "Arguments" -> {}, "Properties" -> <|"AlgebraRole" -> "Metric", "TensorSpace" -> space|>|>;
algebraVectorTensor[space_, vector_, index_] := <|"Tensor" -> "VectorComponent", "Indices" -> {index}, "Arguments" -> {vector}, "Properties" -> <|"AlgebraRole" -> "VectorComponent", "TensorSpace" -> space|>|>;

(* Contract an explicitly declared metric/identity, rejecting ambiguous wires.
   Removing one tensor is the strictly decreasing measure of this step. *)
algebraContractTwoIndexTensor[factors_List, position_Integer, space_, traceValue_] :=
 Module[{indices, rest, restIndices, restKeys, flatIndices, flatKeys, left, right, leftKey, rightKey,
    leftUses, rightUses, from, to, uses, fromKey},
  indices = ObjectPart[factors, position, 2];
  If[! MatchQ[indices, {(_?(RecordQ["Index"])), (_?(RecordQ["Index"]))}] ||
      ! AllTrue[indices, SameQ[ObjectPart[#, 2], space] &],
    algebraFail["InvalidTwoIndexTensor", <|"Tensor" -> ObjectPart[factors, position]|>]];
  {left, right} = indices;
  {leftKey, rightKey} = algebraIndexKey /@ indices;
  rest = Delete[factors, position];
  (* Each occurrence's wire key is formed once and compared by SameQ. *)
  restIndices = algebraIndices /@ rest;
  restKeys = Map[algebraIndexKey, restIndices, {2}];
  flatIndices = Flatten[restIndices, 1];
  flatKeys = Flatten[restKeys, 1];
  leftUses = Pick[flatIndices, SameQ[#, leftKey] & /@ flatKeys];
  rightUses = Pick[flatIndices, SameQ[#, rightKey] & /@ flatKeys];
  If[SameQ[leftKey, rightKey],
    If[leftUses =!= {} || ! algebraIndexPairQ[left, right],
      algebraFail["InvalidIndexTrace", <|"Indices" -> indices|>]];
    If[MissingQ[traceValue],
      algebraFail["AlgebraTraceDimensionRequired", <|"Space" -> space|>]];
    Return[Append[rest, traceValue]]
  ];
  If[Length[leftUses] > 1 || Length[rightUses] > 1,
    algebraFail["AmbiguousIndexContraction", <|"Indices" -> indices,
      "OccurrenceCounts" -> {Length[leftUses] + 1, Length[rightUses] + 1}|>]];
  If[leftUses === {} && rightUses === {}, Return[factors]];
  {from, to, uses} = If[leftUses =!= {}, {left, right, leftUses}, {right, left, rightUses}];
  If[! algebraIndexPairQ[from, FirstArgument[uses]],
    algebraFail["IndexVarianceMismatch", <|"Indices" -> {from, FirstArgument[uses]}|>]];
  (* A metric/identity contraction is not a binding alias. The surviving
     occurrence inherits the other tensor leg's variance, e.g.
     g_(mu nu) gamma^mu = gamma_nu. Binding resolution separately preserves
     occurrence variance because it does not insert a metric. *)
  (* Only the factor carrying the other occurrence changes. *)
  fromKey = If[from === left, leftKey, rightKey];
  MapAt[
    ReplaceAll[#, index_?(RecordQ["Index"]) /; algebraSameIndexQ[index, from] :>
      <|"IndexLabel" -> ObjectPart[to, 1], "IndexSpace" -> ObjectPart[to, 2], "Variance" -> ObjectPart[to, 3], "Scope" -> ObjectPart[to, 4]|>] &,
    rest,
    Position[restKeys, keys_List /; MemberQ[keys, fromKey], {1}, Heads -> False]]
];

flattenIRSumTerms[terms_List] := FixedPoint[
  Flatten[Replace[#, Inactive[Total][nested_List] :> nested, {1}], 1] &, terms];
flattenIRProductFactors[factors_List] := FixedPoint[
  Flatten[Replace[#, Inactive[Apply][Times, nested_List] :> nested, {1}], 1] &, factors];
flattenIRNCFactors[space_, factors_List] := FixedPoint[
  Flatten[Replace[#, (KeyValuePattern[{"AlgebraSpace" -> space, "OrderedFactors" -> nested_List}]?(RecordQ["NCProduct"])) :> nested, {1}], 1] &, factors];

algebraTermData[(value_?ordinaryCoefficientQ)] := {value, (1)};
algebraTermData[Inactive[Apply][Times, factors_List]] := {
  Times @@ Cases[factors, (value_?ordinaryCoefficientQ) :> value],
  canonicalizeIRProduct[DeleteCases[factors, (_?(RecordQ["Scalar"]))]]
};
algebraTermData[term_] := {1, term};

algebraNumericPart[c_Times] /; NumericQ[First[c]] := {First[c], Rest[c]};
algebraNumericPart[c_?NumericQ] := {c, 1};
algebraNumericPart[c_] := {1, c};
(* Numeric multiples of one coefficient add as a multiple, which keeps a
   factored coefficient factored; only distinct ones are expanded to decide
   an exact cancellation. *)
algebraCoefficientSum[coefficients_List] := With[
  {parts = GroupBy[algebraNumericPart /@ coefficients, Last -> First, Total]},
  If[Length[parts] === 1, First[Values[parts]] First[Keys[parts]],
    Expand[Total[KeyValueMap[#1 #2 &, parts]]]]];
canonicalizeIRSum[terms_List] := Module[{data, combined},
  algebraCheck[terms];
  data = algebraTermData /@ flattenIRSumTerms[terms];
  combined = Map[
    canonicalizeIRProduct[{algebraCoefficientSum[ObjectPart[#, All, 1]], ObjectPart[#, 1, 2]}] &,
    GatherBy[data, Last]];
  combined = Sort[DeleteCases[combined, 0]];
  Switch[Length[combined], 0, (0), 1, FirstArgument[combined], _, Inactive[Total][combined]]
];

(* The same merge for terms already in canonical form, as canonicalizeIR
   produces them: a canonical product leads with its ordinary coefficient and
   its other factors are merged and sorted, so the term splits into
   coefficient and key, and the merged term is rebuilt, without
   canonicalizing either product again. *)
algebraCanonicalTermData[Inactive[Apply][Times, factors_List]] := If[ordinaryCoefficientQ[First[factors]],
  {First[factors], If[Length[factors] === 2, Last[factors], Inactive[Apply][Times, Rest[factors]]]},
  {1, Inactive[Apply][Times, factors]}];
algebraCanonicalTermData[(value_?ordinaryCoefficientQ)] := {value, (1)};
algebraCanonicalTermData[term_] := {1, term};
algebraCanonicalTerm[coefficient_, key_] := Which[
  coefficient === 0, (0), key === (1), coefficient, coefficient === 1, key,
  MatchQ[key, Inactive[Apply][Times, _List]], Inactive[Apply][Times, Prepend[ObjectPart[key, 1], coefficient]],
  True, Inactive[Apply][Times, {coefficient, key}]];
canonicalizeIRCanonicalSum[terms_List] := Module[{combined},
  algebraCheck[terms];
  combined = Map[algebraCanonicalTerm[algebraCoefficientSum[ObjectPart[#, All, 1]], ObjectPart[#, 1, 2]] &,
    GatherBy[algebraCanonicalTermData /@ flattenIRSumTerms[terms], Last]];
  combined = Sort[DeleteCases[combined, 0]];
  Switch[Length[combined], 0, (0), 1, FirstArgument[combined], _, Inactive[Total][combined]]
];

(* Combine integer powers of scalar algebra only. Measures, distributions,
   indexed tensors and matrix factors must retain their occurrences. *)
algebraMergeableScalarQ[(_?(RecordQ["ScalarProduct"])) | (_?(RecordQ["PropagatorDenominator"])) |
  (_?(RecordQ["ScalarPropagatorDenominator"]))] := True;
algebraMergeableScalarQ[t_?(RecordQ["Tensor"])] :=
  ObjectPart[t, 2] === {} && MemberQ[{"LinearDenominator", "ScalarDenominator"}, algebraTensorRole[t]];
algebraMergeableScalarQ[_] := False;
algebraPowerData[Inactive[Power][base_, exponent_]] := With[
  {n = Replace[exponent, (value_?ordinaryCoefficientQ) :> value]},
  If[IntegerQ[n] && algebraMergeableScalarQ[base], {base, n}, None]
];
algebraPowerData[base_] := If[algebraMergeableScalarQ[base], {base, 1}, None];

(* ReduceAlgebraIR temporarily memoizes canonicalizeIRProduct over this value. *)
canonicalizeIRProduct[factors_List] := canonicalizeIRProductValue[factors];

canonicalizeIRProductValue[factors_List] := Module[
  {flat, exponentials, coefficient, others, powers, remaining, combined},
  algebraCheck[factors];
  flat = flattenIRProductFactors[factors];
  (* Scalar exponentials commute. Combine the complete phase before any
     asymptotic operation, including phases from different physical factors. *)
  exponentials = Cases[flat, (_?(RecordQ["Exp"]))];
  If[Length[exponentials] > 1,
    flat = Append[DeleteCases[flat, (_?(RecordQ["Exp"]))],
      canonicalizeIR[Inactive[Exp][canonicalizeIRSum[FirstArgument /@ exponentials]]]]];
  Scan[If[MatchQ[#, Inactive[Power][0, _]],
    canonicalizeIRPower[ObjectPart[#, 1], ObjectPart[#, 2]]] &, flat];
  coefficient = Times @@ Cases[flat, (value_?ordinaryCoefficientQ) :> value];
  If[coefficient === 0, Return[(0)]];
  others = DeleteCases[flat, (_?(RecordQ["Scalar"]))];
  powers = DeleteCases[algebraPowerData /@ others, None];
  remaining = Select[others, algebraPowerData[#] === None &];
  (* A positive and a negative power may cancel only after the base has been
     shown nonzero.  In particular a declared null scalar product must reach
     Lorentz reduction before its inverse can be diagnosed as undefined. *)
  combined = Join[remaining, Flatten[
    Function[group,
      With[{base = ObjectPart[group, 1, 1], exponents = ObjectPart[group, All, 2]},
        If[Min[exponents] < 0 && Max[exponents] > 0,
          {canonicalizeIRPower[base, Total[Select[exponents, # > 0 &]]],
            canonicalizeIRPower[base, Total[Select[exponents, # < 0 &]]]},
          {canonicalizeIRPower[base, Total[exponents]]}]
      ]
    ] /@ GatherBy[powers, FirstArgument], 1]];
  combined = DeleteCases[combined, 1];
  combined = Join[If[coefficient === 1, {}, {(coefficient)}], Sort[combined]];
  Switch[Length[combined], 0, (1), 1, FirstArgument[combined], _, Inactive[Apply][Times, combined]]
];

canonicalizeIRPower[base_, exponent_] := Module[{n},
  algebraCheck[{base, exponent}];
  n = Replace[exponent, (value_?ordinaryCoefficientQ) :> value];
  Which[
    base === (0) && NumberQ[n] && TrueQ[n <= 0],
      algebraFail["UndefinedIRPower", <|"Base" -> base, "Exponent" -> exponent|>],
    n === 0, (1),
    n === 1, base,
    MatchQ[base, (_?ordinaryCoefficientQ)] && (IntegerQ[n] || MatchQ[exponent, (_?(RecordQ["Scalar"]))]),
      (base^n),
    True, Inactive[Power][base, If[IntegerQ[n], n, exponent]]
  ]
];

canonicalizeIRNCProduct[space_, factors_List] := Module[{flat, coefficient, word},
  algebraCheck[factors];
  flat = flattenIRNCFactors[space, factors];
  coefficient = Times @@ Cases[flat, (value_?ordinaryCoefficientQ) :> value];
  If[coefficient === 0, Return[(0)]];
  word = DeleteCases[flat, (_?(RecordQ["Scalar"]))];
  If[coefficient === 1, <|"AlgebraSpace" -> space, "OrderedFactors" -> word|>,
    canonicalizeIRProduct[{(coefficient), <|"AlgebraSpace" -> space, "OrderedFactors" -> word|>}]]
];

canonicalizeIR[Inactive[Total][terms_List]] := canonicalizeIRCanonicalSum[canonicalizeIR /@ terms];
canonicalizeIR[Inactive[Apply][Times, factors_List]] := canonicalizeIRProduct[canonicalizeIR /@ factors];
canonicalizeIR[(KeyValuePattern[{"AlgebraSpace" -> space_, "OrderedFactors" -> factors_List}]?(RecordQ["NCProduct"]))] :=
  canonicalizeIRNCProduct[space, canonicalizeIR /@ factors];
canonicalizeIR[Inactive[Power][base_, exponent_]] :=
  canonicalizeIRPower[canonicalizeIR[base], canonicalizeIR[exponent]];
canonicalizeIR[Inactive[Exp][argument_]] := With[{value = canonicalizeIR[argument]},
  If[MatchQ[value, (_?(RecordQ["Scalar"]))], (Exp[value]), Inactive[Exp][value]]];
canonicalizeIR[(value_?ordinaryCoefficientQ)] := (value);
(* The ordinary scalar 0 also stands for the zero vector (an empty momentum sum or a
   transverse component fixed to zero); a bilinear form vanishes on it. *)
canonicalizeIR[(KeyValuePattern[{"Metric" -> space_, "LeftVector" -> left_, "RightVector" -> right_}]?(RecordQ["ScalarProduct"]))] := With[
  {l = canonicalizeIR[left], r = canonicalizeIR[right]},
  If[l === (0) || r === (0), (0), <|"Metric" -> space, "LeftVector" -> l, "RightVector" -> r|>]];
canonicalizeIR[e_] := algebraMapChildren[canonicalizeIR, e];

(* Distribute only sums that can participate in the current algebraic
   subsystem.  Sums certified irrelevant by expandQ remain factored, so an
   unrelated scalar/additive structure does not acquire a Cartesian product
   merely because another factor carries color, Clifford or Lorentz data. *)
algebraProductTermsSelective[factors_List, expandQ_] := Fold[
  Function[{prefixes, factor},
    If[
      MatchQ[factor, Inactive[Total][_List]] && TrueQ[expandQ[factor]],
      Flatten[
        Map[
          Function[prefix, Append[prefix, #] & /@ ObjectPart[factor, 1]],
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
(* Connected components of the actual index-incidence graph. A factor is a
   vertex, and occurrences of the same (label, space, owner) wire link factors.
   Star edges suffice; no clique or distributive term product is built.
   Components share no contraction index, so their reductions can be factored. *)
algebraProductIndexComponents[factors_List] := Module[{incidences, wires, edges},
  If[factors === {}, Return[{}, Module]];
  incidences = Flatten[MapIndexed[Function[{factor, position},
    ({#, FirstArgument[position]} &) /@
      DeleteDuplicates[algebraIndexKey /@ algebraIndices[factor]]
  ], factors], 1];
  wires = GatherBy[incidences, FirstArgument];
  edges = Flatten[Map[Function[wire,
    With[{positions = DeleteDuplicates[Last /@ wire]},
      (UndirectedEdge[FirstArgument[positions], #] &) /@ Rest[positions]
    ]
  ], wires], 1];
  SortBy[Sort /@ ConnectedComponents[Graph[Range[Length[factors]], edges]], FirstArgument]
];

(* A factored expression has a free-index type even when its alternatives
   contain different dummy contractions. Check that type recursively, without
   forming the Cartesian product of sums. Bound wires may be reused between
   alternatives, but not between simultaneously multiplied factors. This is
   needed before sending an Einstein-index expression to an external algebra
   engine: such engines cannot diagnose a third or fourth use of a wire for us. *)
algebraFreeIndexSignature[indices_List] := Sort[Map[Function[index,
  {algebraIndexKey[index], If[
    Lookup[algebraSpaceData[ObjectPart[index, 2]], "IndexConvention", "Variance"] ===
      "ComponentLabels", None, ObjectPart[index, 3]]}], indices]];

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
      "OccurrenceCounts" -> ({algebraIndexKey[FirstArgument[#]], Length[#]} & /@ groups)|>]];
  pairs = Select[groups, Length[#] === 2 &];
  If[! AllTrue[pairs, algebraIndexPairQ[ObjectPart[#, 1], ObjectPart[#, 2]] &],
    algebraFail["FactoredIndexVarianceMismatch", <|"Indices" -> pairs|>]];
  <|"Free" -> Flatten[Select[groups, Length[#] === 1 &], 1],
    "Bound" -> Join[bound, algebraIndexKey[FirstArgument[#]] & /@ pairs],
    "Zero" -> AnyTrue[parts, TrueQ[#["Zero"]] &]|>
];

algebraIndexSignature[index_?(RecordQ["Index"])] :=
  <|"Free" -> {index}, "Bound" -> {}, "Zero" -> False|>;
algebraIndexSignature[(value_?ordinaryCoefficientQ)] :=
  <|"Free" -> {}, "Bound" -> {}, "Zero" -> SameQ[value, 0]|>;
algebraIndexSignature[(_?(RecordQ["AlgebraSpace"])) | (_?(RecordQ["Momentum"])) | (_?(RecordQ["ExternalVector"])) |
    (_?(RecordQ["ScalarParameter"])) | (_?(RecordQ["PolePrescription"]))] :=
  <|"Free" -> {}, "Bound" -> {}, "Zero" -> False|>;
algebraIndexSignature[Inactive[Total][terms_List]] := Module[{parts, nonzero, signatures},
  parts = algebraIndexSignature /@ terms;
  nonzero = Select[parts, ! TrueQ[#["Zero"]] &];
  signatures = DeleteDuplicates[algebraFreeIndexSignature[#["Free"]] & /@ nonzero];
  If[Length[signatures] > 1,
    algebraFail["InconsistentAdditiveIndexSignature", <|"Signatures" -> signatures|>]];
  <|"Free" -> If[nonzero === {}, {}, FirstArgument[nonzero]["Free"]],
    "Bound" -> DeleteDuplicates[Flatten[Lookup[parts, "Bound", {}], 1]],
    "Zero" -> (nonzero === {})|>
];
algebraIndexSignature[Inactive[Apply][Times, factors_List]] :=
  algebraIndexProductSignature[algebraIndexSignature /@ factors];
algebraIndexSignature[(KeyValuePattern[{"AlgebraSpace" -> _, "OrderedFactors" -> factors_List}]?(RecordQ["NCProduct"]))] :=
  algebraIndexProductSignature[algebraIndexSignature /@ factors];
algebraIndexSignature[(KeyValuePattern[{"TraceSpace" -> _, "Trace" -> body_}]?(RecordQ["Trace"]))] := algebraIndexSignature[body];
algebraIndexSignature[(KeyValuePattern[{"MatrixSpace" -> _, "Indices" -> indices_List, "Matrix" -> body_}]?(RecordQ["MatrixElement"]))] :=
  algebraIndexProductSignature[algebraIndexSignature /@ Append[indices, body]];
algebraIndexSignature[(KeyValuePattern[{"Tensor" -> _, "Indices" -> indices_List, "Arguments" -> arguments_List, "Properties" -> _Association}]?(RecordQ["Tensor"]))] :=
  algebraIndexProductSignature[algebraIndexSignature /@ Join[indices, arguments]];
algebraIndexSignature[Inactive[Power][base_, exponent_]] := Module[{signature},
  signature = algebraIndexSignature[base];
  If[signature["Free"] =!= {} || signature["Bound"] =!= {},
    algebraFail["IndexedPowerRequiresExplicitScopes", <|"Base" -> base|>]];
  <|"Free" -> {}, "Bound" -> {}, "Zero" ->
    (TrueQ[signature["Zero"]] && TrueQ[Replace[exponent, (n_?ordinaryCoefficientQ) :> n] > 0])|>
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
  groups = Cases[expression, (KeyValuePattern[{"Expression" -> _, "Bindings" -> b_}]?(RecordQ["BoundExpression"])) :> b, {0, Infinity}];
  If[! AllTrue[groups, ListQ], algebraFail["InvalidIndexBindings", <|"Bindings" -> groups|>]];
  bindings = Flatten[groups, 1];
  If[! AllTrue[bindings, MatchQ[#, (KeyValuePattern[{"FromIndex" -> _?(RecordQ["Index"]), "ToIndex" -> _?(RecordQ["Index"])}]?(RecordQ["IndexBinding"]))] &],
    algebraFail["InvalidIndexBinding", <|"Bindings" -> bindings|>]];
  pairs = bindings /. (KeyValuePattern[{"FromIndex" -> left_, "ToIndex" -> right_}]?(RecordQ["IndexBinding"])) :> {left, right};
  If[! AllTrue[pairs, SameQ[ObjectPart[#, 1, 2], ObjectPart[#, 2, 2]] &],
    algebraFail["IndexBindingSpaceMismatch", <|"Pairs" -> pairs|>]];
  If[pairs === {}, Return[{}]];
  components = ConnectedComponents[Graph[
    UndirectedEdge @@@ Map[algebraIndexKey, pairs, {2}]]];
  representatives = Map[Function[component,
    With[{chosen = FirstArgument@SortBy[component,
        If[MatchQ[ObjectPart[#, 3], (_?(RecordQ["FreeIndexOwner"]))], 0, 1] &]},
      (# -> chosen) & /@ component]], components];
  representatives = Association[Flatten[representatives, 1]];
  indices = DeleteDuplicates@Cases[expression, (_?(RecordQ["Index"])), {0, Infinity}];
  Map[Function[index,
    key = algebraIndexKey[index];
    If[KeyExistsQ[representatives, key],
      representative = representatives[key];
      index -> <|"IndexLabel" -> ObjectPart[representative, 1], "IndexSpace" -> ObjectPart[index, 2], "Variance" -> ObjectPart[index, 3], "Scope" -> ObjectPart[representative, 3]|>,
      Nothing]], indices]
];

resolveAlgebraIRBindings[expression_] := Catch[Module[{rules, resolved},
  algebraCheck[expression];
  rules = algebraBindingRules[expression];
  resolved = expression /. rules;
  resolved //. (KeyValuePattern[{"Expression" -> body_, "Bindings" -> _List}]?(RecordQ["BoundExpression"])) :> body
], algebraFailureTag];

(* Reduce a linear family with independent scalar coefficients. Color
   contraction can then combine equal Clifford/Lorentz structures before
   those structures are reduced. Insert the actual scalar IR weights only
   afterwards; they need not be ordinary coefficients themselves. *)
algebraReduceWeightedSum[expressions_List, weights_List, backend_] := Module[
  {markers = Table[Unique["linear", {Temporary}], Length[expressions]], input, reduced, insert},
  input = If[Length[expressions] === 1,
    Inactive[Apply][Times, {FirstArgument[markers], FirstArgument[expressions]}],
    Inactive[Total][MapThread[Inactive[Apply][Times, {#1, #2}] &, {markers, expressions}]]];
  reduced = ReduceAlgebraIR[input, "CliffordBackend" -> backend];
  If[FailureQ[reduced], Return[reduced]];
  If[reduced === 0, Return[(0)]];
  With[{markerPat = Alternatives @@ markers},
    insert[p_?ordinaryCoefficientQ] := If[FreeQ[p, markerPat], p,
      canonicalizeIRSum[MapThread[
        canonicalizeIRProduct[{Coefficient[p, #1], #2}] &, {markers, weights}]]];
    insert[e_] := If[FreeQ[e, markerPat], e, algebraMapChildren[insert, e]];
    canonicalizeIR[insert[reduced]]]
];

(* Rename a complete coupled scope, not its expression and measure separately.
   Variance variants of the same wire receive the same new label. *)
alphaRenameAlgebraIR[expression_] := Module[
  {indices, keys, owners, momenta, keyMap, ownerMap, indexRules, momentumRules},
  indices = DeleteDuplicates@Cases[expression,
    (KeyValuePattern[{"IndexLabel" -> _, "IndexSpace" -> _, "Variance" -> _, "Scope" -> _?(RecordQ["LocalIndexOwner"])}]?(RecordQ["Index"])), {0, Infinity}];
  keys = DeleteDuplicates[algebraIndexKey /@ indices];
  owners = DeleteDuplicates[ObjectPart[#, 3] & /@ keys];
  keyMap = Association@MapIndexed[#1 -> FirstArgument[#2] &, keys];
  ownerMap = Association@MapIndexed[#1 -> <|"LocalScope" -> FirstArgument[#2]|> &, owners];
  momenta = DeleteDuplicates@Cases[expression,
    (KeyValuePattern[{"VectorLabel" -> _?(RecordQ["DummyMomentum"]), "VectorSpace" -> _}]?(RecordQ["Momentum"])), {0, Infinity}];
  momentumRules = MapIndexed[
    #1 -> <|"VectorLabel" -> <|"DummyMomentum" -> FirstArgument[#2]|>, "VectorSpace" -> ObjectPart[#1, 2]|> &, momenta];
  (* Build concrete rules before traversing Associations. ReplaceAll may leave
     a delayed RHS unevaluated inside an Association value; such a RHS must not
     retain lookups into this Module's renaming tables. *)
  indexRules = Map[Function[index,
    index -> <|"IndexLabel" -> keyMap[algebraIndexKey[index]], "IndexSpace" -> ObjectPart[index, 2], "Variance" -> ObjectPart[index, 3], "Scope" -> ownerMap[ObjectPart[index, 4]]|>], indices];
  expression /. Join[indexRules, momentumRules]
];

CanonicalizeAlgebraIR[expression_] := Catch[
  algebraCheck[expression];
  canonicalizeIR[alphaRenameAlgebraIR[canonicalizeIR[expression]]], algebraFailureTag
];

algebraReducePreparedLoop[expression_, backend_] := Module[
  {current = expression, next, iter = 0, changed},
  While[True,
    iter++;
    changed = False;
    next = If[colorAlgebraRelevantQ[current],
      algebraCheck[colorReducePrepared[current]],
      current];
    If[! SameQ[next, current], changed = True];
    If[changed && MatchQ[next, Inactive[Apply][Times, _List]] && ! colorAlgebraRelevantQ[next],
      Return[algebraReduceProductComponents[ObjectPart[next, 1], backend]]];
    If[diracAlgebraRelevantQ[next],
      With[{afterDirac = algebraCheck[diracReducePrepared[next, backend]]},
        If[! SameQ[afterDirac, next], changed = True; next = afterDirac]]];
    If[iter > 1 && ! changed, Break[]];
    If[lorentzNeedsPrepareQ[next] || lorentzAlgebraRelevantQ[next],
      next = algebraCheck[lorentzReducePrepared[next]],
      If[iter === 1 && ! changed, next = canonicalizeIR[next]]];
    If[SameQ[current, next], Break[]];
    current = next
  ];
  next
];

algebraReduceCachedComponent[compExpr_, backend_] := Module[{cacheable, key, reduced},
  cacheable = AssociationQ[$algebraComponentReductionCache] &&
    FreeQ[compExpr, _?(RecordQ["DummyMomentum"])] &&
    algebraIndexSignature[compExpr]["Free"] === {};
  If[cacheable,
    key = If[diracAlgebraRelevantQ[compExpr],
      {alphaRenameAlgebraIR[compExpr], backend},
      alphaRenameAlgebraIR[compExpr]];
    If[KeyExistsQ[$algebraComponentReductionCache, key],
      Return[$algebraComponentReductionCache[key]]]];
  reduced = algebraReducePreparedLoop[compExpr, backend];
  If[cacheable && ! FailureQ[reduced] && algebraIndices[reduced] === {},
    $algebraComponentReductionCache[key] = reduced];
  reduced
];

algebraReduceProductComponents[factors_List, backend_] := Module[
  {flat, comps, scalars = {}, nonColor = {}, color = {}, nonColorRes, colorRes},
  flat = flattenIRProductFactors[factors];
  comps = algebraProductIndexComponents[flat];
  If[Length[comps] <= 1,
    Return[algebraReducePreparedLoop[Inactive[Apply][Times, flat], backend]]];
  Do[
    With[{block = ObjectPart[flat, comp]},
      Which[
        algebraIndices[block] === {} && ! colorAlgebraRelevantQ[block] &&
          ! diracAlgebraRelevantQ[block] && ! lorentzAlgebraRelevantQ[block] &&
          ! lorentzNeedsPrepareQ[block],
          scalars = Join[scalars, block],
        colorAlgebraRelevantQ[block],
          AppendTo[color, If[Length[block] === 1, FirstArgument[block], Inactive[Apply][Times, block]]],
        True,
          AppendTo[nonColor, If[Length[block] === 1, FirstArgument[block], Inactive[Apply][Times, block]]]]],
    {comp, comps}];
  nonColorRes = algebraReduceCachedComponent[#, backend] & /@ nonColor;
  If[MemberQ[nonColorRes, 0],
    Scan[If[MatchQ[#, Inactive[Power][0, _]],
      canonicalizeIRPower[ObjectPart[#, 1], ObjectPart[#, 2]]] &, scalars];
    Return[(0)]];
  colorRes = algebraReduceCachedComponent[#, backend] & /@ color;
  If[MemberQ[colorRes, 0],
    Scan[If[MatchQ[#, Inactive[Power][0, _]],
      canonicalizeIRPower[ObjectPart[#, 1], ObjectPart[#, 2]]] &, scalars];
    Return[(0)]];
  canonicalizeIR[canonicalizeIRProduct[Join[scalars, nonColorRes, colorRes]]]
];

(* Local rewrites may expose contractions in another subsystem, including
   inside explicitly defined elements. Keep the global fixed point; reduce
   intermediate size rather than assuming a model-independent one-pass DAG.
   Dummy names remain scoped by the caller's coupled canonicalization. *)
Options[ReduceAlgebraIR] = {"CliffordBackend" -> None};
ReduceAlgebraIR[expression_, OptionsPattern[]] := Catch[Block[{canonicalizeIRProduct, algebraIndices,
    colorAlgebraRelevantQ, diracAlgebraRelevantQ, lorentzAlgebraRelevantQ},
  (* Color, Clifford and Lorentz reduction repeatedly encounter the same
     products and query the indices of the same factors. Their canonical form
     depends on the complete factor list, including all space declarations.
     Share both only during this reduction; Block restores the ordinary
     definitions on return, Failure or abort. *)
  canonicalizeIRProduct[factors_List] := canonicalizeIRProduct[factors] =
    canonicalizeIRProductValue[factors];
  algebraIndices[e_] := algebraIndices[e] = algebraIndicesValue[e];
  colorAlgebraRelevantQ[e_] := colorAlgebraRelevantQ[e] = colorAlgebraRelevantQValue[e];
  diracAlgebraRelevantQ[e_] := diracAlgebraRelevantQ[e] = diracAlgebraRelevantQValue[e];
  lorentzAlgebraRelevantQ[e_] := lorentzAlgebraRelevantQ[e] = lorentzAlgebraRelevantQValue[e];
  Module[
    {current, backend = OptionValue["CliffordBackend"]},
    If[backend =!= None, algebraCheck[formBackendValidation[backend]]];
    current=algebraCheck[resolveAlgebraIRBindings[expression]];
    Scan[colorValidateTensor,Cases[current,(_?(RecordQ["Tensor"])),{0,Infinity}]];
    If[! FreeQ[current, "LieGeneratorChain"] && ! FreeQ[current, t_?(RecordQ["Tensor"]) /; algebraTensorRole[t] === "LieGeneratorChain"],
      current = colorPrepareExpression[current]];
    If[diracAlgebraRelevantQ[current] || ! FreeQ[current, _?(RecordQ["MatrixElement"])],
      current = diracPrepareExpression[current]];
    algebraIndexSignature[current];
    If[MatchQ[current, Inactive[Apply][Times, _List]],
      algebraReduceProductComponents[ObjectPart[current, 1], backend],
      algebraReducePreparedLoop[current, backend]]
  ]
], algebraFailureTag];
