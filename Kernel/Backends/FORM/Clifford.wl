(* Exact closed-Clifford / symmetric-bilinear adapter. The input remains
   factored until FORM expands each ordered subword; tracen uses the declared
   general dimension after the source word has been reassembled.
   Rational coefficient GCD/collection is deliberately enabled only AFTER
   Clifford and Lorentz contraction. No graph labels, numerical evaluation,
   saved results, or backend-failure fallback enter this transformation. *)
ClearAll[formCliffordContext, formCliffordExecute,
  formCanonicalClosedNetwork, formReduceClosedCliffordNetwork];

If[! AssociationQ[$formCliffordNetworkCache], $formCliffordNetworkCache = <||>];

formCliffordContext[expression_] := Catch[Module[
  {spaces = {}, collect, vectorSpaces, vs, dimension, freeIndices,
   atoms = <||>, vectors = <||>, indices = <||>, scalarSymbols = <||>,
   namesBySymbol = <||>, coefficientAtom, scalarSymbol, atom, vector, index,
   ordinaryScalar, ordinary, ordinaryRender, coefficient, render, slashed,
   component, projector, fail, traceCount = 0, rendered, dim, vlist, ilist, pairRules,
   vectorRules, metricRules, nullVectors, nullRules, dagDefinitions = {},
   dagIndex = 0, bindWord, script},
  fail[tag_, data_: <||>] := algebraFail[tag, data];
  algebraCheck[expression];
  collect[(KeyValuePattern[{"TraceSpace" -> s_, "Trace" -> body_}]?(RecordQ["Trace"]))] := (AppendTo[spaces, s]; collect[body]);
  collect[e_] := (algebraMapChildren[collect, e]; Null);
  collect[expression];
  spaces = DeleteDuplicates[spaces];
  If[spaces === {}, fail["FORMClosedCliffordTraceRequired"]];
  vectorSpaces = DeleteDuplicates[(cliffordSpaceData[#]["VectorSpace"] &) /@ spaces];
  If[Length[vectorSpaces] =!= 1,
    fail["FORMCliffordSharedVectorSpaceRequired", <|"Spaces" -> vectorSpaces|>]];
  vs = FirstArgument[vectorSpaces];
  If[! TrueQ[Lookup[algebraSpaceData[vs], "Symmetric", False]],
    fail["FORMCliffordSymmetricBilinearSpaceRequired", <|"Space" -> vs|>]];
  dimension = Lookup[algebraSpaceData[vs], "Dimension", Missing["NotDeclared"]];
  If[MissingQ[dimension], fail["FORMCliffordDimensionRequired", <|"Space" -> vs|>]];
  freeIndices = algebraIndexSignature[expression]["Free"];
  atom[e_] := If[KeyExistsQ[atoms, e], atoms[e],
    With[{name = "ec" <> ToString[Length[atoms] + 1]},
      AssociateTo[atoms, e -> name]; name]];
  vector[e_] := If[KeyExistsQ[vectors, e], vectors[e],
    With[{name = "ev" <> ToString[Length[vectors] + 1]},
      AssociateTo[vectors, e -> name]; name]];
  index[e_?(RecordQ["Index"])] := Module[{key = algebraIndexKey[e]},
    If[ObjectPart[e, 2] =!= vs, fail["FORMCliffordIndexSpaceMismatch", <|"Index" -> e|>]];
    If[KeyExistsQ[indices, key], ObjectPart[indices[key], 1],
      With[{name = "ei" <> ToString[Length[indices] + 1]},
        AssociateTo[indices, key -> {name, e}]; name]]
  ];
  index[e_] := fail["FORMCliffordIndexRequired", <|"Index" -> e|>];
  Scan[index, freeIndices];
  scalarSymbol[e_] := If[KeyExistsQ[scalarSymbols, e], scalarSymbols[e],
    With[{s = Indexed[coefficientAtom, {Length[scalarSymbols] + 1}]},
      AssociateTo[scalarSymbols, e -> s]; AssociateTo[namesBySymbol, s -> atom[e]]; s]];
  ordinaryScalar[x_Integer] := x;
  ordinaryScalar[x_Rational] := x;
  ordinaryScalar[x_Plus] := Total[ordinaryScalar /@ (ExpressionArguments[x])];
  ordinaryScalar[x_Times] := Times @@ (ordinaryScalar /@ (ExpressionArguments[x]));
  ordinaryScalar[x_Power] /; IntegerQ[ObjectPart[x, 2]] := ordinaryScalar[ObjectPart[x, 1]]^ObjectPart[x, 2];
  ordinaryScalar[x_] := If[FreeQ[x,
      _Real | (_?(RecordQ["Tensor"])) | (_?(RecordQ["Index"])) | (_?(RecordQ["NCProduct"])) | (_?(RecordQ["MatrixElement"])) | (_?(RecordQ["Trace"])) |
      _NonCommutativeMultiply | _Dot | _Failure | _Missing | $Failed | Indeterminate |
      ComplexInfinity | DirectedInfinity[_]], scalarSymbol[(x)],
    fail["FORMExactCommutingScalarRequired", <|"Value" -> HoldForm[x]|>]];
  ordinary[(x_?ordinaryCoefficientQ)] := ordinaryScalar[x];
  ordinary[Inactive[Total][x_List]] := Total[ordinary /@ x];
  ordinary[Inactive[Apply][Times, x_List]] := Times @@ (ordinary /@ x);
  ordinary[e : (KeyValuePattern[{"Metric" -> s_, "LeftVector" -> a_, "RightVector" -> b_}]?(RecordQ["ScalarProduct"]))] := With[
    {r = lorentzScalarProduct[s, a, b]}, If[r === e, scalarSymbol[e], ordinary[r]]];
  ordinary[Inactive[Power][b_, n_Integer]] := With[{base = ordinary[b]},
    If[base === 0 && n <= 0, fail["FORMCliffordZeroDenominator"]]; base^n];
  ordinary[e : ((_?(RecordQ["PropagatorDenominator"])) | (_?(RecordQ["ScalarPropagatorDenominator"])))] :=
    If[algebraIndices[e] === {}, scalarSymbol[e], fail["FORMIndexedScalarDenominator"]];
  ordinary[t_?(RecordQ["Tensor"])] /; ObjectPart[t, 2] === {} &&
      MemberQ[{"LinearDenominator", "ScalarDenominator"}, algebraTensorRole[t]] :=
    If[algebraIndices[ObjectPart[t, 3]] === {}, scalarSymbol[t], fail["FORMIndexedScalarDenominator"]];
  ordinary[e_] := fail["FORMCliffordScalarStructureUnsupported", <|"Expression" -> e|>];
  ordinaryRender[x_Integer] := ToString[x, InputForm];
  ordinaryRender[x_Rational] := "(" <> ToString[x, InputForm] <> ")";
  ordinaryRender[x_] /; KeyExistsQ[namesBySymbol, x] := namesBySymbol[x];
  ordinaryRender[x_Plus] := "(" <> StringRiffle[ordinaryRender /@ (ExpressionArguments[x]), "+"] <> ")";
  ordinaryRender[x_Times] := "(" <> StringRiffle[ordinaryRender /@ (ExpressionArguments[x]), "*"] <> ")";
  ordinaryRender[x_Power] /; IntegerQ[ObjectPart[x, 2]] :=
    "(" <> ordinaryRender[ObjectPart[x, 1]] <> ")^(" <> ToString[ObjectPart[x, 2], InputForm] <> ")";
  (* Rational simplification can expose an algebraically zero denominator. *)
  ordinaryRender[x:(Indeterminate|_DirectedInfinity)] :=
    fail["FORMCliffordCoefficientRenderFailed", <|"Expression" -> x|>];
  coefficient[e_] := With[{o = Together[ordinary[e]]},
    If[IntegerQ[o] || Head[o] === Rational, "(" <> ToString[o, InputForm] <> ")",
      "efrat(" <> ordinaryRender[Numerator[o]] <> "," <>
        ordinaryRender[Denominator[o]] <> ")"]];
  slashed[v_, line_Integer] := Module[{terms = lorentzVectorTerms[v, vs]},
    If[terms === {}, "0", "(" <> StringRiffle[
      (coefficient[ObjectPart[#, 1]] <> "*g_(" <> ToString[line] <> "," <>
        vector[ObjectPart[#, 2]] <> ")") & /@ terms, "+"] <> ")"]];
  component[v_, i_] := Module[{terms = lorentzVectorTerms[v, vs]},
    If[terms === {}, "0", "(" <> StringRiffle[
      (coefficient[ObjectPart[#, 1]] <> "*" <> vector[ObjectPart[#, 2]] <> "(" <> index[i] <> ")") & /@ terms,
      "+"] <> ")"]];
  projector[t_?(RecordQ["Tensor"])] := Module[{data, slots, terms},
    data = lorentzPolarizationProjectorData[t];
    If[data["Space"] =!= vs,
      fail["FORMCliffordProjectorSpaceMismatch", <|"Tensor" -> t|>]];
    slots = data["Indices"];
    terms = lorentzPolarizationProjectorTerms[data];
    (* Render the defining rank-two decomposition directly. Its scalar
       coefficients stay rational functions until FORM has contracted the
       indices; no expanded tensor network is constructed in Wolfram. The
       shared projector definition validates the reference denominator. *)
    "(" <> StringRiffle[Map[Function[term,
      "(" <> coefficient[term["Coefficient"]] <> "*" <>
        Switch[term["Kind"],
          "Metric", "d_(" <> StringRiffle[index /@ slots, ","] <> ")",
          "Outer", component[term["Left"], ObjectPart[slots, 1]] <> "*" <>
            component[term["Right"], ObjectPart[slots, 2]]] <>
        ")"], terms], "+"] <> ")"
  ];
  (* Materialize source-ordered subwords from children to parents. Each
     occurrence keeps its own trace line and index names; no cross-line
     sharing, reordering or cyclic trace identity is used. The source
     algebra signature rejects conflicting bound scopes before any
     subword can be evaluated and supplies the shared free indices for
     contraction when the parent word is assembled. *)
  bindWord[body_String] := With[{name = "eftSub" <> ToString[++dagIndex]},
    AppendTo[dagDefinitions, <|"Name" -> name, "Body" -> body|>]; name];
  render[(x_?ordinaryCoefficientQ), _] := coefficient[(x)];
  render[Inactive[Total][x_List], scope_] := If[x === {}, "0",
    "(" <> StringRiffle[render[#, scope] & /@ x, "+"] <> ")"];
  render[Inactive[Apply][Times, x_List], scope_] := Module[{},
    If[scope =!= None && Count[x, e_ /; cliffordContainsQ[e, ObjectPart[scope, 2]]] > 1,
      fail["UnorderedCliffordProduct", <|"Factors" -> x|>]];
    If[x === {}, "1", "(" <> StringRiffle[render[#, scope] & /@ x, "*"] <> ")"]
  ];
  render[(KeyValuePattern[{"TraceSpace" -> s_, "Trace" -> body_}]?(RecordQ["Trace"])), _] := Module[{line = ++traceCount, unit},
    unit = cliffordSpaceData[s]["TraceIdentity"];
    "(" <> coefficient[unit] <>
      "*gi_(" <> ToString[line] <> ")*(" <> render[body, {line, s}] <> "))"
  ];
  render[(KeyValuePattern[{"AlgebraSpace" -> s_, "OrderedFactors" -> x_List}]?(RecordQ["NCProduct"])), scope_] := Module[{},
    If[scope === None || s =!= ObjectPart[scope, 2],
      fail["FORMCliffordClosedOrderedWordRequired", <|"Space" -> s|>]];
    If[x === {}, "gi_(" <> ToString[ObjectPart[scope, 1]] <> ")",
      bindWord["(" <> StringRiffle[render[#, scope] & /@ x, "*"] <> ")"]]
  ];
  render[t_?(RecordQ["Tensor"]), scope_] := Switch[algebraTensorRole[t],
    "Gamma",
      If[scope === None || algebraTensorSpace[t] =!= ObjectPart[scope, 2] ||
          KeyExistsQ[ObjectPart[t, 4], "MatrixSlots"] || Length[ObjectPart[t, 2]] =!= 1 ||
          ObjectPart[t, 3] =!= {} || Lookup[ObjectPart[t, 4], "VectorIndexSlot", None] =!= 1,
        fail["FORMCliffordGammaSchemaMismatch", <|"Tensor" -> t|>]];
      "g_(" <> ToString[ObjectPart[scope, 1]] <> "," <> index[ObjectPart[t, 2, 1]] <> ")",
    "Slash",
      If[scope === None || algebraTensorSpace[t] =!= ObjectPart[scope, 2] ||
          KeyExistsQ[ObjectPart[t, 4], "MatrixSlots"] || ObjectPart[t, 2] =!= {} ||
          Length[ObjectPart[t, 3]] =!= 1 || Lookup[ObjectPart[t, 4], "VectorArgument", None] =!= 1,
        fail["FORMCliffordSlashSchemaMismatch", <|"Tensor" -> t|>]];
      slashed[ObjectPart[t, 3, 1], ObjectPart[scope, 1]],
    "VectorComponent",
      If[algebraTensorSpace[t] =!= vs || Length[ObjectPart[t, 2]] =!= 1 || Length[ObjectPart[t, 3]] =!= 1,
        fail["FORMCliffordVectorSchemaMismatch", <|"Tensor" -> t|>]];
      component[ObjectPart[t, 3, 1], ObjectPart[t, 2, 1]],
    "Metric",
      If[algebraTensorSpace[t] =!= vs || Length[ObjectPart[t, 2]] =!= 2 || ObjectPart[t, 3] =!= {},
        fail["FORMCliffordMetricSchemaMismatch", <|"Tensor" -> t|>]];
      "d_(" <> StringRiffle[index /@ ObjectPart[t, 2], ","] <> ")",
    "PolarizationProjector", projector[t],
    "LinearDenominator" | "ScalarDenominator", coefficient[t],
    _, fail["FORMCliffordTensorUnsupported", <|"Tensor" -> t|>]
  ];
  render[e : ((_?(RecordQ["ScalarProduct"])) | (_?(RecordQ["Power"])) | (_?(RecordQ["PropagatorDenominator"])) |
      (_?(RecordQ["ScalarPropagatorDenominator"]))), _] := coefficient[e];
  render[e_, _] := fail["FORMCliffordStructureUnsupported", <|"Expression" -> e|>];

  rendered = render[expression, None];
  dim = atom[dimension];
  vlist = Keys[vectors];
  ilist = (indices[algebraIndexKey[#]] &) /@ freeIndices;
  pairRules = Flatten[Table[
    "id " <> vectors[ObjectPart[vlist, i]] <> "." <> vectors[ObjectPart[vlist, j]] <> "=" <>
      coefficient[lorentzScalarProduct[vs, ObjectPart[vlist, i], ObjectPart[vlist, j]]] <> ";",
    {i, Length[vlist]}, {j, i, Length[vlist]}]];
  vectorRules = Flatten[Table[
    "id " <> vectors[v] <> "(" <> ObjectPart[ix, 1] <> ")=" <>
      atom[algebraVectorTensor[vs, v, ObjectPart[ix, 2]]] <> ";", {v, vlist}, {ix, ilist}]];
  (* Never emit d_(i,i) on a rule's left: FORM has already replaced it by
     Dimension, so such a rule would accidentally rewrite the dimension. *)
  metricRules = Flatten[Table[
    "id d_(" <> ObjectPart[ilist, i, 1] <> "," <> ObjectPart[ilist, j, 1] <> ")=" <>
      atom[algebraMetricTensor[vs, ObjectPart[ilist, i, 2], ObjectPart[ilist, j, 2]]] <> ";",
    {i, Length[ilist]}, {j, i + 1, Length[ilist]}]];
  nullVectors = Select[vlist, lorentzScalarProduct[vs, #, #] === (0) &];
  (* For a source-proved null vector v, vv=0 and vwv=2(v.w)v are
     identities of the ordered Clifford word, including an indexed middle
     gamma. FORM's built-in g_ pattern matches a contiguous substring and
     preserves its prefix/suffix; sequence wildcards would not match here.
     Each surviving rewrite shortens the word by two, so repeat terminates.
     Apply the exact Gram rules in the same loop to discard zero coefficients
     before tracen recursively expands the remaining word. *)
  nullRules = If[nullVectors === {}, {}, Join[{"repeat;"},
    Flatten[Table[With[{line = ToString[j], v = vectors[n]}, {
      "id g_(" <> line <> "," <> v <> "," <> v <> ")=0;",
      "id g_(" <> line <> "," <> v <> ",efNullW?," <> v <>
        ")=2*" <> v <> ".efNullW*g_(" <> line <> "," <> v <> ");",
      "id g_(" <> line <> "," <> v <> ",efNullI?," <> v <>
        ")=2*" <> v <> "(efNullI)*g_(" <> line <> "," <> v <> ");"
    }], {j, traceCount}, {n, nullVectors}]], pairRules, {"endrepeat;"}]];
  script = StringRiffle[Join[
    {"Off Statistics;", "Symbols " <> StringRiffle[Values[atoms], ","] <> ";",
      "Dimension " <> dim <> ";", "CFunctions efrat;", "Format Mathematica;"},
    If[vlist === {}, {}, {"Vectors " <> StringRiffle[Values[vectors], ","] <> ";"}],
    If[indices === <||>, {}, {"Indices " <> StringRiffle[ObjectPart[Values[indices], All, 1], ","] <> ";"}],
    If[nullVectors === {}, {}, {"Vectors efNullW;", "Indices efNullI;"}],
    {"UnitTrace 1;"},
    Flatten[(Join[{"Local " <> #["Name"] <> "=" <> #["Body"] <> ";"},
      nullRules, {".sort", "Hide " <> #["Name"] <> ";"}] &) /@ dagDefinitions],
    {"Local EFTrixExpression=" <> rendered <> ";"},
    nullRules, ("tracen " <> ToString[#] <> ";" &) /@ Range[traceCount],
    (* These local exact substitutions precede sorting, so zero Gram factors
       and contracted components never enter an otherwise redundant sort. *)
    pairRules, {"id " <> dim <> "=efrat(" <> dim <> ",1);"}, vectorRules, metricRules,
    {".sort", "PolyRatFun efrat;", "Multiply efrat(1,1);", ".sort",
      "#write \"EFTrixFORMBEGIN:%E:EFTrixFORMEND\",EFTrixExpression", ".end", ""}], "\n"];
  <|"Script" -> script, "Atoms" -> atoms|>
], algebraFailureTag];

(* Execution and the arithmetic stream parser are shared with exact algebra. *)
formCliffordExecute[context_Association,backend_Association] :=
  formExecuteExpression[context["Script"],backend,
    Function[read,formParseExactArithmetic[read,context]]];

formCanonicalClosedNetwork[expression_] := Module[
  {freeKeys, indices, keys, owners, keyMap, ownerMap, indexRules},
  freeKeys = algebraIndexKey /@ algebraIndexSignature[expression]["Free"];
  indices = DeleteDuplicates@Cases[expression,
    (KeyValuePattern[{"IndexLabel" -> _, "IndexSpace" -> _, "Variance" -> _, "Scope" -> _?(RecordQ["LocalIndexOwner"])}]?(RecordQ["Index"])), {0, Infinity}];
  indices = Select[indices, ! MemberQ[freeKeys, algebraIndexKey[#]] &];
  If[indices === {}, Return[expression]];
  keys = DeleteDuplicates[algebraIndexKey /@ indices];
  owners = DeleteDuplicates[ObjectPart[#, 3] & /@ keys];
  keyMap = Association@MapIndexed[#1 -> FirstArgument[#2] &, keys];
  ownerMap = Association@MapIndexed[#1 -> <|"LocalScope" -> FirstArgument[#2]|> &, owners];
  indexRules = Map[Function[index,
    index -> <|"IndexLabel" -> keyMap[algebraIndexKey[index]], "IndexSpace" -> ObjectPart[index, 2], "Variance" -> ObjectPart[index, 3], "Scope" -> ownerMap[ObjectPart[index, 4]]|>], indices];
  expression /. indexRules
];

formReduceClosedCliffordNetwork[expression_, backend_Association] := Module[
  {canonical, key, context, result},
  canonical = canonicalizeIR[formCanonicalClosedNetwork[expression]];
  key = {canonical, Lookup[backend, "Executable", None], Lookup[backend, "Flavor", None]};
  If[AssociationQ[$formCliffordNetworkCache] && KeyExistsQ[$formCliffordNetworkCache, key],
    Return[$formCliffordNetworkCache[key]]];
  context = formCliffordContext[canonical];
  If[FailureQ[context], Return[context]];
  result = formCliffordExecute[context, backend];
  If[! FailureQ[result] && AssociationQ[$formCliffordNetworkCache],
    If[Length[$formCliffordNetworkCache] >= 4096, $formCliffordNetworkCache = <||>];
    AssociateTo[$formCliffordNetworkCache, key -> result]];
  result
];
