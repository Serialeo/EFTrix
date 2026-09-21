(* Exact closed-Clifford / symmetric-bilinear adapter. The input remains
   factored until FORM expands each ordered subword; tracen uses the declared
   general dimension after the source word has been reassembled.
   Rational coefficient GCD/collection is deliberately enabled only AFTER
   Clifford and Lorentz contraction. No graph labels, numerical evaluation,
   saved results, or backend-failure fallback enter this transformation. *)
ClearAll[formCliffordContext, formCliffordExecute,
  formReduceClosedCliffordNetwork];

formCliffordContext[expression_] := Catch[Module[
  {spaces = {}, collect, vectorSpaces, vs, dimension, signature, freeIndices,
   atoms = <||>, vectors = <||>, indices = <||>, scalarSymbols = <||>,
   namesBySymbol = <||>, coefficientAtom, scalarSymbol, atom, vector, index,
   ordinaryScalar, ordinary, ordinaryRender, coefficient, render, slashed,
   component, projector, fail, traceCount = 0, rendered, dim, vlist, ilist, pairRules,
   vectorRules, metricRules, nullVectors, nullRules, dagDefinitions = {},
   dagIndex = 0, bindWord, script},
  fail[tag_, data_: <||>] := algebraFail[tag, data];
  algebraCheck[expression];
  collect[IRTrace[s_, body_]] := (AppendTo[spaces, s]; collect[body]);
  collect[e_] := (algebraMapChildren[collect, e]; Null);
  collect[expression];
  spaces = DeleteDuplicates[spaces];
  If[spaces === {}, fail["FORMClosedCliffordTraceRequired"]];
  vectorSpaces = DeleteDuplicates[(cliffordSpaceData[#]["VectorSpace"] &) /@ spaces];
  If[Length[vectorSpaces] =!= 1,
    fail["FORMCliffordSharedVectorSpaceRequired", <|"Spaces" -> vectorSpaces|>]];
  vs = First[vectorSpaces];
  If[! TrueQ[Lookup[algebraSpaceData[vs], "Symmetric", False]],
    fail["FORMCliffordSymmetricBilinearSpaceRequired", <|"Space" -> vs|>]];
  dimension = Lookup[algebraSpaceData[vs], "Dimension", Missing["NotDeclared"]];
  If[MissingQ[dimension], fail["FORMCliffordDimensionRequired", <|"Space" -> vs|>]];
  signature = algebraIndexSignature[expression];
  freeIndices = signature["Free"];

  atom[e_] := If[KeyExistsQ[atoms, e], atoms[e],
    With[{name = "ec" <> ToString[Length[atoms] + 1]},
      AssociateTo[atoms, e -> name]; name]];
  vector[e_] := If[KeyExistsQ[vectors, e], vectors[e],
    With[{name = "ev" <> ToString[Length[vectors] + 1]},
      AssociateTo[vectors, e -> name]; name]];
  index[e_IRIndex] := Module[{key = algebraIndexKey[e]},
    If[e[[2]] =!= vs, fail["FORMCliffordIndexSpaceMismatch", <|"Index" -> e|>]];
    If[KeyExistsQ[indices, key], indices[key][[1]],
      With[{name = "ei" <> ToString[Length[indices] + 1]},
        AssociateTo[indices, key -> {name, e}]; name]]
  ];
  index[e_] := fail["FORMCliffordIndexRequired", <|"Index" -> e|>];
  Scan[index, freeIndices];
  scalarSymbol[e_] := If[KeyExistsQ[scalarSymbols, e], scalarSymbols[e],
    With[{s = coefficientAtom[Length[scalarSymbols] + 1]},
      AssociateTo[scalarSymbols, e -> s]; AssociateTo[namesBySymbol, s -> atom[e]]; s]];
  ordinaryScalar[x_Integer] := x;
  ordinaryScalar[x_Rational] := x;
  ordinaryScalar[x_Plus] := Total[ordinaryScalar /@ (List @@ x)];
  ordinaryScalar[x_Times] := Times @@ (ordinaryScalar /@ (List @@ x));
  ordinaryScalar[x_Power] /; IntegerQ[x[[2]]] := ordinaryScalar[x[[1]]]^x[[2]];
  ordinaryScalar[x_] := If[FreeQ[x,
      _Real | _IRTensor | _IRIndex | _IRNCProduct | _IRMatrixElement | _IRTrace |
      _NonCommutativeMultiply | _Dot | _Failure | _Missing | $Failed | Indeterminate |
      ComplexInfinity | DirectedInfinity[_]], scalarSymbol[IRScalar[x]],
    fail["FORMExactCommutingScalarRequired", <|"Value" -> HoldForm[x]|>]];
  ordinary[IRScalar[x_]] := ordinaryScalar[x];
  ordinary[IRSum[x_List]] := Total[ordinary /@ x];
  ordinary[IRProduct[x_List]] := Times @@ (ordinary /@ x);
  ordinary[e : IRScalarProduct[s_, a_, b_]] := With[
    {r = lorentzScalarProduct[s, a, b]}, If[r === e, scalarSymbol[e], ordinary[r]]];
  ordinary[IRPower[b_, IRScalar[n_Integer]]] := ordinary[IRPower[b, n]];
  ordinary[IRPower[b_, n_Integer]] := With[{base = ordinary[b]},
    If[base === 0 && n <= 0, fail["FORMCliffordZeroDenominator"]]; base^n];
  ordinary[e : (_IRPropagatorDenominator | _IRScalarPropagatorDenominator)] :=
    If[algebraIndices[e] === {}, scalarSymbol[e], fail["FORMIndexedScalarDenominator"]];
  ordinary[t_IRTensor] /; t[[2]] === {} &&
      MemberQ[{"LinearDenominator", "ScalarDenominator"}, algebraTensorRole[t]] :=
    If[algebraIndices[t[[3]]] === {}, scalarSymbol[t], fail["FORMIndexedScalarDenominator"]];
  ordinary[e_] := fail["FORMCliffordScalarStructureUnsupported", <|"Expression" -> e|>];
  ordinaryRender[x_Integer] := ToString[x, InputForm];
  ordinaryRender[x_Rational] := "(" <> ToString[x, InputForm] <> ")";
  ordinaryRender[x_] /; KeyExistsQ[namesBySymbol, x] := namesBySymbol[x];
  ordinaryRender[x_Plus] := "(" <> StringRiffle[ordinaryRender /@ (List @@ x), "+"] <> ")";
  ordinaryRender[x_Times] := "(" <> StringRiffle[ordinaryRender /@ (List @@ x), "*"] <> ")";
  ordinaryRender[x_Power] /; IntegerQ[x[[2]]] :=
    "(" <> ordinaryRender[x[[1]]] <> ")^(" <> ToString[x[[2]], InputForm] <> ")";
  ordinaryRender[x_] := fail["FORMCliffordCoefficientRenderFailed", <|"Expression" -> x|>];
  coefficient[e_] := With[{o = Together[ordinary[e]]},
    If[IntegerQ[o] || Head[o] === Rational, "(" <> ToString[o, InputForm] <> ")",
      "efrat(" <> ordinaryRender[Numerator[o]] <> "," <>
        ordinaryRender[Denominator[o]] <> ")"]];
  slashed[v_, line_Integer] := Module[{terms = lorentzVectorTerms[v, vs]},
    If[terms === {}, "0", "(" <> StringRiffle[
      (coefficient[#[[1]]] <> "*g_(" <> ToString[line] <> "," <>
        vector[#[[2]]] <> ")") & /@ terms, "+"] <> ")"]];
  component[v_, i_] := Module[{terms = lorentzVectorTerms[v, vs]},
    If[terms === {}, "0", "(" <> StringRiffle[
      (coefficient[#[[1]]] <> "*" <> vector[#[[2]]] <> "(" <> index[i] <> ")") & /@ terms,
      "+"] <> ")"]];
  projector[t_IRTensor] := Module[{data, slots, terms},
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
          "Outer", component[term["Left"], slots[[1]]] <> "*" <>
            component[term["Right"], slots[[2]]],
          _, fail["FORMCliffordProjectorTermUnsupported", <|"Term" -> term|>]] <>
        ")"], terms], "+"] <> ")"
  ];
  (* Materialize source-ordered subwords from children to parents. Each
     occurrence keeps its own trace line and index names; no cross-line
     sharing, reordering or cyclic trace identity is used. The full source
     index signature above rejects conflicting bound scopes before any
     subword can be evaluated. Shared free indices remain available for
     contraction when the parent word is assembled. *)
  bindWord[body_String] := With[{name = "eftSub" <> ToString[++dagIndex]},
    AppendTo[dagDefinitions, <|"Name" -> name, "Body" -> body|>]; name];
  render[IRScalar[x_], _] := coefficient[IRScalar[x]];
  render[IRSum[x_List], scope_] := If[x === {}, "0",
    "(" <> StringRiffle[render[#, scope] & /@ x, "+"] <> ")"];
  render[IRProduct[x_List], scope_] := Module[{},
    If[scope =!= None && Count[x, e_ /; cliffordContainsQ[e, scope[[2]]]] > 1,
      fail["UnorderedCliffordProduct", <|"Factors" -> x|>]];
    If[x === {}, "1", "(" <> StringRiffle[render[#, scope] & /@ x, "*"] <> ")"]
  ];
  render[IRTrace[s_, body_], _] := Module[{line = ++traceCount, unit},
    unit = cliffordSpaceData[s]["TraceIdentity"];
    "(" <> coefficient[If[MatchQ[unit, _IRScalar], unit, IRScalar[unit]]] <>
      "*gi_(" <> ToString[line] <> ")*(" <> render[body, {line, s}] <> "))"
  ];
  render[IRNCProduct[s_, x_List], scope_] := Module[{},
    If[scope === None || s =!= scope[[2]],
      fail["FORMCliffordClosedOrderedWordRequired", <|"Space" -> s|>]];
    If[x === {}, "gi_(" <> ToString[scope[[1]]] <> ")",
      bindWord["(" <> StringRiffle[render[#, scope] & /@ x, "*"] <> ")"]]
  ];
  render[t_IRTensor, scope_] := Switch[algebraTensorRole[t],
    "Gamma",
      If[scope === None || algebraTensorSpace[t] =!= scope[[2]] ||
          KeyExistsQ[t[[4]], "MatrixSlots"] || Length[t[[2]]] =!= 1 ||
          t[[3]] =!= {} || Lookup[t[[4]], "VectorIndexSlot", None] =!= 1,
        fail["FORMCliffordGammaSchemaMismatch", <|"Tensor" -> t|>]];
      "g_(" <> ToString[scope[[1]]] <> "," <> index[t[[2, 1]]] <> ")",
    "Slash",
      If[scope === None || algebraTensorSpace[t] =!= scope[[2]] ||
          KeyExistsQ[t[[4]], "MatrixSlots"] || t[[2]] =!= {} ||
          Length[t[[3]]] =!= 1 || Lookup[t[[4]], "VectorArgument", None] =!= 1,
        fail["FORMCliffordSlashSchemaMismatch", <|"Tensor" -> t|>]];
      slashed[t[[3, 1]], scope[[1]]],
    "VectorComponent",
      If[algebraTensorSpace[t] =!= vs || Length[t[[2]]] =!= 1 || Length[t[[3]]] =!= 1,
        fail["FORMCliffordVectorSchemaMismatch", <|"Tensor" -> t|>]];
      component[t[[3, 1]], t[[2, 1]]],
    "Metric",
      If[algebraTensorSpace[t] =!= vs || Length[t[[2]]] =!= 2 || t[[3]] =!= {},
        fail["FORMCliffordMetricSchemaMismatch", <|"Tensor" -> t|>]];
      "d_(" <> StringRiffle[index /@ t[[2]], ","] <> ")",
    "PolarizationProjector", projector[t],
    "LinearDenominator" | "ScalarDenominator", coefficient[t],
    _, fail["FORMCliffordTensorUnsupported", <|"Tensor" -> t|>]
  ];
  render[e : (_IRScalarProduct | _IRPower | _IRPropagatorDenominator |
      _IRScalarPropagatorDenominator), _] := coefficient[e];
  render[e_, _] := fail["FORMCliffordStructureUnsupported", <|"Expression" -> e|>];

  rendered = render[expression, None];
  dim = atom[If[MatchQ[dimension, _IRScalar], dimension, IRScalar[dimension]]];
  vlist = Keys[vectors];
  ilist = (indices[algebraIndexKey[#]] &) /@ freeIndices;
  pairRules = Flatten[Table[
    "id " <> vectors[vlist[[i]]] <> "." <> vectors[vlist[[j]]] <> "=" <>
      coefficient[lorentzScalarProduct[vs, vlist[[i]], vlist[[j]]]] <> ";",
    {i, Length[vlist]}, {j, i, Length[vlist]}]];
  vectorRules = Flatten[Table[
    "id " <> vectors[v] <> "(" <> ix[[1]] <> ")=" <>
      atom[algebraVectorTensor[vs, v, ix[[2]]]] <> ";", {v, vlist}, {ix, ilist}]];
  (* Never emit d_(i,i) on a rule's left: FORM has already replaced it by
     Dimension, so such a rule would accidentally rewrite the dimension. *)
  metricRules = Flatten[Table[
    "id d_(" <> ilist[[i, 1]] <> "," <> ilist[[j, 1]] <> ")=" <>
      atom[algebraMetricTensor[vs, ilist[[i, 2]], ilist[[j, 2]]]] <> ";",
    {i, Length[ilist]}, {j, i + 1, Length[ilist]}]];
  nullVectors = Select[vlist, lorentzScalarProduct[vs, #, #] === IRScalar[0] &];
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
    If[indices === <||>, {}, {"Indices " <> StringRiffle[Values[indices][[All, 1]], ","] <> ";"}],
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
  <|"Script" -> script, "Atoms" -> atoms, "FreeIndexSignature" ->
    algebraFreeIndexSignature[freeIndices], "TraceCount" -> traceCount|>
], algebraFailureTag];

(* Execution and the arithmetic stream parser are shared with exact algebra. *)
formCliffordExecute[context_Association,backend_FORMBackend] :=
  formExecuteExpression[context["Script"],backend,
    Function[read,formParseExactArithmetic[read,context]]];

formReduceClosedCliffordNetwork[expression_, backend_FORMBackend] := Module[{validation, context},
  validation = formBackendValidation[backend];
  If[FailureQ[validation], Return[validation]];
  context = formCliffordContext[expression];
  If[FailureQ[context], Return[context]];
  formCliffordExecute[context, backend]
];
