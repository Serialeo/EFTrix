(* Exact closed-Clifford / symmetric-bilinear adapter. The input remains
   factored until FORM expands each ordered subword; tracen uses the declared
   general dimension after the source word has been reassembled.
   Rational coefficient GCD/collection is deliberately enabled only AFTER
   Clifford and Lorentz contraction. No graph labels, numerical evaluation,
   saved results, or backend-failure fallback enter this transformation. *)
ClearAll[formCliffordContext, formCliffordParse, formCliffordExecute,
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

(* Parse the small arithmetic grammar ourselves, not executable Wolfram text.
   Alias atoms are local formal variables until coefficient factorization is
   finished. efrat accepts two scalar polynomials, never a tensor denominator.
   No input text is passed to ToExpression, ReleaseHold or Get. *)
formCliffordParse[payload_String, context_Association] := Catch[Module[
  {clean, tokens, position = 1, token, expect, primary, power, unary, product,
   sum, fail, atoms = context["Atoms"], alias, variables, reverse, names,
   scalarAliasSet, value, factored, convert, result, signature},
  (* FORM's Mathematica format continues long integer literals with a
     backslash, newline and indentation. Join only decimal-token continuations;
     an escaped newline inside an alias or arbitrary backslash remains invalid. *)
  clean = StringReplace[payload,
    number : RegularExpression[
      "(?<![A-Za-z0-9])[0-9]+(?:\\\\\\r?\\n[ \\t]*[0-9]+)+"] :>
        StringReplace[number, RegularExpression["\\\\\\r?\\n[ \\t]*"] -> ""]];
  clean = StringReplace[clean, WhitespaceCharacter -> ""];
  tokens = StringCases[clean, RegularExpression["[A-Za-z][A-Za-z0-9]*|[0-9]+|[+*/^(),\\[\\]-]"]];
  fail[tag_] := algebraFail[tag, <|"TokenPosition" -> position|>];
  If[tokens === {} || StringJoin[tokens] =!= clean, fail["FORMCliffordResultSyntax"]];
  names = Values[atoms]; variables = alias /@ Range[Length[atoms]];
  reverse = AssociationThread[variables, Keys[atoms]];
  names = AssociationThread[names, variables];
  scalarAliasSet = Association[(# -> True &) /@
    Select[variables, algebraIndices[reverse[#]] === {} &]];
  token[] := If[position <= Length[tokens], tokens[[position]], EndOfFile];
  expect[t_] := If[token[] === t, position++, fail["FORMCliffordResultSyntax"]];
  primary[] := Module[{t = token[], n, d, actualAliases},
    Which[
      StringQ[t] && StringMatchQ[t, DigitCharacter ..], position++; FromDigits[t],
      t === "(", position++; n = sum[]; expect[")"]; n,
      t === "efrat",
        position++; expect["["]; n = sum[]; expect[","]; d = sum[]; expect["]"];
        (* The closed grammar introduces only exact numbers and declared
           aliases. Absent variables cannot affect polynomiality; inspect the
           actual alias support instead of the entire network's symbol table
           for every small coefficient. Tensor aliases remain inadmissible. *)
        actualAliases = DeleteDuplicates@Cases[{n, d}, _alias, {0, Infinity}];
        If[d === 0 || ! AllTrue[actualAliases, KeyExistsQ[scalarAliasSet, #] &] ||
            ! PolynomialQ[n, actualAliases] || ! PolynomialQ[d, actualAliases],
          fail["FORMCliffordInvalidRationalCoefficient"]]; n/d,
      StringQ[t] && KeyExistsQ[names, t], position++; names[t],
      True, fail["FORMCliffordResultUnknownToken"]
    ]
  ];
  power[] := Module[{b = primary[], e},
    If[token[] === "^", position++; e = unary[];
      If[! IntegerQ[e] || (b === 0 && e <= 0), fail["FORMCliffordResultPower"]]; b = b^e]; b];
  unary[] := Switch[token[], "+", position++; unary[], "-", position++; -unary[], _, power[]];
  (* These are commuting formal aliases, not ordered Clifford words. Collect
     each grammar level before constructing Plus/Times: incremental arithmetic
     repeatedly sorts the growing prefix of a large FORM polynomial. Nested
     Reap scopes keep parentheses and efrat arguments separate. Parse every
     operand and check each divisor even after encountering a zero factor. *)
  product[] := Module[{first = unary[], t, r, factors},
    If[! MemberQ[{"*", "/"}, token[]], Return[first, Module]];
    factors = Reap[Sow[first];
      While[MemberQ[{"*", "/"}, token[]], t = token[]; position++; r = unary[];
        If[t === "/" && r === 0, fail["FORMCliffordZeroDenominator"]];
        Sow[If[t === "*", r, 1/r]]]][[2, 1]];
    Times @@ factors];
  sum[] := Module[{first = product[], t, terms},
    If[! MemberQ[{"+", "-"}, token[]], Return[first, Module]];
    terms = Reap[Sow[first];
      While[MemberQ[{"+", "-"}, token[]], t = token[]; position++;
        Sow[If[t === "+", 1, -1]*product[]]]][[2, 1]];
    Total[terms]];
  value = sum[];
  If[position =!= Length[tokens] + 1, fail["FORMCliffordResultTrailingTokens"]];
  (* Factor is an exact operation on this closed formal rational-function
     grammar. Keep its compact representation for downstream factor separation;
     recomputing Together[value - Factor[value]] would only repeat arithmetic
     in the same formal field, not check the source IR, poles or reconstruction.
     The structural conversion and complete index checks below remain required. *)
  factored = Factor[value];
  convert[x_Integer] := IRScalar[x];
  convert[x_Rational] := IRScalar[x];
  convert[x_] /; KeyExistsQ[reverse, x] := reverse[x];
  convert[x_Plus] := IRSum[convert /@ (List @@ x)];
  convert[x_Times] := IRProduct[convert /@ (List @@ x)];
  convert[x_Power] /; IntegerQ[x[[2]]] := IRPower[convert[x[[1]]], x[[2]]];
  convert[x_] := fail["FORMCliffordResultStructure"];
  result = canonicalizeIR[convert[factored]];
  signature = algebraIndexSignature[result];
  If[! TrueQ[signature["Zero"]] &&
      algebraFreeIndexSignature[signature["Free"]] =!= context["FreeIndexSignature"],
    fail["FORMCliffordResultIndexSignatureMismatch"]];
  result
], algebraFailureTag];

(* Own exactly one child process and a newly-created communication directory.
   Drain both pipes while running; a time/output limit is a Failure, not zero.
   Abort and every normal exit kill only this owned process and remove only its
   owned directory, including scratch files emitted by FORM itself. *)
formCliffordExecute[context_Association, backend_FORMBackend] := Module[
  {data = backend[[2]], directory = None, process = None, stream = None,
   limit, maxBytes, started, output = {}, errors = {}, bytes = 0, read,
   cleanup, cleaned, outcome, payload, code, chunk},
  limit = Lookup[data, "TimeConstraint", Infinity];
  maxBytes = Lookup[data, "MaxOutputBytes", 64*2^20];
  If[! (limit === Infinity || (NumberQ[limit] && TrueQ[limit > 0])) ||
      ! IntegerQ[maxBytes] || maxBytes < 1,
    Return[formBackendFailure["FORMCliffordResourceContractInvalid"]]];
  If[! DirectoryQ[data["JobDirectory"]] || ! FileExistsQ[data["Executable"]],
    Return[formBackendFailure["FORMCliffordExecutionPathsUnavailable", <|
      "JobDirectory" -> data["JobDirectory"], "Executable" -> data["Executable"]|>]]];
  cleanup[] := Module[{ok = True},
    If[MatchQ[stream, _OutputStream], Quiet@Check[Close[stream], ok = False]; stream = None];
    If[MatchQ[process, _ProcessObject] && Quiet[ProcessStatus[process]] === "Running",
      Quiet@Check[KillProcess[process], ok = False]];
    If[StringQ[directory] && DirectoryQ[directory],
      Quiet@Check[DeleteDirectory[directory, DeleteContents -> True], ok = False]];
    ok && (! StringQ[directory] || ! DirectoryQ[directory]) &&
      (! MatchQ[process, _ProcessObject] || Quiet[ProcessStatus[process]] =!= "Running")
  ];
  read[connection_] := Module[{chunk = ReadString[connection, EndOfBuffer]},
    If[chunk === EndOfFile, Return[""]];
    If[! StringQ[chunk], algebraFail["FORMCliffordProcessReadFailed", <||>]];
    bytes += Length[ToCharacterCode[chunk, "UTF8"]];
    If[bytes > maxBytes, algebraFail["FORMCliffordOutputLimit", <|"MaxOutputBytes" -> maxBytes|>]];
    chunk
  ];
  outcome = CheckAbort[Catch[
    directory = Quiet@Check[CreateDirectory[FileNameJoin[
      {data["JobDirectory"], "eftrix-clifford-" <> CreateUUID[]}]], $Failed];
    If[! StringQ[directory], algebraFail["FORMCliffordDirectoryCreationFailed", <||>]];
    stream = Quiet@Check[OpenWrite[FileNameJoin[{directory, "input.frm"}],
      CharacterEncoding -> "UTF-8"], $Failed];
    If[! MatchQ[stream, _OutputStream], algebraFail["FORMCliffordInputWriteFailed", <||>]];
    If[! TrueQ[Check[WriteString[stream, formBackendSetup[backend], context["Script"]];
        Close[stream]; True, False]],
      algebraFail["FORMCliffordInputWriteFailed", <||>]];
    stream = None;
    started = AbsoluteTime[];
    process = Quiet@Check[StartProcess[formExactAlgebraArguments[backend,
      FileNameJoin[{directory, "input.frm"}]], ProcessDirectory -> directory], $Failed];
    If[! MatchQ[process, _ProcessObject], algebraFail["FORMCliffordProcessStartFailed", <||>]];
    While[ProcessStatus[process] === "Running",
      AppendTo[output, read[process]];
      AppendTo[errors, read[ProcessConnection[process, "StandardError"]]];
      If[AbsoluteTime[] - started > limit,
        algebraFail["FORMCliffordTimeLimit", <|"TimeConstraint" -> limit|>]];
      Pause[0.01]
    ];
    (* A terminated process can still have several buffered chunks. One
       EndOfBuffer read is not an EOF drain (ProcessLink may return only
       10000 characters); retain the entire bounded result before parsing. *)
    While[(chunk = read[process]) =!= "", AppendTo[output, chunk]];
    While[(chunk = read[ProcessConnection[process, "StandardError"]]) =!= "",
      AppendTo[errors, chunk]];
    code = ProcessInformation[process, "ExitCode"];
    If[code =!= 0, algebraFail["FORMCliffordExecutionFailed", <|"ExitCode" -> code,
      "StandardOutput" -> StringJoin[output], "StandardError" -> StringJoin[errors]|>]];
    payload = formExactAlgebraExtractPayload[StringJoin[output]];
    If[FailureQ[payload], algebraFail[payload[[1]], Join[payload[[2]], <|
      "StandardOutput" -> StringJoin[output],
      "StandardError" -> StringJoin[errors]|>]]];
    formCliffordParse[payload, context], algebraFailureTag],
    cleaned = cleanup[];
    If[TrueQ[cleaned], Abort[], Return[formBackendFailure["FORMCliffordAbortCleanupFailed",
      <|"Directory" -> directory|>], Module]]
  ];
  cleaned = cleanup[];
  If[TrueQ[cleaned], outcome, formBackendFailure["FORMCliffordCleanupFailed",
    <|"Directory" -> directory, "CalculationResult" -> outcome|>]]
];

formReduceClosedCliffordNetwork[expression_, backend_FORMBackend] := Module[{validation, context},
  validation = formBackendValidation[backend];
  If[FailureQ[validation], Return[validation]];
  context = formCliffordContext[expression];
  If[FailureQ[context], Return[context]];
  formCliffordExecute[context, backend]
];
