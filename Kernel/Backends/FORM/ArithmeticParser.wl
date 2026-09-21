(* Incremental non-executing parser for FORM exact arithmetic and declared aliases. *)
ClearAll[formParseExactArithmetic];

(* Parse the small arithmetic grammar ourselves, not executable Wolfram text.
   Alias atoms are local formal variables until coefficient factorization is
   finished. efrat accepts two scalar polynomials, never a tensor denominator.
   No input text is passed to ToExpression, ReleaseHold or Get. *)
formParseExactArithmetic[readChunk_Function, context_Association] := Catch[Module[
  {position=0, current, buffer="", cursor=1, character, takeCharacter, lex, advance,
   token, expect, primary, power, unary, product, sum, fail,
   atoms=context["Atoms"], alias, variables, reverse, names,
   scalarAliasSet, value, factored, convert, result, signature},
  fail[tag_] := algebraFail[tag,<|"TokenPosition"->position|>];
  character[] := Module[{},
    While[cursor>StringLength[buffer],
      buffer=readChunk[];cursor=1;
      If[buffer===EndOfFile,buffer="";Return[EndOfFile,Module]];
      If[!StringQ[buffer],fail["FORMResultReadFailed"]]];
    StringTake[buffer,{cursor}]
  ];
  takeCharacter[] := With[{ch=character[]},If[ch=!=EndOfFile,cursor++];ch];
  lex[] := Module[{ch,parts={},numberQ},
    While[MemberQ[{" ","\t","\r","\n"},character[]],takeCharacter[]];
    ch=character[];
    If[ch===EndOfFile,Return[EndOfFile,Module]];
    If[MemberQ[{"+","-","*","/","^","(",")",",","[","]"},ch],Return[takeCharacter[],Module]];
    numberQ=StringMatchQ[ch,DigitCharacter];
    If[!numberQ && !StringMatchQ[ch,LetterCharacter],fail["FORMResultSyntax"]];
    While[True,
      ch=character[];
      If[StringQ[ch] && StringMatchQ[ch,If[numberQ,DigitCharacter,LetterCharacter|DigitCharacter]],
        AppendTo[parts,takeCharacter[]],
        If[numberQ && ch==="\\",
          takeCharacter[];
          If[character[]==="\r",takeCharacter[]];
          If[takeCharacter[]=!="\n",fail["FORMResultIntegerContinuation"]];
          While[MemberQ[{" ","\t"},character[]],takeCharacter[]];
          If[!StringQ[character[]] || !StringMatchQ[character[],DigitCharacter],
            fail["FORMResultIntegerContinuation"]],
          Break[]]]
    ];
    StringJoin[parts]
  ];
  advance[] := (position++;current=lex[]);
  names = Values[atoms]; variables = alias /@ Range[Length[atoms]];
  reverse = AssociationThread[variables, Keys[atoms]];
  names = AssociationThread[names, variables];
  scalarAliasSet = Association[(# -> True &) /@
    Select[variables, algebraIndices[reverse[#]] === {} &]];
  token[] := current;
  advance[];
  expect[t_] := If[token[] === t, advance[], fail["FORMResultSyntax"]];
  primary[] := Module[{t = token[], n, d, actualAliases},
    Which[
      StringQ[t] && StringMatchQ[t, DigitCharacter ..], advance[]; FromDigits[t],
      t === "(", advance[]; n = sum[]; expect[")"]; n,
      t === "efrat",
        advance[]; expect["["]; n = sum[]; expect[","]; d = sum[]; expect["]"];
        (* The closed grammar introduces only exact numbers and declared
           aliases. Absent variables cannot affect polynomiality; inspect the
           actual alias support instead of the entire network's symbol table
           for every small coefficient. Tensor aliases remain inadmissible. *)
        actualAliases = DeleteDuplicates@Cases[{n, d}, _alias, {0, Infinity}];
        If[d === 0 || ! AllTrue[actualAliases, KeyExistsQ[scalarAliasSet, #] &] ||
            ! PolynomialQ[n, actualAliases] || ! PolynomialQ[d, actualAliases],
          fail["FORMInvalidRationalCoefficient"]]; n/d,
      StringQ[t] && KeyExistsQ[names, t], advance[]; names[t],
      True, fail["FORMResultUnknownToken"]
    ]
  ];
  power[] := Module[{b = primary[], e},
    If[token[] === "^", advance[]; e = unary[];
      If[! IntegerQ[e] || (b === 0 && e <= 0), fail["FORMResultPower"]]; b = b^e]; b];
  unary[] := Switch[token[], "+", advance[]; unary[], "-", advance[]; -unary[], _, power[]];
  (* These are commuting formal aliases, not ordered Clifford words. Collect
     each grammar level before constructing Plus/Times: incremental arithmetic
     repeatedly sorts the growing prefix of a large FORM polynomial. Nested
     Reap scopes keep parentheses and efrat arguments separate. Parse every
     operand and check each divisor even after encountering a zero factor. *)
  product[] := Module[{first = unary[], t, r, factors},
    If[! MemberQ[{"*", "/"}, token[]], Return[first, Module]];
    factors = Reap[Sow[first];
      While[MemberQ[{"*", "/"}, token[]], t = token[]; advance[]; r = unary[];
        If[t === "/" && r === 0, fail["FORMZeroDenominator"]];
        Sow[If[t === "*", r, 1/r]]]][[2, 1]];
    Times @@ factors];
  sum[] := Module[{first = product[], t, terms},
    If[! MemberQ[{"+", "-"}, token[]], Return[first, Module]];
    terms = Reap[Sow[first];
      While[MemberQ[{"+", "-"}, token[]], t = token[]; advance[];
        Sow[If[t === "+", 1, -1]*product[]]]][[2, 1]];
    Total[terms]];
  value = sum[];
  If[token[] =!= EndOfFile, fail["FORMResultTrailingTokens"]];
  (* Factor is an exact operation on this closed formal rational-function
     grammar. Keep its compact representation for downstream factor separation;
     recomputing Together[value - Factor[value]] would only repeat arithmetic
     in the same formal field, not check the source IR, poles or reconstruction.
     The structural conversion and complete index checks below remain required. *)
  factored = Factor[value]; value=.; buffer=.;
  convert[x_Integer] := IRScalar[x];
  convert[x_Rational] := IRScalar[x];
  convert[x_] /; KeyExistsQ[reverse, x] := reverse[x];
  convert[x_Plus] := IRSum[convert /@ (List @@ x)];
  convert[x_Times] := IRProduct[convert /@ (List @@ x)];
  convert[x_Power] /; IntegerQ[x[[2]]] := IRPower[convert[x[[1]]], x[[2]]];
  convert[x_] := fail["FORMResultStructure"];
  result = canonicalizeIR[convert[factored]];
  signature = algebraIndexSignature[result];
  If[! TrueQ[signature["Zero"]] &&
      algebraFreeIndexSignature[signature["Free"]] =!= context["FreeIndexSignature"],
    fail["FORMResultIndexSignatureMismatch"]];
  result
], algebraFailureTag];
