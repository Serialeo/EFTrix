(* Compile and run exact Laurent algebra with FORM; no integral or Clifford-specific policy. *)
ClearAll[formExactAlgebraContext,formExactAlgebraJobContext,formExactAlgebraAliasData,formExactAlgebraRender,formExactAlgebraScript,CompileFORMExactAlgebraJob,RunFORMExactAlgebra];

formExactAlgebraContext[expression_, declarations_Association, backend_] := Module[
  {validatedBackend, input, aliases, script},
  validatedBackend = formBackendValidation[backend];
  If[FailureQ[validatedBackend], Return[validatedBackend]];
  input = formExactAlgebraInput[expression, declarations];
  If[FailureQ[input], Return[input]];
  aliases = formExactAlgebraAliasData[Join[input["Variables"], input["Parameters"]]];
  script = formExactAlgebraScript[input["Expression"], aliases];
  If[FailureQ[script], Return[script]];
  <|"Backend" -> validatedBackend, "AliasData" -> aliases, "Script" -> script|>
];

formExactAlgebraJobContext[data_Association] := Module[{aliases},
  If[Sort[Keys[data]] =!= Sort[{"Backend", "AliasData", "Script"}] ||
      !MatchQ[data["Backend"], _FORMBackend] ||
      !AssociationQ[data["AliasData"]] || !StringQ[data["Script"]],
    Return[formBackendFailure["InvalidFORMExactAlgebraJobData", <|"Keys" -> Keys[data]|>]]];
  aliases = data["AliasData"];
  If[!ContainsAll[Keys[aliases], {"Declarations", "Names", "Forward"}] ||
      !ListQ[aliases["Declarations"]] || !ListQ[aliases["Names"]] ||
      !AssociationQ[aliases["Forward"]],
    Return[formBackendFailure["InvalidFORMExactAlgebraCompiledAliases"]]];
  data
];

formExactAlgebraAliasData[declarations_List] := Module[{names},
  names = "efv" <> ToString[#] & /@ Range[Length[declarations]];
  <|"Declarations" -> declarations, "Names" -> names,
    "Forward" -> AssociationThread[declarations, names]|>
];

formExactAlgebraRender[value_Integer, _Association] := ToString[value, InputForm];
formExactAlgebraRender[value_Rational, _Association] :=
  "(" <> ToString[Numerator[value], InputForm] <> "/" <>
    ToString[Denominator[value], InputForm] <> ")";
formExactAlgebraRender[value_Symbol, aliases_Association] := Module[{name},
  name = Lookup[aliases, value, Missing["NotDeclared"]];
  If[
    MissingQ[name],
    formBackendFailure[
      "FORMExactAlgebraUndeclaredSymbol",
      <|"Symbol" -> HoldForm[value]|>
    ],
    name
  ]
];
formExactAlgebraRender[expression_Plus, aliases_Association] := Module[{rendered},
  rendered = formExactAlgebraRender[#, aliases] & /@ (List @@ expression);
  If[
    AnyTrue[rendered, FailureQ],
    SelectFirst[rendered, FailureQ],
    "(" <> StringRiffle[rendered, "+"] <> ")"
  ]
];
formExactAlgebraRender[expression_Times, aliases_Association] := Module[{rendered},
  rendered = formExactAlgebraRender[#, aliases] & /@ (List @@ expression);
  If[
    AnyTrue[rendered, FailureQ],
    SelectFirst[rendered, FailureQ],
    "(" <> StringRiffle[rendered, "*"] <> ")"
  ]
];
formExactAlgebraRender[
  expression_Power,
  aliases_Association
] /; IntegerQ[expression[[2]]] &&
    (expression[[2]]>=0 || Head[expression[[1]]]===Symbol) := Module[
  {base, exponent, renderedBase},
  base = expression[[1]];
  exponent = expression[[2]];
  renderedBase = formExactAlgebraRender[base, aliases];
  If[
    FailureQ[renderedBase],
    renderedBase,
    "(" <> renderedBase <> ")^" <> ToString[exponent, InputForm]
  ]
];
formExactAlgebraRender[expression_, _Association] := formBackendFailure[
  "FORMExactAlgebraRenderUnsupported",
  <|"Expression" -> HoldForm[expression]|>
];

formExactAlgebraScript[ordinary_, aliasData_Association] := Module[{rendered, symbolLine},
  rendered = formExactAlgebraRender[ordinary, aliasData["Forward"]];
  If[FailureQ[rendered], Return[rendered]];
  symbolLine = If[
    aliasData["Names"] === {},
    Nothing,
    "Symbols " <> StringRiffle[aliasData["Names"], ","] <> ";"
  ];
  StringRiffle[
    DeleteCases[
      {
        symbolLine,
        "Local EFTrixExpression=" <> rendered <> ";",
        ".sort",
        "#write \"EFTrixFORMBEGIN:%E:EFTrixFORMEND\",EFTrixExpression",
        ".end",
        ""
      },
      Nothing
    ],
    "\n"
  ]
];

CompileFORMExactAlgebraJob[
  workID_, expression_, requirements_Association, backend_FORMBackend
] := Module[{context},
  context = formExactAlgebraContext[expression, requirements, backend];
  If[FailureQ[context], Return[context]];
  FORMExactAlgebraJob[workID, context]
];

CompileFORMExactAlgebraJob[arguments___] := formBackendFailure[
  "InvalidFORMExactAlgebraCompileInput", <|"Arguments" -> HoldForm[{arguments}]|>
];

RunFORMExactAlgebra[job:FORMExactAlgebraJob[workID_,data_Association]] := Module[
  {context,backend,backendData,aliases,parseContext,result},
  context=formExactAlgebraJobContext[data];If[FailureQ[context],Return[context]];
  backend=context["Backend"];backendData=backend[[2]];aliases=context["AliasData"];
  parseContext=<|"Atoms"->AssociationThread[IRScalar/@aliases["Declarations"],aliases["Names"]],
    "FreeIndexSignature"->{}|>;
  result=formExecuteExpression[context["Script"],backend,Function[read,
    Module[{ir,ordinary},
      ir=formParseExactArithmetic[read,parseContext];If[FailureQ[ir],Return[ir,Module]];
      ordinary=coefficientDomainToOrdinary[ir];
      If[!formExactAlgebraOrdinaryQ[ordinary,aliases["Declarations"]],
        formBackendFailure["FORMExactAlgebraResultStructureUnsupported"],ir]]]];
  If[FailureQ[result],Return[result]];
  FORMExactAlgebraResult[result,Join[<|"WorkID"->workID,"BackendVersion"->backend[[1]],
    "Flavor"->backendData["Flavor"]|>,
    If[backendData["Flavor"]==="TFORM",<|"Workers"->backendData["Workers"]|>,<||>]]]
];

RunFORMExactAlgebra[job_] := formBackendFailure[
  "InvalidFORMExactAlgebraJob",
  <|"Job" -> HoldForm[job]|>
];
