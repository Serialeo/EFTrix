(* EFT-independent QGRAF 4 rendering, execution and parsing.
   The compilation of EFT structures belongs in Calculation/Graphs/QGRAFProjection.wl. *)

ClearAll[
  qgraf4RenderPropagator,
  qgraf4RenderProperty,
  qgraf4RenderVertex,
  qgraf4RenderExternalDeclaration,
  qgraf4RenderModel,
  qgraf4WrapStatement,
  qgraf4RenderDataFile,
  qgraf4RenderMachineStyle,
  qgraf4MaximumVertexDegree,
  qgraf4SplitVertices,
  qgraf4MergeSplitVertices,
  qgraf4BuildJob,
  qgraf4ParseOutput,
  qgraf4ParseUnsignedInteger,
  qgraf4ParseSignedInteger,
  qgraf4ParseRational,
  qgraf4ReverseProjection,
  qgraf4FieldOfAlias,
  qgraf4CompiledVertex,
  qgraf4PropagatorAliasKey,
  qgraf4CompiledPropagator,
  qgraf4RequireParts,
  qgraf4ParseVertex,
  qgraf4ParsePropagator,
  qgraf4ParseDiagramBlock,
  qgraf4ScanOutput
];

qgraf4RenderPropagator[projected_Association] :=
  "[" <> StringRiffle[
    Join[
      projected["FieldAliases"],
      {projected["Sign"]},
      projected["Properties"]
    ],
    ", "
  ] <> "]";

qgraf4RenderProperty[{name_String, value_String}] :=
  name <> "='" <> value <> "'";

qgraf4RenderVertex[projected_Association] :=
  "[" <> StringRiffle[projected["FieldAliases"], ", "] <>
    "; " <> StringRiffle[
      qgraf4RenderProperty /@ projected["PropertyAssignments"],
      ", "
    ] <> "]";

qgraf4RenderExternalDeclaration[declaration_Association] :=
  declaration["QGRAFProcessFieldAlias"] <> "[" <>
    declaration["MomentumLabel"] <> "]";

(* QGRAF 4 limits input lines to 120 characters; a statement continues with a
   trailing backslash. Breaks fall only at separators, never inside an
   identifier or encoded string. *)
qgraf4WrapStatement[statement_String] := Module[{pieces, lines = {}, current = ""},
  If[StringLength[statement] <= 120, Return[statement]];
  pieces = StringSplit[statement, x : (", " | "; ") :> x];
  Scan[Function[piece,
    If[current =!= "" && StringLength[current] + StringLength[piece] > 116,
      AppendTo[lines, current]; current = "  " <> piece,
      current = current <> piece]], pieces];
  AppendTo[lines, current];
  StringRiffle[StringTrim[#, Whitespace ~~ EndOfString] & /@ lines, " \\\n"]
];

(* Vertex functions are declared before use; order functions enter vsum and
   are therefore integer functions. *)
qgraf4RenderModel[
  projection_Association
] := Module[{propagatorLines, vertexLines, orderAliases},
  propagatorLines = qgraf4WrapStatement /@ (qgraf4RenderPropagator /@
    projection["QGRAFPropagators"]);
  vertexLines = qgraf4WrapStatement /@ (qgraf4RenderVertex /@
    projection["QGRAFVertices"]);
  orderAliases = projection["PerturbativeOrderAliases"][#] & /@
    projection["PerturbativeOrderNames"];
  StringRiffle[
    Join[
      {
        "% EFTrix finite QGRAF 4 model",
        "[ v_function :: v ]",
        qgraf4WrapStatement["[ integer v_function :: " <> StringRiffle[orderAliases, ", "] <> " ]"],
        "",
        "% Propagators"
      },
      propagatorLines,
      {"", "% Vertices"},
      vertexLines,
      {""}
    ],
    "\n"
  ]
];

qgraf4RenderDataFile[
  projection_Association,
  files_Association
] := StringRiffle[
  Join[
    {
      "output= '" <> files["Output"] <> "';",
      "style= '" <> files["Style"] <> "';",
      "model= '" <> files["Model"] <> "';",
      qgraf4WrapStatement["in= " <> StringRiffle[
        qgraf4RenderExternalDeclaration /@
          projection["ExternalDeclarations"]["In"],
        ", "
      ] <> ";"],
      qgraf4WrapStatement["out= " <> StringRiffle[
        qgraf4RenderExternalDeclaration /@
          projection["ExternalDeclarations"]["Out"],
        ", "
      ] <> ";"],
      "loops= " <> ToString[projection["AugmentedLoopNumber"]] <> ";",
      "loop_momentum= qgk;",
      "options=;"
    },
    Map[
      "true = vsum[" <>
        projection["PerturbativeOrderAliases"][#] <> ", " <>
        ToString[projection["TargetPerturbativeOrder"][#]] <> ", " <>
        ToString[projection["TargetPerturbativeOrder"][#]] <> "];" &,
      projection["PerturbativeOrderNames"]
    ],
    {""}
  ],
  "\n"
];

qgraf4RenderMachineStyle[] := StringJoin[
  "<prologue>\n",
  "<diagram>\n",
  "DIAGRAM|<diagram_index>|<symmetry_factor>\n",
  "<vertex_loop>",
  "VERTEX|<vertex_index>|[v]\n",
  "<end>",
  "<propagator_loop>",
  "PROP|<propagator_index>|<field>|\n",
  "<back><dual-field>|\n",
  "<back><vertex_index>|<dual-vertex_index>\n",
  "<end>",
  "ENDDIAGRAM\n",
  "<epilogue>\n",
  "<exit>\n"
];

(* QGRAF 4.0.6 accepts vertices of degree at most 8, its compile-time parameter
   maxdeg, which its manual advises against raising. A vertex of higher degree
   is rendered as a chain of pieces joined by auxiliary propagators: each
   auxiliary field occurs in one piece and its dual in the next, and every
   group of equal fields lies in one piece, the groups in increasing size so
   that the largest lies in the last piece. An auxiliary field is fermionic
   when the legs before it hold an odd number of fermions, so that every
   piece holds an even number, as QGRAF requires. Contracting the auxiliary
   propagators is then a bijection onto the diagrams of the unsplit vertex
   that preserves automorphism groups, hence symmetry factors, and loop
   numbers. The first piece carries the vertex properties; the others carry
   auxiliary vertex aliases and zero perturbative orders. *)
qgraf4MaximumVertexDegree = 8;

qgraf4SplitVertices[projection_Association] := Catch[Module[
  {limit = qgraf4MaximumVertexDegree, link = 0, orderAliases, signs, chain, vertices,
   propagators = {}, fieldAliases = {}, vertexAliases = {}},
  orderAliases = projection["PerturbativeOrderAliases"][#] & /@
    projection["PerturbativeOrderNames"];
  signs = Association@Flatten[Thread[#["FieldAliases"] -> #["Sign"]] & /@
    projection["QGRAFPropagators"]];
  chain[groups_List, incoming_List, parity_Integer, properties_List] := Module[
    {prefix, placed, next, aliases, piece},
    If[Total[Length /@ groups] + Length[incoming] <= limit,
      Return[{<|"FieldAliases" -> Join[incoming, Flatten[groups]],
        "PropertyAssignments" -> properties|>}, Module]];
    prefix = LengthWhile[Accumulate[Length /@ groups], # + Length[incoming] + 1 <= limit &];
    If[prefix === 0, Throw[Failure["QGRAF4FieldGroupExceedsVertexDegree", <|
      "FieldAliases" -> First[groups], "MaximumVertexDegree" -> limit|>], qgraf4SplitTag]];
    placed = Flatten[Take[groups, prefix]];
    next = Mod[parity + Count[Lookup[signs, placed], "-"], 2];
    link++;
    aliases = {"ys" <> ToString[link], "yd" <> ToString[link]};
    AppendTo[propagators, <|"FieldAliases" -> aliases,
      "Sign" -> If[next === 1, "-", "+"], "Properties" -> {}|>];
    fieldAliases = Join[fieldAliases, aliases];
    AppendTo[vertexAliases, "yv" <> ToString[link]];
    piece = <|"FieldAliases" -> Join[incoming, placed, {First[aliases]}],
      "PropertyAssignments" -> properties|>;
    Prepend[chain[Drop[groups, prefix], {Last[aliases]}, next,
      Join[{{"v", Last[vertexAliases]}}, {#, "0"} & /@ orderAliases]], piece]
  ];
  vertices = Join @@ Map[
    If[Length[#["FieldAliases"]] <= limit, {#},
      chain[SortBy[GatherBy[#["FieldAliases"], Identity], Length], {}, 0,
        #["PropertyAssignments"]]] &,
    projection["QGRAFVertices"]];
  If[propagators === {}, Return[projection, Module]];
  Join[projection, <|
    "QGRAFPropagators" -> Join[projection["QGRAFPropagators"], propagators],
    "QGRAFVertices" -> vertices,
    "ReverseProjection" -> Join[projection["ReverseProjection"], <|
      "SplitFieldAliases" -> fieldAliases, "SplitVertexAliases" -> vertexAliases|>]
  |>]
], qgraf4SplitTag];

(* Every piece of a split vertex takes the number of the piece that carries
   the compiled vertex, and the auxiliary propagators are removed. *)
qgraf4MergeSplitVertices[vertices_List, propagators_List] := Module[
  {links, pieces, target, renumber},
  links = Select[propagators, KeyExistsQ[#["PropagatorData"], "SplitLink"] &];
  If[links === {}, Return[{vertices, propagators}]];
  pieces = #["VertexNumber"] & /@
    Select[vertices, KeyExistsQ[#["VertexData"], "SplitPiece"] &];
  target = Association@Flatten@Map[
    Function[component, With[{head = First[Complement[component, pieces]]},
      Thread[DeleteCases[component, head] -> head]]],
    ConnectedComponents[Graph[UndirectedEdge @@ Lookup[#["PropagatorData"],
      {"SourceVertexNumber", "TargetVertexNumber"}] & /@ links]]];
  renumber[number_] := Lookup[target, number, number];
  {
    Select[vertices, ! KeyExistsQ[target, #["VertexNumber"]] &],
    Map[
      <|"PropagatorNumber" -> #["PropagatorNumber"], "PropagatorData" -> Join[#["PropagatorData"], <|
        "TargetVertexNumber" -> renumber[#["PropagatorData"]["TargetVertexNumber"]],
        "SourceVertexNumber" -> renumber[#["PropagatorData"]["SourceVertexNumber"]]|>]|> &,
      Select[propagators, ! KeyExistsQ[#["PropagatorData"], "SplitLink"] &]]
  }
];

qgraf4BuildJob[
  workID_,
  unsplitProjection_Association,
  backendData_Association
] := Module[{files, texts, projection},
  If[! AllTrue[Lookup[backendData, {"Executable", "JobDirectory"}, None],
      StringQ[#] && StringTrim[#] =!= "" &],
    Return[Failure["InvalidQGRAF4Backend", <|"Backend" -> backendData|>]]];
  projection = qgraf4SplitVertices[unsplitProjection];
  If[FailureQ[projection], Return[projection]];
  files = <|
    "Data" -> "qgraf4.dat",
    "Model" -> "qgraf4.model",
    "Style" -> "qgraf4.sty",
    "Output" -> "qgraf4.out"
  |>;
  texts = <|
    "Model" -> qgraf4RenderModel[projection],
    "Data" -> qgraf4RenderDataFile[projection, files],
    "Style" -> qgraf4RenderMachineStyle[]
  |>;
  <|"WorkID" -> workID, "QGRAFInput" -> <|
      "Executable" -> backendData["Executable"],
      "JobDirectory" -> backendData["JobDirectory"],
      "Files" -> files,
      "Texts" -> texts,
      "Projection" -> projection
    |>|>
];

RunQGRAF4[job : (KeyValuePattern[{"WorkID" -> _, "QGRAFInput" -> data_Association}]?(RecordQ["QGRAFJob"]))] := Module[
  {executable, files, texts},
  executable = data["Executable"];
  files = data["Files"];
  texts = data["Texts"];
  executionWithOwnedWorkspace[data["JobDirectory"], "qgraf",
    Function[{workspace, write, run}, Module[{localJob, process},
      localJob = <|"WorkID" -> job["WorkID"], "QGRAFInput" -> Join[data, <|"Workspace" -> workspace|>]|>;
      write[files["Model"], texts["Model"]];
      write[files["Data"], texts["Data"]];
      write[files["Style"], texts["Style"]];
      process = executionCaptureProcess[run, {executable, files["Data"]}];
      If[FailureQ[process], Return[process, Module]];
      (* QGRAF reports input errors on its standard error with exit code 0
         and writes no output file. *)
      If[process["ExitCode"] =!= 0 || ! FileExistsQ[FileNameJoin[{workspace, files["Output"]}]],
        Return[Failure["QGRAF4ExecutionFailed", <|"ProcessResult" -> process|>], Module]
      ];
      qgraf4ParseOutput[localJob]
    ]]]
];

RunQGRAF4[job_] := Failure[
  "InvalidQGRAF4Job", <|"Job" -> HoldForm[job]|>
];

qgraf4ParseUnsignedInteger[text_String] := If[
  StringMatchQ[text, RegularExpression["[0-9]+"]],
  FromDigits[text],
  Failure["InvalidQGRAF4UnsignedInteger", <|"Text" -> text|>]
];

qgraf4ParseSignedInteger[text_String] := Which[
  StringStartsQ[text, "-"], -FromDigits[StringDrop[text, 1]],
  StringStartsQ[text, "+"], FromDigits[StringDrop[text, 1]],
  True, FromDigits[text]
];

qgraf4ParseRational[text_String] := Module[{parts, denominator},
  If[! StringMatchQ[text, RegularExpression["[+-]?[0-9]+(/[0-9]+)?"]],
    Return[Failure["InvalidQGRAF4Rational", <|"Text" -> text|>]]
  ];
  parts = StringSplit[text, "/"];
  If[Length[parts] === 1, Return[qgraf4ParseSignedInteger[First[parts]]]];
  denominator = FromDigits[parts[[2]]];
  If[denominator === 0,
    Return[Failure["ZeroQGRAF4RationalDenominator", <|"Text" -> parts[[2]]|>]]];
  Rational[qgraf4ParseSignedInteger[parts[[1]]], denominator]
];

qgraf4ReverseProjection[data_Association] := data["Projection"]["ReverseProjection"];

qgraf4FieldOfAlias[data_Association, alias_String] :=
  qgraf4ReverseProjection[data]["FieldAliasToField"][alias];

qgraf4CompiledVertex[data_Association, alias_String] :=
  qgraf4ReverseProjection[data]["VertexAliasToRecord"][alias];

qgraf4PropagatorAliasKey[aliases_List] := graphIRStableKey[Sort[aliases]];

qgraf4CompiledPropagator[
  data_Association, fieldAlias_String, dualFieldAlias_String
] := Module[{table, key},
  table = qgraf4ReverseProjection[data]["PropagatorAliasPairToRecord"];
  key = qgraf4PropagatorAliasKey[{fieldAlias, dualFieldAlias}];
  table[key]
];

qgraf4RequireParts[
  line_String,
  expected_Integer,
  recordKind_String
] := Module[{parts},
  parts = StringSplit[line, "|"];
  If[
    StringCount[line, "|"] === expected - 1 &&
      Length[parts] === expected && AllTrue[parts, # =!= "" &],
    parts,
    Failure[
      "InvalidQGRAF4RecordFields",
      <|
        "RecordKind" -> recordKind,
        "ExpectedFieldCount" -> expected,
        "ActualFieldCount" -> Length[parts],
        "Line" -> line
      |>
    ]
  ]
];

qgraf4ParseVertex[jobData_Association, line_String] := Module[
  {parts, number, compiledVertex},
  parts = qgraf4RequireParts[line, 3, "VERTEX"];
  If[FailureQ[parts], Return[parts]];
  number = qgraf4ParseUnsignedInteger[parts[[2]]];
  If[FailureQ[number], Return[number]];
  If[MemberQ[Lookup[qgraf4ReverseProjection[jobData], "SplitVertexAliases", {}], parts[[3]]],
    Return[<|"VertexNumber" -> number, "VertexData" -> <|"SplitPiece" -> parts[[3]]|>|>]];
  compiledVertex = qgraf4CompiledVertex[jobData, parts[[3]]];
  <|"VertexNumber" -> number, "VertexData" -> <|"CompiledVertex" -> compiledVertex|>|>
];

qgraf4ParsePropagator[jobData_Association, line_String] := Module[
  {parts, number, target, source, fieldAlias, dualAlias, reverse,
   declarations, sourceLink, field, dualField, compiledPropagator, data},
  parts = qgraf4RequireParts[line, 6, "PROP"];
  If[FailureQ[parts], Return[parts]];
  {number, target, source} = qgraf4ParseUnsignedInteger /@ parts[[{2, 5, 6}]];
  If[! FreeQ[{number, target, source}, _Failure],
    Return[FirstCase[{number, target, source}, f_Failure :> f]]];
  {fieldAlias, dualAlias} = parts[[{3, 4}]];
  reverse = qgraf4ReverseProjection[jobData];
  declarations = reverse["SourceLinkPropagators"];
  sourceLink = Select[declarations,
    Sort[#["FieldAliases"]] === Sort[{fieldAlias, dualAlias}] &];
  data = <|"TargetVertexNumber" -> target, "SourceVertexNumber" -> source|>;
  (* The declared source-link propagator shapes generation and is not a forward-graph edge. *)
  If[sourceLink =!= {}, Return[Nothing]];
  If[MemberQ[Lookup[reverse, "SplitFieldAliases", {}], fieldAlias],
    Return[<|"PropagatorNumber" -> number, "PropagatorData" -> Append[data, "SplitLink" -> fieldAlias]|>]];
  field = qgraf4FieldOfAlias[jobData, fieldAlias];
  dualField = qgraf4FieldOfAlias[jobData, dualAlias];
  compiledPropagator = qgraf4CompiledPropagator[jobData, fieldAlias, dualAlias];
  <|"PropagatorNumber" -> number, "PropagatorData" -> Join[data,
    <|"Field" -> field, "DualField" -> dualField,
      "CompiledPropagator" -> compiledPropagator|>]|>
];

qgraf4ParseDiagramBlock[
  (KeyValuePattern[{"WorkID" -> workID_, "QGRAFInput" -> jobData_Association}]?(RecordQ["QGRAFJob"])), block_List
] := Module[
  {header, diagramNumber, symmetryFactor, vertices = {},
   propagators = {}, parsed, failure},
  header = qgraf4RequireParts[First[block], 2, "DIAGRAM"];
  If[FailureQ[header], Return[header]];
  diagramNumber = qgraf4ParseUnsignedInteger[header[[1]]];
  If[FailureQ[diagramNumber], Return[diagramNumber]];
  symmetryFactor = qgraf4ParseRational[header[[2]]];
  If[FailureQ[symmetryFactor], Return[symmetryFactor]];
  failure = Catch[Do[
    Which[
      StringStartsQ[line, "VERTEX|"],
        parsed = qgraf4ParseVertex[jobData, line];
        If[FailureQ[parsed], Throw[parsed, qgraf4DiagramFailureTag]];
        AppendTo[vertices, parsed],
      StringStartsQ[line, "PROP|"],
        parsed = qgraf4ParsePropagator[jobData, line];
        If[FailureQ[parsed], Throw[parsed, qgraf4DiagramFailureTag]];
        AppendTo[propagators, parsed],
      True,
        Throw[Failure["UnknownQGRAF4DiagramRecord",
          <|"DiagramNumber" -> diagramNumber, "Line" -> line|>],
          qgraf4DiagramFailureTag]
    ], {line, Rest[block]}], qgraf4DiagramFailureTag];
  If[FailureQ[failure], Return[failure]];
  {vertices, propagators} = qgraf4MergeSplitVertices[vertices, propagators];
  <|"QGRAFDiagramID" -> {workID, diagramNumber}, "DiagramData" -> <|
    "SymmetryFactor" -> symmetryFactor,
    "Vertices" -> vertices,
    "Propagators" -> propagators|>|>
];

qgraf4ScanOutput[
  job : (KeyValuePattern[{"WorkID" -> _, "QGRAFInput" -> data_Association}]?(RecordQ["QGRAFJob"])),
  consumer_
] := Module[
  {outputPath, stream, line, lineNumber, block, result, record},
  outputPath = FileNameJoin[{data["Workspace"], data["Files"]["Output"]}];
  stream = OpenRead[outputPath];
  lineNumber = 0;
  block = {};
  result = CheckAbort[
    Catch[
      (* Blank lines are read as records and rejected below. *)
      line = Read[stream, Record, RecordSeparators -> {"\r\n", "\n"}, NullRecords -> True];
      While[line =!= EndOfFile,
        lineNumber++;
        If[line === "" || line =!= StringTrim[line],
          Throw[
            Failure[
              "UnexpectedQGRAF4Whitespace",
              <|"LineNumber" -> lineNumber, "Line" -> line|>
            ],
            qgraf4ScanFailureTag
          ]
        ];
        If[block === {},
          If[StringStartsQ[line, "DIAGRAM|"],
            block = {StringDrop[line, StringLength["DIAGRAM|"]]},
            Throw[Failure["UnexpectedQGRAF4TopLevelRecord",
              <|"LineNumber" -> lineNumber, "Line" -> line|>], qgraf4ScanFailureTag]],
          Which[
            StringStartsQ[line, "DIAGRAM|"],
              Throw[Failure["NestedQGRAF4Diagram",
                <|"LineNumber" -> lineNumber, "Line" -> line|>], qgraf4ScanFailureTag],
            line === "ENDDIAGRAM",
              record = qgraf4ParseDiagramBlock[job, block];
              If[FailureQ[record], Throw[record, qgraf4ScanFailureTag]];
              consumer[record];
              block = {},
            True,
              AppendTo[block, line]]
        ];
        line = Read[stream, Record, RecordSeparators -> {"\r\n", "\n"}, NullRecords -> True]
      ];
      If[block === {}, True,
        Failure["UnterminatedQGRAF4Diagram",
          <|"OutputPath" -> outputPath, "Block" -> block|>]],
      qgraf4ScanFailureTag
    ],
    Close[stream];
    Abort[]
  ];
  Close[stream];
  result
];

qgraf4ParseOutput[job : (KeyValuePattern[{"WorkID" -> _, "QGRAFInput" -> _Association}]?(RecordQ["QGRAFJob"]))] := Module[
  {scan, scanResult},
  scan = Reap[qgraf4ScanOutput[job,
    Function[record, Sow[record, qgraf4RecordTag]]], qgraf4RecordTag];
  scanResult = scan[[1]];
  If[FailureQ[scanResult], Return[scanResult]];
  If[scan[[2]] === {}, {}, First[scan[[2]]]]
];
