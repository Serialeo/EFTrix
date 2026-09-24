(* Backend-neutral QGRAF 4 rendering, execution and parsing.
   EFT-specific topology compilation belongs in Calculation/Graphs/QGRAFProjection.wl. *)

ClearAll[
  qgraf4StableKey,
  qgraf4Alias,
  qgraf4RenderPropagator,
  qgraf4RenderProperty,
  qgraf4RenderTopologyVertex,
  qgraf4RenderExternalDeclaration,
  qgraf4RenderModel,
  qgraf4WrapStatement,
  qgraf4RenderDataFile,
  qgraf4RenderMachineStyle,
  qgraf4BuildJob,
  qgraf4Failure,
  qgraf4JobFilePaths,
  qgraf4ParseOutput,
  qgraf4ParseUnsignedInteger,
  qgraf4ParsePositiveInteger,
  qgraf4ParseSignedInteger,
  qgraf4ParseRational,
  qgraf4Projection,
  qgraf4ReverseProjection,
  qgraf4StableField,
  qgraf4ProjectedVertex,
  qgraf4PropagatorAliasKey,
  qgraf4ProjectedPropagator,
  qgraf4RequireParts,
  qgraf4ParseVertex,
  qgraf4ParsePropagator,
  qgraf4ValidateDiagramReferences,
  qgraf4StripAuxiliaryPropagators,
  qgraf4ParseDiagramBlock,
  qgraf4ScanOutput
];

qgraf4StableKey[expr_] := ToString[
  FullForm[expr],
  InputForm
];

qgraf4Alias[table_Association, id_] := table["Forward"][id];

qgraf4RenderPropagator[projected_Association] :=
  "[" <> StringRiffle[
    Join[
      projected["FieldAliases"],
      {projected["Statistics"]},
      projected["Properties"]
    ],
    ", "
  ] <> "]";

qgraf4RenderProperty[{name_String, value_String}] :=
  name <> "='" <> value <> "'";

qgraf4RenderTopologyVertex[projected_Association] :=
  "[" <> StringRiffle[projected["FieldAliases"], ", "] <>
    "; " <> StringRiffle[
      qgraf4RenderProperty /@ projected["PropertyAssignments"],
      ", "
    ] <> "]";

qgraf4RenderExternalDeclaration[declaration_Association] :=
  declaration["QGRAFProcessFieldAlias"] <> "[" <>
    declaration["MomentumLabel"] <> "]";

(* QGRAF 4 limits input lines to 120 characters; a statement continues with a
   trailing backslash. Breaks fall only after separators, never inside an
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
] := Module[{propagatorLines, topologyLines, orderAliases},
  propagatorLines = qgraf4WrapStatement /@ (qgraf4RenderPropagator /@
    projection["QGRAFPropagators"]);
  topologyLines = qgraf4WrapStatement /@ (qgraf4RenderTopologyVertex /@
    projection["QGRAFVertices"]);
  orderAliases = qgraf4Alias[projection["Aliases"]["PerturbativeOrders"], #] & /@
    projection["PerturbativeOrderNames"];
  StringRiffle[
    Join[
      {
        "% EFTrix finite QGRAF 4 model",
        "[ v_function :: v, r ]",
        qgraf4WrapStatement["[ integer v_function :: " <> StringRiffle[orderAliases, ", "] <> " ]"],
        "",
        "% Propagators"
      },
      propagatorLines,
      {"", "% Vertices"},
      topologyLines,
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
      "loops= " <> ToString[projection["LoopOrder"]] <> ";",
      "loop_momentum= qgk;",
      "options=;"
    },
    Map[
      "true = vsum[" <>
        qgraf4Alias[projection["Aliases"]["PerturbativeOrders"], #] <> ", " <>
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
  "EFTrixQGRAF4|4.0\n",
  "<diagram>\n",
  "DIAGRAM|<diagram_index>|<sign>1|<symmetry_factor>\n",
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
  "ENDEFTrixQGRAF4\n",
  "<exit>\n"
];

qgraf4BuildJob[
  workID_,
  projection_Association,
  QGRAFBackend["4.0", backendData_Association]
] := Module[{files, texts},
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
  QGRAF4Job[
    workID,
    <|
      "Dialect" -> "4.0",
      "Executable" -> backendData["Executable"],
      "Directory" -> backendData["JobDirectory"],
      "Files" -> files,
      "Texts" -> texts,
      "Projection" -> projection
    |>
  ]
];

qgraf4Failure[tag_String, data_Association : <||>] := Failure[tag, data];

qgraf4JobFilePaths[
  QGRAF4Job[_, data_Association]
] := Module[{directory, files, expectedFiles, names},
  directory = Lookup[data, "Directory", Missing["NotSpecified"]];
  files = Lookup[data, "Files", Missing["NotSpecified"]];
  expectedFiles = <|
    "Data" -> "qgraf4.dat",
    "Model" -> "qgraf4.model",
    "Style" -> "qgraf4.sty",
    "Output" -> "qgraf4.out"
  |>;
  If[
    ! StringQ[directory] || StringTrim[directory] === "" || ! AssociationQ[files] ||
      ! SameQ[KeySort[files], KeySort[expectedFiles]],
    Return[qgraf4Failure[
      "InvalidQGRAF4JobFiles",
      <|"Directory" -> directory, "Files" -> files|>
    ]]
  ];
  names = Lookup[files, {"Model", "Data", "Style", "Output"}];
  FileNameJoin[{directory, #}] & /@ names
];

RunQGRAF4[job : QGRAF4Job[_, data_Association]] := Module[
  {paths, executable, files, texts},
  paths = qgraf4JobFilePaths[job];
  If[FailureQ[paths], Return[paths]];
  executable = Lookup[data, "Executable", None];
  files = data["Files"];
  texts = Lookup[data, "Texts", None];
  If[!StringQ[executable] || StringTrim[executable] === "" ||
      !AssociationQ[texts] ||
      !AllTrue[{"Model", "Data", "Style"}, StringQ[Lookup[texts, #, None]] &],
    Return[qgraf4Failure["InvalidQGRAF4ExecutionInput", <||>]]
  ];
  executionWithOwnedWorkspace[data["Directory"], "qgraf",
    Function[{directory, write, run}, Module[{localJob, process, outputPath},
      localJob = QGRAF4Job[job[[1]], Join[data, <|"Directory" -> directory|>]];
      write[files["Model"], texts["Model"]];
      write[files["Data"], texts["Data"]];
      write[files["Style"], texts["Style"]];
      outputPath = FileNameJoin[{directory, files["Output"]}];
      process = executionCaptureProcess[run, {executable, files["Data"]}];
      If[FailureQ[process], Return[process, Module]];
      If[process["ExitCode"] =!= 0 || !FileExistsQ[outputPath],
        Return[qgraf4Failure["QGRAF4ExecutionFailed", <|"ProcessResult" -> process|>], Module]
      ];
      qgraf4ParseOutput[localJob]
    ]]]
];

RunQGRAF4[job_] := qgraf4Failure[
  "InvalidQGRAF4Job", <|"Job" -> HoldForm[job]|>
];

qgraf4ParseUnsignedInteger[text_String] := If[
  StringMatchQ[text, RegularExpression["[0-9]+"]],
  FromDigits[text],
  qgraf4Failure["InvalidQGRAF4UnsignedInteger", <|"Text" -> text|>]
];

qgraf4ParsePositiveInteger[text_String] := Module[{value},
  value = qgraf4ParseUnsignedInteger[text];
  If[
    FailureQ[value] || ! Positive[value],
    If[
      FailureQ[value],
      value,
      qgraf4Failure["InvalidQGRAF4PositiveInteger", <|"Text" -> text|>]
    ],
    value
  ]
];

qgraf4ParseSignedInteger[text_String] := If[
  StringMatchQ[text, RegularExpression["[+-]?[0-9]+"]],
  Which[
    StringStartsQ[text, "-"], -FromDigits[StringDrop[text, 1]],
    StringStartsQ[text, "+"], FromDigits[StringDrop[text, 1]],
    True, FromDigits[text]
  ],
  qgraf4Failure["InvalidQGRAF4SignedInteger", <|"Text" -> text|>]
];

qgraf4ParseRational[text_String] := Module[
  {parts, numerator, denominator},
  If[! StringMatchQ[text, RegularExpression["[+-]?[0-9]+(/[0-9]+)?"]],
    Return[qgraf4Failure["InvalidQGRAF4Rational", <|"Text" -> text|>]]
  ];
  parts = StringSplit[text, "/"];
  Which[
    Length[parts] === 1,
      qgraf4ParseSignedInteger[First[parts]],
    Length[parts] === 2,
      numerator = qgraf4ParseSignedInteger[parts[[1]]];
      denominator = qgraf4ParsePositiveInteger[parts[[2]]];
      If[
        FailureQ[numerator],
        numerator,
        If[
          FailureQ[denominator],
          denominator,
          Rational[numerator, denominator]
        ]
      ],
    True,
      qgraf4Failure["InvalidQGRAF4Rational", <|"Text" -> text|>]
  ]
];


qgraf4Projection[data_Association] := data["Projection"];
qgraf4ReverseProjection[data_Association] := qgraf4Projection[data]["ReverseProjection"];

qgraf4StableField[data_Association, alias_String] := Module[{field},
  field = Lookup[qgraf4ReverseProjection[data]["StableFieldAliases"],
    alias, Missing["NotFound"]];
  If[MissingQ[field],
    qgraf4Failure["UnknownQGRAF4FieldAlias", <|"Alias" -> alias|>], field]
];

qgraf4ProjectedVertex[data_Association, alias_String] := Module[{record},
  record = Lookup[qgraf4ReverseProjection[data]["VertexAliasToRecord"],
    alias, Missing["NotFound"]];
  If[MissingQ[record],
    qgraf4Failure["UnknownQGRAF4VertexAlias", <|"Alias" -> alias|>], record]
];

qgraf4PropagatorAliasKey[aliases_List] := qgraf4StableKey[Sort[aliases]];

qgraf4ProjectedPropagator[
  data_Association, fieldAlias_String, dualFieldAlias_String
] := Module[{table, key, record},
  table = qgraf4ReverseProjection[data]["PropagatorAliasPairToRecord"];
  key = qgraf4PropagatorAliasKey[{fieldAlias, dualFieldAlias}];
  record = Lookup[table, key, Missing["NotFound"]];
  If[MissingQ[record],
    qgraf4Failure["UnknownQGRAF4PropagatorAliasPair",
      <|"FieldAlias" -> fieldAlias, "DualFieldAlias" -> dualFieldAlias|>],
    record]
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
    qgraf4Failure[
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
  {parts, number, projected},
  parts = qgraf4RequireParts[line, 3, "VERTEX"];
  If[FailureQ[parts], Return[parts]];
  If[parts[[1]] =!= "VERTEX",
    Return[qgraf4Failure["InvalidQGRAF4VertexRecord", <|"Line" -> line|>]]];
  number = qgraf4ParsePositiveInteger[parts[[2]]];
  If[FailureQ[number], Return[number]];
  projected = qgraf4ProjectedVertex[jobData, parts[[3]]];
  If[FailureQ[projected], Return[projected]];
  QGRAFVertexRecord[number, <|
    "ProjectionVertex" -> projected,
    "ProjectionVertexAlias" -> parts[[3]]|>]
];

qgraf4ParsePropagator[jobData_Association, line_String] := Module[
  {parts, number, target, source, fieldAlias, dualAlias, reverse,
   declarations, auxiliary, field, dualField, projected, data},
  parts = qgraf4RequireParts[line, 6, "PROP"];
  If[FailureQ[parts], Return[parts]];
  If[parts[[1]] =!= "PROP",
    Return[qgraf4Failure["InvalidQGRAF4PropagatorRecord", <|"Line" -> line|>]]];
  {number, target, source} = qgraf4ParsePositiveInteger /@ parts[[{2, 5, 6}]];
  If[! FreeQ[{number, target, source}, _Failure],
    Return[FirstCase[{number, target, source}, f_Failure :> f]]];
  {fieldAlias, dualAlias} = parts[[{3, 4}]];
  reverse = qgraf4ReverseProjection[jobData];
  declarations = reverse["AuxiliaryPropagators"];
  auxiliary = Select[declarations,
    Sort[#["FieldAliases"]] === Sort[{fieldAlias, dualAlias}] &];
  data = <|"TargetVertexNumber" -> target, "SourceVertexNumber" -> source|>;
  If[auxiliary =!= {},
    Return[QGRAFPropagatorRecord[number, Join[data,
      <|"AuxiliaryFieldAliases" -> {fieldAlias, dualAlias}|>]]]];
  field = qgraf4StableField[jobData, fieldAlias];
  dualField = qgraf4StableField[jobData, dualAlias];
  projected = qgraf4ProjectedPropagator[jobData, fieldAlias, dualAlias];
  If[! FreeQ[{field, dualField, projected}, _Failure],
    Return[FirstCase[{field, dualField, projected}, f_Failure :> f]]];
  QGRAFPropagatorRecord[number, Join[data,
    <|"Field" -> field, "DualField" -> dualField,
      "ProjectionPropagator" -> projected|>]]
];

(* Strip explicitly declared auxiliary edges from the backend graph.
   Counts, endpoint aliases, augmented connectivity and topology are checked
   before removal. No absent/failed contribution is replaced by an empty list. *)
qgraf4StripAuxiliaryPropagators[jobData_Association, vertices_List, propagators_List] := Module[
  {projection, reverse, declarations, auxiliary, retained, aliases, matches,
   endpoints, allowed, order, topology, failure},
  projection = qgraf4Projection[jobData];
  reverse = qgraf4ReverseProjection[jobData];
  declarations = reverse["AuxiliaryPropagators"];
  auxiliary = Select[propagators, KeyExistsQ[#[[2]], "AuxiliaryFieldAliases"] &];
  aliases = Association[(#[[1]] -> #[[2, "ProjectionVertexAlias"]]) & /@ vertices];
  failure = Catch[Do[
    matches = Select[auxiliary, Sort[#[[2, "AuxiliaryFieldAliases"]]] === Sort[decl["FieldAliases"]] &];
    If[Length[matches] =!= decl["Multiplicity"], Throw[qgraf4Failure["AuxiliaryPropagatorMultiplicityMismatch"]]];
    Do[
      endpoints = Lookup[edge[[2]], {"TargetVertexNumber", "SourceVertexNumber"}];
      order = Select[Permutations[{1, 2}], edge[[2, "AuxiliaryFieldAliases"]][[#]] === decl["FieldAliases"] &];
      allowed = decl["EndpointVertexAliases"];
      If[! DuplicateFreeQ[endpoints] || ! AnyTrue[order,
          And @@ MapThread[MemberQ, {allowed, Lookup[aliases, endpoints[[#]]]}] &],
        Throw[qgraf4Failure["AuxiliaryPropagatorEndpointMismatch"]]],
      {edge, matches}],
    {decl, declarations}]; True];
  If[FailureQ[failure], Return[failure]];
  topology = GraphTopologyData[First /@ vertices,
    (Lookup[#[[2]], {"TargetVertexNumber", "SourceVertexNumber"}] &) /@ propagators];
  If[FailureQ[topology], Return[topology]];
  If[topology["ConnectedComponentCount"] =!= 1 || topology["LoopOrder"] =!= projection["LoopOrder"],
    Return[qgraf4Failure["AugmentedQGRAFTopologyMismatch", <|"Topology" -> topology|>]]];
  retained = Select[propagators, ! KeyExistsQ[#[[2]], "AuxiliaryFieldAliases"] &];
  <|"Propagators" -> retained|>
];

qgraf4ValidateDiagramReferences[vertices_List, propagators_List] := Module[
  {vertexNumbers = First /@ vertices, propagatorNumbers = First /@ propagators,
   endpoints},
  endpoints = Flatten[Lookup[#[[2]],
    {"TargetVertexNumber", "SourceVertexNumber"}] & /@ propagators];
  If[vertices === {} || !DuplicateFreeQ[vertexNumbers] ||
      !DuplicateFreeQ[propagatorNumbers] || !ContainsAll[vertexNumbers, endpoints],
    qgraf4Failure["InvalidQGRAF4DiagramReferences", <||>], True]
];

qgraf4ParseDiagramBlock[
  QGRAF4Job[jobID_, jobData_Association], block_List
] := Module[
  {header, diagramNumber, rawSign, combinatorialFactor, vertices = {},
   propagators = {}, parsed, failure, referenceValidation, auxiliaryProjection},
  If[block === {}, Return[qgraf4Failure["EmptyQGRAF4DiagramBlock", <||>]]];
  header = qgraf4RequireParts[First[block], 3, "DIAGRAM"];
  If[FailureQ[header], Return[header]];
  diagramNumber = qgraf4ParsePositiveInteger[header[[1]]];
  If[FailureQ[diagramNumber], Return[diagramNumber]];
  rawSign = qgraf4ParseRational[header[[2]]];
  If[FailureQ[rawSign], Return[rawSign]];
  If[! MemberQ[{-1, 1}, rawSign],
    Return[qgraf4Failure["InvalidQGRAF4DiagramSign",
      <|"DiagramNumber" -> diagramNumber, "RawSign" -> rawSign|>]]];
  combinatorialFactor = qgraf4ParseRational[header[[3]]];
  If[FailureQ[combinatorialFactor], Return[combinatorialFactor]];
  If[! Positive[combinatorialFactor],
    Return[qgraf4Failure["InvalidQGRAF4CombinatorialFactor",
      <|"DiagramNumber" -> diagramNumber, "Factor" -> combinatorialFactor|>]]];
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
        Throw[qgraf4Failure["UnknownQGRAF4DiagramRecord",
          <|"DiagramNumber" -> diagramNumber, "Line" -> line|>],
          qgraf4DiagramFailureTag]
    ], {line, Rest[block]}], qgraf4DiagramFailureTag];
  If[FailureQ[failure], Return[failure]];
  referenceValidation = qgraf4ValidateDiagramReferences[vertices, propagators];
  If[FailureQ[referenceValidation], Return[referenceValidation]];
  auxiliaryProjection = qgraf4StripAuxiliaryPropagators[jobData, vertices, propagators];
  If[FailureQ[auxiliaryProjection], Return[auxiliaryProjection]];
  QGRAFDiagramRecord[{jobID, diagramNumber}, <|
    "RawSign" -> rawSign,
    "CombinatorialFactor" -> combinatorialFactor,
    "Vertices" -> vertices,
    "Propagators" -> auxiliaryProjection["Propagators"]|>]
];

qgraf4ScanOutput[
  job : QGRAF4Job[_, _Association],
  consumer_
] := Module[
  {paths, outputPath, stream, line, lineNumber, state, block, result, record, closeResult},
  paths = qgraf4JobFilePaths[job];
  If[FailureQ[paths], Return[paths]];
  outputPath = Last[paths];
  If[FileType[outputPath] =!= File,
    Return[qgraf4Failure[
      "QGRAF4OutputFileUnavailable",
      <|"OutputPath" -> outputPath|>
    ]]
  ];
  stream = Check[OpenRead[outputPath], $Failed];
  If[stream === $Failed,
    Return[qgraf4Failure[
      "QGRAF4OutputOpenFailed",
      <|"OutputPath" -> outputPath|>
    ]]
  ];
  lineNumber = 0;
  state = "Header";
  block = {};
  result = CheckAbort[
    Catch[
      (* Preserve blank records: ReadLine would silently skip malformed input. *)
      line = Read[stream, Record, RecordSeparators -> {"\r\n", "\n"}, NullRecords -> True];
      While[line =!= EndOfFile,
        lineNumber++;
        If[! StringQ[line],
          Throw[qgraf4Failure[
            "QGRAF4OutputReadFailed",
            <|"OutputPath" -> outputPath, "LineNumber" -> lineNumber|>
          ], qgraf4ScanFailureTag]
        ];
        If[line === "" || line =!= StringTrim[line],
          Throw[
            qgraf4Failure[
              "UnexpectedQGRAF4Whitespace",
              <|"LineNumber" -> lineNumber, "Line" -> line|>
            ],
            qgraf4ScanFailureTag
          ]
        ];
        Switch[
          state,
          "Header",
            If[
              line === "EFTrixQGRAF4|4.0",
              state = "Body",
              Throw[
                qgraf4Failure[
                  "QGRAF4HeaderRequired",
                  <|"LineNumber" -> lineNumber, "Line" -> line|>
                ],
                qgraf4ScanFailureTag
              ]
            ],
          "Body",
            If[
              block === {},
              Which[
                StringStartsQ[line, "DIAGRAM|"],
                  block = {StringDrop[line, StringLength["DIAGRAM|"]]},
                line === "ENDEFTrixQGRAF4",
                  state = "Done",
                True,
                  Throw[
                    qgraf4Failure[
                      "UnexpectedQGRAF4TopLevelRecord",
                      <|"LineNumber" -> lineNumber, "Line" -> line|>
                    ],
                    qgraf4ScanFailureTag
                  ]
              ],
              Which[
                StringStartsQ[line, "DIAGRAM|"],
                  Throw[
                    qgraf4Failure[
                      "NestedQGRAF4Diagram",
                      <|"LineNumber" -> lineNumber, "Line" -> line|>
                    ],
                    qgraf4ScanFailureTag
                  ],
                line === "ENDEFTrixQGRAF4",
                  Throw[
                    qgraf4Failure[
                      "UnterminatedQGRAF4Diagram",
                      <|"LineNumber" -> lineNumber, "Block" -> block|>
                    ],
                    qgraf4ScanFailureTag
                  ],
                line === "ENDDIAGRAM",
                  record = qgraf4ParseDiagramBlock[
                    job,
                    block
                  ];
                  If[FailureQ[record],
                    Throw[record, qgraf4ScanFailureTag]
                  ];
                  consumer[record];
                  block = {},
                True,
                  AppendTo[block, line]
              ]
            ],
          "Done",
            Throw[
              qgraf4Failure[
                "QGRAF4TrailingContent",
                <|"LineNumber" -> lineNumber, "Line" -> line|>
              ],
              qgraf4ScanFailureTag
            ]
        ];
        line = Read[stream, Record, RecordSeparators -> {"\r\n", "\n"}, NullRecords -> True]
      ];
      Which[
        state === "Header",
          qgraf4Failure["QGRAF4HeaderRequired", <|"OutputPath" -> outputPath|>],
        block =!= {},
          qgraf4Failure[
            "UnterminatedQGRAF4Diagram",
            <|"OutputPath" -> outputPath, "Block" -> block|>
          ],
        state =!= "Done",
          qgraf4Failure["QGRAF4FooterRequired", <|"OutputPath" -> outputPath|>],
        True,
          True
      ],
      qgraf4ScanFailureTag
    ],
    Check[Close[stream], Null];
    Abort[]
  ];
  closeResult = Check[Close[stream], $Failed];
  If[
    closeResult === $Failed && ! FailureQ[result],
    qgraf4Failure[
      "QGRAF4OutputStreamCloseFailed",
      <|"OutputPath" -> outputPath|>
    ],
    result
  ]
];

qgraf4ParseOutput[job : QGRAF4Job[_, _Association]] := Module[
  {scan, scanResult, records, diagramNumbers},
  scan = Reap[qgraf4ScanOutput[job,
    Function[record, Sow[record, qgraf4RecordTag]]], qgraf4RecordTag];
  scanResult = scan[[1]];
  If[FailureQ[scanResult], Return[scanResult]];
  records = If[scan[[2]] === {}, {}, First[scan[[2]]]];
  diagramNumbers = #[[1,2]] & /@ records;
  If[! DuplicateFreeQ[diagramNumbers],
    qgraf4Failure["DuplicateQGRAF4DiagramNumber",
      <|"DiagramNumbers" -> diagramNumbers|>], records]
];
