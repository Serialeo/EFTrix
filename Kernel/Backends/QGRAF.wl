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
  qgraf4CleanupJobFiles,
  qgraf4CleanupPaths,
  qgraf4CleanupOnAbort,
  qgraf4WriteInputFiles,
  qgraf4ParseUnsignedInteger,
  qgraf4ParsePositiveInteger,
  qgraf4ParseSignedInteger,
  qgraf4ParseRational,
  qgraf4OutputLines,
  qgraf4Projection,
  qgraf4ReverseProjection,
  qgraf4StableField,
  qgraf4ExternalDeclaration,
  qgraf4RetainExternalAliasQ,
  qgraf4SuppressRayAliasQ,
  qgraf4ProjectedVertex,
  qgraf4PropagatorAliasKey,
  qgraf4ProjectedPropagator,
  qgraf4RequireParts,
  qgraf4ParseExternal,
  qgraf4ParseRay,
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

qgraf4RenderMachineStyle[
  projection_Association
] := Module[{orderColumns},
  orderColumns = StringJoin[
    ("|[" <> qgraf4Alias[
        projection["Aliases"]["PerturbativeOrders"],
        #
      ] <> "]") & /@ projection["PerturbativeOrderNames"]
  ];
  StringJoin[
    "<prologue>\n",
    "EFTrixQGRAF4|4.0\n",
    "<diagram>\n",
    "DIAGRAM|<diagram_index>|<sign>1|<symmetry_factor>\n",
    "<in_loop>",
    "IN|<in_index>|<field>|<field_index>|<momentum>|<vertex_index>\n",
    "<end>",
    "<out_loop>",
    "OUT|<out_index>|<field>|<field_index>|<momentum>|<vertex_index>\n",
    "<end>",
    "<vertex_loop>",
    "VERTEX|<vertex_index>|[v]|[r]", orderColumns, "\n",
    "<ray_loop>",
    "RAY|<vertex_index>|<field>|<field_index>|<momentum>\n",
    "<end>",
    "ENDVERTEX|<vertex_index>\n",
    "<end>",
    "<propagator_loop>",
    "PROP|<propagator_index>|<field>|<field_index>|<momentum>|\n",
    "<back><dual-field>|<dual-field_index>|<dual-momentum>|\n",
    "<back>",
    "<vertex_index>|<dual-vertex_index>\n",
    "<end>",
    "ENDDIAGRAM\n",
    "<epilogue>\n",
    "ENDEFTrixQGRAF4\n",
    "<exit>\n"
  ]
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
    "Style" -> qgraf4RenderMachineStyle[projection]
  |>;
  QGRAF4Job[
    workID,
    <|
      "Dialect" -> "4.0",
      "Executable" -> backendData["Executable"],
      "Directory" -> backendData["JobDirectory"],
      "Files" -> files,
      "Texts" -> texts,
      "Projection" -> projection,
      "Metadata" -> Lookup[projection, "Metadata", <||>]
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

qgraf4CleanupJobFiles[job_QGRAF4Job] := Module[{paths},
  paths = qgraf4JobFilePaths[job];
  If[FailureQ[paths], paths, qgraf4CleanupPaths[paths]]
];

qgraf4CleanupPaths[paths_List] := Module[{failed},
  failed = Select[
    paths,
    Function[path,
      Switch[
        FileType[path],
        None, False,
        File, Check[DeleteFile[path]; FileExistsQ[path], True],
        _, True
      ]
    ]
  ];
  If[
    failed === {},
    True,
    qgraf4Failure[
      "QGRAF4JobCleanupFailed",
      <|"Paths" -> failed|>
    ]
  ]
];

qgraf4CleanupOnAbort[paths_List] := Module[{cleanup},
  cleanup = qgraf4CleanupPaths[paths];
  If[FailureQ[cleanup], Message[RunQGRAF4::cleanup, cleanup]];
  Abort[]
];

qgraf4WriteInputFiles[
  job : QGRAF4Job[_, data_Association]
] := Module[
  {paths, directory, files, texts, specifications, existing, created, result, cleanup, failure},
  paths = qgraf4JobFilePaths[job];
  If[FailureQ[paths], Return[paths]];
  directory = Lookup[data, "Directory", Missing["NotSpecified"]];
  files = Lookup[data, "Files", Missing["NotSpecified"]];
  texts = Lookup[data, "Texts", Missing["NotSpecified"]];
  If[
    ! StringQ[directory] || ! DirectoryQ[directory] ||
      ! AssociationQ[files] || ! AssociationQ[texts],
    Return[qgraf4Failure[
      "InvalidQGRAF4InputDestination",
      <|"Directory" -> directory, "Files" -> files|>
    ]]
  ];
  specifications = {
    {"Model", "Model"},
    {"Data", "Data"},
    {"Style", "Style"}
  };
  If[
    ! AllTrue[
      specifications,
      Function[spec,
        StringQ[Lookup[files, spec[[1]], Missing["NotSpecified"]]] &&
          StringQ[Lookup[texts, spec[[2]], Missing["NotSpecified"]]]
      ]
    ],
    Return[qgraf4Failure[
      "InvalidQGRAF4InputSpecification",
      <|"Files" -> files, "Texts" -> texts|>
    ]]
  ];
  (* Existing inputs or output are a collision, never permission to delete
     another invocation's files or reuse an earlier backend result. *)
  existing = Select[paths, FileExistsQ];
  If[
    existing =!= {},
    Return[qgraf4Failure[
      "QGRAF4JobFilesAlreadyExist",
      <|"Paths" -> existing|>
    ]]
  ];
  created = {};
  failure = CheckAbort[Catch[
    Do[
      (* Export may fail after creating a partial file. *)
      AppendTo[created, FileNameJoin[{directory, files[spec[[1]]]}]];
      result = Check[
        Export[
          FileNameJoin[{directory, files[spec[[1]]]}],
          texts[spec[[2]]],
          "Text"
        ],
        $Failed
      ];
      If[
        result === $Failed ||
          ! FileExistsQ[FileNameJoin[{directory, files[spec[[1]]]}]],
        cleanup = qgraf4CleanupPaths[created];
        Throw[
          If[
            ! FailureQ[cleanup],
            qgraf4Failure[
              "QGRAF4InputWriteFailed",
              <|
                "FileRole" -> spec[[1]],
                "Path" -> FileNameJoin[{directory, files[spec[[1]]]}]
              |>
            ],
            qgraf4Failure[
              "QGRAF4InputWriteAndCleanupFailed",
              <|
                "FileRole" -> spec[[1]],
                "Path" -> FileNameJoin[{directory, files[spec[[1]]]}],
                "CleanupFailure" -> cleanup
              |>
            ]
          ],
          qgraf4InputWriteFailureTag
        ]
      ],
      {spec, specifications}
    ],
    qgraf4InputWriteFailureTag
  ], qgraf4CleanupOnAbort[created]];
  If[FailureQ[failure], failure, True]
];

RunQGRAF4::process =
  "QGRAF 4 could not be started with executable `1` in directory `2`.";

RunQGRAF4::output =
  "QGRAF 4 did not generate `1`. Exit code: `2`. Standard output: `3` Standard error: `4`";

RunQGRAF4::cleanup =
  "Temporary QGRAF files could not be removed after an abort: `1`.";

RunQGRAF4[job : QGRAF4Job[_, data_Association]] := Module[
  {paths, result, outputPath, inputWrite, cleanup},
  (* Validate the file contract before any filesystem mutation. *)
  paths = qgraf4JobFilePaths[job];
  If[FailureQ[paths], Return[paths]];
  outputPath = Last[paths];
  inputWrite = qgraf4WriteInputFiles[job];
  If[FailureQ[inputWrite], Return[inputWrite]];
  CheckAbort[
    result = Check[
      RunProcess[
        {Lookup[data, "Executable", Missing["NotSpecified"]], data["Files"]["Data"]},
        ProcessDirectory -> data["Directory"]
      ],
      $Failed
    ];
    If[result === $Failed,
      Message[
        RunQGRAF4::process,
        Lookup[data, "Executable", Missing["NotSpecified"]],
        data["Directory"]
      ];
      cleanup = qgraf4CleanupJobFiles[job];
      Return[If[
        FailureQ[cleanup],
        qgraf4Failure[
          "QGRAF4ProcessAndCleanupFailed",
          <|"CleanupFailure" -> cleanup|>
        ],
        qgraf4Failure[
          "QGRAF4ProcessStartFailed",
          <|"Executable" -> Lookup[data, "Executable", Missing["NotSpecified"]]|>
        ]
      ]]
    ];
    If[
      result["ExitCode"] =!= 0 || ! FileExistsQ[outputPath],
      Message[
        RunQGRAF4::output,
        outputPath,
        result["ExitCode"],
        result["StandardOutput"],
        result["StandardError"]
      ];
      cleanup = qgraf4CleanupJobFiles[job];
      Return[If[
        FailureQ[cleanup],
        qgraf4Failure[
          "QGRAF4ExecutionAndCleanupFailed",
          <|"ProcessResult" -> result, "CleanupFailure" -> cleanup|>
        ],
        qgraf4Failure[
          "QGRAF4ExecutionFailed",
          <|"ProcessResult" -> result, "OutputPath" -> outputPath|>
        ]
      ]]
    ];
    result,
    qgraf4CleanupOnAbort[paths]
  ]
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

qgraf4OutputLines[text_String] := StringSplit[
  text,
  {"\r\n", "\n", "\r"}
];

qgraf4Projection[data_Association] := Module[{projection},
  projection = Lookup[data, "Projection", Missing["NotSpecified"]];
  If[
    AssociationQ[projection],
    projection,
    qgraf4Failure[
      "InvalidQGRAF4Projection",
      <|"Projection" -> projection|>
    ]
  ]
];

qgraf4ReverseProjection[data_Association] := Module[
  {projection, reverse},
  projection = qgraf4Projection[data];
  If[FailureQ[projection], Return[projection]];
  reverse = Lookup[projection, "ReverseProjection", Missing["NotSpecified"]];
  If[
    AssociationQ[reverse],
    reverse,
    qgraf4Failure[
      "InvalidQGRAF4ReverseProjection",
      <|"ReverseProjection" -> reverse|>
    ]
  ]
];

qgraf4StableField[data_Association, alias_String] := Module[
  {reverse, aliases, field},
  reverse = qgraf4ReverseProjection[data];
  If[FailureQ[reverse], Return[reverse]];
  aliases = Lookup[reverse, "StableFieldAliases", Missing["NotSpecified"]];
  If[! AssociationQ[aliases],
    Return[qgraf4Failure[
      "InvalidQGRAF4StableFieldAliases",
      <|"Aliases" -> aliases|>
    ]]
  ];
  field = Lookup[aliases, alias, Missing["NotFound"]];
  If[
    MissingQ[field],
    qgraf4Failure["UnknownQGRAF4FieldAlias", <|"Alias" -> alias|>],
    field
  ]
];

qgraf4ExternalDeclaration[
  data_Association,
  direction_,
  alias_String
] := Module[{reverse, byDirection, declarations, declaration},
  reverse = qgraf4ReverseProjection[data];
  If[FailureQ[reverse], Return[reverse]];
  byDirection = Lookup[
    reverse,
    "ExternalAliasToDeclarationByDirection",
    Missing["NotSpecified"]
  ];
  declarations = If[
    AssociationQ[byDirection],
    Lookup[byDirection, direction, Missing["NotFound"]],
    Missing["NotFound"]
  ];
  If[! AssociationQ[declarations],
    Return[qgraf4Failure[
      "UnknownQGRAF4ExternalDirection",
      <|"Direction" -> direction|>
    ]]
  ];
  declaration = Lookup[declarations, alias, Missing["NotFound"]];
  If[
    AssociationQ[declaration],
    declaration,
    qgraf4Failure[
      "UnknownQGRAF4ExternalAlias",
      <|"Direction" -> direction, "Alias" -> alias|>
    ]
  ]
];

qgraf4RetainExternalAliasQ[
  data_Association,
  direction_,
  alias_String
] := Module[{declaration, retain},
  declaration = qgraf4ExternalDeclaration[data, direction, alias];
  If[FailureQ[declaration], Return[declaration]];
  retain = Lookup[declaration, "RetainOutput", True];
  If[
    BooleanQ[retain],
    retain,
    qgraf4Failure[
      "InvalidQGRAF4ExternalRetention",
      <|"Direction" -> direction, "Alias" -> alias, "RetainOutput" -> retain|>
    ]
  ]
];

qgraf4SuppressRayAliasQ[
  data_Association,
  alias_String
] := Module[{reverse, aliases},
  reverse = qgraf4ReverseProjection[data];
  If[FailureQ[reverse], Return[reverse]];
  aliases = Lookup[reverse, "SuppressedRayAliases", Missing["NotSpecified"]];
  If[
    ListQ[aliases],
    MemberQ[aliases, alias],
    qgraf4Failure[
      "InvalidQGRAF4SuppressedRayAliases",
      <|"Aliases" -> aliases|>
    ]
  ]
];

qgraf4ProjectedVertex[
  data_Association,
  alias_String
] := Module[{reverse, table, record},
  reverse = qgraf4ReverseProjection[data];
  If[FailureQ[reverse], Return[reverse]];
  table = Lookup[reverse, "VertexAliasToRecord", Missing["NotSpecified"]];
  If[! AssociationQ[table],
    Return[qgraf4Failure[
      "InvalidQGRAF4VertexAliasTable",
      <|"Table" -> table|>
    ]]
  ];
  record = Lookup[table, alias, Missing["NotFound"]];
  If[
    MissingQ[record],
    qgraf4Failure["UnknownQGRAF4VertexAlias", <|"Alias" -> alias|>],
    record
  ]
];

qgraf4PropagatorAliasKey[aliases_List] :=
  qgraf4StableKey[Sort[aliases]];

qgraf4ProjectedPropagator[
  data_Association,
  fieldAlias_String,
  dualFieldAlias_String
] := Module[{reverse, table, key, record},
  reverse = qgraf4ReverseProjection[data];
  If[FailureQ[reverse], Return[reverse]];
  table = Lookup[
    reverse,
    "PropagatorAliasPairToRecord",
    Missing["NotSpecified"]
  ];
  If[! AssociationQ[table],
    Return[qgraf4Failure[
      "InvalidQGRAF4PropagatorAliasTable",
      <|"Table" -> table|>
    ]]
  ];
  key = qgraf4PropagatorAliasKey[{fieldAlias, dualFieldAlias}];
  record = Lookup[table, key, Missing["NotFound"]];
  If[
    MissingQ[record],
    qgraf4Failure[
      "UnknownQGRAF4PropagatorAliasPair",
      <|"FieldAlias" -> fieldAlias, "DualFieldAlias" -> dualFieldAlias|>
    ],
    record
  ]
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

qgraf4ParseExternal[
  jobData_Association,
  direction_,
  line_String
] := Module[
  {parts, index, fieldIndex, vertexNumber, declaration, retain, fieldID, expectedMomentum},
  parts = qgraf4RequireParts[line, 6, direction];
  If[FailureQ[parts], Return[parts]];
  If[
    ! SameQ[parts[[1]], If[direction === "In", "IN", "OUT"]],
    Return[qgraf4Failure[
      "QGRAF4ExternalDirectionMismatch",
      <|"Direction" -> direction, "Line" -> line|>
    ]]
  ];
  index = qgraf4ParsePositiveInteger[parts[[2]]];
  If[FailureQ[index], Return[index]];
  fieldIndex = qgraf4ParseSignedInteger[parts[[4]]];
  If[FailureQ[fieldIndex], Return[fieldIndex]];
  vertexNumber = qgraf4ParsePositiveInteger[parts[[6]]];
  If[FailureQ[vertexNumber], Return[vertexNumber]];
  declaration = qgraf4ExternalDeclaration[jobData, direction, parts[[3]]];
  If[FailureQ[declaration], Return[declaration]];
  expectedMomentum = Lookup[declaration, "MomentumLabel", Missing["NotSpecified"]];
  If[
    ! StringQ[expectedMomentum] || ! SameQ[parts[[5]], expectedMomentum],
    Return[qgraf4Failure[
      "QGRAF4ExternalMomentumLabelMismatch",
      <|
        "Direction" -> direction,
        "Alias" -> parts[[3]],
        "ExpectedMomentumLabel" -> expectedMomentum,
        "ActualMomentumLabel" -> parts[[5]]
      |>
    ]]
  ];
  fieldID = Lookup[declaration, "StableFieldID", Missing["NotSpecified"]];
  If[MissingQ[fieldID],
    Return[qgraf4Failure[
      "QGRAF4ExternalStableFieldRequired",
      <|"Direction" -> direction, "Alias" -> parts[[3]]|>
    ]]
  ];
  retain = qgraf4RetainExternalAliasQ[jobData, direction, parts[[3]]];
  If[FailureQ[retain], Return[retain]];
  If[
    ! retain,
    None,
    QGRAFExternalRecord[
      {direction, index},
      <|
        "Direction" -> direction,
        "Field" -> fieldID,
        "FieldIndex" -> fieldIndex,
        "MomentumLabel" -> parts[[5]],
        "VertexNumber" -> vertexNumber
      |>
    ]
  ]
];

qgraf4ParseRay[
  jobData_Association,
  line_String
] := Module[
  {parts, vertexNumber, fieldIndex, fieldID, suppressed},
  parts = qgraf4RequireParts[line, 5, "RAY"];
  If[FailureQ[parts], Return[parts]];
  If[parts[[1]] =!= "RAY",
    Return[qgraf4Failure["InvalidQGRAF4RayRecord", <|"Line" -> line|>]]
  ];
  vertexNumber = qgraf4ParsePositiveInteger[parts[[2]]];
  If[FailureQ[vertexNumber], Return[vertexNumber]];
  fieldIndex = qgraf4ParseSignedInteger[parts[[4]]];
  If[FailureQ[fieldIndex], Return[fieldIndex]];
  If[parts[[5]] === "",
    Return[qgraf4Failure["QGRAF4RayMomentumLabelRequired", <|"Line" -> line|>]]
  ];
  suppressed = qgraf4SuppressRayAliasQ[jobData, parts[[3]]];
  If[FailureQ[suppressed], Return[suppressed]];
  If[
    suppressed,
    None,
    fieldID = qgraf4StableField[jobData, parts[[3]]];
    If[FailureQ[fieldID], Return[fieldID]];
    QGRAFRayRecord[
      {vertexNumber, fieldIndex},
      <|
        "VertexNumber" -> vertexNumber,
        "Field" -> fieldID,
        "FieldIndex" -> fieldIndex,
        "MomentumLabel" -> parts[[5]]
      |>
    ]
  ]
];

qgraf4ParseVertex[
  jobData_Association,
  line_String
] := Module[
  {
    projection,
    names,
    parts,
    vertexNumber,
    projectedVertex,
    rawValues,
    failure,
    rawOrder,
    projectedData,
    expectedRole,
    expectedOrder
  },
  projection = qgraf4Projection[jobData];
  If[FailureQ[projection], Return[projection]];
  names = Lookup[projection, "PerturbativeOrderNames", Missing["NotSpecified"]];
  If[! MatchQ[names, {___String}],
    Return[qgraf4Failure[
      "InvalidQGRAF4PerturbativeOrderNames",
      <|"Names" -> names|>
    ]]
  ];
  parts = qgraf4RequireParts[line, 4 + Length[names], "VERTEX"];
  If[FailureQ[parts], Return[parts]];
  If[parts[[1]] =!= "VERTEX",
    Return[qgraf4Failure["InvalidQGRAF4VertexRecord", <|"Line" -> line|>]]
  ];
  vertexNumber = qgraf4ParsePositiveInteger[parts[[2]]];
  If[FailureQ[vertexNumber], Return[vertexNumber]];
  projectedVertex = qgraf4ProjectedVertex[jobData, parts[[3]]];
  If[FailureQ[projectedVertex], Return[projectedVertex]];
  rawValues = qgraf4ParseSignedInteger /@ Drop[parts, 4];
  failure = SelectFirst[rawValues, FailureQ, None];
  If[FailureQ[failure], Return[failure]];
  rawOrder = AssociationThread[names, rawValues];
  projectedData = Lookup[projectedVertex, "Data", Missing["NotSpecified"]];
  expectedRole = If[
    AssociationQ[projectedData],
    Replace[
      Lookup[projectedData, "Role", Missing["NotSpecified"]],
      {
        "Bulk" -> "b",
        {"Source", "T"} -> "st",
        {"Source", "AntiT"} -> "sa",
        _ -> Missing["NotSpecified"]
      }
    ],
    Missing["NotSpecified"]
  ];
  If[
    ! StringQ[expectedRole] || ! SameQ[parts[[4]], expectedRole],
    Return[qgraf4Failure[
      "QGRAF4VertexRolePropertyMismatch",
      <|
        "VertexAlias" -> parts[[3]],
        "ExpectedRoleProperty" -> expectedRole,
        "RawRoleProperty" -> parts[[4]]
      |>
    ]]
  ];
  expectedOrder = If[
    AssociationQ[projectedData],
    Lookup[projectedData, "PerturbativeOrder", Missing["NotSpecified"]],
    Missing["NotSpecified"]
  ];
  If[
    ! AssociationQ[expectedOrder] ||
      ! SameQ[KeySort[rawOrder], KeySort[expectedOrder]],
    Return[qgraf4Failure[
      "QGRAF4VertexPerturbativeOrderMismatch",
      <|
        "VertexAlias" -> parts[[3]],
        "ExpectedOrder" -> expectedOrder,
        "RawOrder" -> rawOrder
      |>
    ]]
  ];
  QGRAFVertexRecord[
    vertexNumber,
    <|
      "VertexNumber" -> vertexNumber,
      "ProjectionVertex" -> projectedVertex,
      "ProjectionVertexAlias" -> parts[[3]],
      "RawRoleProperty" -> parts[[4]],
      "RawPerturbativeOrderProperties" -> rawOrder,
      "Rays" -> {}
    |>
  ]
];

qgraf4ParsePropagator[jobData_Association, line_String] := Module[
  {parts, number, fieldAlias, dualAlias, fieldIndex, dualIndex, target, source,
   reverse, declarations, auxiliary, field, dualField, projected, data},
  parts = qgraf4RequireParts[line, 10, "PROP"];
  If[FailureQ[parts], Return[parts]];
  If[parts[[1]] =!= "PROP", Return[qgraf4Failure["InvalidQGRAF4PropagatorRecord", <|"Line" -> line|>]]];
  {number, fieldIndex, dualIndex, target, source} = {
    qgraf4ParsePositiveInteger[parts[[2]]], qgraf4ParseSignedInteger[parts[[4]]],
    qgraf4ParseSignedInteger[parts[[7]]], qgraf4ParsePositiveInteger[parts[[9]]],
    qgraf4ParsePositiveInteger[parts[[10]]]};
  If[! FreeQ[{number, fieldIndex, dualIndex, target, source}, _Failure],
    Return[FirstCase[{number, fieldIndex, dualIndex, target, source}, f_Failure :> f]]];
  {fieldAlias, dualAlias} = parts[[{3, 6}]];
  reverse = qgraf4ReverseProjection[jobData]; If[FailureQ[reverse], Return[reverse]];
  declarations = Lookup[reverse, "AuxiliaryPropagators", {}];
  If[! ListQ[declarations] || ! AllTrue[declarations, AssociationQ],
    Return[qgraf4Failure["InvalidAuxiliaryPropagatorDeclarations"]]];
  auxiliary = Select[declarations, Sort[Lookup[#, "FieldAliases", {}]] === Sort[{fieldAlias, dualAlias}] &];
  If[Length[auxiliary] > 1, Return[qgraf4Failure["AmbiguousAuxiliaryPropagator"]]];
  data = <|"PropagatorNumber" -> number, "FieldIndex" -> fieldIndex,
    "DualFieldIndex" -> dualIndex, "MomentumLabel" -> parts[[5]],
    "DualMomentumLabel" -> parts[[8]], "TargetVertexNumber" -> target,
    "SourceVertexNumber" -> source|>;
  If[auxiliary =!= {}, Return[QGRAFPropagatorRecord[number, Join[data,
    <|"AuxiliaryFieldAliases" -> {fieldAlias, dualAlias}|>]]]];
  field = qgraf4StableField[jobData, fieldAlias];
  dualField = qgraf4StableField[jobData, dualAlias];
  projected = qgraf4ProjectedPropagator[jobData, fieldAlias, dualAlias];
  If[! FreeQ[{field, dualField, projected}, _Failure],
    Return[FirstCase[{field, dualField, projected}, f_Failure :> f]]];
  QGRAFPropagatorRecord[number, Join[data,
    <|"Field" -> field, "DualField" -> dualField, "ProjectionPropagator" -> projected|>]]
];

(* Backend-neutral reversible stripping of explicitly declared auxiliary edges.
   Counts, endpoint aliases, augmented connectivity and topology are checked
   before removal. No absent/failed contribution is replaced by an empty list. *)
qgraf4StripAuxiliaryPropagators[jobData_Association, vertices_List, propagators_List] := Module[
  {projection, reverse, declarations, auxiliary, retained, aliases, matches,
   endpoints, allowed, order, topology, physicalTopology, failure},
  projection = qgraf4Projection[jobData]; If[FailureQ[projection], Return[projection]];
  reverse = qgraf4ReverseProjection[jobData]; If[FailureQ[reverse], Return[reverse]];
  declarations = Lookup[reverse, "AuxiliaryPropagators", {}];
  auxiliary = Select[propagators, KeyExistsQ[#[[2]], "AuxiliaryFieldAliases"] &];
  aliases = Association[(#[[1]] -> #[[2, "ProjectionVertexAlias"]]) & /@ vertices];
  failure = Catch[Do[
    If[! MatchQ[Lookup[decl, "FieldAliases", None], {_String, _String}] ||
        ! IntegerQ[Lookup[decl, "Multiplicity", None]] || decl["Multiplicity"] < 1 ||
        ! MatchQ[Lookup[decl, "EndpointVertexAliases", None], {{__String}, {__String}}],
      Throw[qgraf4Failure["InvalidAuxiliaryPropagatorDeclaration", <|"Declaration" -> decl|>]]];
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
  physicalTopology = GraphTopologyData[First /@ vertices,
    (Lookup[#[[2]], {"TargetVertexNumber", "SourceVertexNumber"}] &) /@ retained];
  If[FailureQ[physicalTopology], Return[physicalTopology]];
  <|"Propagators" -> retained, "Evidence" -> <|"AuxiliaryEdges" -> auxiliary,
    "AugmentedTopology" -> topology, "PhysicalTopology" -> physicalTopology|>|>
];

qgraf4ValidateDiagramReferences[
  incoming_List,
  outgoing_List,
  vertices_List,
  propagators_List
] := Module[
  {vertexNumbers, propagatorNumbers, externalIDs, rayIDs, externalRefs, propagatorRefs},
  vertexNumbers = First /@ vertices;
  propagatorNumbers = First /@ propagators;
  externalIDs = First /@ Join[incoming, outgoing];
  rayIDs = First /@ Flatten[
    Cases[
      vertices,
      QGRAFVertexRecord[_, data_Association] :> Lookup[data, "Rays", {}]
    ],
    1
  ];
  If[
    vertices === {} ||
      ! DuplicateFreeQ[vertexNumbers] ||
      ! DuplicateFreeQ[propagatorNumbers] ||
      ! DuplicateFreeQ[externalIDs] ||
      ! DuplicateFreeQ[rayIDs],
    Return[qgraf4Failure[
      "InvalidQGRAF4DiagramIdentifiers",
      <|
        "VertexNumbers" -> vertexNumbers,
        "PropagatorNumbers" -> propagatorNumbers,
        "ExternalIDs" -> externalIDs,
        "RayIDs" -> rayIDs
      |>
    ]]
  ];
  externalRefs = Cases[
    Join[incoming, outgoing],
    QGRAFExternalRecord[_, data_Association] :> data["VertexNumber"]
  ];
  propagatorRefs = Flatten@Cases[
    propagators,
    QGRAFPropagatorRecord[_, data_Association] :>
      {data["TargetVertexNumber"], data["SourceVertexNumber"]}
  ];
  If[
    ! ContainsAll[vertexNumbers, externalRefs] ||
      ! ContainsAll[vertexNumbers, propagatorRefs],
    qgraf4Failure[
      "InvalidQGRAF4DiagramVertexReference",
      <|
        "VertexNumbers" -> vertexNumbers,
        "ExternalReferences" -> externalRefs,
        "PropagatorReferences" -> propagatorRefs
      |>
    ],
    True
  ]
];

qgraf4ParseDiagramBlock[
  QGRAF4Job[jobID_, jobData_Association],
  block_String
] := Module[
  {
    lines,
    header,
    diagramNumber,
    rawSign,
    combinatorialFactor,
    phase,
    activeVertex,
    vertexRays,
    parsed,
    parts,
    endVertexNumber,
    failure,
    incoming,
    outgoing,
    vertices,
    propagators,
    referenceValidation,
    auxiliaryProjection
  },
  lines = qgraf4OutputLines[block];
  If[lines === {},
    Return[qgraf4Failure["EmptyQGRAF4DiagramBlock", <||>]]
  ];
  header = qgraf4RequireParts[First[lines], 3, "DIAGRAM"];
  If[FailureQ[header], Return[header]];
  diagramNumber = qgraf4ParsePositiveInteger[header[[1]]];
  If[FailureQ[diagramNumber], Return[diagramNumber]];
  rawSign = qgraf4ParseRational[header[[2]]];
  If[FailureQ[rawSign], Return[rawSign]];
  If[! MemberQ[{-1, 1}, rawSign],
    Return[qgraf4Failure[
      "InvalidQGRAF4DiagramSign",
      <|"DiagramNumber" -> diagramNumber, "RawSign" -> rawSign|>
    ]]
  ];
  combinatorialFactor = qgraf4ParseRational[header[[3]]];
  If[FailureQ[combinatorialFactor], Return[combinatorialFactor]];
  If[! Positive[combinatorialFactor],
    Return[qgraf4Failure[
      "InvalidQGRAF4CombinatorialFactor",
      <|"DiagramNumber" -> diagramNumber, "Factor" -> combinatorialFactor|>
    ]]
  ];
  phase = "External";
  activeVertex = None;
  vertexRays = {};
  incoming = {};
  outgoing = {};
  vertices = {};
  propagators = {};
  failure = Catch[
    Do[
      Which[
        StringStartsQ[line, "IN|"],
          If[phase =!= "External" || activeVertex =!= None,
            Throw[qgraf4Failure[
              "InvalidQGRAF4ExternalRecordOrder",
              <|"DiagramNumber" -> diagramNumber, "Line" -> line|>
            ], qgraf4DiagramFailureTag]
          ];
          parsed = qgraf4ParseExternal[jobData, "In", line];
          If[FailureQ[parsed], Throw[parsed, qgraf4DiagramFailureTag]];
          If[parsed =!= None, AppendTo[incoming, parsed]],
        StringStartsQ[line, "OUT|"],
          If[phase =!= "External" || activeVertex =!= None,
            Throw[qgraf4Failure[
              "InvalidQGRAF4ExternalRecordOrder",
              <|"DiagramNumber" -> diagramNumber, "Line" -> line|>
            ], qgraf4DiagramFailureTag]
          ];
          parsed = qgraf4ParseExternal[jobData, "Out", line];
          If[FailureQ[parsed], Throw[parsed, qgraf4DiagramFailureTag]];
          If[parsed =!= None, AppendTo[outgoing, parsed]],
        StringStartsQ[line, "VERTEX|"],
          If[activeVertex =!= None || phase === "Propagators",
            Throw[qgraf4Failure[
              "InvalidQGRAF4VertexRecordOrder",
              <|"DiagramNumber" -> diagramNumber, "Line" -> line|>
            ], qgraf4DiagramFailureTag]
          ];
          parsed = qgraf4ParseVertex[jobData, line];
          If[FailureQ[parsed], Throw[parsed, qgraf4DiagramFailureTag]];
          activeVertex = parsed;
          vertexRays = {};
          phase = "Vertices",
        StringStartsQ[line, "RAY|"],
          If[activeVertex === None,
            Throw[qgraf4Failure[
              "QGRAF4RayOutsideVertex",
              <|"DiagramNumber" -> diagramNumber, "Line" -> line|>
            ], qgraf4DiagramFailureTag]
          ];
          parsed = qgraf4ParseRay[jobData, line];
          If[FailureQ[parsed], Throw[parsed, qgraf4DiagramFailureTag]];
          If[
            parsed =!= None && parsed[[2]]["VertexNumber"] =!= activeVertex[[1]],
            Throw[qgraf4Failure[
              "QGRAF4RayVertexMismatch",
              <|
                "DiagramNumber" -> diagramNumber,
                "ActiveVertex" -> activeVertex[[1]],
                "Line" -> line
              |>
            ], qgraf4DiagramFailureTag]
          ];
          If[parsed =!= None, AppendTo[vertexRays, parsed]],
        StringStartsQ[line, "ENDVERTEX|"],
          If[activeVertex === None,
            Throw[qgraf4Failure[
              "QGRAF4VertexEndWithoutStart",
              <|"DiagramNumber" -> diagramNumber, "Line" -> line|>
            ], qgraf4DiagramFailureTag]
          ];
          parts = qgraf4RequireParts[line, 2, "ENDVERTEX"];
          If[FailureQ[parts], Throw[parts, qgraf4DiagramFailureTag]];
          endVertexNumber = qgraf4ParsePositiveInteger[parts[[2]]];
          If[FailureQ[endVertexNumber], Throw[endVertexNumber, qgraf4DiagramFailureTag]];
          If[endVertexNumber =!= activeVertex[[1]],
            Throw[qgraf4Failure[
              "QGRAF4VertexEndMismatch",
              <|
                "DiagramNumber" -> diagramNumber,
                "ActiveVertex" -> activeVertex[[1]],
                "EndVertex" -> endVertexNumber
              |>
            ], qgraf4DiagramFailureTag]
          ];
          AppendTo[
            vertices,
            QGRAFVertexRecord[
              activeVertex[[1]],
              Join[activeVertex[[2]], <|"Rays" -> vertexRays|>]
            ]
          ];
          activeVertex = None;
          vertexRays = {},
        StringStartsQ[line, "PROP|"],
          If[activeVertex =!= None,
            Throw[qgraf4Failure[
              "QGRAF4PropagatorInsideVertex",
              <|"DiagramNumber" -> diagramNumber, "Line" -> line|>
            ], qgraf4DiagramFailureTag]
          ];
          phase = "Propagators";
          parsed = qgraf4ParsePropagator[jobData, line];
          If[FailureQ[parsed], Throw[parsed, qgraf4DiagramFailureTag]];
          AppendTo[propagators, parsed],
        True,
          Throw[qgraf4Failure[
            "UnknownQGRAF4DiagramRecord",
            <|"DiagramNumber" -> diagramNumber, "Line" -> line|>
          ], qgraf4DiagramFailureTag]
      ],
      {line, Rest[lines]}
    ],
    qgraf4DiagramFailureTag
  ];
  If[FailureQ[failure], Return[failure]];
  If[activeVertex =!= None,
    Return[qgraf4Failure[
      "UnterminatedQGRAF4Vertex",
      <|"DiagramNumber" -> diagramNumber, "VertexNumber" -> activeVertex[[1]]|>
    ]]
  ];
  referenceValidation = qgraf4ValidateDiagramReferences[
    incoming,
    outgoing,
    vertices,
    propagators
  ];
  If[FailureQ[referenceValidation], Return[referenceValidation]];
  auxiliaryProjection = qgraf4StripAuxiliaryPropagators[jobData, vertices, propagators];
  If[FailureQ[auxiliaryProjection], Return[auxiliaryProjection]];
  propagators = auxiliaryProjection["Propagators"];
  QGRAFDiagramRecord[
    {jobID, diagramNumber},
    <|
      "DiagramNumber" -> diagramNumber,
      "RawSign" -> rawSign,
      "CombinatorialFactor" -> combinatorialFactor,
      "Incoming" -> incoming,
      "Outgoing" -> outgoing,
      "Vertices" -> vertices,
      "Propagators" -> propagators,
      "RawLines" -> lines,
      "QGRAFJobID" -> jobID,
      "AuxiliaryProjection" -> auxiliaryProjection["Evidence"]
    |>
  ]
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
                    StringRiffle[block, "\n"]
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

ParseQGRAF4Output[
  job : QGRAF4Job[_, _Association]
] := CheckAbort[Module[
  {records, scanResult, diagramNumbers, parseResult, cleanup},
  records = {};
  scanResult = qgraf4ScanOutput[
    job,
    Function[record, AppendTo[records, record]]
  ];
  parseResult = If[
    FailureQ[scanResult],
    scanResult,
    diagramNumbers = Cases[
      records,
      QGRAFDiagramRecord[_, data_Association] :> data["DiagramNumber"]
    ];
    If[
      Length[diagramNumbers] =!= Length[records] ||
        ! DuplicateFreeQ[diagramNumbers],
      qgraf4Failure[
        "DuplicateQGRAF4DiagramNumber",
        <|"DiagramNumbers" -> diagramNumbers|>
      ],
      records
    ]
  ];
  cleanup = qgraf4CleanupJobFiles[job];
  Which[
    FailureQ[parseResult] && FailureQ[cleanup],
      qgraf4Failure[
        "QGRAF4ParseAndCleanupFailed",
        <|"ParseFailure" -> parseResult, "CleanupFailure" -> cleanup|>
      ],
    FailureQ[parseResult],
      parseResult,
    FailureQ[cleanup],
      cleanup,
    True,
      parseResult
  ]
],
  With[{paths = qgraf4JobFilePaths[job]},
    If[FailureQ[paths], Abort[], qgraf4CleanupOnAbort[paths]]
  ]
];

ParseQGRAF4Output[job_] := qgraf4Failure[
  "InvalidQGRAF4Job", <|"Job" -> HoldForm[job]|>
];
