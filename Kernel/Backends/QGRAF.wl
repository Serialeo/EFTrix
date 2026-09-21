(* Backend-neutral QGRAF 3.6 rendering, execution and parsing.
   EFT-specific topology compilation belongs in Calculation/Graphs/QGRAFProjection.wl. *)

ClearAll[
  qgraf36StableKey,
  qgraf36Alias,
  qgraf36RenderPropagator,
  qgraf36RenderProperty,
  qgraf36RenderTopologyVertex,
  qgraf36RenderExternalDeclaration,
  qgraf36RenderModel,
  qgraf36RenderDataFile,
  qgraf36RenderMachineStyle,
  qgraf36BuildJob,
  qgraf36Failure,
  qgraf36JobFilePaths,
  qgraf36CleanupJobFiles,
  qgraf36CleanupPaths,
  qgraf36CleanupOnAbort,
  qgraf36WriteInputFiles,
  qgraf36ParseUnsignedInteger,
  qgraf36ParsePositiveInteger,
  qgraf36ParseSignedInteger,
  qgraf36ParseRational,
  qgraf36OutputLines,
  qgraf36Projection,
  qgraf36ReverseProjection,
  qgraf36StableField,
  qgraf36ExternalDeclaration,
  qgraf36RetainExternalAliasQ,
  qgraf36SuppressRayAliasQ,
  qgraf36ProjectedVertex,
  qgraf36PropagatorAliasKey,
  qgraf36ProjectedPropagator,
  qgraf36RequireParts,
  qgraf36ParseExternal,
  qgraf36ParseRay,
  qgraf36ParseVertex,
  qgraf36ParsePropagator,
  qgraf36ValidateDiagramReferences,
  qgraf36StripAuxiliaryPropagators,
  qgraf36ParseDiagramBlock,
  qgraf36ScanOutput
];

qgraf36StableKey[expr_] := ToString[
  FullForm[expr],
  InputForm
];

qgraf36Alias[table_Association, id_] := table["Forward"][id];

qgraf36RenderPropagator[projected_Association] :=
  "[" <> StringRiffle[
    Join[
      projected["FieldAliases"],
      {projected["Statistics"]},
      projected["Properties"]
    ],
    ", "
  ] <> "]";

qgraf36RenderProperty[{name_String, value_String}] :=
  name <> "='" <> value <> "'";

qgraf36RenderTopologyVertex[projected_Association] :=
  "[" <> StringRiffle[projected["FieldAliases"], ", "] <>
    "; " <> StringRiffle[
      qgraf36RenderProperty /@ projected["PropertyAssignments"],
      ", "
    ] <> "]";

qgraf36RenderExternalDeclaration[declaration_Association] :=
  declaration["QGRAFProcessFieldAlias"] <> "[" <>
    declaration["MomentumLabel"] <> "]";

qgraf36RenderModel[
  projection_Association
] := Module[{propagatorLines, topologyLines},
  propagatorLines = qgraf36RenderPropagator /@
    projection["QGRAFPropagators"];
  topologyLines = qgraf36RenderTopologyVertex /@
    projection["QGRAFVertices"];
  StringRiffle[
    Join[
      {
        "[ model = 'EFTrix finite QGRAF 3.6 model' ]",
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

qgraf36RenderDataFile[
  projection_Association,
  files_Association
] := StringRiffle[
  Join[
    {
      "output= '" <> files["Output"] <> "';",
      "style= '" <> files["Style"] <> "';",
      "model= '" <> files["Model"] <> "';",
      "in= " <> StringRiffle[
        qgraf36RenderExternalDeclaration /@
          projection["ExternalDeclarations"]["In"],
        ", "
      ] <> ";",
      "out= " <> StringRiffle[
        qgraf36RenderExternalDeclaration /@
          projection["ExternalDeclarations"]["Out"],
        ", "
      ] <> ";",
      "loops= " <> ToString[projection["LoopOrder"]] <> ";",
      "loop_momentum= qgk;",
      "options=;"
    },
    Map[
      "true = vsum[" <>
        qgraf36Alias[projection["Aliases"]["PerturbativeOrders"], #] <> ", " <>
        ToString[projection["TargetPerturbativeOrder"][#]] <> ", " <>
        ToString[projection["TargetPerturbativeOrder"][#]] <> "];" &,
      projection["PerturbativeOrderNames"]
    ],
    {""}
  ],
  "\n"
];

qgraf36RenderMachineStyle[
  projection_Association
] := Module[{orderColumns},
  orderColumns = StringJoin[
    ("|[" <> qgraf36Alias[
        projection["Aliases"]["PerturbativeOrders"],
        #
      ] <> "]") & /@ projection["PerturbativeOrderNames"]
  ];
  StringJoin[
    "<prologue>\n",
    "EFTrixQGRAF36|3.6\n",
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
    "ENDEFTrixQGRAF36\n",
    "<exit>\n"
  ]
];

qgraf36BuildJob[
  workID_,
  projection_Association,
  QGRAFBackend["3.6", backendData_Association]
] := Module[{files, texts},
  files = <|
    "Data" -> "qgraf.dat",
    "Model" -> "qgraf36.model",
    "Style" -> "qgraf36.sty",
    "Output" -> "qgraf36.out"
  |>;
  texts = <|
    "Model" -> qgraf36RenderModel[projection],
    "Data" -> qgraf36RenderDataFile[projection, files],
    "Style" -> qgraf36RenderMachineStyle[projection]
  |>;
  QGRAF36Job[
    workID,
    <|
      "Dialect" -> "3.6",
      "Executable" -> backendData["Executable"],
      "Directory" -> backendData["JobDirectory"],
      "Files" -> files,
      "Texts" -> texts,
      "Projection" -> projection,
      "Metadata" -> Lookup[projection, "Metadata", <||>]
    |>
  ]
];

qgraf36Failure[tag_String, data_Association : <||>] := Failure[tag, data];

qgraf36JobFilePaths[
  QGRAF36Job[_, data_Association]
] := Module[{directory, files, expectedFiles, names},
  directory = Lookup[data, "Directory", Missing["NotSpecified"]];
  files = Lookup[data, "Files", Missing["NotSpecified"]];
  expectedFiles = <|
    "Data" -> "qgraf.dat",
    "Model" -> "qgraf36.model",
    "Style" -> "qgraf36.sty",
    "Output" -> "qgraf36.out"
  |>;
  If[
    ! StringQ[directory] || StringTrim[directory] === "" || ! AssociationQ[files] ||
      ! SameQ[KeySort[files], KeySort[expectedFiles]],
    Return[qgraf36Failure[
      "InvalidQGRAF36JobFiles",
      <|"Directory" -> directory, "Files" -> files|>
    ]]
  ];
  names = Lookup[files, {"Model", "Data", "Style", "Output"}];
  FileNameJoin[{directory, #}] & /@ names
];

qgraf36CleanupJobFiles[job_QGRAF36Job] := Module[{paths},
  paths = qgraf36JobFilePaths[job];
  If[FailureQ[paths], paths, qgraf36CleanupPaths[paths]]
];

qgraf36CleanupPaths[paths_List] := Module[{failed},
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
    qgraf36Failure[
      "QGRAF36JobCleanupFailed",
      <|"Paths" -> failed|>
    ]
  ]
];

qgraf36CleanupOnAbort[paths_List] := Module[{cleanup},
  cleanup = qgraf36CleanupPaths[paths];
  If[FailureQ[cleanup], Message[RunQGRAF36::cleanup, cleanup]];
  Abort[]
];

qgraf36WriteInputFiles[
  job : QGRAF36Job[_, data_Association]
] := Module[
  {paths, directory, files, texts, specifications, existing, created, result, cleanup, failure},
  paths = qgraf36JobFilePaths[job];
  If[FailureQ[paths], Return[paths]];
  directory = Lookup[data, "Directory", Missing["NotSpecified"]];
  files = Lookup[data, "Files", Missing["NotSpecified"]];
  texts = Lookup[data, "Texts", Missing["NotSpecified"]];
  If[
    ! StringQ[directory] || ! DirectoryQ[directory] ||
      ! AssociationQ[files] || ! AssociationQ[texts],
    Return[qgraf36Failure[
      "InvalidQGRAF36InputDestination",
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
    Return[qgraf36Failure[
      "InvalidQGRAF36InputSpecification",
      <|"Files" -> files, "Texts" -> texts|>
    ]]
  ];
  (* Existing inputs or output are a collision, never permission to delete
     another invocation's files or reuse an earlier backend result. *)
  existing = Select[paths, FileExistsQ];
  If[
    existing =!= {},
    Return[qgraf36Failure[
      "QGRAF36JobFilesAlreadyExist",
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
        cleanup = qgraf36CleanupPaths[created];
        Throw[
          If[
            ! FailureQ[cleanup],
            qgraf36Failure[
              "QGRAF36InputWriteFailed",
              <|
                "FileRole" -> spec[[1]],
                "Path" -> FileNameJoin[{directory, files[spec[[1]]]}]
              |>
            ],
            qgraf36Failure[
              "QGRAF36InputWriteAndCleanupFailed",
              <|
                "FileRole" -> spec[[1]],
                "Path" -> FileNameJoin[{directory, files[spec[[1]]]}],
                "CleanupFailure" -> cleanup
              |>
            ]
          ],
          qgraf36InputWriteFailureTag
        ]
      ],
      {spec, specifications}
    ],
    qgraf36InputWriteFailureTag
  ], qgraf36CleanupOnAbort[created]];
  If[FailureQ[failure], failure, True]
];

RunQGRAF36::process =
  "QGRAF 3.6 could not be started with executable `1` in directory `2`.";

RunQGRAF36::output =
  "QGRAF 3.6 did not generate `1`. Exit code: `2`. Standard output: `3` Standard error: `4`";

RunQGRAF36::cleanup =
  "Temporary QGRAF files could not be removed after an abort: `1`.";

RunQGRAF36[job : QGRAF36Job[_, data_Association]] := Module[
  {paths, result, outputPath, inputWrite, cleanup},
  (* Validate the file contract before any filesystem mutation. *)
  paths = qgraf36JobFilePaths[job];
  If[FailureQ[paths], Return[paths]];
  outputPath = Last[paths];
  inputWrite = qgraf36WriteInputFiles[job];
  If[FailureQ[inputWrite], Return[inputWrite]];
  CheckAbort[
    result = Check[
      RunProcess[
        {Lookup[data, "Executable", Missing["NotSpecified"]]},
        ProcessDirectory -> data["Directory"]
      ],
      $Failed
    ];
    If[result === $Failed,
      Message[
        RunQGRAF36::process,
        Lookup[data, "Executable", Missing["NotSpecified"]],
        data["Directory"]
      ];
      cleanup = qgraf36CleanupJobFiles[job];
      Return[If[
        FailureQ[cleanup],
        qgraf36Failure[
          "QGRAF36ProcessAndCleanupFailed",
          <|"CleanupFailure" -> cleanup|>
        ],
        qgraf36Failure[
          "QGRAF36ProcessStartFailed",
          <|"Executable" -> Lookup[data, "Executable", Missing["NotSpecified"]]|>
        ]
      ]]
    ];
    If[
      result["ExitCode"] =!= 0 || ! FileExistsQ[outputPath],
      Message[
        RunQGRAF36::output,
        outputPath,
        result["ExitCode"],
        result["StandardOutput"],
        result["StandardError"]
      ];
      cleanup = qgraf36CleanupJobFiles[job];
      Return[If[
        FailureQ[cleanup],
        qgraf36Failure[
          "QGRAF36ExecutionAndCleanupFailed",
          <|"ProcessResult" -> result, "CleanupFailure" -> cleanup|>
        ],
        qgraf36Failure[
          "QGRAF36ExecutionFailed",
          <|"ProcessResult" -> result, "OutputPath" -> outputPath|>
        ]
      ]]
    ];
    result,
    qgraf36CleanupOnAbort[paths]
  ]
];

RunQGRAF36[job_] := qgraf36Failure[
  "InvalidQGRAF36Job", <|"Job" -> HoldForm[job]|>
];

qgraf36ParseUnsignedInteger[text_String] := If[
  StringMatchQ[text, RegularExpression["[0-9]+"]],
  FromDigits[text],
  qgraf36Failure["InvalidQGRAF36UnsignedInteger", <|"Text" -> text|>]
];

qgraf36ParsePositiveInteger[text_String] := Module[{value},
  value = qgraf36ParseUnsignedInteger[text];
  If[
    FailureQ[value] || ! Positive[value],
    If[
      FailureQ[value],
      value,
      qgraf36Failure["InvalidQGRAF36PositiveInteger", <|"Text" -> text|>]
    ],
    value
  ]
];

qgraf36ParseSignedInteger[text_String] := If[
  StringMatchQ[text, RegularExpression["[+-]?[0-9]+"]],
  Which[
    StringStartsQ[text, "-"], -FromDigits[StringDrop[text, 1]],
    StringStartsQ[text, "+"], FromDigits[StringDrop[text, 1]],
    True, FromDigits[text]
  ],
  qgraf36Failure["InvalidQGRAF36SignedInteger", <|"Text" -> text|>]
];

qgraf36ParseRational[text_String] := Module[
  {parts, numerator, denominator},
  If[! StringMatchQ[text, RegularExpression["[+-]?[0-9]+(/[0-9]+)?"]],
    Return[qgraf36Failure["InvalidQGRAF36Rational", <|"Text" -> text|>]]
  ];
  parts = StringSplit[text, "/"];
  Which[
    Length[parts] === 1,
      qgraf36ParseSignedInteger[First[parts]],
    Length[parts] === 2,
      numerator = qgraf36ParseSignedInteger[parts[[1]]];
      denominator = qgraf36ParsePositiveInteger[parts[[2]]];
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
      qgraf36Failure["InvalidQGRAF36Rational", <|"Text" -> text|>]
  ]
];

qgraf36OutputLines[text_String] := StringSplit[
  text,
  {"\r\n", "\n", "\r"}
];

qgraf36Projection[data_Association] := Module[{projection},
  projection = Lookup[data, "Projection", Missing["NotSpecified"]];
  If[
    AssociationQ[projection],
    projection,
    qgraf36Failure[
      "InvalidQGRAF36Projection",
      <|"Projection" -> projection|>
    ]
  ]
];

qgraf36ReverseProjection[data_Association] := Module[
  {projection, reverse},
  projection = qgraf36Projection[data];
  If[FailureQ[projection], Return[projection]];
  reverse = Lookup[projection, "ReverseProjection", Missing["NotSpecified"]];
  If[
    AssociationQ[reverse],
    reverse,
    qgraf36Failure[
      "InvalidQGRAF36ReverseProjection",
      <|"ReverseProjection" -> reverse|>
    ]
  ]
];

qgraf36StableField[data_Association, alias_String] := Module[
  {reverse, aliases, field},
  reverse = qgraf36ReverseProjection[data];
  If[FailureQ[reverse], Return[reverse]];
  aliases = Lookup[reverse, "StableFieldAliases", Missing["NotSpecified"]];
  If[! AssociationQ[aliases],
    Return[qgraf36Failure[
      "InvalidQGRAF36StableFieldAliases",
      <|"Aliases" -> aliases|>
    ]]
  ];
  field = Lookup[aliases, alias, Missing["NotFound"]];
  If[
    MissingQ[field],
    qgraf36Failure["UnknownQGRAF36FieldAlias", <|"Alias" -> alias|>],
    field
  ]
];

qgraf36ExternalDeclaration[
  data_Association,
  direction_,
  alias_String
] := Module[{reverse, byDirection, declarations, declaration},
  reverse = qgraf36ReverseProjection[data];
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
    Return[qgraf36Failure[
      "UnknownQGRAF36ExternalDirection",
      <|"Direction" -> direction|>
    ]]
  ];
  declaration = Lookup[declarations, alias, Missing["NotFound"]];
  If[
    AssociationQ[declaration],
    declaration,
    qgraf36Failure[
      "UnknownQGRAF36ExternalAlias",
      <|"Direction" -> direction, "Alias" -> alias|>
    ]
  ]
];

qgraf36RetainExternalAliasQ[
  data_Association,
  direction_,
  alias_String
] := Module[{declaration, retain},
  declaration = qgraf36ExternalDeclaration[data, direction, alias];
  If[FailureQ[declaration], Return[declaration]];
  retain = Lookup[declaration, "RetainOutput", True];
  If[
    BooleanQ[retain],
    retain,
    qgraf36Failure[
      "InvalidQGRAF36ExternalRetention",
      <|"Direction" -> direction, "Alias" -> alias, "RetainOutput" -> retain|>
    ]
  ]
];

qgraf36SuppressRayAliasQ[
  data_Association,
  alias_String
] := Module[{reverse, aliases},
  reverse = qgraf36ReverseProjection[data];
  If[FailureQ[reverse], Return[reverse]];
  aliases = Lookup[reverse, "SuppressedRayAliases", Missing["NotSpecified"]];
  If[
    ListQ[aliases],
    MemberQ[aliases, alias],
    qgraf36Failure[
      "InvalidQGRAF36SuppressedRayAliases",
      <|"Aliases" -> aliases|>
    ]
  ]
];

qgraf36ProjectedVertex[
  data_Association,
  alias_String
] := Module[{reverse, table, record},
  reverse = qgraf36ReverseProjection[data];
  If[FailureQ[reverse], Return[reverse]];
  table = Lookup[reverse, "VertexAliasToRecord", Missing["NotSpecified"]];
  If[! AssociationQ[table],
    Return[qgraf36Failure[
      "InvalidQGRAF36VertexAliasTable",
      <|"Table" -> table|>
    ]]
  ];
  record = Lookup[table, alias, Missing["NotFound"]];
  If[
    MissingQ[record],
    qgraf36Failure["UnknownQGRAF36VertexAlias", <|"Alias" -> alias|>],
    record
  ]
];

qgraf36PropagatorAliasKey[aliases_List] :=
  qgraf36StableKey[Sort[aliases]];

qgraf36ProjectedPropagator[
  data_Association,
  fieldAlias_String,
  dualFieldAlias_String
] := Module[{reverse, table, key, record},
  reverse = qgraf36ReverseProjection[data];
  If[FailureQ[reverse], Return[reverse]];
  table = Lookup[
    reverse,
    "PropagatorAliasPairToRecord",
    Missing["NotSpecified"]
  ];
  If[! AssociationQ[table],
    Return[qgraf36Failure[
      "InvalidQGRAF36PropagatorAliasTable",
      <|"Table" -> table|>
    ]]
  ];
  key = qgraf36PropagatorAliasKey[{fieldAlias, dualFieldAlias}];
  record = Lookup[table, key, Missing["NotFound"]];
  If[
    MissingQ[record],
    qgraf36Failure[
      "UnknownQGRAF36PropagatorAliasPair",
      <|"FieldAlias" -> fieldAlias, "DualFieldAlias" -> dualFieldAlias|>
    ],
    record
  ]
];

qgraf36RequireParts[
  line_String,
  expected_Integer,
  recordKind_String
] := Module[{parts},
  parts = StringSplit[line, "|"];
  If[
    StringCount[line, "|"] === expected - 1 &&
      Length[parts] === expected && AllTrue[parts, # =!= "" &],
    parts,
    qgraf36Failure[
      "InvalidQGRAF36RecordFields",
      <|
        "RecordKind" -> recordKind,
        "ExpectedFieldCount" -> expected,
        "ActualFieldCount" -> Length[parts],
        "Line" -> line
      |>
    ]
  ]
];

qgraf36ParseExternal[
  jobData_Association,
  direction_,
  line_String
] := Module[
  {parts, index, fieldIndex, vertexNumber, declaration, retain, fieldID, expectedMomentum},
  parts = qgraf36RequireParts[line, 6, direction];
  If[FailureQ[parts], Return[parts]];
  If[
    ! SameQ[parts[[1]], If[direction === "In", "IN", "OUT"]],
    Return[qgraf36Failure[
      "QGRAF36ExternalDirectionMismatch",
      <|"Direction" -> direction, "Line" -> line|>
    ]]
  ];
  index = qgraf36ParsePositiveInteger[parts[[2]]];
  If[FailureQ[index], Return[index]];
  fieldIndex = qgraf36ParseSignedInteger[parts[[4]]];
  If[FailureQ[fieldIndex], Return[fieldIndex]];
  vertexNumber = qgraf36ParsePositiveInteger[parts[[6]]];
  If[FailureQ[vertexNumber], Return[vertexNumber]];
  declaration = qgraf36ExternalDeclaration[jobData, direction, parts[[3]]];
  If[FailureQ[declaration], Return[declaration]];
  expectedMomentum = Lookup[declaration, "MomentumLabel", Missing["NotSpecified"]];
  If[
    ! StringQ[expectedMomentum] || ! SameQ[parts[[5]], expectedMomentum],
    Return[qgraf36Failure[
      "QGRAF36ExternalMomentumLabelMismatch",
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
    Return[qgraf36Failure[
      "QGRAF36ExternalStableFieldRequired",
      <|"Direction" -> direction, "Alias" -> parts[[3]]|>
    ]]
  ];
  retain = qgraf36RetainExternalAliasQ[jobData, direction, parts[[3]]];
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

qgraf36ParseRay[
  jobData_Association,
  line_String
] := Module[
  {parts, vertexNumber, fieldIndex, fieldID, suppressed},
  parts = qgraf36RequireParts[line, 5, "RAY"];
  If[FailureQ[parts], Return[parts]];
  If[parts[[1]] =!= "RAY",
    Return[qgraf36Failure["InvalidQGRAF36RayRecord", <|"Line" -> line|>]]
  ];
  vertexNumber = qgraf36ParsePositiveInteger[parts[[2]]];
  If[FailureQ[vertexNumber], Return[vertexNumber]];
  fieldIndex = qgraf36ParseSignedInteger[parts[[4]]];
  If[FailureQ[fieldIndex], Return[fieldIndex]];
  If[parts[[5]] === "",
    Return[qgraf36Failure["QGRAF36RayMomentumLabelRequired", <|"Line" -> line|>]]
  ];
  suppressed = qgraf36SuppressRayAliasQ[jobData, parts[[3]]];
  If[FailureQ[suppressed], Return[suppressed]];
  If[
    suppressed,
    None,
    fieldID = qgraf36StableField[jobData, parts[[3]]];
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

qgraf36ParseVertex[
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
  projection = qgraf36Projection[jobData];
  If[FailureQ[projection], Return[projection]];
  names = Lookup[projection, "PerturbativeOrderNames", Missing["NotSpecified"]];
  If[! MatchQ[names, {___String}],
    Return[qgraf36Failure[
      "InvalidQGRAF36PerturbativeOrderNames",
      <|"Names" -> names|>
    ]]
  ];
  parts = qgraf36RequireParts[line, 4 + Length[names], "VERTEX"];
  If[FailureQ[parts], Return[parts]];
  If[parts[[1]] =!= "VERTEX",
    Return[qgraf36Failure["InvalidQGRAF36VertexRecord", <|"Line" -> line|>]]
  ];
  vertexNumber = qgraf36ParsePositiveInteger[parts[[2]]];
  If[FailureQ[vertexNumber], Return[vertexNumber]];
  projectedVertex = qgraf36ProjectedVertex[jobData, parts[[3]]];
  If[FailureQ[projectedVertex], Return[projectedVertex]];
  rawValues = qgraf36ParseSignedInteger /@ Drop[parts, 4];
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
    Return[qgraf36Failure[
      "QGRAF36VertexRolePropertyMismatch",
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
    Return[qgraf36Failure[
      "QGRAF36VertexPerturbativeOrderMismatch",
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

qgraf36ParsePropagator[jobData_Association, line_String] := Module[
  {parts, number, fieldAlias, dualAlias, fieldIndex, dualIndex, target, source,
   reverse, declarations, auxiliary, field, dualField, projected, data},
  parts = qgraf36RequireParts[line, 10, "PROP"];
  If[FailureQ[parts], Return[parts]];
  If[parts[[1]] =!= "PROP", Return[qgraf36Failure["InvalidQGRAF36PropagatorRecord", <|"Line" -> line|>]]];
  {number, fieldIndex, dualIndex, target, source} = {
    qgraf36ParsePositiveInteger[parts[[2]]], qgraf36ParseSignedInteger[parts[[4]]],
    qgraf36ParseSignedInteger[parts[[7]]], qgraf36ParsePositiveInteger[parts[[9]]],
    qgraf36ParsePositiveInteger[parts[[10]]]};
  If[! FreeQ[{number, fieldIndex, dualIndex, target, source}, _Failure],
    Return[FirstCase[{number, fieldIndex, dualIndex, target, source}, f_Failure :> f]]];
  {fieldAlias, dualAlias} = parts[[{3, 6}]];
  reverse = qgraf36ReverseProjection[jobData]; If[FailureQ[reverse], Return[reverse]];
  declarations = Lookup[reverse, "AuxiliaryPropagators", {}];
  If[! ListQ[declarations] || ! AllTrue[declarations, AssociationQ],
    Return[qgraf36Failure["InvalidAuxiliaryPropagatorDeclarations"]]];
  auxiliary = Select[declarations, Sort[Lookup[#, "FieldAliases", {}]] === Sort[{fieldAlias, dualAlias}] &];
  If[Length[auxiliary] > 1, Return[qgraf36Failure["AmbiguousAuxiliaryPropagator"]]];
  data = <|"PropagatorNumber" -> number, "FieldIndex" -> fieldIndex,
    "DualFieldIndex" -> dualIndex, "MomentumLabel" -> parts[[5]],
    "DualMomentumLabel" -> parts[[8]], "TargetVertexNumber" -> target,
    "SourceVertexNumber" -> source|>;
  If[auxiliary =!= {}, Return[QGRAFPropagatorRecord[number, Join[data,
    <|"AuxiliaryFieldAliases" -> {fieldAlias, dualAlias}|>]]]];
  field = qgraf36StableField[jobData, fieldAlias];
  dualField = qgraf36StableField[jobData, dualAlias];
  projected = qgraf36ProjectedPropagator[jobData, fieldAlias, dualAlias];
  If[! FreeQ[{field, dualField, projected}, _Failure],
    Return[FirstCase[{field, dualField, projected}, f_Failure :> f]]];
  QGRAFPropagatorRecord[number, Join[data,
    <|"Field" -> field, "DualField" -> dualField, "ProjectionPropagator" -> projected|>]]
];

(* Backend-neutral reversible stripping of explicitly declared auxiliary edges.
   Counts, endpoint aliases, augmented connectivity and topology are checked
   before removal. No absent/failed contribution is replaced by an empty list. *)
qgraf36StripAuxiliaryPropagators[jobData_Association, vertices_List, propagators_List] := Module[
  {projection, reverse, declarations, auxiliary, retained, aliases, matches,
   endpoints, allowed, order, topology, physicalTopology, failure},
  projection = qgraf36Projection[jobData]; If[FailureQ[projection], Return[projection]];
  reverse = qgraf36ReverseProjection[jobData]; If[FailureQ[reverse], Return[reverse]];
  declarations = Lookup[reverse, "AuxiliaryPropagators", {}];
  auxiliary = Select[propagators, KeyExistsQ[#[[2]], "AuxiliaryFieldAliases"] &];
  aliases = Association[(#[[1]] -> #[[2, "ProjectionVertexAlias"]]) & /@ vertices];
  failure = Catch[Do[
    If[! MatchQ[Lookup[decl, "FieldAliases", None], {_String, _String}] ||
        ! IntegerQ[Lookup[decl, "Multiplicity", None]] || decl["Multiplicity"] < 1 ||
        ! MatchQ[Lookup[decl, "EndpointVertexAliases", None], {{__String}, {__String}}],
      Throw[qgraf36Failure["InvalidAuxiliaryPropagatorDeclaration", <|"Declaration" -> decl|>]]];
    matches = Select[auxiliary, Sort[#[[2, "AuxiliaryFieldAliases"]]] === Sort[decl["FieldAliases"]] &];
    If[Length[matches] =!= decl["Multiplicity"], Throw[qgraf36Failure["AuxiliaryPropagatorMultiplicityMismatch"]]];
    Do[
      endpoints = Lookup[edge[[2]], {"TargetVertexNumber", "SourceVertexNumber"}];
      order = Select[Permutations[{1, 2}], edge[[2, "AuxiliaryFieldAliases"]][[#]] === decl["FieldAliases"] &];
      allowed = decl["EndpointVertexAliases"];
      If[! DuplicateFreeQ[endpoints] || ! AnyTrue[order,
          And @@ MapThread[MemberQ, {allowed, Lookup[aliases, endpoints[[#]]]}] &],
        Throw[qgraf36Failure["AuxiliaryPropagatorEndpointMismatch"]]],
      {edge, matches}],
    {decl, declarations}]; True];
  If[FailureQ[failure], Return[failure]];
  topology = GraphTopologyData[First /@ vertices,
    (Lookup[#[[2]], {"TargetVertexNumber", "SourceVertexNumber"}] &) /@ propagators];
  If[FailureQ[topology], Return[topology]];
  If[topology["ConnectedComponentCount"] =!= 1 || topology["LoopOrder"] =!= projection["LoopOrder"],
    Return[qgraf36Failure["AugmentedQGRAFTopologyMismatch", <|"Topology" -> topology|>]]];
  retained = Select[propagators, ! KeyExistsQ[#[[2]], "AuxiliaryFieldAliases"] &];
  physicalTopology = GraphTopologyData[First /@ vertices,
    (Lookup[#[[2]], {"TargetVertexNumber", "SourceVertexNumber"}] &) /@ retained];
  If[FailureQ[physicalTopology], Return[physicalTopology]];
  <|"Propagators" -> retained, "Evidence" -> <|"AuxiliaryEdges" -> auxiliary,
    "AugmentedTopology" -> topology, "PhysicalTopology" -> physicalTopology|>|>
];

qgraf36ValidateDiagramReferences[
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
    Return[qgraf36Failure[
      "InvalidQGRAF36DiagramIdentifiers",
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
    qgraf36Failure[
      "InvalidQGRAF36DiagramVertexReference",
      <|
        "VertexNumbers" -> vertexNumbers,
        "ExternalReferences" -> externalRefs,
        "PropagatorReferences" -> propagatorRefs
      |>
    ],
    True
  ]
];

qgraf36ParseDiagramBlock[
  QGRAF36Job[jobID_, jobData_Association],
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
  lines = qgraf36OutputLines[block];
  If[lines === {},
    Return[qgraf36Failure["EmptyQGRAF36DiagramBlock", <||>]]
  ];
  header = qgraf36RequireParts[First[lines], 3, "DIAGRAM"];
  If[FailureQ[header], Return[header]];
  diagramNumber = qgraf36ParsePositiveInteger[header[[1]]];
  If[FailureQ[diagramNumber], Return[diagramNumber]];
  rawSign = qgraf36ParseRational[header[[2]]];
  If[FailureQ[rawSign], Return[rawSign]];
  If[! MemberQ[{-1, 1}, rawSign],
    Return[qgraf36Failure[
      "InvalidQGRAF36DiagramSign",
      <|"DiagramNumber" -> diagramNumber, "RawSign" -> rawSign|>
    ]]
  ];
  combinatorialFactor = qgraf36ParseRational[header[[3]]];
  If[FailureQ[combinatorialFactor], Return[combinatorialFactor]];
  If[! Positive[combinatorialFactor],
    Return[qgraf36Failure[
      "InvalidQGRAF36CombinatorialFactor",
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
            Throw[qgraf36Failure[
              "InvalidQGRAF36ExternalRecordOrder",
              <|"DiagramNumber" -> diagramNumber, "Line" -> line|>
            ], qgraf36DiagramFailureTag]
          ];
          parsed = qgraf36ParseExternal[jobData, "In", line];
          If[FailureQ[parsed], Throw[parsed, qgraf36DiagramFailureTag]];
          If[parsed =!= None, AppendTo[incoming, parsed]],
        StringStartsQ[line, "OUT|"],
          If[phase =!= "External" || activeVertex =!= None,
            Throw[qgraf36Failure[
              "InvalidQGRAF36ExternalRecordOrder",
              <|"DiagramNumber" -> diagramNumber, "Line" -> line|>
            ], qgraf36DiagramFailureTag]
          ];
          parsed = qgraf36ParseExternal[jobData, "Out", line];
          If[FailureQ[parsed], Throw[parsed, qgraf36DiagramFailureTag]];
          If[parsed =!= None, AppendTo[outgoing, parsed]],
        StringStartsQ[line, "VERTEX|"],
          If[activeVertex =!= None || phase === "Propagators",
            Throw[qgraf36Failure[
              "InvalidQGRAF36VertexRecordOrder",
              <|"DiagramNumber" -> diagramNumber, "Line" -> line|>
            ], qgraf36DiagramFailureTag]
          ];
          parsed = qgraf36ParseVertex[jobData, line];
          If[FailureQ[parsed], Throw[parsed, qgraf36DiagramFailureTag]];
          activeVertex = parsed;
          vertexRays = {};
          phase = "Vertices",
        StringStartsQ[line, "RAY|"],
          If[activeVertex === None,
            Throw[qgraf36Failure[
              "QGRAF36RayOutsideVertex",
              <|"DiagramNumber" -> diagramNumber, "Line" -> line|>
            ], qgraf36DiagramFailureTag]
          ];
          parsed = qgraf36ParseRay[jobData, line];
          If[FailureQ[parsed], Throw[parsed, qgraf36DiagramFailureTag]];
          If[
            parsed =!= None && parsed[[2]]["VertexNumber"] =!= activeVertex[[1]],
            Throw[qgraf36Failure[
              "QGRAF36RayVertexMismatch",
              <|
                "DiagramNumber" -> diagramNumber,
                "ActiveVertex" -> activeVertex[[1]],
                "Line" -> line
              |>
            ], qgraf36DiagramFailureTag]
          ];
          If[parsed =!= None, AppendTo[vertexRays, parsed]],
        StringStartsQ[line, "ENDVERTEX|"],
          If[activeVertex === None,
            Throw[qgraf36Failure[
              "QGRAF36VertexEndWithoutStart",
              <|"DiagramNumber" -> diagramNumber, "Line" -> line|>
            ], qgraf36DiagramFailureTag]
          ];
          parts = qgraf36RequireParts[line, 2, "ENDVERTEX"];
          If[FailureQ[parts], Throw[parts, qgraf36DiagramFailureTag]];
          endVertexNumber = qgraf36ParsePositiveInteger[parts[[2]]];
          If[FailureQ[endVertexNumber], Throw[endVertexNumber, qgraf36DiagramFailureTag]];
          If[endVertexNumber =!= activeVertex[[1]],
            Throw[qgraf36Failure[
              "QGRAF36VertexEndMismatch",
              <|
                "DiagramNumber" -> diagramNumber,
                "ActiveVertex" -> activeVertex[[1]],
                "EndVertex" -> endVertexNumber
              |>
            ], qgraf36DiagramFailureTag]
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
            Throw[qgraf36Failure[
              "QGRAF36PropagatorInsideVertex",
              <|"DiagramNumber" -> diagramNumber, "Line" -> line|>
            ], qgraf36DiagramFailureTag]
          ];
          phase = "Propagators";
          parsed = qgraf36ParsePropagator[jobData, line];
          If[FailureQ[parsed], Throw[parsed, qgraf36DiagramFailureTag]];
          AppendTo[propagators, parsed],
        True,
          Throw[qgraf36Failure[
            "UnknownQGRAF36DiagramRecord",
            <|"DiagramNumber" -> diagramNumber, "Line" -> line|>
          ], qgraf36DiagramFailureTag]
      ],
      {line, Rest[lines]}
    ],
    qgraf36DiagramFailureTag
  ];
  If[FailureQ[failure], Return[failure]];
  If[activeVertex =!= None,
    Return[qgraf36Failure[
      "UnterminatedQGRAF36Vertex",
      <|"DiagramNumber" -> diagramNumber, "VertexNumber" -> activeVertex[[1]]|>
    ]]
  ];
  referenceValidation = qgraf36ValidateDiagramReferences[
    incoming,
    outgoing,
    vertices,
    propagators
  ];
  If[FailureQ[referenceValidation], Return[referenceValidation]];
  auxiliaryProjection = qgraf36StripAuxiliaryPropagators[jobData, vertices, propagators];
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

qgraf36ScanOutput[
  job : QGRAF36Job[_, _Association],
  consumer_
] := Module[
  {paths, outputPath, stream, line, lineNumber, state, block, result, record, closeResult},
  paths = qgraf36JobFilePaths[job];
  If[FailureQ[paths], Return[paths]];
  outputPath = Last[paths];
  If[FileType[outputPath] =!= File,
    Return[qgraf36Failure[
      "QGRAF36OutputFileUnavailable",
      <|"OutputPath" -> outputPath|>
    ]]
  ];
  stream = Check[OpenRead[outputPath], $Failed];
  If[stream === $Failed,
    Return[qgraf36Failure[
      "QGRAF36OutputOpenFailed",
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
          Throw[qgraf36Failure[
            "QGRAF36OutputReadFailed",
            <|"OutputPath" -> outputPath, "LineNumber" -> lineNumber|>
          ], qgraf36ScanFailureTag]
        ];
        If[line === "" || line =!= StringTrim[line],
          Throw[
            qgraf36Failure[
              "UnexpectedQGRAF36Whitespace",
              <|"LineNumber" -> lineNumber, "Line" -> line|>
            ],
            qgraf36ScanFailureTag
          ]
        ];
        Switch[
          state,
          "Header",
            If[
              line === "EFTrixQGRAF36|3.6",
              state = "Body",
              Throw[
                qgraf36Failure[
                  "QGRAF36HeaderRequired",
                  <|"LineNumber" -> lineNumber, "Line" -> line|>
                ],
                qgraf36ScanFailureTag
              ]
            ],
          "Body",
            If[
              block === {},
              Which[
                StringStartsQ[line, "DIAGRAM|"],
                  block = {StringDrop[line, StringLength["DIAGRAM|"]]},
                line === "ENDEFTrixQGRAF36",
                  state = "Done",
                True,
                  Throw[
                    qgraf36Failure[
                      "UnexpectedQGRAF36TopLevelRecord",
                      <|"LineNumber" -> lineNumber, "Line" -> line|>
                    ],
                    qgraf36ScanFailureTag
                  ]
              ],
              Which[
                StringStartsQ[line, "DIAGRAM|"],
                  Throw[
                    qgraf36Failure[
                      "NestedQGRAF36Diagram",
                      <|"LineNumber" -> lineNumber, "Line" -> line|>
                    ],
                    qgraf36ScanFailureTag
                  ],
                line === "ENDEFTrixQGRAF36",
                  Throw[
                    qgraf36Failure[
                      "UnterminatedQGRAF36Diagram",
                      <|"LineNumber" -> lineNumber, "Block" -> block|>
                    ],
                    qgraf36ScanFailureTag
                  ],
                line === "ENDDIAGRAM",
                  record = qgraf36ParseDiagramBlock[
                    job,
                    StringRiffle[block, "\n"]
                  ];
                  If[FailureQ[record],
                    Throw[record, qgraf36ScanFailureTag]
                  ];
                  consumer[record];
                  block = {},
                True,
                  AppendTo[block, line]
              ]
            ],
          "Done",
            Throw[
              qgraf36Failure[
                "QGRAF36TrailingContent",
                <|"LineNumber" -> lineNumber, "Line" -> line|>
              ],
              qgraf36ScanFailureTag
            ]
        ];
        line = Read[stream, Record, RecordSeparators -> {"\r\n", "\n"}, NullRecords -> True]
      ];
      Which[
        state === "Header",
          qgraf36Failure["QGRAF36HeaderRequired", <|"OutputPath" -> outputPath|>],
        block =!= {},
          qgraf36Failure[
            "UnterminatedQGRAF36Diagram",
            <|"OutputPath" -> outputPath, "Block" -> block|>
          ],
        state =!= "Done",
          qgraf36Failure["QGRAF36FooterRequired", <|"OutputPath" -> outputPath|>],
        True,
          True
      ],
      qgraf36ScanFailureTag
    ],
    Check[Close[stream], Null];
    Abort[]
  ];
  closeResult = Check[Close[stream], $Failed];
  If[
    closeResult === $Failed && ! FailureQ[result],
    qgraf36Failure[
      "QGRAF36OutputStreamCloseFailed",
      <|"OutputPath" -> outputPath|>
    ],
    result
  ]
];

ParseQGRAF36Output[
  job : QGRAF36Job[_, _Association]
] := CheckAbort[Module[
  {records, scanResult, diagramNumbers, parseResult, cleanup},
  records = {};
  scanResult = qgraf36ScanOutput[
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
      qgraf36Failure[
        "DuplicateQGRAF36DiagramNumber",
        <|"DiagramNumbers" -> diagramNumbers|>
      ],
      records
    ]
  ];
  cleanup = qgraf36CleanupJobFiles[job];
  Which[
    FailureQ[parseResult] && FailureQ[cleanup],
      qgraf36Failure[
        "QGRAF36ParseAndCleanupFailed",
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
  With[{paths = qgraf36JobFilePaths[job]},
    If[FailureQ[paths], Abort[], qgraf36CleanupOnAbort[paths]]
  ]
];

ParseQGRAF36Output[job_] := qgraf36Failure[
  "InvalidQGRAF36Job", <|"Job" -> HoldForm[job]|>
];
