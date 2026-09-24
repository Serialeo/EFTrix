(* Exact regulated OPMC Bare calculation. The Example supplies only the
   physical request (or an explicitly supplied graph stage) and the public
   calculation call. It contains no integral formula, coefficient table,
   regulator expansion, subtraction, counterterm or known-answer branch. *)
Needs["EFTrix`"];
Needs["EFTrix`Physics`SCETII`"];
Get[FileNameJoin[{DirectoryName[$InputFileName], "QuarkDGLAPProblem.wl"}]];

ClearAll[OPMCQuarkDGLAPCalculation, opmcExecutionOptions];

opmcExecutionOptions[execution_Association, required_List] := Module[
  {allowed, threadPolicy, workers},
  allowed = Join[
    required,
    {"IBPBackend", "DifferentialBackend", "CliffordBackend", "ParallelWorkers", "ThreadPolicy"}
  ];
  If[
    ! ContainsAll[Keys[execution], required] ||
      Complement[Keys[execution], allowed] =!= {},
    Return[Failure[
      "ExplicitOPMCExecutionRequirements",
      <|"RequiredKeys" -> required, "AllowedKeys" -> allowed|>
    ], Module]
  ];
  threadPolicy = Lookup[execution, "ThreadPolicy", <||>];
  If[
    ! AssociationQ[threadPolicy] ||
      Complement[
        Keys[threadPolicy],
        {"ControllerThreads", "WorkerThreads"}
      ] =!= {},
    Return[Failure["InvalidOPMCThreadPolicy", <||>], Module]
  ];
  workers = Lookup[execution, "ParallelWorkers", 1];
  If[
    ! IntegerQ[workers] || workers < 1,
    Return[Failure["PositiveParallelWorkerCountRequired", <||>], Module]
  ];
  <|"Session" -> Join[threadPolicy, <|"ParallelWorkers" -> workers|>],
    "Context" -> Join[
      <|
        "LightConeFrame" -> SCETIIPowerCounting["LightConeBasis"],
        "SquaredDistance" -> OPMCSquaredImpactParameter
      |>,
      KeyTake[execution, {"IBPBackend", "DifferentialBackend"}]
    ],
    "CliffordBackend" -> Lookup[execution, "CliffordBackend", None],
    "ParallelWorkers" -> workers|>
];

(* Fresh request: generate the graph stage with QGRAF, then continue. *)
OPMCQuarkDGLAPCalculation[
  request_CalculationRequest,
  execution_Association
] := Module[{options, declaration},
  options = opmcExecutionOptions[execution, {"QGRAFBackend"}];
  If[FailureQ[options], Return[options, Module]];
  declaration = OPMCQuarkDGLAPProblem[request];
  If[FailureQ[declaration], Return[declaration, Module]];
  WithExecutionSession[
    options["Session"],
    CalculateBareMatrixElement[
      declaration,
      execution["QGRAFBackend"],
      options["Context"],
      "CliffordBackend" -> options["CliffordBackend"],
      "ParallelWorkers" -> options["ParallelWorkers"]
    ]
  ]
];

(* Supplied graph stage: continue from its cuts without regenerating. *)
OPMCQuarkDGLAPCalculation[
  graphs_GraphGenerationResult,
  execution_Association
] := Module[{options},
  options = opmcExecutionOptions[execution, {}];
  If[FailureQ[options], Return[options, Module]];
  WithExecutionSession[
    options["Session"],
    CalculateBareMatrixElement[
      graphs,
      options["Context"],
      "CliffordBackend" -> options["CliffordBackend"],
      "ParallelWorkers" -> options["ParallelWorkers"]
    ]
  ]
];

OPMCQuarkDGLAPCalculation[___] := Failure[
  "OPMCRequestOrGraphStageAndExplicitExecutionRequired",
  <||>
];

(* Current invocation: Examples/OPMC/QuarkDGLAPRun.wl generates the graph
   stage for this run and calls
   OPMCQuarkDGLAPCalculation[graphs, execution].

   result is BareMatrixElementIR only when every supplied source contribution
   is fully integrated at generic D, eta and JL. A Failure remains a Failure;
   it is never interpreted as a vanishing coefficient. *)
