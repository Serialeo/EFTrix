(* Arithmetic at the integrated Bare boundary: the sum of the integrated source
   contributions with their merged analytic context, expanded in the declared
   regulator sequence and truncated at the declared orders. A source that is
   exact is expanded here; a truncated source must be exact through the
   declared orders. This module selects no integration method and performs no
   subtraction or renormalization. *)

ClearAll[
  bareSourceCollectionData,
  bareExpandEvaluation,
  bareMatrixElementData,
  bareMatrixElementFromValidatedData,
  AssembleBareMatrixElement
];

bareSourceCollectionData[tasks_List,retainTasks_:False] := Join[
  <|"SourceBindings"->(bareEvaluationSourceBinding/@tasks),
    "RegulatorExpansion"->First[tasks][[2,"Regulators","Expansion"]]|>,
  If[TrueQ[retainTasks],<|"Tasks"->tasks|>,<||>]];

(* Every source value arrives expanded at its producing boundary. Assembly
   only truncates each Laurent polynomial at the declared orders; a value
   without an expansion, or one exact through lower orders, is reported. *)
bareExpandEvaluation[evaluation_,entries_List] := Module[
  {data=evaluation[[2]],targets,identity},
  targets=Association[#["Variable"]->#["Order"]&/@entries];
  If[!KeyExistsQ[data,"Expansion"],
    Return[bareEvaluationFailure["RegulatorExpansionUnavailable",
      <|"Sources"->Lookup[data,"Sources",None]|>]]];
  If[AnyTrue[Keys[targets],data["Expansion"][#]<targets[#]&],
    Return[bareEvaluationFailure["InsufficientRegulatorExpansionDepth",
      <|"Achieved"->data["Expansion"],"Target"->targets|>]]];
  identity=Map[Append[#,"Substitution"->(#["Variable"]->#["Variable"])]&,entries];
  canonicalizeIR[IRSum[Map[Function[term,With[{truncated=regulatorExpansion[Last[term],identity,targets]},
    If[truncated===None,Return[bareEvaluationFailure["RegulatorExpansionUnavailable",
      <|"Sources"->Lookup[data,"Sources",None]|>],Module]];
    canonicalizeIRProduct[Append[First[term],IRScalar[truncated["Expression"]]]]]],
    integralExpansionTerms[data["Expression"],entries]]]]
];

bareMatrixElementData[
  sourceData_Association,
  evaluations_List
] := Module[
  {result,analyticContext,entries,expressions},
  entries=sourceData["RegulatorExpansion"];
  expressions=If[entries==={},#[[2,"Expression"]]&/@evaluations,
    bareExpandEvaluation[#,entries]&/@evaluations];
  If[AnyTrue[expressions,FailureQ],Return[SelectFirst[expressions,FailureQ]]];

  result=canonicalizeIR[
    IRSum[
      expressions
    ]
  ];

  analyticContext=bareMergeAnalyticContexts[#[[2,"AnalyticContext"]]&/@evaluations];
  If[FailureQ[analyticContext],Return[analyticContext]];
  <|
    "Expression"->result,
    "AnalyticContext"->analyticContext,
    "RegulatorExpansion"->entries
  |>
];

bareMatrixElementFromValidatedData[
  sourceData_Association,
  evaluations_List
] := Module[{data},
  data=bareMatrixElementData[
    sourceData,
    evaluations
  ];
  If[
    FailureQ[data],
    data,
    BareMatrixElementIR[
      "IntegratedBareMatrixElement",
      data
    ]
  ]
];

AssembleBareMatrixElement[
  tasks_List,
  evaluations_List
] := bareMatrixElementFromValidatedData[
  bareSourceCollectionData[tasks],
  evaluations
];

AssembleBareMatrixElement[___] :=
  bareEvaluationFailure[
    "TaskAndEvaluationListsRequired"
  ];
