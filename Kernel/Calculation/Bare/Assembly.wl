(* Arithmetic at the integrated Bare boundary: the exact sum of the integrated
   source contributions with their merged analytic context. This module selects
   no integration method and performs no regulator limit, asymptotic expansion,
   Laurent expansion, subtraction or renormalization. *)

ClearAll[
  bareSourceCollectionData,
  bareEvaluationData,
  bareMatrixElementData,
  bareMatrixElementFromValidatedData,
  AssembleBareMatrixElement
];

bareSourceCollectionData[tasks_List,retainTasks_:False] := Join[
  <|"InputIDs"->(First/@tasks),
    "SourceTargets"->(#[[2,"CalculationTarget"]]&/@tasks),
    "SourceBindings"->(bareEvaluationSourceBinding/@tasks),
    "CalculationTarget"->First[tasks][[2,"CalculationTarget"]]|>,
  If[TrueQ[retainTasks],<|"Tasks"->tasks|>,<||>]];

bareEvaluationData[evaluations_List] :=
  <|"Evaluations"->evaluations,"SourceBindings"->(#[[2,"Sources"]]&/@evaluations)|>;

bareMatrixElementData[
  sourceData_Association,
  evaluationData_Association
] := Module[
  {evaluations,result,target,analyticContext},

  target=sourceData["CalculationTarget"];
  evaluations=evaluationData["Evaluations"];

  result=canonicalizeIR[
    IRSum[
      #[[2,"Expression"]]&/@evaluations
    ]
  ];

  analyticContext=bareMergeAnalyticContexts[#[[2,"AnalyticContext"]]&/@evaluations];
  If[FailureQ[analyticContext],Return[analyticContext]];
  <|
    "Expression"->result,
    "AnalyticContext"->analyticContext,
    "BareRegulatorStatus"->"Retained",
    "CalculationTarget"->target
  |>
];

bareMatrixElementFromValidatedData[
  sourceData_Association,
  evaluationData_Association
] := Module[{data},
  data=bareMatrixElementData[
    sourceData,
    evaluationData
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
  bareEvaluationData[evaluations]
];

AssembleBareMatrixElement[___] :=
  bareEvaluationFailure[
    "TaskAndEvaluationListsRequired"
  ];
