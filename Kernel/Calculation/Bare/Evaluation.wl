(* Bare target validation, complete-source coverage, assembly and optional
   same-invocation diagnostics. Integration derives the internal operation plan
   and its mathematical grouping; Execution owns worker scheduling. *)
ClearAll[bareIntegralCollectionData,EvaluateBareIntegralCollection,
  EvaluateBareIntegralCollectionWithLedger];

bareIntegralCollectionData[
  tasks_List,
  context_Association,
  retainEvaluationDataQ_:False,
  requestedWorkers_:1
] := Catch[Module[
  {
    check,sourceData,evaluationData,coverageCheck,
    evaluations,bare,workers,inputs,preparation
  },

  check[value_,stage_] := If[
    !FreeQ[value,_Failure|$Failed|$Aborted],
    Throw[
      Failure[
        "BareIntegralCollectionReductionFailed",
        <|"Stage"->stage,"Cause"->value|>
      ],
      bareIntegralCollectionReductionTag
    ],
    value
  ];

  sourceData=check[
    bareSourceCollectionData[tasks,retainEvaluationDataQ],
    "SourceValidation"
  ];
  workers=check[
    executionWorkerCount[requestedWorkers],
    "ParallelWorkerCount"
  ];

  inputs=MapThread[integralTaskMathematicalInput,{tasks,sourceData["SourceBindings"]}];
  preparation=check[integralCollectionPreparation[tasks,inputs,context],"IntegrationPreparation"];
  inputs=.;
  evaluations=check[integralExecuteCollection[preparation["Inputs"],preparation["Plan"],sourceData["SourceBindings"],workers],
    "IntegralPlanExecution"];
  preparation=.;

  evaluationData=check[
    bareEvaluationValidationData[evaluations],
    "EvaluationValidation"
  ];
  evaluations=.;
  coverageCheck=check[
    bareCheckEvaluationSourceCoverage[sourceData,evaluationData],
    "SourceCoverage"
  ];

  bare=check[
    bareMatrixElementFromValidatedData[
      sourceData,
      evaluationData
    ],
    "CompleteIntegratedBareMatrixElement"
  ];

  If[
    TrueQ[retainEvaluationDataQ],
    <|
      "BareMatrixElement"->bare,
      "SourceValidationData"->sourceData,
      "EvaluationValidationData"->evaluationData
    |>,
    bare
  ]
],bareIntegralCollectionReductionTag];

Options[EvaluateBareIntegralCollection] = {
  "ParallelWorkers" -> 1
};

EvaluateBareIntegralCollection[
  tasks_List,
  context_Association,
  OptionsPattern[]
] := bareIntegralCollectionData[
  tasks,
  context,
  False,
  OptionValue["ParallelWorkers"]
];

Options[EvaluateBareIntegralCollectionWithLedger] =
  Options[EvaluateBareIntegralCollection];

EvaluateBareIntegralCollectionWithLedger[
  tasks_List,
  cuts_List,
  bornCuts_,
  context_Association,
  OptionsPattern[]
] := Module[{data,ledger},
  data=bareIntegralCollectionData[
    tasks,
    context,
    True,
    OptionValue["ParallelWorkers"]
  ];
  If[FailureQ[data],Return[data,Module]];

  ledger=bareContributionLedgerFromValidatedData[
    data["SourceValidationData"],
    data["EvaluationValidationData"],
    cuts,
    bornCuts
  ];
  (* The ledger owns grouped results separately from per-cut topology. A
     diagnostic failure still cannot discard a completed compact Bare. *)

  <|
    "BareMatrixElement"->data["BareMatrixElement"],
    "ContributionLedger"->ledger
  |>
];

EvaluateBareIntegralCollectionWithLedger[
  tasks_List,
  cuts_List,
  context_Association,
  OptionsPattern[]
] := EvaluateBareIntegralCollectionWithLedger[
  tasks,
  cuts,
  None,
  context,
  "ParallelWorkers" -> OptionValue["ParallelWorkers"]
];

EvaluateBareIntegralCollection[___] :=
  Failure["IntegralSourcesAndMathematicalContextRequired",<||>];
EvaluateBareIntegralCollectionWithLedger[___] :=
  Failure["IntegralSourcesCutsOptionalBornAndMathematicalContextRequired",<||>];
