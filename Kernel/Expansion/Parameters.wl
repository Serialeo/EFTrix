(* Parameter provenance and affine analytic-coordinate graph for completed Bare sources. *)

expressionExpansionSourceTasks[source_BareMatrixElementIR] :=
  BareMatrixElementSources[source];
expressionExpansionSourceTasks[source_] :=
  expressionExpansionFailure[
    "CompleteBareExpansionSourceRequired",
    <|"SourceHead"->Head[source]|>
  ];

expressionExpansionParameterEntries[
  task_IntegralTaskIR,
  sourceOrdinal_Integer
] := Module[
  {declarations,rows},
  declarations=task[[2,"Parameters","Declarations"]];
  rows=Flatten[
    KeyValueMap[
      Function[{role,value},
        Cases[
          value,
          parameter_IRScalarParameter :>
            <|
              "ID"->parameter[[1]],
              "Declaration"->parameter,
              "Role"->role,
              "SourceOrdinal"->sourceOrdinal
            |>,
          Infinity
        ]
      ],
      declarations
    ],
    1
  ];
  rows
];

expressionExpansionRequirementEntries[
  source:BareMatrixElementIR[_,data_Association]
] := Flatten[
  MapIndexed[
    Function[{evaluation,position},
      Cases[
        Lookup[evaluation[[2]],"Requirements",<||>],
        parameter_IRScalarParameter :>
          <|
            "ID"->parameter[[1]],
            "Declaration"->parameter,
            "Role"->"AnalyticRequirement",
            "EvaluationOrdinal"->First[position]
          |>,
        Infinity
      ]
    ],
    data["Evaluations"]
  ],
  1
];

expressionExpansionCatalogData[source_] := Module[
  {
    tasks,rows,requirementRows,groups,conflict,entries,sourceExpression,
    duplicateExpression
  },
  tasks=expressionExpansionSourceTasks[source];
  If[FailureQ[tasks],Return[tasks,Module]];
  If[tasks==={} || !AllTrue[tasks,MatchQ[#,_IntegralTaskIR]&],
    Return[expressionExpansionFailure["NonemptyExpansionSourceTasksRequired"],Module]
  ];
  rows=Flatten[
    MapIndexed[
      expressionExpansionParameterEntries[#1,First[#2]]&,
      tasks
    ],
    1
  ];
  requirementRows=expressionExpansionRequirementEntries[source];
  rows=Join[rows,requirementRows];
  If[rows==={},
    Return[expressionExpansionFailure["ExpansionSourceParameterDeclarationsRequired"],Module]
  ];
  groups=GatherBy[rows,Lookup[#,"ID"]&];
  conflict=SelectFirst[
    groups,
    Length[DeleteDuplicates[Lookup[#,"Declaration"]]]>1&,
    Missing["NotFound"]
  ];
  If[!MissingQ[conflict],
    Return[
      expressionExpansionFailure[
        "ConflictingExpansionParameterDeclarations",
        <|"ParameterID"->First[conflict]["ID"],"Declarations"->Lookup[conflict,"Declaration"]|>
      ],
      Module
    ]
  ];
  sourceExpression=MathematicalExpressionView[source];
  If[FailureQ[sourceExpression],Return[sourceExpression,Module]];
  entries=Map[
    Function[group,Module[{parameter,expression,ordinaryExpression},
      parameter=First[group]["Declaration"];
      expression=IRScalarParameterExpression[parameter];
      If[FailureQ[expression],Return[expression,Module]];
      ordinaryExpression=coefficientDomainToOrdinary[expression];
      If[MissingQ[ordinaryExpression],ordinaryExpression=expression];
      <|
        "ID"->First[group]["ID"],
        "Declaration"->parameter,
        "Expression"->expression,
        "OrdinaryExpression"->ordinaryExpression,
        "Domain"->parameter[[2,"Domain"]],
        "Assumptions"->parameter[[2,"Assumptions"]],
        "MassDimension"->parameter[[2,"MassDimension"]],
        "Roles"->Sort@DeleteDuplicates[Lookup[group,"Role"]],
        "SourceOrdinals"->DeleteCases[
          DeleteDuplicates[Lookup[group,"SourceOrdinal",None]],None
        ],
        "EvaluationOrdinals"->DeleteCases[
          DeleteDuplicates[Lookup[group,"EvaluationOrdinal",None]],None
        ],
        "OccursInSourceExpression"->
          (!FreeQ[sourceExpression,expression] ||
            !FreeQ[sourceExpression,ordinaryExpression])
      |>
    ]],
    groups
  ];
  If[!FreeQ[entries,_Failure],Return[FirstCase[entries,f_Failure:>f],Module]];
  duplicateExpression=SelectFirst[
    GatherBy[entries,Lookup[#,"OrdinaryExpression"]&],
    Length[#]>1&,
    Missing["NotFound"]
  ];
  If[!MissingQ[duplicateExpression],
    Return[
      expressionExpansionFailure[
        "AmbiguousExpansionParameterExpression",
        <|"ParameterIDs"->Lookup[duplicateExpression,"ID"],
          "Expression"->First[duplicateExpression]["OrdinaryExpression"]|>
      ],
      Module
    ]
  ];
  <|
    "SourceHead"->Head[source],
    "Entries"->SortBy[entries,Lookup[#,"ID"]&],
    "ParameterIDs"->Sort[Lookup[entries,"ID"]],
    "Assumptions"->DeleteDuplicates@Flatten[Lookup[entries,"Assumptions"],1]
  |>
];

ExpansionParameterCatalog[source_] := expressionExpansionCatalogData[source];
