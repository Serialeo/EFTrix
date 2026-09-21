(* Expansion result construction, chart branching, accessors and exact
   reconstruction validators.  Multi-chart results retain a common prefix once
   and keep each local chart as an independent branch from that exact prefix. *)

expansionBuildStageIR[
  identityPrefix_List,
  compiled_Association,
  applied_Association
] := ExpansionStageIR[
  Append[identityPrefix,compiled["StageIndex"]],
  <|
    "StageIndex"->compiled["StageIndex"],
    "Declaration"->compiled["Declaration"],
    "ResolvedCoordinate"->KeyTake[
      compiled,
      {
        "CoordinateID","CoordinateKind","CoordinateExpression",
        "CoordinateMassDimension","LocalVariable","Center","Scale",
        "LocalVariableMassDimension",
        "PivotParameterID","PivotSymbol","SubstitutionRule",
        "HeldFixedParameterIDs"
      }
    ],
    "InputStage"->compiled["StageIndex"]-1,
    "ThroughOrder"->compiled["ThroughOrder"],
    "CoefficientTerms"->applied["Terms"],
    "Valuations"->applied["Valuations"],
    "PoleLedger"->applied["PoleLedger"],
    "OrderBudget"->applied["OrderBudget"],
    "Remainder"->applied["Remainder"],
    "ActiveLocalVariables"->applied["ActiveLocalVariables"],
    "Expression"->applied["Expression"],
    "FeynCalcValidation"->applied["FeynCalcValidation"]
  |>
];

expansionExecuteCompiledStages[
  initialTerms_List,
  priorCompiledStages_List,
  compiledStages_List,
  identityPrefix_List
] := Module[
  {terms=initialTerms,stages=priorCompiledStages,stageIRs={},compiled,applied,index},
  Do[
    compiled=compiledStages[[index]];
    applied=expansionApplySeriesStage[terms,compiled,stages];
    If[FailureQ[applied],Return[applied,Module]];
    AppendTo[stages,compiled];
    AppendTo[
      stageIRs,
      expansionBuildStageIR[identityPrefix,compiled,applied]
    ];
    terms=applied["Terms"],
    {index,Length[compiledStages]}
  ];
  <|"Terms"->terms,"CompiledStages"->stages,"StageIRs"->stageIRs|>
];

expansionBuildData[source_,request_] := Module[
  {
    sourceValidation,sourceFeynCalc,requestValidation,requestData,graph,
    sourceExpression,ordinarySource,initialTerms,compiledPipeline,
    commonExecution,chartIRs,requestID,final
  },
  sourceValidation=If[
    MatchQ[source,_BareMatrixElementIR],
    ValidateBareMatrixElementIR[source],
    expressionExpansionFailure[
      "CompleteBareExpansionSourceRequired",
      <|"SourceHead"->Head[source]|>
    ]
  ];
  If[FailureQ[sourceValidation],Return[sourceValidation,Module]];
  sourceFeynCalc=ValidateFeynCalcRoundTrip[source];
  If[
    FailureQ[sourceFeynCalc],
    Return[
      expressionExpansionFailure[
        "ExpansionSourceFeynCalcRoundTripFailed",
        <|"Cause"->sourceFeynCalc|>
      ],
      Module
    ]
  ];
  requestValidation=ValidateExpressionExpansionRequest[request];
  If[FailureQ[requestValidation],Return[requestValidation,Module]];
  requestData=expansionRequestData[requestValidation];
  graph=expansionCoordinateGraphData[source,requestValidation];
  If[FailureQ[graph],Return[graph,Module]];
  sourceExpression=MathematicalExpressionView[source];
  If[FailureQ[sourceExpression],Return[sourceExpression,Module]];
  ordinarySource=expansionScalarOrdinary[sourceExpression];
  initialTerms={<|"Powers"->{}, "Coefficient"->ordinarySource|>};
  requestID=requestData["ID"];

  (* The complete linear prefix and every chart-local sequence are compiled
     before this first Series execution. *)
  compiledPipeline=expansionCompilePipeline[
    ordinarySource,requestData,graph
  ];
  If[FailureQ[compiledPipeline],Return[compiledPipeline,Module]];

  commonExecution=expansionExecuteCompiledStages[
    initialTerms,{},compiledPipeline["Stages"],{requestID}
  ];
  If[FailureQ[commonExecution],Return[commonExecution,Module]];

  If[compiledPipeline["Kind"]==="Linear",
    final=If[
      commonExecution["StageIRs"]==={},
      ordinarySource,
      Last[commonExecution["StageIRs"]][[2,"Expression"]]
    ];
    Return[
      <|
        "Source"->source,
        "SourceFeynCalcValidation"->KeyTake[
          sourceFeynCalc,{"Status","FeynCalcVersion","BindingCount"}
        ],
        "Request"->requestValidation,
        "ParameterCatalog"->graph["Catalog"],
        "CoordinateGraph"->KeyDrop[graph,{"Catalog"}],
        "Stages"->commonExecution["StageIRs"],
        "Expression"->final,
        "RepresentationStatus"->"TruncatedExpansion"
      |>,
      Module
    ]
  ];

  chartIRs=Map[
    Function[chart,Module[{branch,chartFinal},
      branch=expansionExecuteCompiledStages[
        commonExecution["Terms"],
        compiledPipeline["Stages"],
        chart["Stages"],
        {requestID,"Chart",chart["ID"]}
      ];
      If[FailureQ[branch],Return[branch,Module]];
      chartFinal=Last[branch["StageIRs"]][[2,"Expression"]];
      ExpansionChartIR[
        {requestID,chart["ID"]},
        <|
          "ChartID"->chart["ID"],
          "Declaration"->chart["Declaration"],
          "InputStageCount"->Length[compiledPipeline["Stages"]],
          "Stages"->branch["StageIRs"],
          "Expression"->chartFinal,
          "RepresentationStatus"->"LocalChartExpansion"
        |>
      ]
    ]],
    compiledPipeline["Charts"]
  ];
  If[!FreeQ[chartIRs,_Failure],
    Return[FirstCase[chartIRs,f_Failure:>f],Module]
  ];
  <|
    "Source"->source,
    "SourceFeynCalcValidation"->KeyTake[
      sourceFeynCalc,{"Status","FeynCalcVersion","BindingCount"}
    ],
    "Request"->requestValidation,
    "ParameterCatalog"->graph["Catalog"],
    "CoordinateGraph"->KeyDrop[graph,{"Catalog"}],
    "CommonStages"->commonExecution["StageIRs"],
    "Charts"->chartIRs,
    "RepresentationStatus"->"MultiChartExpansion"
  |>
];

ExpandAnalyticExpression[source_,request_] := Module[{data,id},
  data=expansionBuildData[source,request];
  If[FailureQ[data],Return[data,Module]];
  id={First[source],First[data["Request"]]};
  Switch[
    data["RepresentationStatus"],
    "TruncatedExpansion",ExpressionExpansionIR[id,data],
    "MultiChartExpansion",ExpressionExpansionAtlasIR[id,data],
    _,expressionExpansionFailure[
      "UnknownExpressionExpansionRepresentationStatus",
      <|"Status"->data["RepresentationStatus"]|>
    ]
  ]
];

expansionResultData[
  result:ExpressionExpansionIR[_,data_Association]
] := Module[{required},
  required={
    "Source","SourceFeynCalcValidation","Request","ParameterCatalog",
    "CoordinateGraph","Stages","Expression","RepresentationStatus"
  };
  If[
    !ContainsAll[Keys[data],required] ||
      data["RepresentationStatus"] =!= "TruncatedExpansion" ||
      !ListQ[data["Stages"]] ||
      !AllTrue[data["Stages"],MatchQ[#,_ExpansionStageIR]&],
    expressionExpansionFailure["InvalidExpressionExpansionIRStructure"],
    data
  ]
];
expansionResultData[_] :=
  expressionExpansionFailure["ExpressionExpansionIRRequired"];

expansionChartIRData[
  chart:ExpansionChartIR[_,data_Association]
] := Module[{required},
  required={
    "ChartID","Declaration","InputStageCount","Stages",
    "Expression","RepresentationStatus"
  };
  If[
    !ContainsAll[Keys[data],required] ||
      !StringQ[data["ChartID"]] ||
      !IntegerQ[data["InputStageCount"]] || data["InputStageCount"]<0 ||
      data["RepresentationStatus"]=!="LocalChartExpansion" ||
      !ListQ[data["Stages"]] || data["Stages"]==={} ||
      !AllTrue[data["Stages"],MatchQ[#,_ExpansionStageIR]&],
    expressionExpansionFailure["InvalidExpansionChartIRStructure"],
    data
  ]
];
expansionChartIRData[_] :=
  expressionExpansionFailure["ExpansionChartIRRequired"];

expansionAtlasData[
  atlas:ExpressionExpansionAtlasIR[_,data_Association]
] := Module[{required,chartData,ids},
  required={
    "Source","SourceFeynCalcValidation","Request","ParameterCatalog",
    "CoordinateGraph","CommonStages","Charts","RepresentationStatus"
  };
  If[
    !ContainsAll[Keys[data],required] ||
      data["RepresentationStatus"]=!="MultiChartExpansion" ||
      !ListQ[data["CommonStages"]] ||
      !AllTrue[data["CommonStages"],MatchQ[#,_ExpansionStageIR]&] ||
      !ListQ[data["Charts"]] || Length[data["Charts"]]<2 ||
      !AllTrue[data["Charts"],MatchQ[#,_ExpansionChartIR]&],
    Return[
      expressionExpansionFailure["InvalidExpressionExpansionAtlasIRStructure"],
      Module
    ]
  ];
  chartData=expansionChartIRData/@data["Charts"];
  If[!FreeQ[chartData,_Failure],
    Return[FirstCase[chartData,f_Failure:>f],Module]
  ];
  ids=Lookup[chartData,"ChartID"];
  If[!DuplicateFreeQ[ids],
    Return[
      expressionExpansionFailure[
        "DuplicateExpressionExpansionAtlasChartIDs",
        <|"ChartIDs"->ids|>
      ],
      Module
    ]
  ];
  data
];
expansionAtlasData[_] :=
  expressionExpansionFailure["ExpressionExpansionAtlasIRRequired"];

expansionSelectChart[data_Association,chartID_String] := Module[{chart},
  chart=SelectFirst[
    data["Charts"],
    #[[2,"ChartID"]]===chartID&,
    Missing["NotFound"]
  ];
  If[
    MissingQ[chart],
    expressionExpansionFailure[
      "UnknownExpansionChartID",
      <|"ChartID"->chartID,"AvailableChartIDs"->(#[[2,"ChartID"]]&/@data["Charts"])|>
    ],
    chart
  ]
];

ValidateExpansionStageIR[
  stage:ExpansionStageIR[_,data_Association]
] := Module[
  {
    required,fc,coefficientCheck,variables,reconstructed,
    expectedValuations,expectedPoleLedger,resolved,remainder,orderBudget
  },
  required={
    "StageIndex","Declaration","ResolvedCoordinate","InputStage",
    "ThroughOrder","CoefficientTerms","Valuations","PoleLedger",
    "OrderBudget","Remainder","ActiveLocalVariables","Expression",
    "FeynCalcValidation"
  };
  If[!ContainsAll[Keys[data],required],
    Return[expressionExpansionFailure["IncompleteExpansionStageIR"],Module]
  ];
  variables=data["ActiveLocalVariables"];
  If[
    !IntegerQ[data["StageIndex"]] || data["StageIndex"]<1 ||
      data["InputStage"]=!=data["StageIndex"]-1 ||
      !ListQ[variables] || Length[variables]=!=data["StageIndex"] ||
      !AllTrue[variables,MatchQ[#,_Symbol]&] ||
      !ListQ[data["CoefficientTerms"]] ||
      !AllTrue[
        data["CoefficientTerms"],
        AssociationQ[#] &&
          ContainsAll[Keys[#],{"Powers","Coefficient"}] &&
          ListQ[#["Powers"]] &&
          Length[#["Powers"]]===Length[variables] &&
          AllTrue[#["Powers"],IntegerQ]&
      ],
    Return[expressionExpansionFailure["InvalidExpansionStageIR"],Module]
  ];
  reconstructed=If[
    data["CoefficientTerms"]==={},
    0,
    Total[
      Function[term,
        term["Coefficient"] Times@@
          MapThread[Power,{variables,term["Powers"]}]
      ]/@data["CoefficientTerms"]
    ]
  ];
  If[
    !TrueQ[FullSimplify[reconstructed-data["Expression"]]==0],
    Return[
      expressionExpansionFailure[
        "ExpansionStageCoefficientReconstructionMismatch",
        <|"StageIndex"->data["StageIndex"]|>
      ],
      Module
    ]
  ];
  expectedValuations=expansionValuationData[
    data["CoefficientTerms"],Length[variables]
  ];
  If[!SameQ[data["Valuations"],expectedValuations],
    Return[
      expressionExpansionFailure[
        "ExpansionStageValuationLedgerMismatch",
        <|"StageIndex"->data["StageIndex"]|>
      ],
      Module
    ]
  ];
  expectedPoleLedger=expansionPoleLedger[data["CoefficientTerms"]];
  If[!SameQ[data["PoleLedger"],expectedPoleLedger],
    Return[
      expressionExpansionFailure[
        "ExpansionStagePoleLedgerMismatch",
        <|"StageIndex"->data["StageIndex"]|>
      ],
      Module
    ]
  ];
  resolved=data["ResolvedCoordinate"];
  remainder=data["Remainder"];
  orderBudget=data["OrderBudget"];
  If[
    !AssociationQ[resolved] ||
      !ContainsAll[
        Keys[resolved],
        {"CoordinateID","LocalVariable","LocalVariableMassDimension"}
      ] ||
      !AssociationQ[remainder] ||
      Lookup[remainder,"Kind",None]=!="BigO" ||
      Lookup[remainder,"CoordinateID",None]=!=resolved["CoordinateID"] ||
      Lookup[remainder,"LocalVariable",None]=!=resolved["LocalVariable"] ||
      Lookup[remainder,"StartsAtPower",None]=!=data["ThroughOrder"]+1 ||
      !ListQ[Lookup[remainder,"PriorPowerVectors",None]] ||
      !AllTrue[
        Lookup[remainder,"PriorPowerVectors",{}],
        ListQ[#] &&
          Length[#]===data["StageIndex"]-1 &&
          AllTrue[#,IntegerQ]&
      ],
    Return[
      expressionExpansionFailure[
        "ExpansionStageRemainderMismatch",
        <|"StageIndex"->data["StageIndex"]|>
      ],
      Module
    ]
  ];
  If[
    !AssociationQ[orderBudget] ||
      Lookup[orderBudget,"TargetThroughOrder",None]=!=data["ThroughOrder"] ||
      Lookup[orderBudget,"Strategy",None]=!="WholeCoefficientSeries" ||
      !ListQ[Lookup[orderBudget,"CoefficientBackends",None]] ||
      !AllTrue[
        Lookup[orderBudget,"CoefficientBackends",{}],
        MemberQ[
          {"ExactLaurentCoefficients","WholeCoefficientSeries"},
          #
        ]&
      ] ||
      !ListQ[Lookup[orderBudget,"ExactEngineFallbackReasons",None]] ||
      !AllTrue[
        Lookup[orderBudget,"ExactEngineFallbackReasons",{}],
        StringQ
      ] ||
      !ListQ[Lookup[orderBudget,"LocalValuations",None]] ||
      !AllTrue[
        Lookup[orderBudget,"LocalValuations",{}],
        AssociationQ[#] &&
          Sort[Keys[#]]===Sort[{"PriorPowers","LowestPower"}] &&
          ListQ[#["PriorPowers"]] &&
          Length[#["PriorPowers"]]===data["StageIndex"]-1 &&
          AllTrue[#["PriorPowers"],IntegerQ] &&
          (IntegerQ[#["LowestPower"]] ||
            SameQ[#["LowestPower"],Infinity])&
      ] ||
      If[
        Lookup[orderBudget,"LocalValuations",{}]==={},
        {},
        Lookup[
          Lookup[orderBudget,"LocalValuations",{}],
          "PriorPowers"
        ]
      ]=!=Lookup[remainder,"PriorPowerVectors",{}] ||
      Lookup[orderBudget,"InputCoefficientCount",None]=!=
        Length[Lookup[remainder,"PriorPowerVectors",{}]] ||
      Lookup[orderBudget,"InputCoefficientCount",None]=!=
        Length[Lookup[orderBudget,"LocalValuations",{}]] ||
      Lookup[orderBudget,"OutputCoefficientCount",None]=!=
        Length[data["CoefficientTerms"]],
    Return[
      expressionExpansionFailure[
        "ExpansionStageOrderBudgetMismatch",
        <|"StageIndex"->data["StageIndex"]|>
      ],
      Module
    ]
  ];
  coefficientCheck=expansionCoefficientFeynCalcCheck[
    data["CoefficientTerms"],data["StageIndex"]
  ];
  If[FailureQ[coefficientCheck],Return[coefficientCheck,Module]];
  fc=ValidateFeynCalcRoundTrip[data["Expression"]];
  If[FailureQ[fc],Return[fc,Module]];
  stage
];
ValidateExpansionStageIR[_] :=
  expressionExpansionFailure["ExpansionStageIRRequired"];

ValidateExpansionChartIR[
  chart:ExpansionChartIR[_,data_Association]
] := Module[{checked,stages,validated,indices,expected},
  checked=expansionChartIRData[chart];
  If[FailureQ[checked],Return[checked,Module]];
  stages=data["Stages"];
  validated=ValidateExpansionStageIR/@stages;
  If[!FreeQ[validated,_Failure],
    Return[FirstCase[validated,f_Failure:>f],Module]
  ];
  indices=#[[2,"StageIndex"]]&/@stages;
  expected=Range[
    data["InputStageCount"]+1,
    data["InputStageCount"]+Length[stages]
  ];
  If[indices=!=expected,
    Return[
      expressionExpansionFailure[
        "ExpansionChartStageSequenceMismatch",
        <|"ChartID"->data["ChartID"],"StageIndices"->indices,
          "ExpectedStageIndices"->expected|>
      ],
      Module
    ]
  ];
  If[!SameQ[data["Expression"],Last[stages][[2,"Expression"]]],
    Return[
      expressionExpansionFailure[
        "ExpansionChartExpressionMismatch",
        <|"ChartID"->data["ChartID"]|>
      ],
      Module
    ]
  ];
  chart
];
ValidateExpansionChartIR[_] :=
  expressionExpansionFailure["ExpansionChartIRRequired"];

expansionHistoryRows[stages_List] := Map[
  Function[stage,
    <|
      "StageIndex"->stage[[2,"StageIndex"]],
      "Declaration"->stage[[2,"Declaration"]],
      "ResolvedCoordinate"->stage[[2,"ResolvedCoordinate"]],
      "Valuations"->stage[[2,"Valuations"]],
      "PoleCount"->Length[stage[[2,"PoleLedger"]]],
      "OrderBudget"->stage[[2,"OrderBudget"]],
      "Remainder"->stage[[2,"Remainder"]],
      "FeynCalcStatus"->Lookup[
        stage[[2,"FeynCalcValidation"]],"Status",None
      ]
    |>
  ],
  stages
];

expansionPoleRows[stages_List] := Map[
  <|
    "StageIndex"->#[[2,"StageIndex"]],
    "CoordinateID"->#[[2,"ResolvedCoordinate","CoordinateID"]],
    "Entries"->#[[2,"PoleLedger"]]
  |>&,
  stages
];

expansionCoefficientFromStages[stages_List,powers_List] := Module[
  {term,count,throughOrders},
  count=Length[stages];
  If[
    count===0 || Length[powers]=!=count || !AllTrue[powers,IntegerQ],
    Return[
      expressionExpansionFailure[
        "ExpansionCoefficientPowerVectorRequired",
        <|"ExpectedLength"->count,"Powers"->powers|>
      ],
      Module
    ]
  ];
  throughOrders=#[[2,"ThroughOrder"]]&/@stages;
  If[
    AnyTrue[MapThread[#1>#2&,{powers,throughOrders}],TrueQ],
    Return[
      expressionExpansionFailure[
        "ExpansionCoefficientOutsideComputedOrder",
        <|"Powers"->powers,"ThroughOrders"->throughOrders|>
      ],
      Module
    ]
  ];
  term=SelectFirst[
    Last[stages][[2,"CoefficientTerms"]],
    Lookup[#,"Powers"]===powers&,
    Missing["NotFound"]
  ];
  If[MissingQ[term],0,term["Coefficient"]]
];

ExpansionHistory[
  result:ExpressionExpansionIR[_,_Association]
] := Module[{data},
  data=expansionResultData[result];
  If[FailureQ[data],Return[data,Module]];
  expansionHistoryRows[data["Stages"]]
];

ExpansionHistory[
  atlas:ExpressionExpansionAtlasIR[_,_Association]
] := Module[{data},
  data=expansionAtlasData[atlas];
  If[FailureQ[data],Return[data,Module]];
  <|
    "Common"->expansionHistoryRows[data["CommonStages"]],
    "Charts"->Association[
      (#[[2,"ChartID"]]->expansionHistoryRows[#[[2,"Stages"]]])&/@data["Charts"]
    ]
  |>
];

ExpansionHistory[
  atlas:ExpressionExpansionAtlasIR[_,_Association],
  chartID_String
] := Module[{data,chart},
  data=expansionAtlasData[atlas];
  If[FailureQ[data],Return[data,Module]];
  chart=expansionSelectChart[data,chartID];
  If[FailureQ[chart],Return[chart,Module]];
  Join[
    expansionHistoryRows[data["CommonStages"]],
    expansionHistoryRows[chart[[2,"Stages"]]]
  ]
];
ExpansionHistory[___] :=
  expressionExpansionFailure["ExpressionExpansionResultRequired"];

ExpansionPoleLedger[
  result:ExpressionExpansionIR[_,_Association]
] := Module[{data},
  data=expansionResultData[result];
  If[FailureQ[data],Return[data,Module]];
  expansionPoleRows[data["Stages"]]
];

ExpansionPoleLedger[
  atlas:ExpressionExpansionAtlasIR[_,_Association]
] := Module[{data},
  data=expansionAtlasData[atlas];
  If[FailureQ[data],Return[data,Module]];
  <|
    "Common"->expansionPoleRows[data["CommonStages"]],
    "Charts"->Association[
      (#[[2,"ChartID"]]->expansionPoleRows[#[[2,"Stages"]]])&/@data["Charts"]
    ]
  |>
];

ExpansionPoleLedger[
  atlas:ExpressionExpansionAtlasIR[_,_Association],
  chartID_String
] := Module[{data,chart},
  data=expansionAtlasData[atlas];
  If[FailureQ[data],Return[data,Module]];
  chart=expansionSelectChart[data,chartID];
  If[FailureQ[chart],Return[chart,Module]];
  Join[
    expansionPoleRows[data["CommonStages"]],
    expansionPoleRows[chart[[2,"Stages"]]]
  ]
];
ExpansionPoleLedger[___] :=
  expressionExpansionFailure["ExpressionExpansionResultRequired"];

ExpansionChartIDs[
  atlas:ExpressionExpansionAtlasIR[_,_Association]
] := Module[{data},
  data=expansionAtlasData[atlas];
  If[FailureQ[data],Return[data,Module]];
  #[[2,"ChartID"]]&/@data["Charts"]
];
ExpansionChartIDs[_] :=
  expressionExpansionFailure["ExpressionExpansionAtlasIRRequired"];

ExpansionChartExpression[
  atlas:ExpressionExpansionAtlasIR[_,_Association],
  chartID_String
] := Module[{data,chart},
  data=expansionAtlasData[atlas];
  If[FailureQ[data],Return[data,Module]];
  chart=expansionSelectChart[data,chartID];
  If[FailureQ[chart],Return[chart,Module]];
  chart[[2,"Expression"]]
];
ExpansionChartExpression[___] :=
  expressionExpansionFailure["ExpressionExpansionAtlasAndChartIDRequired"];

ExpansionStageExpression[
  result:ExpressionExpansionIR[_,_Association],
  index_Integer
] := Module[{data},
  data=expansionResultData[result];
  If[FailureQ[data],Return[data,Module]];
  If[index<0 || index>Length[data["Stages"]],
    Return[
      expressionExpansionFailure[
        "ExpansionStageIndexOutOfRange",
        <|"StageIndex"->index|>
      ],
      Module
    ]
  ];
  If[
    index===0,
    expansionScalarOrdinary[MathematicalExpressionView[data["Source"]]],
    data["Stages"][[index,2,"Expression"]]
  ]
];

ExpansionStageExpression[
  atlas:ExpressionExpansionAtlasIR[_,_Association],
  chartID_String,
  index_Integer
] := Module[{data,chart,commonCount,chartStages},
  data=expansionAtlasData[atlas];
  If[FailureQ[data],Return[data,Module]];
  chart=expansionSelectChart[data,chartID];
  If[FailureQ[chart],Return[chart,Module]];
  commonCount=Length[data["CommonStages"]];
  chartStages=chart[[2,"Stages"]];
  If[index<0 || index>commonCount+Length[chartStages],
    Return[
      expressionExpansionFailure[
        "ExpansionStageIndexOutOfRange",
        <|"ChartID"->chartID,"StageIndex"->index|>
      ],
      Module
    ]
  ];
  Which[
    index===0,
      expansionScalarOrdinary[MathematicalExpressionView[data["Source"]]],
    index<=commonCount,
      data["CommonStages"][[index,2,"Expression"]],
    True,
      chartStages[[index-commonCount,2,"Expression"]]
  ]
];
ExpansionStageExpression[___] :=
  expressionExpansionFailure["ExpressionExpansionResultAndStageRequired"];

ExpansionCoefficient[
  result:ExpressionExpansionIR[_,_Association],
  powers_List
] := Module[{data},
  data=expansionResultData[result];
  If[FailureQ[data],Return[data,Module]];
  expansionCoefficientFromStages[data["Stages"],powers]
];

ExpansionCoefficient[
  atlas:ExpressionExpansionAtlasIR[_,_Association],
  chartID_String,
  powers_List
] := Module[{data,chart,stages},
  data=expansionAtlasData[atlas];
  If[FailureQ[data],Return[data,Module]];
  chart=expansionSelectChart[data,chartID];
  If[FailureQ[chart],Return[chart,Module]];
  stages=Join[data["CommonStages"],chart[[2,"Stages"]]];
  expansionCoefficientFromStages[stages,powers]
];
ExpansionCoefficient[___] :=
  expressionExpansionFailure["ExpressionExpansionResultAndPowerVectorRequired"];

ValidateExpressionExpansionIR[
  result:ExpressionExpansionIR[_,data_Association]
] := Module[{required,rebuilt,stages},
  required={
    "Source","SourceFeynCalcValidation","Request","ParameterCatalog",
    "CoordinateGraph","Stages","Expression","RepresentationStatus"
  };
  If[!ContainsAll[Keys[data],required],
    Return[expressionExpansionFailure["IncompleteExpressionExpansionIR"],Module]
  ];
  If[data["RepresentationStatus"]=!="TruncatedExpansion",
    Return[
      expressionExpansionFailure[
        "TruncatedExpansionRepresentationStatusRequired"
      ],
      Module
    ]
  ];
  stages=ValidateExpansionStageIR/@data["Stages"];
  If[!FreeQ[stages,_Failure],
    Return[FirstCase[stages,f_Failure:>f],Module]
  ];
  rebuilt=ExpandAnalyticExpression[data["Source"],data["Request"]];
  If[FailureQ[rebuilt],Return[rebuilt,Module]];
  If[
    SameQ[result,rebuilt],
    result,
    expressionExpansionFailure["ExpressionExpansionReconstructionMismatch"]
  ]
];
ValidateExpressionExpansionIR[_] :=
  expressionExpansionFailure["ExpressionExpansionIRRequired"];

ValidateExpressionExpansionAtlasIR[
  atlas:ExpressionExpansionAtlasIR[_,data_Association]
] := Module[
  {checked,common,charts,commonIndices,rebuilt,commonCount},
  checked=expansionAtlasData[atlas];
  If[FailureQ[checked],Return[checked,Module]];
  common=data["CommonStages"];
  commonCount=Length[common];
  commonIndices=If[commonCount===0,{},Range[commonCount]];
  If[
    (#[[2,"StageIndex"]]&/@common)=!=commonIndices,
    Return[
      expressionExpansionFailure[
        "ExpansionAtlasCommonStageSequenceMismatch",
        <|"StageIndices"->(#[[2,"StageIndex"]]&/@common)|>
      ],
      Module
    ]
  ];
  common=ValidateExpansionStageIR/@common;
  If[!FreeQ[common,_Failure],
    Return[FirstCase[common,f_Failure:>f],Module]
  ];
  charts=ValidateExpansionChartIR/@data["Charts"];
  If[!FreeQ[charts,_Failure],
    Return[FirstCase[charts,f_Failure:>f],Module]
  ];
  If[
    !AllTrue[
      data["Charts"],
      #[[2,"InputStageCount"]]===commonCount&
    ],
    Return[
      expressionExpansionFailure[
        "ExpansionAtlasChartInputStageMismatch",
        <|"CommonStageCount"->commonCount|>
      ],
      Module
    ]
  ];
  rebuilt=ExpandAnalyticExpression[data["Source"],data["Request"]];
  If[FailureQ[rebuilt],Return[rebuilt,Module]];
  If[
    SameQ[atlas,rebuilt],
    atlas,
    expressionExpansionFailure["ExpressionExpansionAtlasReconstructionMismatch"]
  ]
];
ValidateExpressionExpansionAtlasIR[_] :=
  expressionExpansionFailure["ExpressionExpansionAtlasIRRequired"];
