(* Expansion result construction, history accessors and exact reconstruction validators. *)

expansionBuildData[source_,request_] := Module[
  {
    sourceValidation,sourceFeynCalc,requestValidation,requestData,graph,sourceExpression,
    ordinarySource,terms,stages={},stageIRs={},compiledPipeline,
    compiledStages,compiled,applied,index,requestID,final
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
  terms={<|"Powers"->{},"Coefficient"->ordinarySource|>};
  requestID=requestData["ID"];
  compiledPipeline=expansionCompilePipeline[
    ordinarySource,requestData,graph
  ];
  If[FailureQ[compiledPipeline],Return[compiledPipeline,Module]];
  compiledStages=compiledPipeline["Stages"];

  Do[
    compiled=compiledStages[[index]];
    applied=expansionApplySeriesStage[terms,compiled,stages];
    If[FailureQ[applied],Return[applied,Module]];
    AppendTo[stages,compiled];
    AppendTo[
      stageIRs,
      ExpansionStageIR[
        {requestID,index},
        <|
          "StageIndex"->index,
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
          "InputStage"->index-1,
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
      ]
    ];
    terms=applied["Terms"],
    {index,Length[compiledStages]}
  ];
  final=If[stageIRs==={},ordinarySource,Last[stageIRs][[2,"Expression"]]];
  <|
    "Source"->source,
    "SourceFeynCalcValidation"->KeyTake[
      sourceFeynCalc,{"Status","FeynCalcVersion","BindingCount"}
    ],
    "Request"->requestValidation,
    "ParameterCatalog"->graph["Catalog"],
    "CoordinateGraph"->KeyDrop[graph,{"Catalog"}],
    "Stages"->stageIRs,
    "Expression"->final,
    "RepresentationStatus"->"TruncatedExpansion"
  |>
];

ExpandAnalyticExpression[source_,request_] := Module[{data},
  data=expansionBuildData[source,request];
  If[
    FailureQ[data],
    data,
    ExpressionExpansionIR[
      {First[source],First[ValidateExpressionExpansionRequest[request]]},
      data
    ]
  ]
];

expansionResultData[
  result:ExpressionExpansionIR[_,data_Association]
] := Module[{required},
  required={
    "Source","SourceFeynCalcValidation","Request","ParameterCatalog","CoordinateGraph","Stages",
    "Expression","RepresentationStatus"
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
      Lookup[remainder,"StartsAtPower",None]=!=data["ThroughOrder"]+1,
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

ExpansionHistory[
  result:ExpressionExpansionIR[_,data_Association]
] := Module[{validated},
  validated=expansionResultData[result];
  If[FailureQ[validated],Return[validated,Module]];
  Map[
    Function[stage,
      <|
        "StageIndex"->stage[[2,"StageIndex"]],
        "Declaration"->stage[[2,"Declaration"]],
        "ResolvedCoordinate"->stage[[2,"ResolvedCoordinate"]],
        "Valuations"->stage[[2,"Valuations"]],
        "PoleCount"->Length[stage[[2,"PoleLedger"]]],
        "OrderBudget"->stage[[2,"OrderBudget"]],
        "Remainder"->stage[[2,"Remainder"]],
        "FeynCalcStatus"->Lookup[stage[[2,"FeynCalcValidation"]],"Status",None]
      |>
    ],
    data["Stages"]
  ]
];
ExpansionHistory[_] :=
  expressionExpansionFailure["ExpressionExpansionIRRequired"];

ExpansionPoleLedger[
  result:ExpressionExpansionIR[_,data_Association]
] := Module[{validated},
  validated=expansionResultData[result];
  If[FailureQ[validated],Return[validated,Module]];
  Map[
    <|
      "StageIndex"->#[[2,"StageIndex"]],
      "CoordinateID"->#[[2,"ResolvedCoordinate","CoordinateID"]],
      "Entries"->#[[2,"PoleLedger"]]
    |>&,
    data["Stages"]
  ]
];
ExpansionPoleLedger[_] :=
  expressionExpansionFailure["ExpressionExpansionIRRequired"];

ExpansionStageExpression[
  result:ExpressionExpansionIR[_,data_Association],
  index_Integer
] := Module[{validated},
  validated=expansionResultData[result];
  If[FailureQ[validated],Return[validated,Module]];
  If[index<0 || index>Length[data["Stages"]],
    Return[
      expressionExpansionFailure[
        "ExpansionStageIndexOutOfRange",
        <|"StageIndex"->index|>
      ],
      Module
    ]
  ];
  If[index===0,
    expansionScalarOrdinary[MathematicalExpressionView[data["Source"]]],
    data["Stages"][[index,2,"Expression"]]
  ]
];
ExpansionStageExpression[___] :=
  expressionExpansionFailure["ExpressionExpansionIRAndStageIndexRequired"];

ExpansionCoefficient[
  result:ExpressionExpansionIR[_,data_Association],
  powers_List
] := Module[{validated,term,count,stages,throughOrders},
  validated=expansionResultData[result];
  If[FailureQ[validated],Return[validated,Module]];
  stages=data["Stages"];
  count=Length[stages];
  If[
    Length[powers]=!=count || !AllTrue[powers,IntegerQ],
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
    AnyTrue[
      MapThread[#1>#2&,{powers,throughOrders}],
      TrueQ
    ],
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
ExpansionCoefficient[___] :=
  expressionExpansionFailure["ExpressionExpansionIRAndPowerVectorRequired"];

ValidateExpressionExpansionIR[
  result:ExpressionExpansionIR[_,data_Association]
] := Module[{required,rebuilt,stages},
  required={
    "Source","SourceFeynCalcValidation","Request","ParameterCatalog","CoordinateGraph","Stages",
    "Expression","RepresentationStatus"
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
