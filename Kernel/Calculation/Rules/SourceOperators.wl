ClearAll[
  instantiateEmissionTemplate,
  emissionMultiplicityValues,
  emissionCountsForRule,
  instantiateSourceEmissionRuleData,
  instantiateSourceEmissionRule,
  sourceEmissionRules,
  sourceEmissionRuleByID,
  addPerturbativeOrders,
  perturbativeOrderWithinTargetQ,
  sourceEFTPowerQ,
  sourceModelData,
  sourceFieldData,
  sourceIndexSignatureAcceptedQ,
  sourceFieldOrientationAcceptedQ,
  sourceLocalFieldIndex,
  sourceLocalFieldEndpoints,
  sourceZeroPerturbativeOrder,
  WilsonEndpointIndex,
  sourceWilsonLineData,
  sourceFactorContribution,
  sourceFactorContributionData,
  staticFactorContribution,
  localFieldContribution,
  emissionRuleContribution,
  validateSourceEmissionRuleForLine,
  wilsonLineContributions,
  endpointChannel,
  endpointIndicesForChannel,
  orderedAdjacencyBindings,
  combineOrderedPair,
  combineTensorPair,
  combineContributionTuple,
  combineSourceProduct,
  compileSourceOperatorExpression,
  sourceLocalFieldFactor,
  sourceWilsonLineFactor,
  sourceOpenIndexTarget,
  sourceOpenIndexRecord,
  sourceAttachOpenBindings,
  sourceAttachEFTPower,
  compileSourceOperator,
  sourceRayTopologyDescriptor,
  sourceTopologyKey,
  sourceKernelTerms,
  materializeSourceVertex,
  conjugateCompiledSourceOperator,
  materializeSourceOperatorInsertion,
  materializeSourceVertexCatalog
];

instantiateEmissionTemplate[
  EmissionParameter[_],
  _,
  multiplicity_Integer
] := multiplicity;

instantiateEmissionTemplate[
  EmissionList[indexID_, {lower_, upper_}, body_],
  parameterID_,
  multiplicity_Integer
] := Module[
  {lowerBound, upperBound},
  lowerBound = instantiateEmissionTemplate[
    lower,
    parameterID,
    multiplicity
  ];
  upperBound = instantiateEmissionTemplate[
    upper,
    parameterID,
    multiplicity
  ];
  Table[
    instantiateEmissionTemplate[
      body /. EmissionIndex[indexID] -> indexValue,
      parameterID,
      multiplicity
    ],
    {indexValue, lowerBound, upperBound}
  ]
];

instantiateEmissionTemplate[
  EmissionSum[indexID_, range : {_, _}, body_],
  parameterID_,
  multiplicity_Integer
] := IRSum@instantiateEmissionTemplate[
  EmissionList[indexID, range, body],
  parameterID,
  multiplicity
];

instantiateEmissionTemplate[
  EmissionProduct[indexID_, range : {_, _}, body_],
  parameterID_,
  multiplicity_Integer
] := IRProduct@instantiateEmissionTemplate[
  EmissionList[indexID, range, body],
  parameterID,
  multiplicity
];

instantiateEmissionTemplate[
  EmissionNCProduct[
    space_,
    indexID_,
    range : {_, _},
    body_
  ],
  parameterID_,
  multiplicity_Integer
] := IRNCProduct[
  space,
  instantiateEmissionTemplate[
    EmissionList[indexID, range, body],
    parameterID,
    multiplicity
  ]
];

instantiateEmissionTemplate[
  expr_?(AtomQ[#] && !AssociationQ[#] &),
  parameterID_,
  multiplicity_Integer
] := expr;

instantiateEmissionTemplate[
  expr_Association,
  parameterID_,
  multiplicity_Integer
] := Map[
  instantiateEmissionTemplate[#, parameterID, multiplicity] &,
  expr
];

instantiateEmissionTemplate[
  expr_,
  parameterID_,
  multiplicity_Integer
] := Map[
  instantiateEmissionTemplate[#, parameterID, multiplicity] &,
  expr
];

emissionMultiplicityValues[
  multiplicity_Integer,
  data_Association,
  targetPerturbativeOrder_Association
] := {multiplicity};

emissionMultiplicityValues[
  EmissionParameter[_],
  data_Association,
  targetPerturbativeOrder_Association
] := Range[
  0,
  Quotient[
    targetPerturbativeOrder[data["PerturbativeOrderName"]],
    data["PerturbativeOrderPerEmission"]
  ]
];

emissionCountsForRule[
  SourceEmissionRule[_, data_Association],
  targetPerturbativeOrder_Association
] := emissionMultiplicityValues[
  data["Multiplicity"],
  data,
  targetPerturbativeOrder
];

instantiateSourceEmissionRuleData[
  multiplicity_Integer,
  data_Association,
  count_Integer
] := Map[
  instantiateEmissionTemplate[#, None, count] &,
  data
];

instantiateSourceEmissionRuleData[
  EmissionParameter[parameterID_],
  data_Association,
  count_Integer
] := Map[
  instantiateEmissionTemplate[#, parameterID, count] &,
  data
];

instantiateSourceEmissionRule[
  SourceEmissionRule[ruleID_, data_Association],
  count_Integer
] := SourceEmissionRule[
  ruleID,
  instantiateSourceEmissionRuleData[
    data["Multiplicity"],
    data,
    count
  ]
];

sourceEmissionRules[EFTModel[_, data_Association]] :=
  data["SourceEmissionRules"];

sourceEmissionRuleByID[model_EFTModel, ruleID_] := Module[{matches},
  matches = Cases[
    sourceEmissionRules[model],
    rule : SourceEmissionRule[ruleID, _Association] :> rule
  ];
  If[
    Length[matches] =!= 1,
    Failure[
      "SourceEmissionRuleUnresolved",
      <|"RuleID" -> ruleID, "Matches" -> matches|>
    ],
    First[matches]
  ]
];

addPerturbativeOrders[vectors_List] := KeySort@Merge[vectors, Total];

perturbativeOrderWithinTargetQ[
  order_Association,
  target_Association
] := And @@ KeyValueMap[
  order[#1] <= #2 &,
  target
];

sourceEFTPowerQ[value_] := NumberQ[value];

sourceModelData[EFTModel[_, data_Association]] := data;

sourceFieldData[modelData_Association, fieldID_] := Module[{matches},
  matches = Cases[
    Lookup[modelData, "Fields", {}],
    EFTField[fieldID, fieldData_Association] :> fieldData
  ];
  If[
    Length[matches] =!= 1,
    Failure[
      "SourceFieldUnresolved",
      <|"FieldID" -> fieldID, "Matches" -> matches|>
    ],
    First[matches]
  ]
];

sourceIndexSignatureAcceptedQ[signature_Association] := And @@ (
  KeyExistsQ[signature, #] & /@ {"Name", "Space", "Variance"}
);

sourceIndexSignatureAcceptedQ[_] := False;

sourceFieldOrientationAcceptedQ[signatures_List, orientation_] := AllTrue[
  signatures,
  Function[signature,
    If[
      ! KeyExistsQ[signature, "OperatorSideByOrientation"],
      True,
      AssociationQ[signature["OperatorSideByOrientation"]] &&
        KeyExistsQ[signature["OperatorSideByOrientation"], orientation]
    ]
  ]
];

sourceLocalFieldIndex[factorID_, signature_Association] := IRIndex[
  {factorID, "FieldIndex", signature["Name"]},
  signature["Space"],
  signature["Variance"],
  IRLocalIndexOwner[{"LocalField", factorID}]
];

sourceLocalFieldEndpoints[
  orientation_,
  signatures_List,
  indices_List,
  side_
] := Cases[
  Transpose[{signatures, indices}],
  {
    signature : KeyValuePattern[{
      "OperatorChannel" -> _,
      "OperatorSideByOrientation" -> _
    }],
    index_
  } /; signature["OperatorSideByOrientation"][orientation] === side :>
    OperatorEndpoint[signature["OperatorChannel"], index]
];

sourceZeroPerturbativeOrder[modelData_Association] := AssociationThread[
  modelData["PerturbativeOrderNames"],
  ConstantArray[0, Length[modelData["PerturbativeOrderNames"]]]
];

WilsonEndpointIndex[
  lineID_,
  flow_Association,
  side_
] := IRIndex[
  {lineID, "OperatorEndpoint", flow["Channel"], side},
  flow["Space"],
  flow[side <> "Variance"],
  IRLocalIndexOwner[{"WilsonLine", lineID}]
];

sourceWilsonLineData[
  model_EFTModel,
  lineID_,
  data_Association
] := Module[{modelData, representation, flowMap, flows},
  modelData = sourceModelData[model];
  representation = Lookup[data, "Representation", Missing["NotSpecified"]];
  flowMap = Lookup[modelData, "OperatorIndexFlows", <||>];
  If[
    MissingQ[representation] || ! AssociationQ[flowMap] ||
      ! KeyExistsQ[flowMap, representation],
    Return[Failure[
      "WilsonLineIndexFlowUnresolved",
      <|"LineID" -> lineID, "Representation" -> representation|>
    ]]
  ];
  flows = flowMap[representation];
  If[
    ! ListQ[flows] || ! AllTrue[
      flows,
      Function[flow,
        AssociationQ[flow] && And @@ (
          KeyExistsQ[flow, #] & /@ {
            "Channel",
            "Space",
            "LeftVariance",
            "RightVariance"
          }
        )
      ]
    ],
    Return[Failure[
      "InvalidWilsonLineIndexFlow",
      <|"LineID" -> lineID, "Representation" -> representation,
        "Flows" -> flows|>
    ]]
  ];
  Join[
    data,
    <|
      "IndexBindings" -> {},
      "LeftEndpoints" -> Map[
        Function[flow,
          OperatorEndpoint[
            flow["Channel"],
            WilsonEndpointIndex[lineID, flow, "Left"]
          ]
        ],
        flows
      ],
      "RightEndpoints" -> Map[
        Function[flow,
          OperatorEndpoint[
            flow["Channel"],
            WilsonEndpointIndex[lineID, flow, "Right"]
          ]
        ],
        flows
      ]
    |>
  ]
];

sourceFactorContributionData[
  sourceFactorContribution[data_Association]
] := data;

staticFactorContribution[factorID_, data_Association] :=
  sourceFactorContribution[<|
    "RaySlots" -> data["RaySlots"],
    "Kernel" -> data["Kernel"],
    "IndexBindings" -> data["IndexBindings"],
    "LeftEndpoints" -> data["LeftEndpoints"],
    "RightEndpoints" -> data["RightEndpoints"],
    "PerturbativeOrder" -> data["PerturbativeOrder"],
    "EFTPowerShift" -> 0,
    "RuleIDs" -> data["RuleIDs"],
    "FactorSequence" -> {factorID}
  |>];

localFieldContribution[
  model_EFTModel,
  factorID_,
  data_Association
] := Module[{modelData, fieldID, orientation, fieldData, signatures, indices},
  modelData = sourceModelData[model];
  fieldID = Lookup[data, "Field", Missing["NotSpecified"]];
  orientation = Lookup[data, "Orientation", Missing["NotSpecified"]];
  If[MissingQ[fieldID] || MissingQ[orientation],
    Return[Failure[
      "InvalidLocalFieldDeclaration",
      <|"FactorID" -> factorID, "Declaration" -> data|>
    ]]
  ];
  fieldData = sourceFieldData[modelData, fieldID];
  If[FailureQ[fieldData], Return[fieldData]];
  signatures = Lookup[fieldData, "IndexSignature", Missing["NotSpecified"]];
  If[! ListQ[signatures],
    Return[Failure[
      "SourceFieldIndexSignatureRequired",
      <|"FactorID" -> factorID, "FieldID" -> fieldID|>
    ]]
  ];
  If[! AllTrue[signatures, sourceIndexSignatureAcceptedQ],
    Return[Failure[
      "InvalidSourceFieldIndexSignature",
      <|"FactorID" -> factorID, "FieldID" -> fieldID,
        "IndexSignature" -> signatures|>
    ]]
  ];
  If[! sourceFieldOrientationAcceptedQ[signatures, orientation],
    Return[Failure[
      "InvalidLocalFieldOrientation",
      <|"FactorID" -> factorID, "FieldID" -> fieldID,
        "Orientation" -> orientation|>
    ]]
  ];
  indices = sourceLocalFieldIndex[factorID, #] & /@ signatures;
  sourceFactorContribution[<|
    "RaySlots" -> {
      SourceRaySlot[
        factorID,
        fieldID,
        <|
          "Orientation" -> orientation,
          "Indices" -> indices,
          "Role" -> "PhysicalField"
        |>
      ]
    },
    "Kernel" -> IRScalar[1],
    "IndexBindings" -> {},
    "LeftEndpoints" -> sourceLocalFieldEndpoints[
      orientation,
      signatures,
      indices,
      "Left"
    ],
    "RightEndpoints" -> sourceLocalFieldEndpoints[
      orientation,
      signatures,
      indices,
      "Right"
    ],
    "PerturbativeOrder" -> sourceZeroPerturbativeOrder[modelData],
    "EFTPowerShift" -> 0,
    "RuleIDs" -> {{"LocalField", factorID}},
    "FactorSequence" -> {factorID}
  |>]
];

emissionRuleContribution[
  lineID_,
  lineData_Association,
  SourceEmissionRule[ruleID_, data_Association]
] :=
  sourceFactorContribution[<|
    "RaySlots" -> Flatten[{data["RaySlots"]}],
    "Kernel" -> data["Kernel"],
    "IndexBindings" -> Join[
      lineData["IndexBindings"],
      data["IndexBindings"]
    ],
    "LeftEndpoints" -> lineData["LeftEndpoints"],
    "RightEndpoints" -> lineData["RightEndpoints"],
    "PerturbativeOrder" -> data["PerturbativeOrder"],
    "EFTPowerShift" -> data["EFTPowerShift"],
    "RuleIDs" -> {ruleID},
    "FactorSequence" -> {lineID}
  |>];

validateSourceEmissionRuleForLine[
  SourceEmissionRule[ruleID_, data_Association],
  lineID_,
  targetPerturbativeOrder_Association
] := Module[
  {required, missing, orderName, perEmission},
  required = {
    "LineID",
    "Multiplicity",
    "PerturbativeOrderName",
    "PerturbativeOrderPerEmission",
    "RaySlots",
    "Kernel",
    "IndexBindings",
    "PerturbativeOrder",
    "EFTPowerShift"
  };
  missing = Select[required, ! KeyExistsQ[data, #] &];
  If[missing =!= {},
    Return[Failure[
      "IncompleteSourceEmissionRule",
      <|"RuleID" -> ruleID, "MissingKeys" -> missing|>
    ]]
  ];
  If[! SameQ[data["LineID"], lineID],
    Return[Failure[
      "SourceEmissionRuleLineMismatch",
      <|
        "RuleID" -> ruleID,
        "DeclaredLineID" -> data["LineID"],
        "WilsonLineID" -> lineID
      |>
    ]]
  ];
  orderName = data["PerturbativeOrderName"];
  perEmission = data["PerturbativeOrderPerEmission"];
  If[
    ! StringQ[orderName] || ! KeyExistsQ[targetPerturbativeOrder, orderName] ||
      ! IntegerQ[perEmission] || ! Positive[perEmission] ||
      ! (MatchQ[data["Multiplicity"], _EmissionParameter] ||
        (IntegerQ[data["Multiplicity"]] && NonNegative[data["Multiplicity"]])) ||
      ! AssociationQ[data["PerturbativeOrder"]] ||
      Complement[
        Keys[data["PerturbativeOrder"]],
        Keys[targetPerturbativeOrder]
      ] =!= {} ||
      ! ListQ[data["IndexBindings"]] ||
      ! sourceEFTPowerQ[data["EFTPowerShift"]],
    Return[Failure[
      "InvalidSourceEmissionRule",
      <|
        "RuleID" -> ruleID,
        "PerturbativeOrderName" -> orderName,
        "PerturbativeOrderPerEmission" -> perEmission,
        "PerturbativeOrder" -> data["PerturbativeOrder"],
        "EFTPowerShift" -> data["EFTPowerShift"]
      |>
    ]]
  ];
  True
];

wilsonLineContributions[
  model_EFTModel,
  WilsonLine[lineID_, lineData_Association],
  targetPerturbativeOrder_Association
] := Module[
  {ruleIDs, rules, validations, candidates},
  ruleIDs = Lookup[lineData, "EmissionRuleIDs", Missing["NotSpecified"]];
  If[! ListQ[ruleIDs],
    Return[Failure[
      "WilsonLineEmissionRulesRequired",
      <|"LineID" -> lineID, "EmissionRuleIDs" -> ruleIDs|>
    ]]
  ];
  rules = sourceEmissionRuleByID[model, #] & /@ ruleIDs;
  If[AnyTrue[rules, FailureQ],
    Return[Failure[
      "WilsonLineEmissionRuleResolutionFailed",
      <|"LineID" -> lineID, "Rules" -> rules|>
    ]]
  ];
  validations = validateSourceEmissionRuleForLine[
      #,
      lineID,
      targetPerturbativeOrder
    ] & /@ rules;
  If[AnyTrue[validations, FailureQ],
    Return[Failure[
      "WilsonLineEmissionRuleValidationFailed",
      <|"LineID" -> lineID, "Validations" -> validations|>
    ]]
  ];
  candidates = Flatten[
    Map[
      Function[rule,
        emissionRuleContribution[
          lineID,
          lineData,
          instantiateSourceEmissionRule[rule, #]
        ] & /@ emissionCountsForRule[rule, targetPerturbativeOrder]
      ],
      rules
    ],
    1
  ];
  Select[
    candidates,
    perturbativeOrderWithinTargetQ[
      sourceFactorContributionData[#]["PerturbativeOrder"],
      targetPerturbativeOrder
    ] &
  ]
];

endpointChannel[OperatorEndpoint[channelID_, _]] := channelID;

endpointIndicesForChannel[endpoints_List, channelID_] := Cases[
  endpoints,
  OperatorEndpoint[channelID, index_] :> index
];

orderedAdjacencyBindings[
  rightEndpoints_List,
  leftEndpoints_List
] := Module[
  {channels},
  channels = Intersection[
    endpointChannel /@ rightEndpoints,
    endpointChannel /@ leftEndpoints
  ];
  Flatten[
    Map[
      Function[channelID,
        Map[
          IRIndexBinding @@ # &,
          Tuples[{
            endpointIndicesForChannel[rightEndpoints, channelID],
            endpointIndicesForChannel[leftEndpoints, channelID]
          }]
        ]
      ],
      channels
    ],
    1
  ]
];

combineOrderedPair[
  left_sourceFactorContribution,
  right_sourceFactorContribution
] := Module[
  {
    leftData,
    rightData,
    matchedChannels,
    adjacencyBindings
  },
  leftData = sourceFactorContributionData[left];
  rightData = sourceFactorContributionData[right];
  matchedChannels = Intersection[
    endpointChannel /@ leftData["RightEndpoints"],
    endpointChannel /@ rightData["LeftEndpoints"]
  ];
  adjacencyBindings = orderedAdjacencyBindings[
    leftData["RightEndpoints"],
    rightData["LeftEndpoints"]
  ];
  sourceFactorContribution[<|
    "RaySlots" -> Join[
      leftData["RaySlots"],
      rightData["RaySlots"]
    ],
    "Kernel" -> IRProduct[{
      leftData["Kernel"],
      rightData["Kernel"]
    }],
    "IndexBindings" -> Join[
      leftData["IndexBindings"],
      rightData["IndexBindings"],
      adjacencyBindings
    ],
    "LeftEndpoints" -> Join[
      leftData["LeftEndpoints"],
      Select[
        rightData["LeftEndpoints"],
        !MemberQ[matchedChannels, endpointChannel[#]] &
      ]
    ],
    "RightEndpoints" -> Join[
      Select[
        leftData["RightEndpoints"],
        !MemberQ[matchedChannels, endpointChannel[#]] &
      ],
      rightData["RightEndpoints"]
    ],
    "PerturbativeOrder" -> addPerturbativeOrders[{
      leftData["PerturbativeOrder"],
      rightData["PerturbativeOrder"]
    }],
    "EFTPowerShift" -> Total[{
      leftData["EFTPowerShift"],
      rightData["EFTPowerShift"]
    }],
    "RuleIDs" -> Join[
      leftData["RuleIDs"],
      rightData["RuleIDs"]
    ],
    "FactorSequence" -> Join[
      leftData["FactorSequence"],
      rightData["FactorSequence"]
    ]
  |>]
];

combineTensorPair[
  left_sourceFactorContribution,
  right_sourceFactorContribution
] := Module[
  {leftData, rightData},
  leftData = sourceFactorContributionData[left];
  rightData = sourceFactorContributionData[right];
  sourceFactorContribution[<|
    "RaySlots" -> Join[
      leftData["RaySlots"],
      rightData["RaySlots"]
    ],
    "Kernel" -> IRProduct[{
      leftData["Kernel"],
      rightData["Kernel"]
    }],
    "IndexBindings" -> Join[
      leftData["IndexBindings"],
      rightData["IndexBindings"]
    ],
    "LeftEndpoints" -> Join[
      leftData["LeftEndpoints"],
      rightData["LeftEndpoints"]
    ],
    "RightEndpoints" -> Join[
      leftData["RightEndpoints"],
      rightData["RightEndpoints"]
    ],
    "PerturbativeOrder" -> addPerturbativeOrders[{
      leftData["PerturbativeOrder"],
      rightData["PerturbativeOrder"]
    }],
    "EFTPowerShift" -> Total[{
      leftData["EFTPowerShift"],
      rightData["EFTPowerShift"]
    }],
    "RuleIDs" -> Join[
      leftData["RuleIDs"],
      rightData["RuleIDs"]
    ],
    "FactorSequence" -> Join[
      leftData["FactorSequence"],
      rightData["FactorSequence"]
    ]
  |>]
];

combineContributionTuple[contributions_List, combineFunction_] := Fold[
  combineFunction,
  First[contributions],
  Rest[contributions]
];

compileSourceOperatorExpression[
  model_EFTModel,
  LocalField[factorID_, data_Association],
  targetPerturbativeOrder_Association
] := Module[{contribution},
  contribution = localFieldContribution[model, factorID, data];
  If[FailureQ[contribution], contribution, {contribution}]
];

compileSourceOperatorExpression[
  model_EFTModel,
  WilsonLine[lineID_, lineData_Association],
  targetPerturbativeOrder_Association
] := Module[{resolvedLineData},
  resolvedLineData = sourceWilsonLineData[model, lineID, lineData];
  If[FailureQ[resolvedLineData], Return[resolvedLineData]];
  wilsonLineContributions[
    model,
    WilsonLine[lineID, resolvedLineData],
    targetPerturbativeOrder
  ]
];

compileSourceOperatorExpression[
  model_EFTModel,
  factor : Alternatives[
    CovariantDerivative[_, _Association],
    LabelMomentumOperator[_, _Association],
    InverseDerivative[_, _Association],
    DiracTensor[_, _Association],
    LorentzTensor[_, _Association],
    ColorTensor[_, _Association],
    ScalarCoefficient[_, _Association]
  ],
  targetPerturbativeOrder_Association
] := {staticFactorContribution[factor[[1]], factor[[2]]]};

(* Convolve only prefixes which can still meet the declared budget. The
   suffix lower bound comes from the actual remaining factors, so a later
   negative grade is not incorrectly discarded. Prefix kernels are shared;
   factor order and the left-associated noncommutative product are unchanged. *)
combineSourceProduct[factors_List, combine_Symbol, target_Association] := Module[
  {names=Keys[target], orders, lower, states, next, bound, value, harvested},
  If[AnyTrue[factors, SameQ[#, {}]&], Return[{}]];
  orders = Map[Lookup[sourceFactorContributionData[#]["PerturbativeOrder"], names]&, factors, {2}];
  lower = Reverse@FoldList[Plus, ConstantArray[0, Length[names]],
    Reverse[(Min /@ Transpose[#])& /@ orders]];
  states = {<|"Order"->ConstantArray[0, Length[names]], "Value"->None|>};
  Do[
    bound = Lookup[target,names] - lower[[i+1]];
    harvested = Reap[Do[
      next = state["Order"] + orders[[i,j]];
      If[And@@MapThread[LessEqual,{next,bound}],
        value = If[i===1, factors[[i,j]], combine[state["Value"],factors[[i,j]]]];
        If[FailureQ[value], Return[value,Module]];
        Sow[<|"Order"->next,"Value"->value|>]],
      {state,states},{j,Length[factors[[i]]]}]][[2]];
    states = If[harvested==={}, {},First[harvested]],
    {i,Length[factors]}];
  Lookup[states,"Value",{}]
];

compileSourceOperatorExpression[
  model_EFTModel,
  OrderedProduct[factors_List],
  targetPerturbativeOrder_Association
] := Module[{compiledFactors},
  If[factors === {},
    Return[Failure[
      "EmptyOrderedSourceOperatorProduct",
      <||>
    ]]
  ];
  compiledFactors =
    compileSourceOperatorExpression[model, #, targetPerturbativeOrder] & /@ factors;
  If[AnyTrue[compiledFactors, FailureQ],
    Return[Failure[
      "OrderedSourceOperatorFactorCompilationFailed",
      <|"Factors" -> compiledFactors|>
    ]]
  ];
  combineSourceProduct[compiledFactors, combineOrderedPair, targetPerturbativeOrder]
];

compileSourceOperatorExpression[
  model_EFTModel,
  OperatorTensorProduct[factors_List],
  targetPerturbativeOrder_Association
] := Module[{compiledFactors},
  If[factors === {},
    Return[Failure[
      "EmptyTensorSourceOperatorProduct",
      <||>
    ]]
  ];
  compiledFactors =
    compileSourceOperatorExpression[model, #, targetPerturbativeOrder] & /@ factors;
  If[AnyTrue[compiledFactors, FailureQ],
    Return[Failure[
      "TensorSourceOperatorFactorCompilationFailed",
      <|"Factors" -> compiledFactors|>
    ]]
  ];
  combineSourceProduct[compiledFactors, combineTensorPair, targetPerturbativeOrder]
];

compileSourceOperatorExpression[
  model_EFTModel,
  IndexContraction[expression_, bindings_List],
  targetPerturbativeOrder_Association
] := Module[{compiled, resolvedBindings, failure},
  resolvedBindings = bindings /.
    reference : (_FieldIndex | _WilsonEndpoint) :>
      sourceOpenIndexTarget[model, expression, reference];
  failure = FirstCase[resolvedBindings, value_Failure :> value, None, Infinity];
  If[FailureQ[failure], Return[failure]];
  compiled = compileSourceOperatorExpression[
    model,
    expression,
    targetPerturbativeOrder
  ];
  If[FailureQ[compiled], Return[compiled]];
  Map[
    Function[contribution,
      sourceFactorContribution[
        ReplacePart[
          sourceFactorContributionData[contribution],
          "IndexBindings" -> Join[
            sourceFactorContributionData[contribution]["IndexBindings"],
            resolvedBindings
          ]
        ]
      ]
    ],
    compiled
  ]
];

compileSourceOperatorExpression[
  _EFTModel,
  expression_,
  _Association
] := Failure[
  "UnsupportedSourceOperatorExpression",
  <|"Expression" -> HoldForm[expression]|>
];

sourceLocalFieldFactor[expression_, factorID_] := Module[{matches},
  matches = Cases[
    expression,
    factor : LocalField[factorID, _Association] :> factor,
    Infinity
  ];
  If[
    Length[matches] =!= 1,
    Failure[
      "LocalFieldReferenceUnresolved",
      <|"FactorID" -> factorID, "Matches" -> matches|>
    ],
    First[matches]
  ]
];

sourceWilsonLineFactor[expression_, lineID_] := Module[{matches},
  matches = Cases[
    expression,
    line : WilsonLine[lineID, _Association] :> line,
    Infinity
  ];
  If[
    Length[matches] =!= 1,
    Failure[
      "WilsonLineReferenceUnresolved",
      <|"LineID" -> lineID, "Matches" -> matches|>
    ],
    First[matches]
  ]
];

sourceOpenIndexTarget[
  model_EFTModel,
  expression_,
  FieldIndex[factorID_, indexName_]
] := Module[{factor, fieldID, fieldData, signatures, matches},
  factor = sourceLocalFieldFactor[expression, factorID];
  If[FailureQ[factor], Return[factor]];
  fieldID = Lookup[factor[[2]], "Field", Missing["NotSpecified"]];
  If[MissingQ[fieldID],
    Return[Failure[
      "OpenFieldIndexFieldRequired",
      <|"FactorID" -> factorID, "IndexName" -> indexName|>
    ]]
  ];
  fieldData = sourceFieldData[sourceModelData[model], fieldID];
  If[FailureQ[fieldData], Return[fieldData]];
  signatures = Lookup[fieldData, "IndexSignature", {}];
  matches = Cases[
    signatures,
    entry_Association /; Lookup[entry, "Name", Missing[]] === indexName :> entry
  ];
  If[
    Length[matches] =!= 1,
    Return[Failure[
      "OpenFieldIndexUnresolved",
      <|
        "FactorID" -> factorID,
        "FieldID" -> fieldID,
        "IndexName" -> indexName,
        "Matches" -> matches
      |>
    ]]
  ];
  sourceLocalFieldIndex[factorID, First[matches]]
];

sourceOpenIndexTarget[
  model_EFTModel,
  expression_,
  WilsonEndpoint[lineID_, side_, channel_]
] := Module[{line, representation, flowMap, flows, matches},
  line = sourceWilsonLineFactor[expression, lineID];
  If[FailureQ[line], Return[line]];
  If[! MemberQ[{"Left", "Right"}, side],
    Return[Failure[
      "InvalidWilsonEndpointSide",
      <|"LineID" -> lineID, "Side" -> side, "Channel" -> channel|>
    ]]
  ];
  representation = Lookup[line[[2]], "Representation", Missing["NotSpecified"]];
  flowMap = Lookup[sourceModelData[model], "OperatorIndexFlows", <||>];
  If[
    MissingQ[representation] || ! AssociationQ[flowMap] ||
      ! KeyExistsQ[flowMap, representation],
    Return[Failure[
      "WilsonEndpointIndexFlowUnresolved",
      <|"LineID" -> lineID, "Representation" -> representation|>
    ]]
  ];
  flows = flowMap[representation];
  matches = Cases[
    flows,
    entry_Association /; Lookup[entry, "Channel", Missing[]] === channel :> entry
  ];
  If[
    Length[matches] =!= 1,
    Return[Failure[
      "WilsonEndpointChannelUnresolved",
      <|"LineID" -> lineID, "Channel" -> channel, "Matches" -> matches|>
    ]]
  ];
  WilsonEndpointIndex[lineID, First[matches], side]
];

sourceOpenIndexRecord[
  model_EFTModel,
  operatorID_,
  expression_,
  name_,
  OperatorOpenIndex[reference_, variance_]
] := Module[{targetIndex, freeIndex},
  targetIndex = sourceOpenIndexTarget[model, expression, reference];
  If[FailureQ[targetIndex], Return[targetIndex]];
  If[! MatchQ[targetIndex, IRIndex[_, _, _, _]],
    Return[Failure[
      "InvalidOpenIndexTarget",
      <|"OperatorID" -> operatorID, "Name" -> name, "Target" -> targetIndex|>
    ]]
  ];
  freeIndex = IRIndex[
    {operatorID, "OpenIndex", name},
    targetIndex[[2]],
    variance,
    IRFreeIndexOwner[{"EFTSourceOperator", operatorID}]
  ];
  {freeIndex, IRIndexBinding[freeIndex, targetIndex]}
];

sourceOpenIndexRecord[
  _EFTModel,
  operatorID_,
  expression_,
  name_,
  declaration_
] := Failure[
  "InvalidOperatorOpenIndexDeclaration",
  <|"OperatorID" -> operatorID, "Name" -> name, "Declaration" -> declaration|>
];

sourceAttachOpenBindings[
  contribution_sourceFactorContribution,
  bindings_List
] := sourceFactorContribution[
  ReplacePart[
    sourceFactorContributionData[contribution],
    "IndexBindings" -> Join[
      sourceFactorContributionData[contribution]["IndexBindings"],
      bindings
    ]
  ]
];

sourceAttachEFTPower[
  contribution_sourceFactorContribution,
  operatorPower_
] := Module[{data},
  data = sourceFactorContributionData[contribution];
  sourceFactorContribution[
    Join[
      data,
      <|
        "EFTPower" -> operatorPower + data["EFTPowerShift"]
      |>
    ]
  ]
];

compileSourceOperator[
  model_EFTModel,
  EFTSourceOperator[operatorID_, data_Association],
  targetPerturbativeOrder_Association,
  leadingPower_
] := Module[
  {
    required,
    missing,
    expression,
    operatorPower,
    openIndexDeclarations,
    openIndexRecords,
    openIndices,
    openBindings,
    compiledExpression,
    contributions
  },
  required = {"Expression", "OpenIndices", "QuantumNumbers", "EFTPower"};
  missing = Select[required, ! KeyExistsQ[data, #] &];
  If[missing =!= {},
    Return[Failure[
      "IncompleteSourceOperatorDeclaration",
      <|"OperatorID" -> operatorID, "MissingKeys" -> missing|>
    ]]
  ];
  operatorPower = data["EFTPower"];
  If[
    ! sourceEFTPowerQ[operatorPower],
    Return[Failure[
      "OperatorEFTPowerRequired",
      <|"OperatorID" -> operatorID, "EFTPower" -> operatorPower|>
    ]]
  ];
  If[
    ! SameQ[operatorPower, leadingPower],
    Return[Failure[
      "OperatorNotLeadingPower",
      <|
        "OperatorID" -> operatorID,
        "EFTPower" -> operatorPower,
        "LeadingEFTPower" -> leadingPower
      |>
    ]]
  ];
  expression = data["Expression"];
  If[! AssociationQ[data["QuantumNumbers"]],
    Return[Failure[
      "InvalidOperatorQuantumNumbers",
      <|"OperatorID" -> operatorID, "QuantumNumbers" -> data["QuantumNumbers"]|>
    ]]
  ];
  openIndexDeclarations = data["OpenIndices"];
  If[! AssociationQ[openIndexDeclarations],
    Return[Failure[
      "InvalidOperatorOpenIndices",
      <|"OperatorID" -> operatorID, "OpenIndices" -> openIndexDeclarations|>
    ]]
  ];
  openIndexRecords = KeyValueMap[
    sourceOpenIndexRecord[
      model,
      operatorID,
      expression,
      #1,
      #2
    ] &,
    openIndexDeclarations
  ];
  If[AnyTrue[openIndexRecords, FailureQ],
    Return[Failure[
      "OperatorOpenIndexResolutionFailed",
      <|"OperatorID" -> operatorID, "Records" -> openIndexRecords|>
    ]]
  ];
  openIndices = First /@ openIndexRecords;
  openBindings = Last /@ openIndexRecords;
  compiledExpression = compileSourceOperatorExpression[
    model,
    expression,
    targetPerturbativeOrder
  ];
  If[FailureQ[compiledExpression], Return[compiledExpression]];
  If[! ListQ[compiledExpression],
    Return[Failure[
      "InvalidCompiledSourceOperatorExpression",
      <|"OperatorID" -> operatorID, "Compiled" -> compiledExpression|>
    ]]
  ];
  contributions = Select[
    compiledExpression,
    perturbativeOrderWithinTargetQ[
      sourceFactorContributionData[#]["PerturbativeOrder"],
      targetPerturbativeOrder
    ] &
  ];
  contributions = sourceAttachEFTPower[#, operatorPower] & /@ contributions;
  <|
    "Contributions" -> Map[
      sourceAttachOpenBindings[#, openBindings] &,
      contributions
    ],
    "OpenIndices" -> openIndices,
    "OperatorEFTPower" -> operatorPower
  |>
];

sourceRayTopologyDescriptor[
  SourceRaySlot[_, fieldID_, data_Association]
] := {
  fieldID,
  data["Orientation"]
};

sourceTopologyKey[
  branch_,
  contribution_sourceFactorContribution
] := SourceTopologyKey[
  branch,
  Sort[
    sourceRayTopologyDescriptor /@
      sourceFactorContributionData[contribution]["RaySlots"]
  ],
  KeySort[sourceFactorContributionData[contribution]["PerturbativeOrder"]],
  sourceFactorContributionData[contribution]["EFTPower"]
];

sourceKernelTerms[
  topologyKey_SourceTopologyKey,
  contributions_List
] := MapIndexed[
  Function[{contribution, position},
    Module[{data, boundExpression},
      data = sourceFactorContributionData[contribution];
      boundExpression = CanonicalizeAlgebraIR[
        IRBoundExpression[
          {
            data["Kernel"],
            data["RaySlots"]
          },
          data["IndexBindings"]
        ]
      ];
      SourceKernelTerm[
        {topologyKey, First[position]},
        <|
          "Kernel" -> boundExpression[[1, 1]],
          "RaySlots" -> boundExpression[[1, 2]],
          "IndexBindings" -> boundExpression[[2]],
          "FactorSequence" -> data["FactorSequence"],
          "EFTPower" -> data["EFTPower"],
          "RuleIDs" -> data["RuleIDs"]
        |>
      ]
    ]
  ],
  contributions
];

materializeSourceVertex[
  insertionID_,
  branch_,
  position_,
  EFTSourceOperator[operatorID_, operatorData_Association],
  openIndices_List,
  topologyKey_SourceTopologyKey,
  contributions_List
] := SourceVertexIR[
  {insertionID, topologyKey},
  <|
    "TopologyKey" -> topologyKey,
    "Branch" -> branch,
    "Position" -> position,
    "OperatorID" -> operatorID,
    "TopologyFields" -> topologyKey[[2]],
    "PerturbativeOrder" -> topologyKey[[3]],
    "EFTPower" -> topologyKey[[4]],
    "KernelTerms" -> sourceKernelTerms[topologyKey, contributions],
    "OpenIndices" -> openIndices,
    "QuantumNumbers" -> operatorData["QuantumNumbers"]
  |>
];

(* Conjugate the materialized source at every requested emission multiplicity.
   Source syntax is interpreted here; the model's explicit map controls the
   mathematical conjugation and no AntiT formula is copied into an Example. *)
conjugateCompiledSourceOperator[model_EFTModel, operatorID_, compiled_Association] := Module[
  {map, mapData, orientations, open, openRules, contributions, result},
  map = model[[2, "BranchConjugation"]] /.
    BranchConjugationMap[id_, data_Association] :> IRConjugationMap[id, data];
  mapData = map[[2]];
  orientations = Lookup[mapData, "Orientations", <||>];
  open = ConjugateAlgebraIR[compiled["OpenIndices"], map];
  If[FailureQ[open], Return[open]];
  openRules = Map[Function[index, index -> IRIndex[
    {{operatorID, "Adjoint"}, "OpenIndex", index[[1, 3]]}, index[[2]], index[[3]],
    IRFreeIndexOwner[{"EFTSourceOperator", {operatorID, "Adjoint"}}]]], open];
  contributions = Map[Function[contribution, Module[
    {data, rays, transformed},
    data = sourceFactorContributionData[contribution];
    rays = Reverse[data["RaySlots"]];
    If[! AllTrue[rays, KeyExistsQ[orientations, #[[3, "Orientation"]]] &],
      Return[Failure["SourceConjugationOrientationRequired", <|"RaySlots" -> rays|>]]];
    transformed = ConjugateAlgebraIR[IRBoundExpression[
      {data["Kernel"], (Join[#[[3]], <|"Field" -> #[[2]]|>] & /@ rays)},
      data["IndexBindings"]], map];
    If[FailureQ[transformed], Return[transformed]];
    transformed = transformed /. openRules;
    rays = MapThread[Function[{ray, mapped}, SourceRaySlot[ray[[1]], mapped["Field"],
      Join[KeyDrop[mapped, "Field"], <|"Orientation" -> orientations[ray[[3, "Orientation"]]]|>]]],
      {rays, transformed[[1, 2]]}];
    sourceFactorContribution[Join[data, <|
      "Kernel" -> transformed[[1, 1]], "RaySlots" -> rays,
      "IndexBindings" -> transformed[[2]],
      "FactorSequence" -> Reverse[data["FactorSequence"]],
      "ConjugationMap" -> map[[1]]|>]]
  ]], compiled["Contributions"]];
  result = SelectFirst[contributions, FailureQ, None];
  If[FailureQ[result], result, Join[compiled, <|
    "Contributions" -> contributions, "OpenIndices" -> (open /. openRules)|>]]
];

materializeSourceOperatorInsertion[
  model_EFTModel,
  OperatorInsertion[insertionID_, insertionData_Association],
  targetPerturbativeOrder_Association,
  leadingPower_
] := Module[
  {
    required,
    missing,
    branch,
    position,
    operator,
    compiledOperator,
    contributions,
    groups
  },
  required = {"Branch", "Position", "Operator"};
  missing = Select[required, ! KeyExistsQ[insertionData, #] &];
  If[missing =!= {},
    Return[Failure[
      "IncompleteOperatorInsertion",
      <|"InsertionID" -> insertionID, "MissingKeys" -> missing|>
    ]]
  ];
  branch = insertionData["Branch"];
  position = insertionData["Position"];
  operator = insertionData["Operator"];
  If[! MemberQ[{"T", "AntiT"}, branch],
    Return[Failure[
      "InvalidOperatorInsertionBranch",
      <|"InsertionID" -> insertionID, "Branch" -> branch|>
    ]]
  ];
  If[! MatchQ[operator, EFTSourceOperator[_, _Association]],
    Return[Failure[
      "InvalidSourceOperator",
      <|"InsertionID" -> insertionID, "Operator" -> operator|>
    ]]
  ];
  compiledOperator = compileSourceOperator[
    model,
    operator,
    targetPerturbativeOrder,
    leadingPower
  ];
  If[FailureQ[compiledOperator], Return[compiledOperator]];
  If[TrueQ[Lookup[insertionData, "Conjugate", False]],
    compiledOperator = conjugateCompiledSourceOperator[model, operator[[1]], compiledOperator];
    If[FailureQ[compiledOperator], Return[compiledOperator]];
    operator = EFTSourceOperator[{operator[[1]], "Adjoint"}, operator[[2]]]
  ];
  contributions = compiledOperator["Contributions"];
  groups = GroupBy[
    contributions,
    sourceTopologyKey[branch, #] &
  ];
  KeyValueMap[
    materializeSourceVertex[
      insertionID,
      branch,
      position,
      operator,
      compiledOperator["OpenIndices"],
      #1,
      #2
    ] &,
    groups
  ]
];

materializeSourceOperatorInsertion[
  _EFTModel,
  insertion_,
  _Association,
  _
] := Failure[
  "InvalidOperatorInsertion",
  <|"Insertion" -> insertion|>
];

materializeSourceVertexCatalog[
  model : EFTModel[modelID_, _Association],
  SourceContract[contractID_, contractData_Association],
  targetPerturbativeOrder_Association,
  leadingPower_,
  specificationID_
] := Module[
  {required, missing, tInsertion, antiTInsertion, tVertices, antiTVertices},
  required = {"TInsertion", "AntiTInsertion"};
  missing = Select[required, ! KeyExistsQ[contractData, #] &];
  If[missing =!= {},
    Return[Failure[
      "IncompleteSourceContract",
      <|"ContractID" -> contractID, "MissingKeys" -> missing|>
    ]]
  ];
  tInsertion = contractData["TInsertion"];
  antiTInsertion = contractData["AntiTInsertion"];
  If[
    ! MatchQ[tInsertion, OperatorInsertion[_, _Association]] ||
      ! MatchQ[antiTInsertion, OperatorInsertion[_, _Association]],
    Return[Failure[
      "InvalidSourceContractInsertions",
      <|
        "ContractID" -> contractID,
        "TInsertion" -> tInsertion,
        "AntiTInsertion" -> antiTInsertion
      |>
    ]]
  ];
  If[
    ! SameQ[Lookup[tInsertion[[2]], "Branch", Missing[]], "T"] ||
      ! SameQ[Lookup[antiTInsertion[[2]], "Branch", Missing[]], "AntiT"],
    Return[Failure[
      "SourceContractBranchMismatch",
      <|
        "ContractID" -> contractID,
        "TBranch" -> Lookup[tInsertion[[2]], "Branch", Missing["NotSpecified"]],
        "AntiTBranch" -> Lookup[
          antiTInsertion[[2]],
          "Branch",
          Missing["NotSpecified"]
        ]
      |>
    ]]
  ];
  tVertices = materializeSourceOperatorInsertion[
    model,
    tInsertion,
    targetPerturbativeOrder,
    leadingPower
  ];
  If[FailureQ[tVertices], Return[tVertices]];
  antiTVertices = materializeSourceOperatorInsertion[
    model,
    antiTInsertion,
    targetPerturbativeOrder,
    leadingPower
  ];
  If[FailureQ[antiTVertices], Return[antiTVertices]];
  SourceVertexCatalog[
    {modelID, contractID, specificationID},
    <|
      "ModelID" -> modelID,
      "ContractID" -> contractID,
      "CalculationSpecificationID" -> specificationID,
      "EFTPower" -> leadingPower,
      "TSourceVertices" -> tVertices,
      "AntiTSourceVertices" -> antiTVertices
    |>
  ]
];
