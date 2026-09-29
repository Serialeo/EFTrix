ClearAll[
  instantiateEmissionTemplate,
  emissionMultiplicityValues,
  instantiateSourceEmissionRuleData,
  instantiateSourceEmissionRule,
  sourceEmissionRuleByID,
  addPerturbativeOrders,
  perturbativeOrderWithinTargetQ,
  sourceFieldData,
  sourceIndexSignatureAcceptedQ,
  sourceFieldOrientationAcceptedQ,
  sourceLocalFieldIndex,
  sourceLocalFieldEndpoints,
  sourceZeroPerturbativeOrder,
  WilsonEndpointIndex,
  sourceWilsonLineData,
  localFieldContribution,
  emissionRuleContribution,
  validateSourceEmissionRule,
  wilsonLineContributions,
  endpointChannel,
  endpointIndicesForChannel,
  orderedAdjacencyBindings,
  combineOrderedPair,
  combineSourceProduct,
  compileSourceOperatorExpression,
  sourceLocalFieldFactor,
  sourceWilsonLineFactor,
  sourceOpenIndexTarget,
  sourceOpenIndexRecord,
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
  EmissionParameter[id_],
  parameterID_,
  multiplicity_Integer
] /; SameQ[id, parameterID] := multiplicity;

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
  expr_?(AtomQ[#] && !AssociationQ[#] &),
  parameterID_,
  multiplicity_Integer
] := expr;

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

sourceEmissionRuleByID[model_EFTModel, ruleID_] := Module[{matches},
  matches = Cases[
    model[[2,"SourceEmissionRules"]],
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
  modelData = model[[2]];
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

localFieldContribution[
  model_EFTModel,
  factorID_,
  data_Association
] := Module[{modelData, fieldID, orientation, fieldData, signatures, indices},
  modelData = model[[2]];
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
  <|
    "RaySlots" -> {
      SourceRaySlot[
        factorID,
        fieldID,
        <|
          "Orientation" -> orientation,
          "Indices" -> indices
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
    "RuleIDs" -> {{"LocalField", factorID}}
  |>
];

emissionRuleContribution[
  lineData_Association,
  SourceEmissionRule[ruleID_, data_Association]
] :=
  <|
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
    "RuleIDs" -> {ruleID}
  |>;

validateSourceEmissionRule[
  SourceEmissionRule[ruleID_, data_Association],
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
      ! ListQ[data["IndexBindings"]] || ! NumberQ[data["EFTPowerShift"]],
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
  {ruleIDs, rules, mismatches, candidates},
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
  mismatches = Select[rules, #[[2,"LineID"]] =!= lineID &];
  If[mismatches =!= {},
    Return[Failure["SourceEmissionRuleLineMismatch", <|"WilsonLineID" -> lineID,
      "RuleIDs" -> (First /@ mismatches)|>]]];
  candidates = Flatten[
    Map[
      Function[rule,
        emissionRuleContribution[
          lineData,
          instantiateSourceEmissionRule[rule, #]
        ] & /@ emissionMultiplicityValues[rule[[2,"Multiplicity"]], rule[[2]], targetPerturbativeOrder]
      ],
      rules
    ],
    1
  ];
  Select[
    candidates,
    perturbativeOrderWithinTargetQ[
      #["PerturbativeOrder"],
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
  leftData_Association,
  rightData_Association
] := Module[
  {
    matchedChannels,
    adjacencyBindings
  },
  matchedChannels = Intersection[
    endpointChannel /@ leftData["RightEndpoints"],
    endpointChannel /@ rightData["LeftEndpoints"]
  ];
  adjacencyBindings = orderedAdjacencyBindings[
    leftData["RightEndpoints"],
    rightData["LeftEndpoints"]
  ];
  <|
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
    ]
  |>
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

(* Convolve only prefixes which can still meet the declared budget. The
   suffix lower bound comes from the actual remaining factors, so a later
   negative grade is not incorrectly discarded. Prefix kernels are shared;
   factor order and the left-associated noncommutative product are unchanged. *)
combineSourceProduct[factors_List, target_Association] := Module[
  {names=Keys[target], orders, lower, states, next, bound, value, harvested},
  If[AnyTrue[factors, SameQ[#, {}]&], Return[{}]];
  orders = Map[Lookup[#["PerturbativeOrder"], names]&, factors, {2}];
  lower = Reverse@FoldList[Plus, ConstantArray[0, Length[names]],
    Reverse[(Min /@ Transpose[#])& /@ orders]];
  states = {<|"Order"->ConstantArray[0, Length[names]], "Value"->None|>};
  Do[
    bound = Lookup[target,names] - lower[[i+1]];
    harvested = Reap[Do[
      next = state["Order"] + orders[[i,j]];
      If[And@@MapThread[LessEqual,{next,bound}],
        value = If[i===1, factors[[i,j]], combineOrderedPair[state["Value"],factors[[i,j]]]];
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
  combineSourceProduct[compiledFactors, targetPerturbativeOrder]
];

compileSourceOperatorExpression[
  _EFTModel,
  expression_,
  _Association
] := Failure[
  "InvalidSourceOperatorExpression",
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
  fieldData = sourceFieldData[model[[2]], fieldID];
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
  flowMap = Lookup[model[[2]], "OperatorIndexFlows", <||>];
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

sourceOpenIndexTarget[_EFTModel, _, reference_] := Failure[
  "InvalidOperatorOpenIndexReference", <|"Reference" -> reference|>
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

compileSourceOperator[
  model_EFTModel,
  EFTSourceOperator[operatorID_, data_Association],
  targetPerturbativeOrder_Association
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
  required = {"Expression", "OpenIndices", "EFTPower"};
  missing = Select[required, ! KeyExistsQ[data, #] &];
  If[missing =!= {},
    Return[Failure[
      "IncompleteSourceOperatorDeclaration",
      <|"OperatorID" -> operatorID, "MissingKeys" -> missing|>
    ]]
  ];
  operatorPower = data["EFTPower"];
  If[
    ! NumberQ[operatorPower],
    Return[Failure[
      "OperatorEFTPowerRequired",
      <|"OperatorID" -> operatorID, "EFTPower" -> operatorPower|>
    ]]
  ];
  expression = data["Expression"];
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
  contributions = Select[
    compiledExpression,
    perturbativeOrderWithinTargetQ[
      #["PerturbativeOrder"],
      targetPerturbativeOrder
    ] &
  ];
  <|
    "Contributions" -> Map[
      Join[#, <|"IndexBindings" -> Join[#["IndexBindings"], openBindings],
        "EFTPower" -> operatorPower + #["EFTPowerShift"]|>] &,
      contributions
    ],
    "OpenIndices" -> openIndices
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
  contribution_Association
] := SourceTopologyKey[
  branch,
  Sort[
    sourceRayTopologyDescriptor /@
      contribution["RaySlots"]
  ],
  KeySort[contribution["PerturbativeOrder"]],
  contribution["EFTPower"]
];

sourceKernelTerms[
  topologyKey_SourceTopologyKey,
  contributions_List
] := MapIndexed[
  Function[{contribution, position},
    Module[{data, boundExpression},
      data = contribution;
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
  openIndices_List,
  topologyKey_SourceTopologyKey,
  contributions_List
] := SourceVertexIR[
  {insertionID, topologyKey},
  <|
    "Branch" -> branch,
    "TopologyFields" -> topologyKey[[2]],
    "PerturbativeOrder" -> topologyKey[[3]],
    "EFTPower" -> topologyKey[[4]],
    "KernelTerms" -> sourceKernelTerms[topologyKey, contributions],
    "OpenIndices" -> openIndices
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
    data = contribution;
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
    Join[data, <|
      "Kernel" -> transformed[[1, 1]], "RaySlots" -> rays,
      "IndexBindings" -> transformed[[2]]|>]
  ]], compiled["Contributions"]];
  result = SelectFirst[contributions, FailureQ, None];
  If[FailureQ[result], result, Join[compiled, <|
    "Contributions" -> contributions, "OpenIndices" -> (open /. openRules)|>]]
];

materializeSourceOperatorInsertion[
  model_EFTModel,
  OperatorInsertion[insertionID_, insertionData_Association],
  targetPerturbativeOrder_Association
] := Module[
  {
    required,
    missing,
    branch,
    operator,
    compiledOperator,
    contributions,
    groups
  },
  required = {"Position", "Operator"};
  missing = Select[required, ! KeyExistsQ[insertionData, #] &];
  If[missing =!= {},
    Return[Failure[
      "IncompleteOperatorInsertion",
      <|"InsertionID" -> insertionID, "MissingKeys" -> missing|>
    ]]
  ];
  branch = insertionData["Branch"];
  operator = insertionData["Operator"];
  If[! MatchQ[operator, EFTSourceOperator[_, _Association]],
    Return[Failure[
      "InvalidSourceOperator",
      <|"InsertionID" -> insertionID, "Operator" -> operator|>
    ]]
  ];
  compiledOperator = compileSourceOperator[
    model,
    operator,
    targetPerturbativeOrder
  ];
  If[FailureQ[compiledOperator], Return[compiledOperator]];
  If[TrueQ[Lookup[insertionData, "Conjugate", False]],
    compiledOperator = conjugateCompiledSourceOperator[model, operator[[1]], compiledOperator];
    If[FailureQ[compiledOperator], Return[compiledOperator]]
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
      compiledOperator["OpenIndices"],
      #1,
      #2
    ] &,
    groups
  ]
];

materializeSourceVertexCatalog[
  model : EFTModel[modelID_, _Association],
  SourceContract[contractID_, contractData_Association],
  targetPerturbativeOrder_Association,
  specificationID_
] := Module[{tVertices, antiTVertices},
  tVertices = materializeSourceOperatorInsertion[
    model,
    contractData["TInsertion"],
    targetPerturbativeOrder
  ];
  If[FailureQ[tVertices], Return[tVertices]];
  antiTVertices = materializeSourceOperatorInsertion[
    model,
    contractData["AntiTInsertion"],
    targetPerturbativeOrder
  ];
  If[FailureQ[antiTVertices], Return[antiTVertices]];
  SourceVertexCatalog[
    {modelID, contractID, specificationID},
    <|
      "TSourceVertices" -> tVertices,
      "AntiTSourceVertices" -> antiTVertices
    |>
  ]
];
