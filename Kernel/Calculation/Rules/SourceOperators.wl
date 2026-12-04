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
  sourceRuleContributions,
  sourceFactorContributions,
  sourceFactorByID,
  sourceFactorEndpointTerms,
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
  Indexed[Parameters`n, {id_}],
  parameterID_,
  multiplicity_Integer
] /; SameQ[id, parameterID] := multiplicity;

instantiateEmissionTemplate[
  (KeyValuePattern[{"ListIndex" -> indexID_, "IndexRange" -> {lower_, upper_}, "Body" -> body_}]?(RecordQ["EmissionList"])),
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
      body /. Indexed[Indices`i, {indexID}] -> indexValue,
      parameterID,
      multiplicity
    ],
    {indexValue, lowerBound, upperBound}
  ]
];

instantiateEmissionTemplate[
  (KeyValuePattern[{"SumIndex" -> indexID_, "IndexRange" -> range : {_, _}, "Body" -> body_}]?(RecordQ["EmissionSum"])),
  parameterID_,
  multiplicity_Integer
] := Inactive[Total][instantiateEmissionTemplate[
  <|"ListIndex" -> indexID, "IndexRange" -> range, "Body" -> body|>,
  parameterID,
  multiplicity
]];

instantiateEmissionTemplate[
  (KeyValuePattern[{"ProductIndex" -> indexID_, "IndexRange" -> range : {_, _}, "Body" -> body_}]?(RecordQ["EmissionProduct"])),
  parameterID_,
  multiplicity_Integer
] := Inactive[Apply][Times, instantiateEmissionTemplate[
  <|"ListIndex" -> indexID, "IndexRange" -> range, "Body" -> body|>,
  parameterID,
  multiplicity
]];

instantiateEmissionTemplate[
  expr_?(AtomQ[#] && !AssociationQ[#] &),
  _,
  _Integer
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
  _Association,
  _Association
] := {multiplicity};

emissionMultiplicityValues[
  Indexed[Parameters`n, {_}],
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
  _Integer,
  data_Association,
  count_Integer
] := Map[
  instantiateEmissionTemplate[#, None, count] &,
  data
];

instantiateSourceEmissionRuleData[
  Indexed[Parameters`n, {parameterID_}],
  data_Association,
  count_Integer
] := Map[
  instantiateEmissionTemplate[#, parameterID, count] &,
  data
];

instantiateSourceEmissionRule[
  (KeyValuePattern[{"RuleID" -> ruleID_, "Emission" -> data_Association}]?(RecordQ["SourceEmissionRule"])),
  count_Integer
] := <|"RuleID" -> ruleID, "Emission" -> instantiateSourceEmissionRuleData[
    data["Multiplicity"],
    data,
    count
  ]|>;

sourceEmissionRuleByID[model_?(RecordQ["Model"]), ruleID_] := Module[{matches},
  matches = Cases[
    ObjectPart[model, 2, "SourceEmissionRules"],
    rule : (KeyValuePattern[{"RuleID" -> ruleID, "Emission" -> _Association}]?(RecordQ["SourceEmissionRule"])) :> rule
  ];
  If[
    Length[matches] =!= 1,
    Failure[
      "SourceEmissionRuleUnresolved",
      <|"RuleID" -> ruleID, "Matches" -> matches|>
    ],
    FirstArgument[matches]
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
    (KeyValuePattern[{"FieldID" -> fieldID, "Definition" -> fieldData_Association}]?(RecordQ["Field"])) :> fieldData
  ];
  If[
    Length[matches] =!= 1,
    Failure[
      "SourceFieldUnresolved",
      <|"FieldID" -> fieldID, "Matches" -> matches|>
    ],
    FirstArgument[matches]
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

sourceLocalFieldIndex[factorID_, signature_Association] := <|"IndexLabel" -> {factorID, "FieldIndex", signature["Name"]}, "IndexSpace" -> signature["Space"], "Variance" -> signature["Variance"], "Scope" -> <|"LocalScope" -> {"LocalField", factorID}|>|>;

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
    <|"EndpointChannel" -> signature["OperatorChannel"], "EndpointIndex" -> index|>
];

sourceZeroPerturbativeOrder[modelData_Association] := AssociationThread[
  modelData["PerturbativeOrderNames"],
  ConstantArray[0, Length[modelData["PerturbativeOrderNames"]]]
];

WilsonEndpointIndex[
  lineID_,
  flow_Association,
  side_
] := <|"IndexLabel" -> {lineID, "OperatorEndpoint", flow["Channel"], side}, "IndexSpace" -> flow["Space"], "Variance" -> flow[side <> "Variance"], "Scope" -> <|"LocalScope" -> {"WilsonLine", lineID}|>|>;

sourceWilsonLineData[
  model_?(RecordQ["Model"]),
  lineID_,
  data_Association
] := Module[{modelData, representation, flowMap, flows},
  modelData = ObjectPart[model, 2];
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
          <|"EndpointChannel" -> flow["Channel"],
            "EndpointIndex" -> WilsonEndpointIndex[lineID, flow, "Left"]|>
        ],
        flows
      ],
      "RightEndpoints" -> Map[
        Function[flow,
          <|"EndpointChannel" -> flow["Channel"],
            "EndpointIndex" -> WilsonEndpointIndex[lineID, flow, "Right"]|>
        ],
        flows
      ]
    |>
  ]
];

localFieldContribution[
  model_?(RecordQ["Model"]),
  factorID_,
  data_Association
] := Module[{modelData, fieldID, orientation, fieldData, signatures, indices},
  modelData = ObjectPart[model, 2];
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
      <|"SlotID" -> factorID, "Field" -> fieldID, "Slot" -> <|
          "Orientation" -> orientation,
          "Indices" -> indices
        |>|>
    },
    "Kernel" -> (1),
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
  (KeyValuePattern[{"RuleID" -> ruleID_, "Emission" -> data_Association}]?(RecordQ["SourceEmissionRule"]))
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
  (KeyValuePattern[{"RuleID" -> ruleID_, "Emission" -> data_Association}]?(RecordQ["SourceEmissionRule"])),
  targetPerturbativeOrder_Association
] := Module[
  {required, missing, orderName, perEmission},
  required = {
    "OwnerID",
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
      ! (MatchQ[data["Multiplicity"], (_?(RecordQ["ExpansionParameter"]))] ||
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
  model_?(RecordQ["Model"]),
  (KeyValuePattern[{"LineID" -> lineID_, "Definition" -> lineData_Association}]?(RecordQ["WilsonLine"])),
  targetPerturbativeOrder_Association
] := sourceRuleContributions[model, lineID, lineData, targetPerturbativeOrder];

(* Wilson lines and source factors resolve their own emission rules, check
   that each belongs to them, and instantiate each at every multiplicity
   within the target perturbative order. *)
sourceRuleContributions[model_?(RecordQ["Model"]), ownerID_,
  ownerData_Association, targetPerturbativeOrder_Association] := Module[
  {ruleIDs, rules, mismatches, candidates},
  ruleIDs = Lookup[ownerData, "EmissionRuleIDs", Missing["NotSpecified"]];
  If[! ListQ[ruleIDs],
    Return[Failure[
      "SourceEmissionRuleIDsRequired",
      <|"OwnerID" -> ownerID, "EmissionRuleIDs" -> ruleIDs|>
    ]]
  ];
  rules = sourceEmissionRuleByID[model, #] & /@ ruleIDs;
  If[AnyTrue[rules, FailureQ],
    Return[Failure[
      "SourceEmissionRuleResolutionFailed",
      <|"OwnerID" -> ownerID, "Rules" -> rules|>
    ]]
  ];
  mismatches = Select[rules, ObjectPart[#, 2, "OwnerID"] =!= ownerID &];
  If[mismatches =!= {},
    Return[Failure["SourceEmissionRuleOwnerMismatch", <|"OwnerID" -> ownerID,
      "RuleIDs" -> (FirstArgument /@ mismatches)|>]]];
  candidates = Flatten[
    Map[
      Function[rule,
        emissionRuleContribution[
          ownerData,
          instantiateSourceEmissionRule[rule, #]
        ] & /@ emissionMultiplicityValues[ObjectPart[rule, 2, "Multiplicity"], ObjectPart[rule, 2], targetPerturbativeOrder]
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

sourceFactorContributions[model_?(RecordQ["Model"]), factorID_,
  data_Association, target_Association] := Module[{required, missing, contributions, endpointSpaces},
  required = {"EmissionRuleIDs", "Indices", "LeftEndpoints", "RightEndpoints", "IndexBindings"};
  missing = Select[required, !KeyExistsQ[data, #]&];
  If[missing =!= {}, Return[Failure["IncompleteSourceFactorDeclaration",
    <|"FactorID" -> factorID, "MissingKeys" -> missing|>]]];
  If[!AssociationQ[data["Indices"]] ||
      !AllTrue[Values[data["Indices"]], RecordQ["Index"]] ||
      !AllTrue[Lookup[data, {"LeftEndpoints", "RightEndpoints", "IndexBindings"}], ListQ],
    Return[Failure["InvalidSourceFactorDeclaration", <|"FactorID" -> factorID|>]]];
  contributions = sourceRuleContributions[model, factorID, data, target];
  If[FailureQ[contributions], Return[contributions]];
  endpointSpaces = DeleteDuplicates[ObjectPart[#["EndpointIndex"], 2]& /@
    Join[data["LeftEndpoints"], data["RightEndpoints"]]];
  (* Source terms are multilinear vertices. Split every sum carrying an index
     in one of this factor's endpoint spaces into separate kernel terms, so
     dummy wires from alternative words never become shared incidence edges
     when this factor is joined to the surrounding operator. *)
  Flatten[Map[Function[contribution,
    Append[contribution, "Kernel" -> Inactive[Apply][Times, #]]& /@
      sourceFactorEndpointTerms[contribution["Kernel"], endpointSpaces]], contributions], 1]
];

sourceFactorEndpointTerms[expression : Inactive[Total][terms_List], spaces_List] :=
  If[AnyTrue[Cases[terms, _?(RecordQ["Index"]), Infinity], MemberQ[spaces, ObjectPart[#,2]]&],
    Join @@ (sourceFactorEndpointTerms[#, spaces]& /@ terms), {{expression}}];
sourceFactorEndpointTerms[Inactive[Apply][Times, factors_List], spaces_List] := Fold[
  Function[{prefixes, part}, Flatten[Table[Join[a,b], {a,prefixes}, {b,part}], 1]],
  {{}}, sourceFactorEndpointTerms[#, spaces]& /@ factors];
sourceFactorEndpointTerms[expression_, _List] := {{expression}};

endpointChannel[(KeyValuePattern[{"EndpointChannel" -> channelID_}]?(RecordQ["OperatorEndpoint"]))] := channelID;

endpointIndicesForChannel[endpoints_List, channelID_] := Cases[
  endpoints,
  (KeyValuePattern[{"EndpointChannel" -> channelID, "EndpointIndex" -> index_}]?(RecordQ["OperatorEndpoint"])) :> index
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
          (<|"FromIndex"->#[[1]],"ToIndex"->#[[2]]|>&),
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
    "Kernel" -> Inactive[Apply][Times, {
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
  model_?(RecordQ["Model"]),
  (KeyValuePattern[{"SlotID" -> factorID_, "LocalField" -> data_Association}]?(RecordQ["LocalField"])),
  _Association
] := Module[{contribution},
  contribution = localFieldContribution[model, factorID, data];
  If[FailureQ[contribution], contribution, {contribution}]
];

compileSourceOperatorExpression[model_?(RecordQ["Model"]),
  (KeyValuePattern[{"FactorID" -> factorID_, "SourceFactor" -> data_Association}]?(RecordQ["SourceFactor"])),
  target_Association] := sourceFactorContributions[model, factorID, data, target];

compileSourceOperatorExpression[
  model_?(RecordQ["Model"]),
  (KeyValuePattern[{"LineID" -> lineID_, "Definition" -> lineData_Association}]?(RecordQ["WilsonLine"])),
  targetPerturbativeOrder_Association
] := Module[{resolvedLineData},
  resolvedLineData = sourceWilsonLineData[model, lineID, lineData];
  If[FailureQ[resolvedLineData], Return[resolvedLineData]];
  wilsonLineContributions[
    model,
    <|"LineID" -> lineID, "Definition" -> resolvedLineData|>,
    targetPerturbativeOrder
  ]
];

(* Convolve only prefixes which can still meet the declared budget: some
   order reachable by the remaining factors must complete the prefix within
   it. Only the componentwise minimal reachable orders matter, so each
   suffix keeps those, jointly in all couplings; a later negative order is
   kept. Prefix kernels are shared; factor order and the left-associated
   noncommutative product are unchanged. *)
combineSourceProduct[factors_List, target_Association] := Module[
  {names=Keys[target], budget, orders, minimal, reach, states, next, value, harvested},
  If[AnyTrue[factors, SameQ[#, {}]&], Return[{}]];
  budget = Lookup[target, names];
  orders = Map[Lookup[#["PerturbativeOrder"], names]&, factors, {2}];
  minimal[vectors_List] := With[{distinct = DeleteDuplicates[vectors]},
    Select[distinct, Function[a, NoneTrue[distinct, # =!= a && And@@Thread[# <= a] &]]]];
  reach = ConstantArray[{}, Length[factors] + 1];
  reach[[-1]] = {ConstantArray[0, Length[names]]};
  Do[reach[[i]] = minimal[Flatten[Outer[Plus, ObjectPart[orders, i], reach[[i + 1]], 1], 1]],
    {i, Length[factors], 1, -1}];
  states = {<|"Order"->ConstantArray[0, Length[names]], "Value"->None|>};
  Do[
    harvested = ObjectPart[Reap[Do[
      next = state["Order"] + ObjectPart[orders, i, j];
      If[AnyTrue[reach[[i + 1]], And@@Thread[next + # <= budget] &],
        value = If[i===1, ObjectPart[factors, i, j], combineOrderedPair[state["Value"],ObjectPart[factors, i, j]]];
        If[FailureQ[value], Return[value,Module]];
        Sow[<|"Order"->next,"Value"->value|>]],
      {state,states},{j,Length[ObjectPart[factors, i]]}]], 2];
    states = If[harvested==={}, {},FirstArgument[harvested]],
    {i,Length[factors]}];
  Lookup[states,"Value",{}]
];

compileSourceOperatorExpression[
  model_?(RecordQ["Model"]),
  (KeyValuePattern[{"OrderedOperators" -> factors_List}]?(RecordQ["OrderedProduct"])),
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
  (_?(RecordQ["Model"])),
  expression_,
  _Association
] := Failure[
  "InvalidSourceOperatorExpression",
  <|"Expression" -> HoldForm[expression]|>
];

sourceLocalFieldFactor[expression_, slotID_] := Module[{matches},
  matches = Cases[
    expression,
    factor : (KeyValuePattern[{"SlotID" -> slotID, "LocalField" -> _Association}]?(RecordQ["LocalField"])) :> factor,
    Infinity
  ];
  If[
    Length[matches] =!= 1,
    Failure[
      "LocalFieldReferenceUnresolved",
      <|"SlotID" -> slotID, "Matches" -> matches|>
    ],
    FirstArgument[matches]
  ]
];

sourceWilsonLineFactor[expression_, lineID_] := Module[{matches},
  matches = Cases[
    expression,
    line : (KeyValuePattern[{"LineID" -> lineID, "Definition" -> _Association}]?(RecordQ["WilsonLine"])) :> line,
    Infinity
  ];
  If[
    Length[matches] =!= 1,
    Failure[
      "WilsonLineReferenceUnresolved",
      <|"LineID" -> lineID, "Matches" -> matches|>
    ],
    FirstArgument[matches]
  ]
];

sourceOpenIndexTarget[
  model_?(RecordQ["Model"]),
  expression_,
  (KeyValuePattern[{"SlotID" -> slotID_, "IndexName" -> indexName_}]?(RecordQ["FieldIndex"]))
] := Module[{factor, fieldID, fieldData, signatures, matches},
  factor = sourceLocalFieldFactor[expression, slotID];
  If[FailureQ[factor], Return[factor]];
  fieldID = Lookup[ObjectPart[factor, 2], "Field", Missing["NotSpecified"]];
  If[MissingQ[fieldID],
    Return[Failure[
      "OpenFieldIndexFieldRequired",
      <|"SlotID" -> slotID, "IndexName" -> indexName|>
    ]]
  ];
  fieldData = sourceFieldData[ObjectPart[model, 2], fieldID];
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
        "SlotID" -> slotID,
        "FieldID" -> fieldID,
        "IndexName" -> indexName,
        "Matches" -> matches
      |>
    ]]
  ];
  sourceLocalFieldIndex[slotID, FirstArgument[matches]]
];

sourceFactorByID[expression_, factorID_] := Module[{matches},
  matches = Cases[expression,
    factor : (KeyValuePattern[{"FactorID" -> factorID, "SourceFactor" -> _Association}]?(RecordQ["SourceFactor"])) :> factor,
    {0, Infinity}];
  If[Length[matches] === 1, FirstArgument[matches],
    Failure["SourceFactorReferenceUnresolved", <|"FactorID" -> factorID, "Matches" -> matches|>]]
];

sourceOpenIndexTarget[(_?(RecordQ["Model"])), expression_,
  (KeyValuePattern[{"FactorID" -> factorID_, "IndexName" -> name_}]?(RecordQ["SourceFactorIndex"]))] :=
  Module[{factor, indices},
    factor = sourceFactorByID[expression, factorID];
    If[FailureQ[factor], Return[factor]];
    indices = Lookup[ObjectPart[factor, 2], "Indices", <||>];
    If[!AssociationQ[indices] || !KeyExistsQ[indices, name] || !RecordQ["Index"][indices[name]],
      Failure["SourceFactorIndexUnresolved", <|"FactorID" -> factorID, "IndexName" -> name|>],
      indices[name]]
  ];

sourceOpenIndexTarget[
  model_?(RecordQ["Model"]),
  expression_,
  (KeyValuePattern[{"LineID" -> lineID_, "Endpoint" -> side_, "Channel" -> channel_}]?(RecordQ["WilsonEndpoint"]))
] := Module[{line, representation, flowMap, flows, matches},
  line = sourceWilsonLineFactor[expression, lineID];
  If[FailureQ[line], Return[line]];
  If[! MemberQ[{"Left", "Right"}, side],
    Return[Failure[
      "InvalidWilsonEndpointSide",
      <|"LineID" -> lineID, "Side" -> side, "Channel" -> channel|>
    ]]
  ];
  representation = Lookup[ObjectPart[line, 2], "Representation", Missing["NotSpecified"]];
  flowMap = Lookup[ObjectPart[model, 2], "OperatorIndexFlows", <||>];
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
  WilsonEndpointIndex[lineID, FirstArgument[matches], side]
];

sourceOpenIndexTarget[(_?(RecordQ["Model"])), _, reference_] := Failure[
  "InvalidOperatorOpenIndexReference", <|"Reference" -> reference|>
];

sourceOpenIndexRecord[
  model_?(RecordQ["Model"]),
  operatorID_,
  expression_,
  name_,
  (KeyValuePattern[{"Reference" -> reference_, "Variance" -> variance_}]?(RecordQ["OperatorOpenIndex"]))
] := Module[{targetIndex, freeIndex},
  targetIndex = sourceOpenIndexTarget[model, expression, reference];
  If[FailureQ[targetIndex], Return[targetIndex]];
  freeIndex = <|"IndexLabel" -> {operatorID, "OpenIndex", name}, "IndexSpace" -> ObjectPart[targetIndex, 2], "Variance" -> variance, "Scope" -> <|"FreeScope" -> {"SourceOperator", operatorID}|>|>;
  {freeIndex, <|"FromIndex" -> freeIndex, "ToIndex" -> targetIndex|>}
];

sourceOpenIndexRecord[
  (_?(RecordQ["Model"])),
  operatorID_,
  _,
  name_,
  declaration_
] := Failure[
  "InvalidOperatorOpenIndexDeclaration",
  <|"OperatorID" -> operatorID, "Name" -> name, "Declaration" -> declaration|>
];

compileSourceOperator[
  model_?(RecordQ["Model"]),
  (KeyValuePattern[{"OperatorID" -> operatorID_, "Definition" -> data_Association}]?(RecordQ["SourceOperator"])),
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
  openIndices = FirstArgument /@ openIndexRecords;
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
  (KeyValuePattern[{"SlotID" -> _, "Field" -> fieldID_, "Slot" -> data_Association}]?(RecordQ["SourceRaySlot"]))
] := {
  fieldID,
  data["Orientation"]
};

sourceTopologyKey[
  branch_,
  contribution_Association
] := <|"Branch" -> branch, "TopologyFields" -> Sort[
    sourceRayTopologyDescriptor /@
      contribution["RaySlots"]
  ], "PerturbativeOrder" -> KeySort[contribution["PerturbativeOrder"]], "EFTPower" -> contribution["EFTPower"]|>;

sourceKernelTerms[
  topologyKey_?(RecordQ["SourceTopologyKey"]),
  contributions_List
] := MapIndexed[
  Function[{contribution, position},
    Module[{data, boundExpression},
      data = contribution;
      boundExpression = CanonicalizeAlgebraIR[
        <|"Expression" -> {
            data["Kernel"],
            data["RaySlots"]
          }, "Bindings" -> data["IndexBindings"]|>
      ];
      <|"TermID" -> {topologyKey, FirstArgument[position]}, "Term" -> <|
          "Kernel" -> ObjectPart[boundExpression, 1, 1],
          "RaySlots" -> ObjectPart[boundExpression, 1, 2],
          "IndexBindings" -> ObjectPart[boundExpression, 2],
          "RuleIDs" -> data["RuleIDs"]
        |>|>
    ]
  ],
  contributions
];

materializeSourceVertex[
  insertionID_,
  branch_,
  openIndices_List,
  topologyKey_?(RecordQ["SourceTopologyKey"]),
  contributions_List
] := <|"VertexID" -> {insertionID, topologyKey}, "SourceVertex" -> <|
    "Branch" -> branch,
    "TopologyFields" -> ObjectPart[topologyKey, 2],
    "PerturbativeOrder" -> ObjectPart[topologyKey, 3],
    "EFTPower" -> ObjectPart[topologyKey, 4],
    "KernelTerms" -> sourceKernelTerms[topologyKey, contributions],
    "OpenIndices" -> openIndices
  |>|>;

(* Conjugate a compiled source operator: reverse each source term's ray
   slots, map its fields, orientations, indices and kernel through the
   model's BranchConjugation, and relabel the open indices as those of the
   adjoint operator. No AntiT formula is written in an Example. *)
conjugateCompiledSourceOperator[model_?(RecordQ["Model"]), operatorID_, compiled_Association] := Module[
  {map, mapData, orientations, open, openRules, contributions, result},
  map = ObjectPart[model, 2, "BranchConjugation"] /.
    (KeyValuePattern[{"MapID" -> id_, "Adjoint" -> data_Association}]?(RecordQ["BranchConjugationMap"])) :> <|"MapID" -> id, "Conjugation" -> data|>;
  mapData = ObjectPart[map, 2];
  orientations = Lookup[mapData, "Orientations", <||>];
  open = ConjugateAlgebraIR[compiled["OpenIndices"], map];
  If[FailureQ[open], Return[open]];
  openRules = Map[Function[index, index -> <|"IndexLabel" -> {{operatorID, "Adjoint"}, "OpenIndex", ObjectPart[index, 1, 3]}, "IndexSpace" -> ObjectPart[index, 2], "Variance" -> ObjectPart[index, 3], "Scope" -> <|"FreeScope" -> {"SourceOperator", {operatorID, "Adjoint"}}|>|>], open];
  contributions = Map[Function[contribution, Module[
    {data, rays, transformed},
    data = contribution;
    rays = Reverse[data["RaySlots"]];
    If[! AllTrue[rays, KeyExistsQ[orientations, ObjectPart[#, 3, "Orientation"]] &],
      Return[Failure["SourceConjugationOrientationRequired", <|"RaySlots" -> rays|>]]];
    transformed = ConjugateAlgebraIR[<|"Expression" -> {data["Kernel"], (Join[ObjectPart[#, 3], <|"Field" -> ObjectPart[#, 2]|>] & /@ rays)}, "Bindings" -> data["IndexBindings"]|>, map];
    If[FailureQ[transformed], Return[transformed]];
    transformed = transformed /. openRules;
    rays = MapThread[Function[{ray, mapped}, <|"SlotID" -> ObjectPart[ray, 1], "Field" -> mapped["Field"], "Slot" -> Join[KeyDrop[mapped, "Field"], <|"Orientation" -> orientations[ObjectPart[ray, 3, "Orientation"]]|>]|>],
      {rays, ObjectPart[transformed, 1, 2]}];
    Join[data, <|
      "Kernel" -> ObjectPart[transformed, 1, 1], "RaySlots" -> rays,
      "IndexBindings" -> ObjectPart[transformed, 2]|>]
  ]], compiled["Contributions"]];
  result = SelectFirst[contributions, FailureQ, None];
  If[FailureQ[result], result, Join[compiled, <|
    "Contributions" -> contributions, "OpenIndices" -> (open /. openRules)|>]]
];

materializeSourceOperatorInsertion[
  model_?(RecordQ["Model"]),
  (KeyValuePattern[{"InsertionID" -> insertionID_, "Insertion" -> insertionData_Association}]?(RecordQ["OperatorInsertion"])),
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
  required = {"Operator"};
  missing = Select[required, ! KeyExistsQ[insertionData, #] &];
  If[missing =!= {},
    Return[Failure[
      "IncompleteOperatorInsertion",
      <|"InsertionID" -> insertionID, "MissingKeys" -> missing|>
    ]]
  ];
  branch = insertionData["Branch"];
  operator = insertionData["Operator"];
  If[! MatchQ[operator, (KeyValuePattern[{"OperatorID" -> _, "Definition" -> _Association}]?(RecordQ["SourceOperator"]))],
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
    compiledOperator = conjugateCompiledSourceOperator[model, ObjectPart[operator, 1], compiledOperator];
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
  model : (KeyValuePattern[{"ModelID" -> modelID_, "Definition" -> _Association}]?(RecordQ["Model"])),
  (KeyValuePattern[{"ContractID" -> contractID_, "Definition" -> contractData_Association}]?(RecordQ["SourceContract"])),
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
  <|"CatalogID" -> {modelID, contractID, specificationID}, "Vertices" -> <|
      "TSourceVertices" -> tVertices,
      "AntiTSourceVertices" -> antiTVertices
    |>|>
];
