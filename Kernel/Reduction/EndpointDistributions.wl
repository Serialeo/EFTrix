(* Current scalar-endpoint task to ordered analytic/dimensional distributions. This adapter retains the explicit supported binding, limit and remainder obligations. *)

ClearAll[
  endpointMappedRadialTerms,
  endpointLimitParameterData,
  endpointInitialAssumptions,
  endpointDistributionData,
  BuildEndpointDistributionExpansion,
  ValidateEndpointDistributionExpansionIR,
  endpointDimensionalData,
  CompleteEndpointDistributionExpansion,
  ValidateOrderedEndpointDistributionIR
];

endpointMappedRadialTerms[
  ScalarEndpointParameterizationIR[_, data_Association]
] := Module[
  {radial, radialData, supports, supportRules, sourceVariable, forward, width,
   terms, mapped, reconstructed, targetExpression, equivalence},
  radial = data["SourceRadialReduction"];
  radialData = radial[[2]];
  supports = radialData["SupportFactors"];
  supportRules = Thread[
    supports -> ConstantArray[IRScalar[1], Length[supports]]
  ];
  sourceVariable = data["SourceVariable"];
  forward = data["ForwardScalar"];
  width = data["JacobianScalar"];
  terms = Lookup[radialData["TermData"], "Expression", {}];
  mapped = canonicalizeIR[
      IRProduct[{
        IRScalar[width],
        # /. supportRules /. sourceVariable -> forward
      }]
    ] & /@ terms;
  targetExpression = data["Integral"][[3]];
  reconstructed = canonicalizeIR[IRSum[mapped]];
  equivalence = AlgebraEquivalentQ[reconstructed, targetExpression];
  If[FailureQ[equivalence] || ! TrueQ[equivalence],
    Return[endpointDistributionFailure[
      "EndpointMappedRadialTermReconstructionMismatch",
      <|"Reconstructed" -> HoldForm[reconstructed],
        "TargetExpression" -> HoldForm[targetExpression],
        "Equivalence" -> equivalence|>
    ]]
  ];
  mapped
];

endpointLimitParameterData[limit_Association] := Module[
  {parameter, validation, expression},
  If[
    Sort[Keys[limit]] =!= Sort[{"Name", "Parameter", "Limit", "ExpansionOrder"}],
    Return[endpointDistributionFailure[
      "InvalidEndpointRegulatorLimitRecord",
      <|"Limit" -> limit|>
    ]]
  ];
  parameter = limit["Parameter"];
  validation = ValidateIRScalarParameter[parameter];
  If[FailureQ[validation], Return[validation]];
  expression = IRScalarParameterExpression[parameter];
  If[FailureQ[expression] || ! MatchQ[expression, IRScalar[_]],
    Return[endpointDistributionFailure[
      "ScalarEndpointRegulatorParameterRequired",
      <|"Parameter" -> parameter|>
    ]]
  ];
  <|"Record" -> limit, "Parameter" -> parameter,
    "Symbol" -> expression[[1]], "Limit" -> limit["Limit"],
    "ExpansionOrder" -> limit["ExpansionOrder"]|>
];

endpointInitialAssumptions[
  ScalarEndpointParameterizationIR[_, data_Association],
  analytic_Association,
  dimensional_Association
] := Module[{sourceAssumptions, variable, analyticSymbol, dimensionSymbol,
   dimensionLimit, radial, fourier, parameterization, sourceTask, binding,
   bindingData, scale, scaleDomain, scaleAssumptions},
  variable = data["Parameter"];
  sourceAssumptions = Lookup[
    data["SourceRadialReduction"][[2]],
    "Assumptions",
    {}
  ];
  sourceAssumptions = Select[
    sourceAssumptions /. data["SourceVariable"] -> data["ForwardScalar"],
    FreeQ[#, variable] &
  ];
  radial = data["SourceRadialReduction"];
  fourier = radial[[2]]["SourceFourierReduction"];
  parameterization = fourier[[2]]["SourceParameterization"];
  sourceTask = parameterization[[2]]["SourceTask"];
  binding = sourceTask[[2]]["Regulators"]["Binding"];
  If[
    ! MatchQ[binding, RapidityRegulatorBinding[_, _Association]],
    Return[endpointDistributionFailure[
      "EndpointRapidityBindingRequired",
      <|"Binding" -> binding|>
    ]]
  ];
  bindingData = binding[[2]];
  scale = Lookup[bindingData, "Scale", Missing["NotSpecified"]];
  scaleDomain = Lookup[bindingData, "ScaleDomain", Missing["NotSpecified"]];
  scaleAssumptions = Lookup[
    bindingData,
    "ScaleAssumptions",
    Missing["NotSpecified"]
  ];
  If[
    MissingQ[scale] || MissingQ[scaleDomain] ||
      ! ListQ[scaleAssumptions] ||
      Lookup[bindingData, "ScaleMassDimension", Missing["NotSpecified"]] =!= 1,
    Return[endpointDistributionFailure[
      "ExplicitRapidityScaleDomainRequired",
      <|"Binding" -> binding|>
    ]]
  ];
  analyticSymbol = analytic["Symbol"];
  dimensionSymbol = dimensional["Symbol"];
  dimensionLimit = dimensional["Limit"] /. IRScalar[value_] :> value;
  Join[
    sourceAssumptions,
    {Element[scale, scaleDomain]},
    scaleAssumptions,
    {
      Element[analyticSymbol, Reals], -1 < analyticSymbol < 0,
      Element[dimensionSymbol, Reals],
      dimensionLimit < dimensionSymbol < dimensionLimit + 2
    }
  ]
];

endpointDistributionData[
  source : ScalarEndpointParameterizationIR[sourceID_, data_Association]
] := Module[
  {validated, limits, analytic, dimensional, analyticSymbol, dimensionSymbol,
   analyticLimit, dimensionLimit, assumptions, limitAssumptions, terms,
   branches, classified, analyticBranches, dimensionalBranches,
   meromorphicBranches, analyticData, dimensionalData, meromorphicData,
   fullExpression, fullAtAnalyticLimit, sourceKernels, remainder0,
   reconstruction, remainderProof, analyticDistribution, remainingLimits,
   convergenceData, evidence, evidenceValidation, targetWitnesses,
   radial, fourier, parameterization, sourceTask, binding, bindingExponent,
   variable},
  validated = ValidateScalarEndpointParameterizationIR[source];
  If[FailureQ[validated], Return[validated]];
  limits = data["TargetWitnesses"]["RequestedLimits"];
  If[Length[limits] < 2,
    Return[endpointDistributionFailure[
      "OrderedAnalyticAndDimensionalRegulatorLimitsRequired",
      <|"RequestedLimits" -> limits|>
    ]]
  ];
  analytic = endpointLimitParameterData[limits[[1]]];
  If[FailureQ[analytic], Return[analytic]];
  dimensional = endpointLimitParameterData[limits[[2]]];
  If[FailureQ[dimensional], Return[dimensional]];
  analyticSymbol = analytic["Symbol"];
  dimensionSymbol = dimensional["Symbol"];
  analyticLimit = analytic["Limit"] /. IRScalar[value_] :> value;
  dimensionLimit = dimensional["Limit"] /. IRScalar[value_] :> value;
  radial = data["SourceRadialReduction"];
  fourier = radial[[2]]["SourceFourierReduction"];
  parameterization = fourier[[2]]["SourceParameterization"];
  sourceTask = parameterization[[2]]["SourceTask"];
  binding = sourceTask[[2]]["Regulators"]["Binding"];
  bindingExponent = If[
    MatchQ[binding, RapidityRegulatorBinding[_, _Association]],
    Lookup[binding[[2]], "Exponent", Missing["NotSpecified"]],
    Missing["NotSpecified"]
  ];
  If[
    Lookup[analytic["Record"], "Name", Missing["NotSpecified"]] =!= "Analytic" ||
      Lookup[dimensional["Record"], "Name", Missing["NotSpecified"]] =!= "Dimensional" ||
      ! SameQ[analyticSymbol, bindingExponent] ||
      analyticLimit =!= 0 || analytic["ExpansionOrder"] =!= 0 ||
      dimensionLimit =!= 4 || dimensional["ExpansionOrder"] =!= 0,
    Return[endpointDistributionFailure[
      "ZeroOrderAnalyticThenFourDimensionalLimitRequired",
      <|"AnalyticLimit" -> analytic["Record"],
        "DimensionalLimit" -> dimensional["Record"],
        "BindingExponent" -> bindingExponent|>
    ]]
  ];
  If[SameQ[analyticSymbol, dimensionSymbol],
    Return[endpointDistributionFailure[
      "DistinctOrderedRegulatorParametersRequired"
    ]]
  ];
  assumptions = endpointInitialAssumptions[source, analytic, dimensional];
  If[FailureQ[assumptions], Return[assumptions]];
  limitAssumptions = And @@ Select[assumptions, FreeQ[#, analyticSymbol] &];
  variable = data["Parameter"];
  terms = endpointMappedRadialTerms[source];
  If[FailureQ[terms], Return[terms]];
  terms = endpointNormalizeEikonalMonomials[
      #, variable, And @@ assumptions
    ] & /@ terms;
  terms = ReduceAlgebraIR /@ terms;
  If[AnyTrue[terms, FailureQ], Return[SelectFirst[terms, FailureQ]]];
  branches = MapIndexed[
    Function[{term, index},
      Module[{local = endpointRadialBranches[term, variable, assumptions]},
        If[
          FailureQ[local],
          local,
          Join[#, <|"SourceTermIndex" -> First[index]|>] & /@ local
        ]
      ]
    ],
    terms
  ];
  If[AnyTrue[branches, FailureQ], Return[SelectFirst[branches, FailureQ]]];
  classified = endpointClassifyBranch[
      #, analyticSymbol, dimensionSymbol, dimensionLimit, And @@ assumptions
    ] & /@ Flatten[branches, 1];
  If[AnyTrue[classified, FailureQ], Return[SelectFirst[classified, FailureQ]]];
  analyticBranches = Select[
    classified, #["Class"] === "AnalyticEndpointSingular" &
  ];
  dimensionalBranches = Select[
    classified, #["Class"] === "DimensionalEndpointSingular" &
  ];
  meromorphicBranches = Select[
    classified, #["Class"] === "ExternalParameterMeromorphicEndpoint" &
  ];
  analyticData = endpointLocalAnalyticExpansionData[
      #, variable, analyticSymbol, analytic["ExpansionOrder"]
    ] & /@ analyticBranches;
  If[AnyTrue[analyticData, FailureQ], Return[SelectFirst[analyticData, FailureQ]]];
  dimensionalData = endpointLocalDeferredDimensionalData[
      #, variable, analyticSymbol, analytic["ExpansionOrder"]
    ] & /@ dimensionalBranches;
  If[AnyTrue[dimensionalData, FailureQ],
    Return[SelectFirst[dimensionalData, FailureQ]]
  ];
  meromorphicData = endpointLocalMeromorphicData[
      #, variable, analyticSymbol, analytic["ExpansionOrder"]
    ] & /@ meromorphicBranches;
  If[AnyTrue[meromorphicData, FailureQ],
    Return[SelectFirst[meromorphicData, FailureQ]]
  ];
  fullExpression = ReduceAlgebraIR[canonicalizeIR[IRSum[terms]]];
  If[FailureQ[fullExpression], Return[fullExpression]];
  fullAtAnalyticLimit = endpointMathematicalReplace[
    fullExpression, {analyticSymbol -> analyticLimit}
  ];
  If[FailureQ[fullAtAnalyticLimit], Return[fullAtAnalyticLimit]];
  sourceKernels = Join[
    Lookup[analyticData, "SourceKernelAtAnalyticLimit", {}],
    Lookup[dimensionalData, "SourceKernelAtAnalyticLimit", {}],
    Lookup[meromorphicData, "SourceKernelAtAnalyticLimit", {}]
  ];
  remainder0 = ReduceAlgebraIR@canonicalizeIR[IRSum[Join[
    {fullAtAnalyticLimit},
    canonicalizeIR[IRProduct[{IRScalar[-1], #}]] & /@ sourceKernels
  ]]];
  If[FailureQ[remainder0], Return[remainder0]];
  reconstruction = endpointExactEquivalentQ[
    fullAtAnalyticLimit,
    canonicalizeIR[IRSum[Join[{remainder0}, sourceKernels]]],
    limitAssumptions
  ];
  If[! TrueQ[reconstruction],
    Return[endpointDistributionFailure[
      "EndpointLocalSubtractionReconstructionFailed",
      <|"SourceAtAnalyticLimit" -> HoldForm[fullAtAnalyticLimit],
        "Remainder" -> HoldForm[remainder0],
        "SourceKernels" -> HoldForm[sourceKernels],
        "Equivalence" -> reconstruction|>
    ]]
  ];
  remainderProof = endpointSubtractedRemainderIntegrabilityData[
    terms,
    classified,
    variable,
    {analyticSymbol -> analyticLimit},
    limitAssumptions
  ];
  If[FailureQ[remainderProof], Return[remainderProof]];
  analyticDistribution = canonicalizeIR[IRSum[Join[
    {remainder0},
    Lookup[analyticData, "Distribution", {}],
    Lookup[dimensionalData, "SourceKernelAtAnalyticLimit", {}],
    Lookup[meromorphicData, "Distribution", {}]
  ]]];
  remainingLimits = Rest[limits];
  convergenceData = endpointCommonConvergenceDomainData[
    Join[analyticData, dimensionalData, meromorphicData],
    {analyticSymbol, dimensionSymbol},
    And @@ Select[assumptions,
      FreeQ[#, Alternatives[analyticSymbol, dimensionSymbol]] &]
  ];
  targetWitnesses = Join[
    data["TargetWitnesses"],
    <|
      "RequestedLimits" -> remainingLimits,
      "EndpointDistributionApplication" ->
        "EndpointLocalAnalyticExpansionAtFixedDimension",
      "AnalyticRegulatorLaurentRemainder" -> <|
        "Parameter" -> analytic["Parameter"],
        "Order" -> analytic["ExpansionOrder"] + 1
      |>,
      "ExternalParameterEndpointContinuation" -> If[
        TrueQ@Lookup[
          remainderProof,
          "MeromorphicContinuationRequired",
          False
        ],
        <|"Status" -> "DeferredUntilRequestedRegulatorsExpanded",
          "EndpointData" -> Lookup[
            remainderProof,
            "MeromorphicEndpointData",
            {}
          ]|>,
        <|"Status" -> "NotRequired"|>
      ]
    |>
  ];
  evidence = TransformEvidenceIR[
    {sourceID, "EndpointDistributionExpansion"},
    <|
      "Kind" -> "EndpointDistributionExpansion",
      "Status" -> "Qualified",
      "SourceRepresentation" -> source,
      "TargetRepresentation" -> analyticDistribution,
      "Substitution" -> <|
        "AnalyticParameter" -> analytic["Parameter"],
        "AnalyticLimit" -> analytic["Limit"],
        "AnalyticExpansionOrder" -> analytic["ExpansionOrder"],
        "EndpointLocalBranches" -> classified,
        "AnalyticLocalSubtractions" -> analyticData,
        "DeferredDimensionalLocalSubtractions" -> dimensionalData,
        "ExternalMeromorphicLocalSubtractions" -> meromorphicData,
        "SourceAtAnalyticLimit" -> fullAtAnalyticLimit,
        "RegularRemainderAtAnalyticLimit" -> remainder0,
        "RemainderIntegrability" -> remainderProof,
        "ExactReconstruction" -> True
      |>,
      "Jacobian" -> IRScalar[1],
      "Domain" -> <|
        "Status" -> "Preserved",
        "Source" -> <|"Variable" -> variable, "Domain" -> "OpenUnitInterval"|>,
        "Target" -> <|"Variable" -> variable,
          "Domain" -> "DistributionOnClosedSupportOfOpenUnitInterval"|>
      |>,
      "Orientation" -> <|"Status" -> "NotApplicable", "Factor" -> IRScalar[1]|>,
      "BranchConditions" -> {
        <|"ReferenceAsymptoticDomain" -> assumptions|>,
        <|"EndpointConvergenceDomains" -> convergenceData|>,
        <|"BesselKEndpointBranches" ->
          "The small-argument endpoint is detected from exact endpoint powers; the opposite endpoint must be a proven large-argument exponentially suppressed endpoint. Either x=0 or x=1 can be the small endpoint."|>,
        <|"LimitOrder" -> {analytic["Record"], dimensional["Record"]},
          "DimensionalBranchesDeferred" -> True|>
      },
      "BoundaryTerms" -> <|
        "Status" -> "AccountedFor",
        "Reason" -> If[
          TrueQ@Lookup[
            remainderProof,
            "MeromorphicContinuationRequired",
            False
          ],
          "Each regulator singular endpoint is represented by its own local subtraction in y=x or y=1-x. After the exact local source kernels are removed, any residual nonintegrability is allowed only for explicitly identified external-parameter meromorphic families; their exact endpoint continuation is deferred until the requested regulators have been expanded, without imposing an undeclared external-parameter convergence bound.",
          "Each nonintegrable endpoint is represented by its own local subtraction in y=x or y=1-x. The exact sum of local source kernels is removed before the remainder is proven integrable at both endpoints; a common ordinary convergence strip is not required when the endpoint records require separate meromorphic continuation."
        ]
      |>,
      "Provenance" -> <|
        "SourceScalarEndpointID" -> sourceID,
        "Construction" -> "EndpointLocalOrderedAnalyticSubtraction"
      |>,
      "Diagnostics" -> {}
    |>
  ];
  evidenceValidation = ValidateTransformEvidenceIR[evidence];
  If[FailureQ[evidenceValidation], Return[evidenceValidation]];
  <|
    "SourceScalarEndpoint" -> source,
    "Stage" -> "AnalyticExpanded",
    "Distribution" -> analyticDistribution,
    "Variable" -> variable,
    "AnalyticLimit" -> analytic["Record"],
    "DimensionalLimit" -> dimensional["Record"],
    "RemainingLimits" -> remainingLimits,
    "InitialAssumptions" -> assumptions,
    "EndpointSourceTerms" -> terms,
    "EndpointLocalBranches" -> classified,
    "AnalyticLocalSubtractions" -> analyticData,
    "DeferredDimensionalLocalSubtractions" -> dimensionalData,
    "ExternalMeromorphicLocalSubtractions" -> meromorphicData,
    "SourceAtAnalyticLimit" -> fullAtAnalyticLimit,
    "RegularRemainderAtAnalyticLimit" -> remainder0,
    "RemainderIntegrability" -> remainderProof,
    "ConvergenceDomains" -> convergenceData,
    "TargetWitnesses" -> targetWitnesses,
    "TransformEvidence" -> evidence,
    "ContributionIdentity" -> data["ContributionIdentity"],
    "CalculationTarget" -> data["CalculationTarget"],
    "ExpansionTargets" -> data["ExpansionTargets"]
  |>
];

BuildEndpointDistributionExpansion[
  source_ScalarEndpointParameterizationIR
] := Module[{data},
  data = endpointDistributionData[source];
  If[
    FailureQ[data],
    data,
    EndpointDistributionExpansionIR[
      {source[[1]], "EndpointDistributionExpansion"},
      data
    ]
  ]
];

BuildEndpointDistributionExpansion[source_] := endpointDistributionFailure[
  "InvalidEndpointDistributionExpansionInput",
  <|"Source" -> HoldForm[source]|>
];

ValidateEndpointDistributionExpansionIR[
  object : EndpointDistributionExpansionIR[_, data_Association]
] := Module[{rebuilt},
  If[! KeyExistsQ[data, "SourceScalarEndpoint"],
    Return[endpointDistributionFailure[
      "IncompleteEndpointDistributionExpansionIR"
    ]]
  ];
  rebuilt = BuildEndpointDistributionExpansion[data["SourceScalarEndpoint"]];
  If[FailureQ[rebuilt], Return[rebuilt]];
  If[
    SameQ[object, rebuilt],
    object,
    endpointDistributionFailure[
      "EndpointDistributionExpansionReconstructionMismatch"
    ]
  ]
];

ValidateEndpointDistributionExpansionIR[_] := endpointDistributionFailure[
  "InvalidEndpointDistributionExpansionIR"
];

endpointDimensionalData[
  source : EndpointDistributionExpansionIR[sourceID_, data_Association]
] := Module[
  {validated, remainingLimits, dimensional, dimensionSymbol, dimensionLimit,
   dimensionalOrder, analyticRecord, analyticSymbol, variable,
   analyticData, dimensionalData, meromorphicData, dimensionalExpanded,
   coefficientBudget, analyticExpanded, meromorphicExpanded,
   remainderBudget, remainderTruncation, remainderIntegrabilityProof,
   continuationData, continuationEndpoints, remainderDistribution,
   finalAssumptions, orderedDistribution, convergenceData,
   targetWitnesses, evidence, evidenceValidation, shift},
  validated = ValidateEndpointDistributionExpansionIR[source];
  If[FailureQ[validated], Return[validated]];
  If[data["Stage"] =!= "AnalyticExpanded",
    Return[endpointDistributionFailure[
      "AnalyticEndpointExpansionStageRequired",
      <|"Stage" -> data["Stage"]|>
    ]]
  ];
  remainingLimits = data["RemainingLimits"];
  If[Length[remainingLimits] =!= 1,
    Return[endpointDistributionFailure[
      "SingleRemainingDimensionalLimitRequired",
      <|"RemainingLimits" -> remainingLimits|>
    ]]
  ];
  dimensional = endpointLimitParameterData[First[remainingLimits]];
  If[FailureQ[dimensional], Return[dimensional]];
  dimensionSymbol = dimensional["Symbol"];
  dimensionLimit = dimensional["Limit"] /. IRScalar[value_] :> value;
  dimensionalOrder = dimensional["ExpansionOrder"];
  If[dimensionLimit =!= 4 || dimensionalOrder =!= 0,
    Return[endpointDistributionFailure[
      "FourDimensionalZeroOrderEndpointLimitRequired",
      <|"DimensionalLimit" -> dimensional["Record"]|>
    ]]
  ];
  analyticRecord = data["AnalyticLimit"];
  analyticSymbol = IRScalarParameterExpression[analyticRecord["Parameter"]];
  If[FailureQ[analyticSymbol] || ! MatchQ[analyticSymbol, IRScalar[_]],
    Return[endpointDistributionFailure[
      "AnalyticRegulatorSymbolRequiredForOrderedEndpointExpansion"
    ]]
  ];
  analyticSymbol = analyticSymbol[[1]];
  variable = data["Variable"];
  analyticData = Lookup[data, "AnalyticLocalSubtractions", Missing["NotAvailable"]];
  dimensionalData = Lookup[
    data, "DeferredDimensionalLocalSubtractions", Missing["NotAvailable"]
  ];
  meromorphicData = Lookup[
    data, "ExternalMeromorphicLocalSubtractions", Missing["NotAvailable"]
  ];
  If[AnyTrue[{analyticData, dimensionalData, meromorphicData}, ! ListQ[#] &],
    Return[endpointDistributionFailure[
      "EndpointLocalSubtractionRecordsRequired"
    ]]
  ];
  dimensionalExpanded = endpointLocalDimensionalExpansionData[
      #, variable, dimensionSymbol, dimensionLimit, dimensionalOrder
    ] & /@ dimensionalData;
  If[AnyTrue[dimensionalExpanded, FailureQ],
    Return[SelectFirst[dimensionalExpanded, FailureQ]]
  ];
  coefficientBudget = endpointRegulatorOrderBudget[dimensionalOrder, 0, -1];
  If[FailureQ[coefficientBudget], Return[coefficientBudget]];
  analyticExpanded = endpointLaurentTruncationData[
      #["Distribution"], dimensionSymbol, dimensionLimit, coefficientBudget
    ] & /@ analyticData;
  If[AnyTrue[analyticExpanded, FailureQ],
    Return[SelectFirst[analyticExpanded, FailureQ]]
  ];
  meromorphicExpanded = endpointLaurentTruncationData[
      #["Distribution"], dimensionSymbol, dimensionLimit, coefficientBudget
    ] & /@ meromorphicData;
  If[AnyTrue[meromorphicExpanded, FailureQ],
    Return[SelectFirst[meromorphicExpanded, FailureQ]]
  ];
  remainderBudget = endpointRegulatorOrderBudget[dimensionalOrder, 0, -1];
  If[FailureQ[remainderBudget], Return[remainderBudget]];
  remainderTruncation = endpointLaurentTruncationData[
    data["RegularRemainderAtAnalyticLimit"],
    dimensionSymbol,
    dimensionLimit,
    remainderBudget
  ];
  If[FailureQ[remainderTruncation], Return[remainderTruncation]];
  finalAssumptions = And @@ Select[
    data["InitialAssumptions"],
    FreeQ[#, Alternatives[analyticSymbol, dimensionSymbol]] &
  ];
  remainderIntegrabilityProof = endpointLaurentRemainderIntegrabilityData[
    Lookup[data, "EndpointSourceTerms", {}],
    data["EndpointLocalBranches"],
    variable,
    dimensionSymbol,
    dimensionLimit,
    remainderBudget,
    {analyticSymbol -> 0},
    finalAssumptions
  ];
  If[FailureQ[remainderIntegrabilityProof],
    Return[remainderIntegrabilityProof]
  ];
  continuationData = Lookup[
    remainderIntegrabilityProof,
    "MeromorphicEndpointData",
    {}
  ];
  continuationEndpoints = DeleteDuplicates@Lookup[
    continuationData,
    "Endpoint",
    Missing["NotSpecified"]
  ];
  If[MemberQ[continuationEndpoints, _Missing],
    Return[endpointDistributionFailure[
      "IncompleteEndpointMeromorphicContinuationData",
      <|"ContinuationData" -> continuationData|>
    ]]
  ];
  remainderDistribution = If[
    continuationData === {},
    remainderTruncation["Expression"],
    IREndpointMeromorphicContinuation[
      variable,
      continuationEndpoints,
      remainderTruncation["Expression"],
      continuationData
    ]
  ];
  orderedDistribution = canonicalizeIR[IRSum[Join[
    {remainderDistribution},
    Lookup[analyticExpanded, "Expression", {}],
    Lookup[dimensionalExpanded, "Distribution", {}],
    Lookup[meromorphicExpanded, "Expression", {}]
  ]]];
  convergenceData = endpointCommonConvergenceDomainData[
    dimensionalExpanded,
    {dimensionSymbol},
    finalAssumptions
  ];
  shift = IRScalar[dimensionSymbol - dimensionLimit];
  targetWitnesses = Join[
    data["TargetWitnesses"],
    <|
      "RequestedLimits" -> {},
      "EndpointDistributionApplication" ->
        "EndpointLocalAnalyticThenDimensionalExpansion",
      "DimensionalRegulatorLaurentRemainder" -> <|
        "Parameter" -> dimensional["Parameter"],
        "Order" -> dimensionalOrder + 1
      |>,
      "ExternalParameterEndpointContinuation" -> If[
        continuationData === {},
        <|"Status" -> "NotRequired"|>,
        <|"Status" -> "RepresentedExactly",
          "Endpoints" -> continuationEndpoints,
          "EndpointData" -> continuationData|>
      ]
    |>
  ];
  evidence = TransformEvidenceIR[
    {sourceID, "DimensionalEndpointDistributionExpansion"},
    <|
      "Kind" -> "DimensionalEndpointDistributionExpansion",
      "Status" -> "Qualified",
      "SourceRepresentation" -> source,
      "TargetRepresentation" -> orderedDistribution,
      "Substitution" -> <|
        "DimensionalParameter" -> dimensional["Parameter"],
        "DimensionalLimit" -> dimensional["Limit"],
        "DimensionalExpansionOrder" -> dimensionalOrder,
        "AnalyticLocalDistributionLaurentData" -> analyticExpanded,
        "DimensionalLocalDistributionData" -> dimensionalExpanded,
        "ExternalMeromorphicDistributionLaurentData" -> meromorphicExpanded,
        "RegularRemainderLaurentData" -> remainderTruncation,
        "RegularRemainderLaurentIntegrability" -> remainderIntegrabilityProof,
        "RegularRemainderDistribution" -> remainderDistribution,
        "ExternalParameterEndpointContinuationData" -> continuationData
      |>,
      "Jacobian" -> IRScalar[1],
      "Domain" -> <|
        "Status" -> "Preserved",
        "Source" -> <|"Variable" -> variable,
          "Domain" -> "DistributionOnClosedSupportOfOpenUnitInterval"|>,
        "Target" -> <|"Variable" -> variable,
          "Domain" -> "DistributionOnClosedSupportOfOpenUnitInterval"|>
      |>,
      "Orientation" -> <|"Status" -> "NotApplicable",
        "Factor" -> IRScalar[1]|>,
      "BranchConditions" -> {
        <|"LimitOrder" -> {data["AnalyticLimit"], dimensional["Record"]}|>,
        <|"EndpointConvergenceDomains" -> convergenceData|>,
        <|"CoefficientOrderBudget" -> coefficientBudget|>,
        <|"DimensionalDistributionIdentity" ->
          "For local y=x or y=1-x and affine exponent -1+s delta, y^(-1+s delta)=delta_endpoint/(s delta)+[1/y]_+ + s delta [log(y)/y]_+ + O(delta^2). The coefficient window is derived from the kernel minimum Laurent order."|>
      },
      "BoundaryTerms" -> <|
        "Status" -> "AccountedFor",
        "Reason" -> If[
          continuationData === {},
          "Both physical endpoints are represented independently by local delta/plus/log-plus distributions. Deferred dimensional kernels are replaced endpoint by endpoint, while the regular remainder has a regulator-order proof of ordinary endpoint integrability. No residue cancellation between unrelated endpoints is assumed.",
          "Both physical endpoints are represented independently by local delta/plus/log-plus distributions. After the requested regulator Laurent expansions, the complete residual kernel is retained inside IREndpointMeromorphicContinuation at exactly those endpoints whose external-parameter powers lack ordinary convergence on the declared domain. The continuation starts from recorded local convergence conditions and does not impose a hidden bound on the external parameter; no residue cancellation between unrelated endpoints is assumed."
        ]
      |>,
      "Provenance" -> <|
        "SourceAnalyticEndpointExpansionID" -> sourceID,
        "Construction" -> "EndpointLocalOrderedDimensionalSubtraction"
      |>,
      "Diagnostics" -> {}
    |>
  ];
  evidenceValidation = ValidateTransformEvidenceIR[evidence];
  If[FailureQ[evidenceValidation], Return[evidenceValidation]];
  <|
    "SourceAnalyticEndpointExpansion" -> source,
    "Stage" -> "OrderedRegulatorsExpanded",
    "Distribution" -> orderedDistribution,
    "Variable" -> variable,
    "AnalyticLimit" -> data["AnalyticLimit"],
    "DimensionalLimit" -> dimensional["Record"],
    "RemainingLimits" -> {},
    "DimensionalShift" -> shift,
    "AnalyticLocalDistributionLaurentData" -> analyticExpanded,
    "DimensionalLocalDistributionData" -> dimensionalExpanded,
    "ExternalMeromorphicDistributionLaurentData" -> meromorphicExpanded,
    "RegularRemainderLaurentData" -> remainderTruncation,
    "RegularRemainderLaurentIntegrability" -> remainderIntegrabilityProof,
    "RegularRemainderDistribution" -> remainderDistribution,
    "ExternalParameterEndpointContinuationData" -> continuationData,
    "ConvergenceDomains" -> convergenceData,
    "TargetWitnesses" -> targetWitnesses,
    "TransformEvidence" -> evidence,
    "ContributionIdentity" -> data["ContributionIdentity"],
    "CalculationTarget" -> data["CalculationTarget"],
    "ExpansionTargets" -> data["ExpansionTargets"]
  |>
];

CompleteEndpointDistributionExpansion[
  source_EndpointDistributionExpansionIR
] := Module[{data},
  data = endpointDimensionalData[source];
  If[
    FailureQ[data],
    data,
    OrderedEndpointDistributionIR[
      {source[[1]], "DimensionalEndpointDistributionExpansion"},
      data
    ]
  ]
];

CompleteEndpointDistributionExpansion[source_] := endpointDistributionFailure[
  "InvalidDimensionalEndpointDistributionExpansionInput",
  <|"Source" -> HoldForm[source]|>
];

ValidateOrderedEndpointDistributionIR[
  object : OrderedEndpointDistributionIR[_, data_Association]
] := Module[{rebuilt},
  If[! KeyExistsQ[data, "SourceAnalyticEndpointExpansion"],
    Return[endpointDistributionFailure[
      "IncompleteOrderedEndpointDistributionIR"
    ]]
  ];
  rebuilt = CompleteEndpointDistributionExpansion[
    data["SourceAnalyticEndpointExpansion"]
  ];
  If[FailureQ[rebuilt], Return[rebuilt]];
  If[
    SameQ[object, rebuilt],
    object,
    endpointDistributionFailure[
      "OrderedEndpointDistributionReconstructionMismatch"
    ]
  ]
];

ValidateOrderedEndpointDistributionIR[_] := endpointDistributionFailure[
  "InvalidOrderedEndpointDistributionIR"
];
