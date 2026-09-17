(* Endpoint-local subtraction and ordered regulator bookkeeping.  The mathematics
   is expressed in a local coordinate y=x or y=1-x and is independent of the
   physical process that produced the scalar endpoint integral.  Current public
   adapters still request zero-order analytic then dimensional expansion; the
   order budget below derives the coefficient window from the Laurent order of
   the distribution kernel instead of hard-coding individual coefficient calls. *)

ClearAll[
  endpointExactEquivalentQ,
  endpointLocalCoordinate,
  endpointLocalPowerKernel,
  endpointLocalPlusDistribution,
  endpointRegulatorOrderBudget,
  endpointLaurentTruncationData,
  endpointLocalAnalyticExpansionData,
  endpointLocalDeferredDimensionalData,
  endpointLocalMeromorphicData,
  endpointLocalDimensionalExpansionData,
  endpointRemainderIntegrabilityData,
  endpointSubtractedRemainderIntegrabilityData,
  endpointLaurentRemainderIntegrabilityData,
  endpointCommonConvergenceDomainData
];

endpointExactEquivalentQ[left_, right_, assumptions_ : True] := Module[
  {leftNormalized, rightNormalized, equivalence},
  leftNormalized = endpointExactScalarNormalize[left];
  rightNormalized = endpointExactScalarNormalize[right];
  If[SameQ[leftNormalized, rightNormalized], Return[True]];
  equivalence = AlgebraEquivalentQ[
    leftNormalized, rightNormalized, assumptions
  ];
  TrueQ[equivalence]
];

endpointLocalCoordinate[variable_Symbol, 0] := variable;
endpointLocalCoordinate[variable_Symbol, 1] := IRScalar[1 - variable];
endpointLocalCoordinate[variable_, endpoint_] := endpointDistributionFailure[
  "InvalidEndpointLocalCoordinate",
  <|"Variable" -> HoldForm[variable], "Endpoint" -> endpoint|>
];

endpointLocalPowerKernel[
  variable_Symbol, endpoint_Integer, power_
] := Module[{coordinate = endpointLocalCoordinate[variable, endpoint]},
  If[FailureQ[coordinate], coordinate,
    canonicalizeIR[IRPower[coordinate, IRScalar[power]]]]
];

endpointLocalPlusDistribution[
  variable_Symbol, endpoint_Integer, logPower_Integer?NonNegative
] := Module[{coordinate, kernel},
  coordinate = endpointLocalCoordinate[variable, endpoint];
  If[FailureQ[coordinate], Return[coordinate]];
  kernel = canonicalizeIR[IRProduct[DeleteCases[{
    IRPower[coordinate, IRScalar[-1]],
    If[logPower === 0,
      IRScalar[1],
      IRPower[IRLog[coordinate], IRScalar[logPower]]]
  }, IRScalar[1]]]];
  IRPlusDistribution[variable, {0, 1}, kernel]
];

(* If a distribution kernel starts at regulator order k_min and the requested
   output is through order n, its coefficient is required through n-k_min.
   CoefficientMinimumOrder is the current mathematical scope, not an inferred
   answer: analytic-regulator endpoint coefficients are regular, while the
   dimensional stage currently accepts at most simple coefficient poles. *)
endpointRegulatorOrderBudget[
  requestedOrder_Integer?NonNegative,
  kernelMinimumOrder_Integer,
  coefficientMinimumOrder_Integer
] := Module[{through},
  through = requestedOrder - kernelMinimumOrder;
  If[through < coefficientMinimumOrder,
    Return[endpointDistributionFailure[
      "InconsistentEndpointRegulatorOrderBudget",
      <|"RequestedOrder" -> requestedOrder,
        "KernelMinimumOrder" -> kernelMinimumOrder,
        "CoefficientMinimumOrder" -> coefficientMinimumOrder|>
    ]]
  ];
  <|"RequestedOrder" -> requestedOrder,
    "KernelMinimumOrder" -> kernelMinimumOrder,
    "CoefficientMinimumOrder" -> coefficientMinimumOrder,
    "CoefficientThroughOrder" -> through|>
];

endpointLaurentTruncationData[
  expression_, parameter_Symbol, center_, budget_Association
] := Module[
  {minimum, through, guard, orders, coefficients, shift, terms, truncated},
  If[! ContainsAll[Keys[budget],
      {"CoefficientMinimumOrder", "CoefficientThroughOrder"}],
    Return[endpointDistributionFailure[
      "InvalidEndpointRegulatorOrderBudgetData",
      <|"Budget" -> budget|>
    ]]
  ];
  minimum = budget["CoefficientMinimumOrder"];
  through = budget["CoefficientThroughOrder"];
  guard = endpointLaurentOrderGuard[
    expression, parameter, center, minimum, through
  ];
  If[FailureQ[guard], Return[guard]];
  orders = Range[minimum, through];
  coefficients = endpointSeriesCoefficientIR[
      expression, parameter, center, #
    ] & /@ orders;
  If[AnyTrue[coefficients, FailureQ],
    Return[SelectFirst[coefficients, FailureQ]]
  ];
  shift = IRScalar[parameter - center];
  terms = MapThread[
    Function[{order, coefficient},
      Which[
        SameQ[coefficient, IRScalar[0]], IRScalar[0],
        order === 0, coefficient,
        True, canonicalizeIR[IRProduct[{
          coefficient,
          IRPower[shift, IRScalar[order]]
        }]]
      ]
    ],
    {orders, coefficients}
  ];
  truncated = canonicalizeIR[IRSum[terms]];
  <|"Expression" -> truncated,
    "Orders" -> MapThread[<|"Order" -> #1, "Coefficient" -> #2|> &,
      {orders, coefficients}],
    "Budget" -> budget|>
];

endpointLocalAnalyticExpansionData[
  branch_Association,
  variable_Symbol,
  analyticSymbol_Symbol,
  requestedOrder_Integer?NonNegative
] := Module[
  {endpoint, slope, coefficient, budget, coefficientData, c0, c1,
   shift, delta, plus, inverseSlope, sourceKernel, distribution},
  endpoint = Lookup[branch, "Endpoint", Missing["NotSpecified"]];
  slope = Lookup[branch, "AnalyticSlope", Missing["NotSpecified"]];
  coefficient = Lookup[branch, "Coefficient", Missing["NotSpecified"]];
  If[! MemberQ[{0, 1}, endpoint] || MissingQ[slope] || MissingQ[coefficient],
    Return[endpointDistributionFailure[
      "IncompleteAnalyticEndpointLocalBranch",
      <|"Branch" -> branch|>
    ]]
  ];
  budget = endpointRegulatorOrderBudget[requestedOrder, -1, 0];
  If[FailureQ[budget], Return[budget]];
  coefficientData = endpointLaurentTruncationData[
    coefficient, analyticSymbol, 0, budget
  ];
  If[FailureQ[coefficientData], Return[coefficientData]];
  c0 = Lookup[
    SelectFirst[coefficientData["Orders"], #Order === 0 &, <||>],
    "Coefficient", Missing["NotAvailable"]
  ];
  c1 = Lookup[
    SelectFirst[coefficientData["Orders"], #Order === 1 &, <||>],
    "Coefficient", Missing["NotAvailable"]
  ];
  If[MissingQ[c0] || MissingQ[c1],
    Return[endpointDistributionFailure[
      "AnalyticEndpointCoefficientBudgetIncomplete",
      <|"Budget" -> budget|>
    ]]
  ];
  shift = IRScalar[analyticSymbol];
  delta = IREndpointDelta[variable, endpoint];
  plus = endpointLocalPlusDistribution[variable, endpoint, 0];
  inverseSlope = IRScalar[1/slope];
  sourceKernel = canonicalizeIR[IRProduct[{
    c0,
    endpointLocalPowerKernel[variable, endpoint, -1]
  }]];
  distribution = canonicalizeIR[IRSum[{
    canonicalizeIR[IRProduct[{
      c0, inverseSlope,
      IRPower[shift, IRScalar[-1]],
      delta
    }]],
    canonicalizeIR[IRProduct[{c1, inverseSlope, delta}]],
    canonicalizeIR[IRProduct[{c0, plus}]]
  }]];
  <|"Class" -> "AnalyticEndpointSingular",
    "Endpoint" -> endpoint,
    "Slope" -> slope,
    "SourceBranch" -> branch,
    "SourceKernelAtAnalyticLimit" -> sourceKernel,
    "Distribution" -> distribution,
    "CoefficientData" -> coefficientData,
    "OrderBudget" -> budget,
    "InitialConvergenceCondition" -> Re[slope analyticSymbol] > 0|>
];

endpointLocalDeferredDimensionalData[
  branch_Association,
  variable_Symbol,
  analyticSymbol_Symbol,
  requestedOrder_Integer?NonNegative
] := Module[
  {endpoint, power, coefficient, budget, coefficientData, coefficient0,
   sourcePower, sourceKernel},
  endpoint = Lookup[branch, "Endpoint", Missing["NotSpecified"]];
  power = Lookup[branch, "Power", Missing["NotSpecified"]];
  coefficient = Lookup[branch, "Coefficient", Missing["NotSpecified"]];
  If[! MemberQ[{0, 1}, endpoint] || MissingQ[power] || MissingQ[coefficient],
    Return[endpointDistributionFailure[
      "IncompleteDimensionalEndpointLocalBranch",
      <|"Branch" -> branch|>
    ]]
  ];
  budget = endpointRegulatorOrderBudget[requestedOrder, 0, 0];
  If[FailureQ[budget], Return[budget]];
  coefficientData = endpointLaurentTruncationData[
    coefficient, analyticSymbol, 0, budget
  ];
  If[FailureQ[coefficientData], Return[coefficientData]];
  coefficient0 = Lookup[
    SelectFirst[coefficientData["Orders"], #Order === 0 &, <||>],
    "Coefficient", Missing["NotAvailable"]
  ];
  If[MissingQ[coefficient0],
    Return[endpointDistributionFailure[
      "DimensionalEndpointCoefficientBudgetIncomplete",
      <|"Budget" -> budget|>
    ]]
  ];
  sourcePower = Quiet@Check[FullSimplify[power /. analyticSymbol -> 0],
    power /. analyticSymbol -> 0];
  sourceKernel = canonicalizeIR[IRProduct[{
    coefficient0,
    endpointLocalPowerKernel[variable, endpoint, sourcePower]
  }]];
  <|"Class" -> "DimensionalEndpointSingular",
    "Endpoint" -> endpoint,
    "SourceBranch" -> branch,
    "PowerAtAnalyticLimit" -> sourcePower,
    "DimensionalSlope" -> branch["DimensionalSlope"],
    "Coefficient0" -> coefficient0,
    "SourceKernelAtAnalyticLimit" -> sourceKernel,
    "CoefficientData" -> coefficientData,
    "OrderBudget" -> budget|>
];

endpointLocalMeromorphicData[
  branch_Association,
  variable_Symbol,
  analyticSymbol_Symbol,
  requestedOrder_Integer?NonNegative
] := Module[
  {endpoint, power, coefficient, budget, coefficientData, coefficient0,
   sourceKernel, delta, plus, distribution},
  endpoint = Lookup[branch, "Endpoint", Missing["NotSpecified"]];
  power = Lookup[branch, "LimitPower", Lookup[branch, "Power", Missing["NotSpecified"]]];
  coefficient = Lookup[branch, "Coefficient", Missing["NotSpecified"]];
  If[! MemberQ[{0, 1}, endpoint] || MissingQ[power] || MissingQ[coefficient],
    Return[endpointDistributionFailure[
      "IncompleteExternalMeromorphicEndpointBranch",
      <|"Branch" -> branch|>
    ]]
  ];
  budget = endpointRegulatorOrderBudget[requestedOrder, 0, 0];
  If[FailureQ[budget], Return[budget]];
  coefficientData = endpointLaurentTruncationData[
    coefficient, analyticSymbol, 0, budget
  ];
  If[FailureQ[coefficientData], Return[coefficientData]];
  coefficient0 = Lookup[
    SelectFirst[coefficientData["Orders"], #Order === 0 &, <||>],
    "Coefficient", Missing["NotAvailable"]
  ];
  If[MissingQ[coefficient0],
    Return[endpointDistributionFailure[
      "ExternalMeromorphicEndpointCoefficientBudgetIncomplete"
    ]]
  ];
  sourceKernel = canonicalizeIR[IRProduct[{
    coefficient0,
    endpointLocalPowerKernel[variable, endpoint, power]
  }]];
  delta = IREndpointDelta[variable, endpoint];
  plus = IRPlusDistribution[
    variable,
    {0, 1},
    endpointLocalPowerKernel[variable, endpoint, power]
  ];
  distribution = canonicalizeIR[IRSum[{
    canonicalizeIR[IRProduct[{
      coefficient0,
      IRPower[IRScalar[1 + power], IRScalar[-1]],
      delta
    }]],
    canonicalizeIR[IRProduct[{coefficient0, plus}]]
  }]];
  <|"Class" -> "ExternalParameterMeromorphicEndpoint",
    "Endpoint" -> endpoint,
    "Power" -> power,
    "SourceBranch" -> branch,
    "SourceKernelAtAnalyticLimit" -> sourceKernel,
    "Distribution" -> distribution,
    "CoefficientData" -> coefficientData,
    "OrderBudget" -> budget,
    "InitialConvergenceCondition" -> Re[power] > -1|>
];

endpointLocalDimensionalExpansionData[
  record_Association,
  variable_Symbol,
  dimensionSymbol_Symbol,
  dimensionLimit_,
  requestedOrder_Integer?NonNegative
] := Module[
  {endpoint, slope, coefficient, budget, coefficientData, cm1, c0, c1,
   shift, delta, plus0, plus1, inverseSlope,
   deltaCoefficient, plusCoefficient, logPlusCoefficient, distribution},
  endpoint = Lookup[record, "Endpoint", Missing["NotSpecified"]];
  slope = Lookup[record, "DimensionalSlope", Missing["NotSpecified"]];
  coefficient = Lookup[record, "Coefficient0", Missing["NotSpecified"]];
  If[! MemberQ[{0, 1}, endpoint] || MissingQ[slope] || MissingQ[coefficient],
    Return[endpointDistributionFailure[
      "IncompleteDeferredDimensionalEndpointRecord",
      <|"Record" -> record|>
    ]]
  ];
  budget = endpointRegulatorOrderBudget[requestedOrder, -1, -1];
  If[FailureQ[budget], Return[budget]];
  coefficientData = endpointLaurentTruncationData[
    coefficient, dimensionSymbol, dimensionLimit, budget
  ];
  If[FailureQ[coefficientData], Return[coefficientData]];
  cm1 = Lookup[
    SelectFirst[coefficientData["Orders"], #Order === -1 &, <||>],
    "Coefficient", Missing["NotAvailable"]
  ];
  c0 = Lookup[
    SelectFirst[coefficientData["Orders"], #Order === 0 &, <||>],
    "Coefficient", Missing["NotAvailable"]
  ];
  c1 = Lookup[
    SelectFirst[coefficientData["Orders"], #Order === 1 &, <||>],
    "Coefficient", Missing["NotAvailable"]
  ];
  If[AnyTrue[{cm1, c0, c1}, MissingQ],
    Return[endpointDistributionFailure[
      "DimensionalEndpointCoefficientBudgetIncomplete",
      <|"Budget" -> budget|>
    ]]
  ];
  shift = IRScalar[dimensionSymbol - dimensionLimit];
  delta = IREndpointDelta[variable, endpoint];
  plus0 = endpointLocalPlusDistribution[variable, endpoint, 0];
  plus1 = endpointLocalPlusDistribution[variable, endpoint, 1];
  inverseSlope = IRScalar[1/slope];
  deltaCoefficient = canonicalizeIR[IRSum[{
    canonicalizeIR[IRProduct[{
      cm1, inverseSlope,
      IRPower[shift, IRScalar[-2]]
    }]],
    canonicalizeIR[IRProduct[{
      c0, inverseSlope,
      IRPower[shift, IRScalar[-1]]
    }]],
    canonicalizeIR[IRProduct[{c1, inverseSlope}]]
  }]];
  plusCoefficient = canonicalizeIR[IRSum[{
    canonicalizeIR[IRProduct[{
      cm1, IRPower[shift, IRScalar[-1]]
    }]],
    c0
  }]];
  logPlusCoefficient = canonicalizeIR[IRProduct[{IRScalar[slope], cm1}]];
  distribution = canonicalizeIR[IRSum[{
    canonicalizeIR[IRProduct[{deltaCoefficient, delta}]],
    canonicalizeIR[IRProduct[{plusCoefficient, plus0}]],
    canonicalizeIR[IRProduct[{logPlusCoefficient, plus1}]]
  }]];
  <|"Class" -> "DimensionalEndpointDistribution",
    "Endpoint" -> endpoint,
    "Slope" -> slope,
    "SourceRecord" -> record,
    "Distribution" -> distribution,
    "DeltaCoefficient" -> deltaCoefficient,
    "PlusCoefficient" -> plusCoefficient,
    "LogPlusCoefficient" -> logPlusCoefficient,
    "CoefficientData" -> coefficientData,
    "OrderBudget" -> budget,
    "InitialConvergenceCondition" ->
      Re[slope (dimensionSymbol - dimensionLimit)] > 0|>
];

endpointRemainderIntegrabilityData[
  expression_, variable_Symbol, assumptions_
] := Module[
  {zero, endpointData},
  zero = endpointExactEquivalentQ[expression, IRScalar[0], assumptions];
  If[TrueQ[zero],
    Return[<|"Status" -> "Accepted", "Expression" -> IRScalar[0],
      "Endpoints" -> {
        <|"Endpoint" -> 0, "Status" -> "Zero"|>,
        <|"Endpoint" -> 1, "Status" -> "Zero"|>
      }|>]
  ];
  endpointData = Map[
    Function[endpoint,
      Module[{localVariable, localExpression, leading, integrable},
        localVariable = If[endpoint === 0,
          variable,
          Unique["EFTrix`Private`endpointRemainderUpper$"]
        ];
        localExpression = If[endpoint === 0,
          expression,
          expression /. variable -> 1 - localVariable
        ];
        leading = endpointIRLeadingGapData[
          localExpression, localVariable, assumptions
        ];
        If[FailureQ[leading], Return[leading, Module]];
        If[Lookup[leading, "Status", "Rejected"] =!= "Accepted",
          Return[endpointDistributionFailure[
            "EndpointRemainderPowerCountingFailed",
            <|"Endpoint" -> endpoint, "LeadingData" -> leading|>
          ], Module]
        ];
        integrable = TrueQ@Quiet@Check[
          FullSimplify[leading["Power"] > -1, Assumptions -> assumptions],
          False
        ];
        If[! integrable,
          endpointDistributionFailure[
            "EndpointRemainderIntegrabilityUnproven",
            <|"Endpoint" -> endpoint, "LeadingData" -> leading|>
          ],
          <|"Endpoint" -> endpoint, "Status" -> "Integrable",
            "LeadingData" -> leading|>
        ]
      ]
    ],
    {0, 1}
  ];
  If[AnyTrue[endpointData, FailureQ],
    SelectFirst[endpointData, FailureQ],
    <|"Status" -> "Accepted", "Expression" -> expression,
      "Endpoints" -> endpointData|>
  ]
];

endpointSubtractedRemainderIntegrabilityData[
  sourceTerms_List,
  classifiedBranches_List,
  variable_Symbol,
  limitRules_List,
  assumptions_
] := Module[{termData, failure, continuationData},
  termData = MapIndexed[
    Function[{term, index},
      Module[{termBranches, termAtLimit, zero, endpointData, genericProof},
        termBranches = Select[
          classifiedBranches,
          Lookup[#, "SourceTermIndex", Missing["NotSpecified"]] === First[index] &
        ];
        termAtLimit = endpointMathematicalReplace[term, limitRules];
        If[FailureQ[termAtLimit], Return[termAtLimit, Module]];
        zero = endpointExactEquivalentQ[termAtLimit, IRScalar[0], assumptions];
        If[TrueQ[zero],
          Return[<|"SourceTerm" -> term,
            "Status" -> "Accepted",
            "Endpoints" -> {
              <|"Endpoint" -> 0, "Status" -> "Zero"|>,
              <|"Endpoint" -> 1, "Status" -> "Zero"|>
            }|>, Module]
        ];
        If[termBranches === {},
          genericProof = endpointRemainderIntegrabilityData[
            termAtLimit, variable, assumptions
          ];
          If[FailureQ[genericProof], Return[genericProof, Module]];
          Return[Join[
            <|"SourceTerm" -> term|>,
            genericProof
          ], Module]
        ];
        endpointData = Map[
          Function[endpoint,
            Module[{local, oppositeBessel, candidates, limited,
              proofFlags, failedCandidates, meromorphicCandidates,
              convergenceConditions},
              local = Select[
                termBranches,
                Lookup[#, "Endpoint", Missing["NotSpecified"]] === endpoint &
              ];
              If[local === {},
                oppositeBessel = Select[
                  termBranches,
                  Lookup[#, "Endpoint", Missing["NotSpecified"]] === 1-endpoint &&
                    Lookup[#, "OppositeEndpointBehavior", None] ===
                      "LargeArgumentExponentiallySuppressed" &
                ];
                If[oppositeBessel =!= {},
                  Return[<|"Endpoint" -> endpoint,
                    "Status" -> "Integrable",
                    "Reason" -> "LargeArgumentBesselExponentialSuppression",
                    "WitnessBranches" -> oppositeBessel|>, Module]
                ];
                Return[endpointDistributionFailure[
                  "EndpointSubtractedRemainderBranchMissing",
                  <|"Endpoint" -> endpoint,
                    "SourceTerm" -> HoldForm[term]|>
                ], Module]
              ];
              candidates = Map[
                Function[branch,
                  <|"Class" -> branch["Class"],
                    "PowerSource" -> If[
                      branch["Class"] === "EndpointIntegrable",
                      "LeadingPower",
                      "PostSubtractionNextPower"
                    ],
                    "Power" -> If[
                      branch["Class"] === "EndpointIntegrable",
                      branch["Power"],
                      Lookup[branch, "NextPower", Missing["NotSpecified"]]
                    ],
                    "Branch" -> branch|>
                ],
                local
              ];
              If[AnyTrue[candidates, MissingQ[#["Power"]] &],
                Return[endpointDistributionFailure[
                  "EndpointSubtractedRemainderGapRequired",
                  <|"Endpoint" -> endpoint,
                    "Branches" -> local|>
                ], Module]
              ];
              limited = Map[
                Function[candidate,
                  Join[candidate, <|"LimitPower" -> Quiet@Check[
                    FullSimplify[
                      candidate["Power"] /. limitRules,
                      Assumptions -> assumptions
                    ],
                    candidate["Power"] /. limitRules
                  ]|>]
                ],
                candidates
              ];
              proofFlags = TrueQ@Quiet@Check[
                  FullSimplify[#["LimitPower"] > -1,
                    Assumptions -> assumptions], False
                ] & /@ limited;
              If[And @@ proofFlags,
                Return[<|"Endpoint" -> endpoint,
                  "Status" -> "Integrable",
                  "CandidatePowers" -> limited|>, Module]
              ];
              failedCandidates = Pick[limited, Not /@ proofFlags];
              meromorphicCandidates = Select[
                failedCandidates,
                Lookup[#, "Class", None] ===
                  "ExternalParameterMeromorphicEndpoint" &
              ];
              If[Length[meromorphicCandidates] =!= Length[failedCandidates],
                Return[endpointDistributionFailure[
                  "EndpointSubtractedRemainderIntegrabilityUnproven",
                  <|"Endpoint" -> endpoint,
                    "CandidatePowers" -> limited,
                    "NonMeromorphicFailures" -> Complement[
                      failedCandidates, meromorphicCandidates
                    ]|>
                ], Module]
              ];
              convergenceConditions =
                (Re[#["LimitPower"]] > -1 &) /@ meromorphicCandidates;
              <|"Endpoint" -> endpoint,
                "Status" -> "MeromorphicContinuationRequired",
                "CandidatePowers" -> limited,
                "MeromorphicCandidatePowers" -> meromorphicCandidates,
                "InitialConvergenceConditions" -> convergenceConditions,
                "Reason" ->
                  "The post-subtraction remainder is not proven ordinarily integrable for the declared external-parameter domain, but every unresolved local power belongs to an external-parameter meromorphic family. The exact remainder must be retained and continued from the listed endpoint-local convergence conditions rather than adding an undeclared parameter restriction."|>
            ]
          ],
          {0, 1}
        ];
        If[AnyTrue[endpointData, FailureQ],
          SelectFirst[endpointData, FailureQ],
          <|"SourceTerm" -> term,
            "Status" -> "Accepted",
            "Endpoints" -> endpointData|>
        ]
      ]
    ],
    sourceTerms
  ];
  failure = SelectFirst[termData, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure]];
  continuationData = Cases[
    termData,
    record_Association /;
        Lookup[record, "Status", None] ===
          "MeromorphicContinuationRequired" :> record,
    Infinity
  ];
  <|"Status" -> "Accepted",
    "LimitRules" -> limitRules,
    "Terms" -> termData,
    "MeromorphicContinuationRequired" -> (continuationData =!= {}),
    "MeromorphicEndpointData" -> continuationData|>
];

endpointLaurentRemainderIntegrabilityData[
  sourceTerms_List,
  classifiedBranches_List,
  variable_Symbol,
  parameter_Symbol,
  center_,
  budget_Association,
  fixedRules_List,
  assumptions_
] := Module[
  {proof, relevantPowers, affineData, failure, finalRules,
   continuationData},
  finalRules = Join[fixedRules, {parameter -> center}];
  proof = endpointSubtractedRemainderIntegrabilityData[
    sourceTerms,
    classifiedBranches,
    variable,
    finalRules,
    assumptions
  ];
  If[FailureQ[proof], Return[proof]];
  relevantPowers = Map[
    Function[branch,
      <|
        "SourceTermIndex" -> Lookup[
          branch, "SourceTermIndex", Missing["NotSpecified"]
        ],
        "Endpoint" -> Lookup[branch, "Endpoint", Missing["NotSpecified"]],
        "Class" -> branch["Class"],
        "Power" -> If[
          branch["Class"] === "EndpointIntegrable",
          branch["Power"],
          Lookup[branch, "NextPower", Missing["NotSpecified"]]
        ]
      |>
    ],
    classifiedBranches
  ];
  If[AnyTrue[relevantPowers, MissingQ[#["Power"]] &],
    Return[endpointDistributionFailure[
      "EndpointLaurentRemainderGapRequired",
      <|"Branches" -> relevantPowers|>
    ]]
  ];
  affineData = Map[
    Function[record,
      With[{data = endpointAffineRegulatorPowerData[
          record["Power"] /. fixedRules,
          parameter,
          center,
          assumptions
        ]},
        If[FailureQ[data],
          data,
          Join[record, <|"RegulatorPowerData" -> data|>]
        ]
      ]
    ],
    relevantPowers
  ];
  failure = SelectFirst[affineData, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure]];
  continuationData = Lookup[proof, "MeromorphicEndpointData", {}];
  <|
    "Status" -> "Accepted",
    "EndpointProof" -> proof,
    "RegulatorParameter" -> parameter,
    "RegulatorCenter" -> center,
    "OrderBudget" -> budget,
    "BranchPowerData" -> affineData,
    "MeromorphicContinuationRequired" -> (continuationData =!= {}),
    "MeromorphicEndpointData" -> continuationData,
    "Reason" -> If[
      continuationData === {},
      "All local post-subtraction powers are integrable at the regulator center and affine in the expanded regulator. Finite Laurent differentiation can therefore add only finite powers of the local logarithm without lowering the proven endpoint power; opposite-endpoint large-argument Bessel branches remain exponentially suppressed.",
      "Every regulator-dependent post-subtraction power is affine in the expanded regulator. Local powers that are not ordinarily integrable on the declared external-parameter domain belong only to explicitly identified external-parameter meromorphic families; their exact remainder is retained for endpoint-local meromorphic continuation from the recorded convergence conditions, without imposing an undeclared external-parameter bound."
    ]
  |>
];

endpointCommonConvergenceDomainData[
  records_List,
  regulatorSymbols_List,
  assumptions_
] := Module[{conditions, common},
  conditions = DeleteMissing[
    Lookup[records, "InitialConvergenceCondition", Missing["NotSpecified"]]
  ];
  If[conditions === {},
    Return[<|"EndpointConditions" -> {},
      "CommonOrdinaryConvergenceDomain" -> "NotRequired"|>]
  ];
  common = Quiet@Check[
    Reduce[And @@ Join[{assumptions}, conditions], regulatorSymbols, Reals],
    $Failed
  ];
  <|"EndpointConditions" -> conditions,
    "CommonOrdinaryConvergenceDomain" -> Which[
      common === $Failed, "Undetermined",
      common === False, None,
      True, common
    ]|>
];
