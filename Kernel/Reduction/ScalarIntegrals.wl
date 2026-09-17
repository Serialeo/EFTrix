(* Source-aware analytic evaluation of a finite collection of scalar endpoint
   integrals. Requested regulator limits are retained: this entry evaluates the
   integrals at generic regulators, not the requested Laurent expansion. *)
ClearAll[
  scalarEndpointPrescribedFactorQ,
  scalarEndpointOrdinaryPoleLimit,
  scalarEndpointLocalConvergenceCertificate,
  scalarEndpointPoleBoundaryCertificate,
  scalarEndpointOrdinarySources,
  scalarEndpointIntegralData,
  EvaluateScalarEndpointIntegrals,
  scalarEndpointLaurentConvert,
  scalarEndpointLaurentStageData,
  scalarEndpointOrderedRegulatorData,
  CompleteScalarEndpointIntegralRegulators
];

scalarEndpointPrescribedFactorQ[expression_] := MatchQ[
  expression,
  IRPower[
    IRTensor[
      "EikonalScalarDenominator", {},
      {IRScalar[_], IRPolePrescription[-1 | 1]}, _Association
    ],
    _
  ] /; With[{n = coefficientDomainToOrdinary[expression[[2]]]},
    IntegerQ[n] && n < 0]
];

scalarEndpointOrdinaryPoleLimit[expression_] := expression /. HoldPattern[
  IRPower[
    IRTensor[
      "EikonalScalarDenominator", {},
      {scalar_IRScalar, IRPolePrescription[-1 | 1]}, _Association
    ],
    exponent_
  ] /; With[{n = coefficientDomainToOrdinary[exponent]}, IntegerQ[n] && n < 0]
] :> IRPower[scalar, exponent];

scalarEndpointLocalConvergenceCertificate[
  ordinaryTerm_, variable_Symbol,
  source_ScalarEndpointParameterizationIR,
  extraAssumptions_List
] := Module[
  {limits, analytic, dimensional, dimensionLimit, initial, assumptions,
   branches, classified, failure, regulatorSymbols, endpointRecords,
   backgroundAssumptions, local, suppressed, conditions, domain},
  limits = source[[2, "TargetWitnesses", "RequestedLimits"]];
  If[Length[limits] < 2,
    Return[scalarMomentFailure[
      "ScalarEndpointOrderedRegulatorLimitsRequired"
    ]]
  ];
  analytic = endpointLimitParameterData[limits[[1]]];
  If[FailureQ[analytic], Return[analytic]];
  dimensional = endpointLimitParameterData[limits[[2]]];
  If[FailureQ[dimensional], Return[dimensional]];
  dimensionLimit = dimensional["Limit"] /. IRScalar[value_] :> value;
  initial = endpointInitialAssumptions[source, analytic, dimensional];
  If[FailureQ[initial], Return[initial]];
  If[! ListQ[initial],
    Return[scalarMomentFailure[
      "ScalarEndpointInitialAssumptionsRequired"
    ]]
  ];
  assumptions = And @@ Join[initial, extraAssumptions];
  branches = endpointRadialBranches[
    ordinaryTerm, variable, Join[initial, extraAssumptions]
  ];
  If[FailureQ[branches], Return[branches]];
  If[branches === {},
    Return[<|
      "Status" -> "Accepted",
      "OrdinaryTerm" -> ordinaryTerm,
      "EndpointDomains" -> {
        <|"Endpoint" -> 0, "Status" -> "ExactZero"|>,
        <|"Endpoint" -> 1, "Status" -> "ExactZero"|>
      },
      "BranchData" -> {}
    |>]
  ];
  classified = endpointClassifyBranch[
      #,
      analytic["Symbol"],
      dimensional["Symbol"],
      dimensionLimit,
      assumptions
    ] & /@ branches;
  failure = SelectFirst[classified, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure]];
  regulatorSymbols = {analytic["Symbol"], dimensional["Symbol"]};
  backgroundAssumptions = Select[
    initial,
    FreeQ[#, Alternatives @@ regulatorSymbols] &
  ];
  endpointRecords = Map[
    Function[endpoint,
      Catch[
      local = Select[
        classified,
        Lookup[#, "Endpoint", Missing["NotSpecified"]] === endpoint &
      ];
      suppressed = Select[
        classified,
        Lookup[#, "Endpoint", Missing["NotSpecified"]] === 1 - endpoint &&
          Lookup[#, "OppositeEndpointBehavior", None] ===
            "LargeArgumentExponentiallySuppressed" &
      ];
      If[local === {} && suppressed =!= {},
        Throw[
          <|"Endpoint" -> endpoint,
            "Status" -> "ExponentiallySuppressed",
            "WitnessBranches" -> suppressed|>,
          scalarEndpointLocalRecordTag
        ]
      ];
      If[local === {},
        Throw[
          scalarMomentFailure[
            "ScalarEndpointLocalConvergenceBranchMissing",
            <|"Endpoint" -> endpoint,
              "ClassifiedBranches" -> classified|>
          ],
          scalarEndpointLocalRecordTag
        ]
      ];
      conditions = (Re[#["Power"]] > -1 &) /@ local;
      domain = Quiet@Check[
        Reduce[
          And @@ Join[backgroundAssumptions, extraAssumptions, conditions],
          regulatorSymbols,
          Reals
        ],
        $Failed
      ];
      If[domain === $Failed || SameQ[domain, False],
        scalarMomentFailure[
          "ScalarEndpointLocalAbsoluteConvergenceDomainUnproven",
          <|"Endpoint" -> endpoint,
            "Conditions" -> conditions,
            "BackgroundAssumptions" -> backgroundAssumptions,
            "ReducedDomain" -> domain|>
        ],
        <|"Endpoint" -> endpoint,
          "Status" -> "LocalAbsoluteConvergenceDomain",
          "Conditions" -> conditions,
          "ReducedDomain" -> domain,
          "WitnessBranches" -> local|>
      ],
      scalarEndpointLocalRecordTag
      ]
    ],
    {0, 1}
  ];
  failure = SelectFirst[endpointRecords, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure]];
  <|
    "Status" -> "Accepted",
    "OrdinaryTerm" -> ordinaryTerm,
    "EndpointDomains" -> endpointRecords,
    "BranchData" -> classified,
    "ClassificationAssumptions" -> initial,
    "LocalContinuationBackgroundAssumptions" -> backgroundAssumptions
  |>
];

scalarEndpointPoleBoundaryCertificate[
  expression_, variable_Symbol,
  source_ScalarEndpointParameterizationIR,
  assumptions_, extraAssumptions_List
] := Module[
  {reduced, terms, termData, failure, prescribedCount, ordinaryTerms,
   poleData, term, poles, unsupportedPoles, records, ordinaryTerm,
   convergence, delta, exponent, base, sign, realNonzero, modulusIdentity,
   domination},
  reduced = ReduceAlgebraIR[expression];
  If[FailureQ[reduced], Return[reduced]];
  (* Endpoint convergence is certified termwise.  A prior exact radial sum can
     remain factored by a common scalar coefficient, so expose its additive
     terms before counting prescribed factors and Bessel branches.  This is
     pure distributivity within one already-aggregated mathematical kernel. *)
  reduced = algebraExpandProducts[reduced];
  terms = If[Head[reduced] === IRSum, reduced[[1]], {reduced}];
  prescribedCount = Length[Cases[reduced, _IRPolePrescription, Infinity]];
  termData = MapIndexed[
    Function[{current, index},
      Catch[
      term = current;
      poles = Cases[term, item_ /; scalarEndpointPrescribedFactorQ[item] :> item,
        Infinity];
      unsupportedPoles = Cases[
        term,
        item : IRPower[
          IRTensor[
            "EikonalScalarDenominator", {},
            {IRScalar[_], _IRPolePrescription}, _Association
          ], _
        ] /; ! scalarEndpointPrescribedFactorQ[item] :> item,
        Infinity
      ];
      If[unsupportedPoles =!= {},
        Throw[
          scalarMomentFailure[
            "ScalarEndpointUnsupportedPrescribedPower",
            <|"TermIndex" -> First[index],
              "Factors" -> unsupportedPoles|>
          ],
          scalarEndpointTermRecordTag
        ]
      ];
      records = Map[
        Function[pole,
          exponent = coefficientDomainToOrdinary[pole[[2]]];
          base = coefficientDomainToOrdinary[pole[[1, 3, 1]]];
          sign = pole[[1, 3, 2, 1]];
          If[MissingQ[base],
            Throw[
              scalarMomentFailure[
                "ScalarEndpointOrdinaryPoleScalarRequired",
                <|"Factor" -> pole|>
              ],
              scalarEndpointTermRecordTag
            ]
          ];
          realNonzero = TrueQ@Quiet@Check[
            FullSimplify[
              Element[base, Reals] && base != 0,
              Assumptions -> assumptions && 0 < variable < 1
            ],
            False
          ];
          If[! realNonzero,
            Throw[
              scalarMomentFailure[
                "ScalarEndpointInteriorPoleExclusionUnproven",
                <|"Factor" -> pole, "Scalar" -> base|>
              ],
              scalarEndpointTermRecordTag
            ]
          ];
          delta = Unique["EFTrix`Private`scalarPoleDelta$"];
          modulusIdentity = TrueQ@Quiet@Check[
            FullSimplify[
              ComplexExpand[Abs[base + I sign delta]^2] ==
                base^2 + delta^2,
              Assumptions -> assumptions && 0 < variable < 1 &&
                Element[delta, Reals] && delta > 0
            ],
            False
          ];
          domination = TrueQ@Quiet@Check[
            FullSimplify[
              (Abs[base]/Sqrt[base^2 + delta^2])^(-exponent) <= 1,
              Assumptions -> assumptions && 0 < variable < 1 &&
                Element[delta, Reals] && delta > 0
            ],
            False
          ];
          If[! modulusIdentity || ! domination,
            Throw[
              scalarMomentFailure[
                "ScalarEndpointPrescribedDominationUnproven",
                <|"Factor" -> pole, "Scalar" -> base,
                  "Exponent" -> exponent,
                  "ModulusIdentity" -> modulusIdentity,
                  "Domination" -> domination|>
              ],
              scalarEndpointTermRecordTag
            ]
          ];
          <|"Factor" -> pole,
            "Scalar" -> base,
            "PrescriptionSign" -> sign,
            "Power" -> exponent,
            "InteriorRealNonzero" -> True,
            "PointwisePrescriptionLimit" -> "OrdinaryScalarPower",
            "AbsoluteDomination" -> True|>
        ],
        poles
      ];
      failure = SelectFirst[records, FailureQ, Missing["NotFound"]];
      If[FailureQ[failure], Throw[failure, scalarEndpointTermRecordTag]];
      ordinaryTerm = scalarEndpointOrdinaryPoleLimit[term];
      convergence = scalarEndpointLocalConvergenceCertificate[
        ordinaryTerm, variable, source, extraAssumptions
      ];
      If[FailureQ[convergence], Throw[convergence, scalarEndpointTermRecordTag]];
      <|"TermIndex" -> First[index],
        "PrescribedFactors" -> records,
        "OrdinaryTerm" -> ordinaryTerm,
        "LocalConvergence" -> convergence,
        "DominatedPrescriptionLimit" -> True|>,
      scalarEndpointTermRecordTag
      ]
    ],
    terms
  ];
  failure = SelectFirst[termData, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure]];
  If[Total[Length[#["PrescribedFactors"]] & /@ termData] =!= prescribedCount,
    Return[scalarMomentFailure[
      "ScalarEndpointPrescribedFactorCoverageMismatch",
      <|"ExpectedPoleCount" -> prescribedCount,
        "CertifiedPoleCount" ->
          Total[Length[#["PrescribedFactors"]] & /@ termData]|>
    ]]
  ];
  ordinaryTerms = Lookup[termData, "OrdinaryTerm"];
  poleData = Flatten[Lookup[termData, "PrescribedFactors"], 1];
  <|"Status" -> "Accepted",
    "SourceExpression" -> reduced,
    "OrdinaryExpression" -> canonicalizeIR[IRSum[ordinaryTerms]],
    "TermData" -> termData,
    "PoleData" -> poleData,
    "PrescriptionLimitDefinition" ->
      "Split the open support into endpoint-local pieces. On each recorded local absolute-convergence domain every real nonzero prescribed denominator obeys |d/(d+i sign delta)|^n<=1, so dominated convergence gives the ordinary open-domain kernel as delta->0. The two endpoint-local integrals are then meromorphically continued before being added; no standalone closed-support pole distribution or endpoint contact term is inserted."
  |>
];

scalarEndpointOrdinarySources[sources_List, requirements_Association] := Module[
  {variables, declarations, assumptions, extra, frozen = {}, freeze,
   convert, expressions = {}, certificates = {}, certificate, expression,
   currentVariable, ks, values, normalized, bindings, radialObjects, poleData},
  variables = Lookup[sources[[All,2]], "Parameter"];
  If[Keys[requirements] =!= {"KinematicAssumptions"} ||
      ! ListQ[requirements["KinematicAssumptions"]],
    Return[scalarMomentFailure["ScalarEndpointKinematicRequirementsRequired"]]];
  extra = requirements["KinematicAssumptions"];
  If[! AllTrue[variables, FreeQ[extra, #] &],
    Return[scalarMomentFailure["ScalarEndpointAssumptionsCannotRestrictIntegrationVariable"]]];
  declarations = DeleteDuplicates[Flatten[Map[Function[s,
    With[{task = s[[2,"SourceRadialReduction",2,"SourceFourierReduction",2,
        "SourceParameterization",2,"SourceTask"]]},
      {loopScalarParameterAssumptions[task],
       With[{b = task[[2,"Regulators","Binding",2]]},
         And[Element[b["Scale"],b["ScaleDomain"]], And @@ b["ScaleAssumptions"]]]}]], sources],1]];
  assumptions = And @@ Join[declarations, extra];
  freeze[v_] := Module[{pos},
    pos = FirstPosition[frozen, v, Missing["NotFound"], {1}];
    If[MissingQ[pos], AppendTo[frozen,v]; scalarEndpointFrozen[Length[frozen]],
      scalarEndpointFrozen[First[pos]]]];
  convert[v_] := Which[
    SameQ[v,currentVariable], v,
    MatchQ[v,IRScalar[_]], v[[1]],
    Head[v] === IRSum, Total[convert /@ v[[1]]],
    Head[v] === IRProduct, Times @@ (convert /@ v[[1]]),
    MatchQ[v,IRPower[IRTensor["EikonalScalarDenominator",{},
        {_,_IRPolePrescription},_Association],_]],
      Throw[scalarMomentFailure[
        "ScalarEndpointUncertifiedPrescribedFactorReachedConversion",
        <|"Factor" -> v|>
      ]],
    Head[v] === IRPower, convert[v[[1]]]^convert[v[[2]]],
    Head[v] === IRGamma, Gamma[convert[v[[1]]]],
    Head[v] === IRBesselK, BesselK[convert[v[[1]]],convert[v[[2]]]],
    Head[v] === IRLog, Log[convert[v[[1]]]],
    Head[v] === IRExp, Exp[convert[v[[1]]]],
    Head[v] === IRAbs, Abs[convert[v[[1]]]],
    AtomQ[v], v,
    Head[v] === IRTransverseRadius, freeze[v],
    FreeQ[v,currentVariable] && FreeQ[v,_IRPolePrescription | _IRDeclaredIntegral |
        _IRPlusDistribution | _IREndpointDelta | _IREndpointMeromorphicContinuation |
        _Integrate | _Inactive | _Failure], freeze[v],
    True, Throw[scalarMomentFailure["ScalarEndpointUnsupportedScalarNode",
      <|"NodeHead"->Head[v]|>]]
  ];
  values = Catch[Do[
    currentVariable = variables[[i]];
    expression = ReduceAlgebraIR[sources[[i,2,"Integral",3]]];
    If[FailureQ[expression],Throw[expression]];
    certificate = scalarEndpointPoleBoundaryCertificate[
      expression,
      currentVariable,
      sources[[i]],
      assumptions,
      extra
    ];
    If[FailureQ[certificate], Throw[certificate]];
    AppendTo[certificates, certificate];
    AppendTo[expressions, convert[certificate["OrdinaryExpression"]]],
    {i,Length[sources]}]; expressions];
  If[FailureQ[values],Return[values]];
  poleData = Flatten[Lookup[certificates, "PoleData", {}], 1];
  bindings = MapIndexed[scalarEndpointFrozen[First[#2]] -> #1 &,frozen];
  assumptions = assumptions /. Reverse /@ bindings;
  radialObjects = Cases[bindings,Rule[s_,_IRTransverseRadius]:>s];
  If[! AllTrue[radialObjects,scalarMomentPositiveQ[#,assumptions]&],
    Return[scalarMomentFailure["ScalarEndpointPositiveRadiusBranchRequired",
      <|"ScalarBindings"->bindings|>]]];
  normalized = MapThread[Function[{e,x},
    Module[{r,k,c},
      r = e /. (BesselK[n_,z_]) :> BesselK[n,scalarMomentSimplify[z,assumptions && 0<x<1]];
      k = DeleteDuplicates[Cases[r,_BesselK,{0,Infinity}]];
      c = (scalarMomentSimplify[Cancel[Together[Coefficient[Expand[r],#]]],
        assumptions && 0<x<1]&) /@ k;
      Total[MapThread[Times,{c,k}]] + scalarMomentSimplify[
        Cancel[Together[r/.Thread[k->ConstantArray[0,Length[k]]]]],assumptions && 0<x<1]]],
    {values,variables}];
  <|"Expressions"->normalized,"Variables"->variables,"Assumptions"->assumptions,
    "ScalarBindings"->bindings,"PoleData"->poleData,
    "PoleBoundaryCertificates"->certificates|>
];

scalarEndpointIntegralData[sources_List,requirements_Association] := Module[
  {validated, identities, targets, limits, converted, evaluated, bindings, value},
  If[sources === {} || ! AllTrue[sources,MatchQ[#,_ScalarEndpointParameterizationIR]&],
    Return[scalarMomentFailure["ScalarEndpointSourceListRequired"]]];
  validated = ValidateScalarEndpointParameterizationIR /@ sources;
  If[AnyTrue[validated,FailureQ],Return[SelectFirst[validated,FailureQ]]];
  identities = Lookup[sources[[All,2]],"ContributionIdentity"];
  targets = Lookup[sources[[All,2]],"CalculationTarget"];
  limits = (#[[2,"TargetWitnesses","RequestedLimits"]]&) /@ sources;
  If[! DuplicateFreeQ[identities] || Length[DeleteDuplicates[targets]]=!=1 ||
      Length[DeleteDuplicates[limits]]=!=1,
    Return[scalarMomentFailure["ScalarEndpointContributionOrRequestMismatch"]]];
  converted = scalarEndpointOrdinarySources[sources,requirements];
  If[FailureQ[converted],Return[converted]];
  evaluated = scalarMomentCombinedIntervalData[converted["Expressions"],
    converted["Variables"],converted["Assumptions"]];
  If[FailureQ[evaluated],Return[evaluated]];
  bindings = converted["ScalarBindings"];
  value = evaluated["Expression"] /. bindings;
  If[! FreeQ[value,Alternatives @@ Join[converted["Variables"],
        {_Integrate,_Inactive,_Failure,scalarMomentIntegrationCoordinate}]],
    Return[scalarMomentFailure["ScalarEndpointUnevaluatedIntegralRemaining"]]];
  <|"EvaluationKind"->"ScalarEndpointMeromorphicSum",
    "SourceScalarEndpoints"->sources,"Requirements"->requirements,
    "Expression"->value,"ExpressionConvention"->"Ordinary scalar analytic expression with explicit IR geometric scalar operands",
    "ContributionIdentities"->identities,"CalculationTarget"->First[targets],
    "RemainingLimits"->First[limits],
    "ScalarBindings"->bindings,"KinematicConditions"->(converted["Assumptions"]/.bindings),
    "Derivation"->(evaluated/.bindings),"PoleData"->converted["PoleData"],
    "PoleBoundaryCertificates"->(converted["PoleBoundaryCertificates"]/.bindings),
    "PoleBoundaryTreatment"->"Every prescribed denominator is first proven real and nonzero on the open support. On each endpoint-local absolute-convergence domain the finite-delta kernel is bounded in modulus by the ordinary kernel, so dominated convergence gives the open-domain prescription limit before the two local integrals are meromorphically continued and added.",
    "Normalization"->"Source measure, Jacobian, measurement and weights already included; no extra factor applied.",
    "Coverage"->"Exactly the supplied unique contribution identities; completeness of the full request must be checked against its generated contribution set."|>
];

EvaluateScalarEndpointIntegrals[sources_List,requirements_Association] := Module[{data},
  data=scalarEndpointIntegralData[sources,requirements];
  If[FailureQ[data],data,AnalyticIntegralEvaluationIR[
    {sources[[All,1]],"ScalarEndpointMeromorphicSum"},data]]
];
EvaluateScalarEndpointIntegrals[_,_] := scalarMomentFailure["InvalidScalarEndpointIntegralInput"];

(* The integrated result is an ordinary scalar expression, but it deliberately
   retains semantic IR operands such as IRTransverseRadius. Their algebra-space
   metadata can contain the formal dimension symbol and must not be interpreted
   as mathematical regulator dependence. Freeze those operands as atomic exact
   coefficients while walking only ordinary scalar heads. *)
scalarEndpointLaurentConvert[expression_, parameter_Symbol] := Module[
  {frozen = {}, freeze, toScalar, fromScalar, converted, failure = None},
  freeze[value_] := Module[{position, symbol},
    position = SelectFirst[
      Range[Length[frozen]],
      SameQ[frozen[[#, 2]], value] &,
      Missing["NotFound"]
    ];
    If[! MissingQ[position], Return[frozen[[position, 1]]]];
    AppendTo[frozen, {symbol, value}];
    symbol
  ];
  toScalar[value_] := Which[
    Head[Unevaluated[value]] === IRTransverseRadius,
      freeze[value],
    AtomQ[Unevaluated[value]],
      value,
    FreeQ[value, parameter],
      freeze[value],
    Head[Unevaluated[value]] === Plus,
      Total[toScalar /@ (List @@ value)],
    Head[Unevaluated[value]] === Times,
      Times @@ (toScalar /@ (List @@ value)),
    Head[Unevaluated[value]] === Power,
      toScalar[value[[1]]]^toScalar[value[[2]]],
    Head[Unevaluated[value]] === Gamma,
      Gamma[toScalar[value[[1]]]],
    Head[Unevaluated[value]] === Log,
      Log[toScalar[value[[1]]]],
    Head[Unevaluated[value]] === Abs,
      Abs[toScalar[value[[1]]]],
    Head[Unevaluated[value]] === Exp,
      Exp[toScalar[value[[1]]]],
    Head[Unevaluated[value]] === BesselK,
      BesselK[toScalar[value[[1]]], toScalar[value[[2]]]],
    True,
      failure = scalarMomentFailure[
        "ScalarEndpointUnsupportedLaurentScalarNode",
        <|"Node" -> HoldForm[value], "Parameter" -> parameter|>
      ];
      0
  ];
  converted = toScalar[expression];
  If[FailureQ[failure], Return[failure]];
  fromScalar[value_] := value /. Dispatch[
    (#[[1]] -> #[[2]]) & /@ frozen
  ];
  <|"Ordinary" -> converted,
    "FromOrdinary" -> fromScalar,
    "FrozenObjects" -> frozen|>
];

scalarEndpointLaurentStageData[
  expression_, parameter_Symbol, center_, order_Integer?NonNegative
] := Module[
  {conversion, series, normal, shift, decomposition, powers, minimumOrder,
   restored},
  If[! FreeQ[center, parameter],
    Return[scalarMomentFailure["ScalarEndpointInvalidLaurentCenter"]]
  ];
  conversion = scalarEndpointLaurentConvert[expression, parameter];
  If[FailureQ[conversion], Return[conversion]];
  series = Quiet@Check[
    Series[conversion["Ordinary"], {parameter, center, order}],
    $Failed
  ];
  If[series === $Failed || ! FreeQ[series, _SeriesCoefficient],
    Return[scalarMomentFailure[
      "ScalarEndpointOrderedLaurentExpansionFailed",
      <|"Parameter" -> parameter, "Center" -> center,
        "Order" -> order|>
    ]]
  ];
  normal = Normal[series];
  If[! FreeQ[normal, _Series | _SeriesCoefficient | Indeterminate |
      ComplexInfinity | _DirectedInfinity],
    Return[scalarMomentFailure[
      "ScalarEndpointOrderedLaurentExpansionUnresolved",
      <|"Parameter" -> parameter, "Center" -> center,
        "Order" -> order, "Series" -> series|>
    ]]
  ];
  decomposition = polynomialLaurentDecomposition[
    normal /. parameter -> center + shift,
    {shift}
  ];
  If[FailureQ[decomposition],
    Return[scalarMomentFailure[
      "ScalarEndpointLaurentOrderDataRequired",
      <|"Cause" -> decomposition,
        "Parameter" -> parameter,
        "Center" -> center,
        "Order" -> order|>
    ]]
  ];
  powers = (#[[1, 1]] &) /@ decomposition["Terms"];
  minimumOrder = If[powers === {}, 0, Min[powers]];
  If[! IntegerQ[minimumOrder],
    Return[scalarMomentFailure[
      "ScalarEndpointIntegerLaurentOrderRequired",
      <|"Powers" -> powers|>
    ]]
  ];
  restored = conversion["FromOrdinary"][normal];
  If[! FreeQ[restored, _Series | _SeriesCoefficient | Indeterminate |
      ComplexInfinity | _DirectedInfinity],
    Return[scalarMomentFailure[
      "ScalarEndpointLaurentRestorationUnresolved"
    ]]
  ];
  <|"Expression" -> restored,
    "Parameter" -> parameter,
    "Center" -> center,
    "RequestedOrder" -> order,
    "MinimumPower" -> minimumOrder,
    "Series" -> series|>
];

scalarEndpointOrderedRegulatorData[
  source : AnalyticIntegralEvaluationIR[sourceID_, data_Association]
] := Module[
  {validated, limits, current, stages = {}, record, parsed, stage,
   failure = None},
  validated = ValidateAnalyticIntegralEvaluationIR[source];
  If[FailureQ[validated], Return[validated]];
  If[Lookup[data, "EvaluationKind", None] =!= "ScalarEndpointMeromorphicSum" ||
      ! KeyExistsQ[data, "RemainingLimits"],
    Return[scalarMomentFailure[
      "ScalarEndpointMeromorphicIntegralEvaluationRequired"
    ]]
  ];
  limits = data["RemainingLimits"];
  If[! ListQ[limits] || limits === {},
    Return[scalarMomentFailure[
      "ScalarEndpointRemainingRegulatorLimitsRequired"
    ]]
  ];
  current = data["Expression"];
  Do[
    record = limits[[i]];
    parsed = endpointLimitParameterData[record];
    If[FailureQ[parsed], failure = parsed; Break[]];
    stage = scalarEndpointLaurentStageData[
      current,
      parsed["Symbol"],
      parsed["Limit"] /. IRScalar[value_] :> value,
      parsed["ExpansionOrder"]
    ];
    If[FailureQ[stage], failure = stage; Break[]];
    AppendTo[stages, Join[
      <|"LimitRecord" -> record, "StageIndex" -> i|>,
      KeyDrop[stage, "Series"]
    ]];
    current = stage["Expression"],
    {i, Length[limits]}
  ];
  If[FailureQ[failure], Return[failure]];
  If[Length[stages] =!= Length[limits],
    Return[scalarMomentFailure[
      "ScalarEndpointOrderedRegulatorCoverageMismatch",
      <|"RequestedLimitCount" -> Length[limits],
        "CompletedStageCount" -> Length[stages]|>
    ]]
  ];
  Join[
    KeyDrop[data, {"EvaluationKind", "Expression", "RemainingLimits"}],
    <|"EvaluationKind" -> "ScalarEndpointOrderedRegulators",
      "SourceEvaluation" -> source,
      "Expression" -> current,
      "RemainingLimits" -> {},
      "OrderedRegulatorStages" -> stages,
      "RegulatorExpansionSemantics" ->
        "Each requested Laurent series is completed in the declared order. Poles at a completed regulator center remain as explicit powers of its Laurent shift; an empty RemainingLimits field means the requested expansions were performed, not that poles cancel."
    |>
  ]
];

CompleteScalarEndpointIntegralRegulators[
  source_AnalyticIntegralEvaluationIR
] := Module[{data},
  data = scalarEndpointOrderedRegulatorData[source];
  If[
    FailureQ[data],
    data,
    AnalyticIntegralEvaluationIR[
      {source[[1]], "OrderedRegulatorsExpanded"},
      data
    ]
  ]
];
CompleteScalarEndpointIntegralRegulators[_] :=
  scalarMomentFailure["InvalidScalarEndpointOrderedRegulatorInput"];
