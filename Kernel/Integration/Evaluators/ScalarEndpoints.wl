(* Source-aware analytic evaluation of a finite collection of scalar endpoint
   integrals at generic regulator parameters. The Bare result retains all
   regulator dependence and performs no regulator limit or Laurent expansion. *)
ClearAll[
  scalarEndpointPrescribedFactorQ,
  scalarEndpointOrdinaryPoleLimit,
  scalarEndpointBareRegulatorData,
  scalarEndpointLocalConvergenceCertificate,
  scalarEndpointPoleBoundaryCertificate,
  scalarEndpointOrdinarySources,
  scalarEndpointIntegralData,
  EvaluateScalarEndpointIntegrals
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

scalarEndpointBareRegulatorData[
  source_ScalarEndpointParameterizationIR
] := Module[
  {regulators,expressions,symbols,declarations,declarationExpressions,parameterSymbols},
  regulators=source[[2,"RegulatorParameters"]];
  expressions=IRScalarParameterExpression/@regulators;
  If[
    !AllTrue[expressions,MatchQ[#,IRScalar[_Symbol]]&],
    Return[
      scalarMomentFailure[
        "ScalarEndpointSymbolicRegulatorParametersRequired",
        <|"Regulators"->regulators,"Expressions"->expressions|>
      ]
    ]
  ];
  symbols=DeleteDuplicates[(#[[1]]&)/@expressions];
  declarations=DeleteDuplicates@Cases[
    source[[2,"AnalyticContext","Parameters"]],
    parameter_IRScalarParameter:>parameter,
    Infinity
  ];
  declarationExpressions=IRScalarParameterExpression/@declarations;
  parameterSymbols=DeleteDuplicates@Cases[
    declarationExpressions,
    IRScalar[s_Symbol]:>s,
    {1}
  ];
  <|"Symbols"->symbols,"ParameterSymbols"->parameterSymbols|>

];

scalarEndpointLocalConvergenceCertificate[
  ordinaryTerm_, variable_Symbol,
  source_ScalarEndpointParameterizationIR, regulatorData_Association,
  extraAssumptions_List
] := Module[
  {regulatorSymbols,sourceAssumptions,assumptions,
   branches,failure,endpointRecords,backgroundAssumptions,local,suppressed,
   conditions,branchDomainConditions,domain,domainConditions,
   parameterSymbols,activeSymbols,continuationAssumptions,activePhysicalAssumptions},
  regulatorSymbols=regulatorData["Symbols"];
  parameterSymbols=regulatorData["ParameterSymbols"];
  sourceAssumptions=source[[2,"Assumptions"]];
  If[!ListQ[sourceAssumptions],
    Return[scalarMomentFailure["ScalarEndpointInitialAssumptionsRequired"]]
  ];
  sourceAssumptions=Select[
    Join[
      sourceAssumptions,
      source[[2,"BindingAssumptions"]]
    ],
    FreeQ[#,variable]&
  ];
  assumptions=And@@Join[sourceAssumptions,extraAssumptions];
  branches=endpointRadialBranches[
    ordinaryTerm,variable,Join[sourceAssumptions,extraAssumptions]
  ];
  If[FailureQ[branches],Return[branches]];
  branchDomainConditions=DeleteDuplicates@Flatten[
    Lookup[branches,"InitialDomainConditions",{}],
    1
  ];
  If[branches==={},
    Return[<|
      "Status"->"Accepted",
      "OrdinaryTerm"->ordinaryTerm,
      "EndpointDomains"->{
        <|"Endpoint"->0,"Status"->"ExactZero"|>,
        <|"Endpoint"->1,"Status"->"ExactZero"|>
      },
      "BranchData"->{},
      "RegulatorSymbols"->regulatorSymbols
    |>]
  ];
  endpointRecords=Map[
    Function[endpoint,
      Catch[
        local=Select[
          branches,
          Lookup[#,"Endpoint",Missing["NotSpecified"]]===endpoint&
        ];
        suppressed=Select[
          branches,
          Lookup[#,"Endpoint",Missing["NotSpecified"]]===1-endpoint &&
            Lookup[#,"OppositeEndpointBehavior",None]===
              "LargeArgumentExponentiallySuppressed"&
        ];
        If[local==={}&&suppressed=!={},
          Throw[
            <|"Endpoint"->endpoint,
              "Status"->"ExponentiallySuppressed",
              "WitnessBranches"->suppressed|>,
            scalarEndpointLocalRecordTag
          ]
        ];
        If[local==={},
          Throw[
            scalarMomentFailure[
              "ScalarEndpointLocalConvergenceBranchMissing",
              <|"Endpoint"->endpoint,"Branches"->branches|>
            ],
            scalarEndpointLocalRecordTag
          ]
        ];
        conditions=(Re[#["Power"]]>-1&)/@local;
        activeSymbols=Select[
          parameterSymbols,
          !FreeQ[
            {conditions,branchDomainConditions},
            #
          ]&
        ];
        activePhysicalAssumptions=If[
          activeSymbols==={},
          {},
          Select[
            Join[sourceAssumptions,extraAssumptions],
            !FreeQ[#,Alternatives@@activeSymbols]&
          ]
        ];
        continuationAssumptions=If[
          activeSymbols==={},
          Join[sourceAssumptions,extraAssumptions],
          Select[
            Join[sourceAssumptions,extraAssumptions],
            FreeQ[#,Alternatives@@activeSymbols]&
          ]
        ];
        backgroundAssumptions=continuationAssumptions;
        domainConditions=And@@Join[
          continuationAssumptions,
          branchDomainConditions,
          conditions
        ];
        domain=Quiet@Check[
          If[
            activeSymbols==={},
            FullSimplify[domainConditions],
            Reduce[domainConditions,activeSymbols,Reals]
          ],
          $Failed
        ];
        If[domain===$Failed||SameQ[domain,False],
          scalarMomentFailure[
            "ScalarEndpointLocalAbsoluteConvergenceDomainUnproven",
            <|"Endpoint"->endpoint,
              "Conditions"->conditions,
              "BranchInitialDomainConditions"->branchDomainConditions,
              "BackgroundAssumptions"->backgroundAssumptions,
              "RegulatorSymbols"->regulatorSymbols,
              "ContinuationSymbols"->activeSymbols,
              "PhysicalAssumptionsRemovedForInitialDomain"->
                activePhysicalAssumptions,
              "ReducedDomain"->domain|>
          ],
          <|"Endpoint"->endpoint,
            "Status"->"LocalAbsoluteConvergenceDomain",
            "Conditions"->conditions,
            "ContinuationSymbols"->activeSymbols,
            "PhysicalAssumptionsRemovedForInitialDomain"->
              activePhysicalAssumptions,
            "ReducedDomain"->domain,
            "WitnessBranches"->local|>
        ],
        scalarEndpointLocalRecordTag
      ]
    ],
    {0,1}
  ];
  failure=SelectFirst[endpointRecords,FailureQ,Missing["NotFound"]];
  If[FailureQ[failure],Return[failure]];
  <|
    "Status"->"Accepted",
    "OrdinaryTerm"->ordinaryTerm,
    "EndpointDomains"->endpointRecords,
    "BranchData"->branches,
    "BranchInitialDomainConditions"->branchDomainConditions,
    "RegulatorSymbols"->regulatorSymbols,
    "DeclaredParameterSymbols"->parameterSymbols,
    "ClassificationAssumptions"->sourceAssumptions,
    "MeromorphicContinuationSemantics"->
      "Each endpoint is first defined on a nonempty ordinary-convergence domain in the declared scalar parameters that actually occur in its local power conditions. Physical assumptions on those active continuation variables are not imposed on that initial domain; the exact analytic result is then meromorphically continued to the declared physical parameter domain. Assumptions on inactive kinematic quantities remain in force."
  |>
];

scalarEndpointPoleBoundaryCertificate[
  expression_, variable_Symbol,
  source_ScalarEndpointParameterizationIR, regulatorData_Association,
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
        {0, Infinity}];
      unsupportedPoles = Cases[
        term,
        item : IRPower[
          IRTensor[
            "EikonalScalarDenominator", {},
            {IRScalar[_], _IRPolePrescription}, _Association
          ], _
        ] /; ! scalarEndpointPrescribedFactorQ[item] :> item,
        {0, Infinity}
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
        ordinaryTerm, variable, source, regulatorData, extraAssumptions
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
   convert, expressions = {}, certificate, expression, regulatorData,
   currentVariable, values, normalized, bindings, radialObjects},
  variables = Lookup[sources[[All,2]], "Parameter"];
  If[Keys[requirements] =!= {"KinematicAssumptions"} ||
      ! ListQ[requirements["KinematicAssumptions"]],
    Return[scalarMomentFailure["ScalarEndpointKinematicRequirementsRequired"]]];
  extra = requirements["KinematicAssumptions"];
  If[! AllTrue[variables, FreeQ[extra, #] &],
    Return[scalarMomentFailure["ScalarEndpointAssumptionsCannotRestrictIntegrationVariable"]]];
  declarations=DeleteDuplicates@Flatten[
    Join[#[[2,"ParameterAssumptions"]],#[[2,"BindingAssumptions"]]]&/@sources,1];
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
    expression = sources[[i,2,"Integral",3]];
    regulatorData=scalarEndpointBareRegulatorData[sources[[i]]];
    If[FailureQ[regulatorData],Throw[regulatorData]];
    certificate = scalarEndpointPoleBoundaryCertificate[
      expression,
      currentVariable,
      sources[[i]],
      regulatorData,
      assumptions,
      extra
    ];
    If[FailureQ[certificate], Throw[certificate]];
    AppendTo[expressions, convert[certificate["OrdinaryExpression"]]];
    certificate=.;expression=.;regulatorData=.,
    {i,Length[sources]}]; expressions];
  If[FailureQ[values],Return[values]];
  bindings = MapIndexed[scalarEndpointFrozen[First[#2]] -> #1 &,frozen];
  assumptions = assumptions /. Reverse /@ bindings;
  radialObjects = Cases[bindings,Rule[s_,_IRTransverseRadius]:>s];
  If[! AllTrue[radialObjects,scalarMomentPositiveQ[#,assumptions]&],
    Return[scalarMomentFailure["ScalarEndpointPositiveRadiusBranchRequired",
      <|"ScalarBindings"->bindings|>]]];
  normalized = MapThread[Function[{e,x},
    Module[{r,k,c,expanded},
      r = e /. (BesselK[n_,z_]) :> BesselK[n,scalarMomentSimplify[z,assumptions && 0<x<1]];
      k = DeleteDuplicates[Cases[r,_BesselK,{0,Infinity}]];
      expanded=If[k==={},r,Expand[r]];
      c = (scalarMomentSimplify[Cancel[Together[Coefficient[expanded,#]]],
        assumptions && 0<x<1]&) /@ k;
      Total[MapThread[Times,{c,k}]] + scalarMomentSimplify[
        Cancel[Together[r/.Thread[k->ConstantArray[0,Length[k]]]]],assumptions && 0<x<1]]],
    {values,variables}];
  <|"Expressions"->normalized,"Variables"->variables,"Assumptions"->assumptions,
    "ScalarBindings"->bindings|>
];

scalarEndpointIntegralData[sources_List,requirements_Association] := Module[
  {validated, sourceBindings, identities, targets, converted, evaluated, bindings, value, context},
  If[sources === {} || ! AllTrue[sources,MatchQ[#,_ScalarEndpointParameterizationIR]&],
    Return[scalarMomentFailure["ScalarEndpointSourceListRequired"]]];
  validated = ValidateScalarEndpointParameterizationIR /@ sources;
  If[AnyTrue[validated,FailureQ],Return[SelectFirst[validated,FailureQ]]];
  sourceBindings=Lookup[sources[[All,2]],"SourceBinding"];
  identities=Lookup[sourceBindings,"ID"];
  targets = Lookup[sources[[All,2]],"CalculationTarget"];
  If[! DuplicateFreeQ[identities] || Length[DeleteDuplicates[targets]]=!=1,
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
  context=bareMergeAnalyticContexts[Append[Lookup[sources[[All,2]],"AnalyticContext"],
    bareAnalyticContext[{},{},{converted["Assumptions"]/.bindings},
      {"Positive real transverse radius; powers use the real logarithm on positive bases. Endpoint moments are continued meromorphically to the declared parameter domain, retaining regulator poles."},{}]]];
  If[FailureQ[context],Return[context]];
  <|"EvaluationKind"->"ScalarEndpointMeromorphicSum",
    "Sources"->sourceBindings,
    "Expression"->value,
    "AnalyticContext"->context,
    "BareRegulatorStatus"->"Retained",
    "CalculationTarget"->First[targets]|>
];

EvaluateScalarEndpointIntegrals[sources_List,requirements_Association] := Module[{data},
  data=scalarEndpointIntegralData[sources,requirements];
  If[FailureQ[data],data,BareIntegralEvaluationIR[
    {sources[[All,1]],"ScalarEndpointMeromorphicSum"},data]]
];
EvaluateScalarEndpointIntegrals[_,_] := scalarMomentFailure["InvalidScalarEndpointIntegralInput"];
