(* Exact source coverage and arithmetic at the integrated bare boundary. This
   module selects no integration method and performs no regulator limit,
   asymptotic expansion, Laurent expansion, subtraction or renormalization.
   Completeness means that every supplied current bare source task is covered
   exactly once by a fully integrated regulator-dependent contribution. *)
ClearAll[
  EvaluateZeroVariableIntegral,
  integralEvaluationSourceTasks,
  integralCollectionSourceTasks,
  bareIntegratedExpressionQ,
  bareSourceCollectionCheck,
  bareIntegralEvaluationQ,
  bareMatrixElementData,
  AnalyticEvaluationSources,
  BareMatrixElementSources,
  AssembleBareMatrixElement,
  ValidateBareMatrixElementIR
];

EvaluateZeroVariableIntegral[task:IntegralTaskIR[id_,d_Association]] := Module[
  {validation,expr},
  validation=ValidateIntegralTaskIR[task];
  If[FailureQ[validation],Return[validation,Module]];
  If[
    d["Integration"]["Variables"]=!={} ||
      d["Integration"]["DeclaredSubintegrals"]=!={} ||
      d["Cut"]["Particles"]=!={} ||
      d["Integration"]["SupportFactors"]=!={},
    Return[
      analyticEvaluationFailure[
        "NoIntegrationVariablesOrUnresolvedDistributionsRequired"
      ],
      Module
    ]
  ];
  expr=coefficientDomainToOrdinary[d["Expression"]];
  If[
    !bareIntegratedExpressionQ[expr] ||
      !FreeQ[
        expr,
        _IRMomentum | _IRDeclaredIntegral | _IRIndex | _IRTensor |
          _IRPlusDistribution
      ],
    Return[
      analyticEvaluationFailure["ExplicitScalarZeroVariableKernelRequired"],
      Module
    ]
  ];
  AnalyticIntegralEvaluationIR[
    {id,"ZeroVariable"},
    <|
      "EvaluationKind"->"ZeroVariableIntegral",
      "SourceTask"->task,
      "Expression"->IRScalar[expr],
      "BareRegulatorStatus"->"Retained",
      "ContributionIdentity"->d["ContributionIdentity"],
      "CalculationTarget"->d["CalculationTarget"],
      "Derivation"-><|
        "ExactScalar"->expr,
        "RegulatorTreatment"->
          "No regulator limit or expansion is performed at the bare boundary."
      |>
    |>
  ]
];
EvaluateZeroVariableIntegral[___] :=
  analyticEvaluationFailure["ExplicitIntegralTaskRequired"];

integralEvaluationSourceTasks[
  AnalyticIntegralEvaluationIR[_,d_Association]
] := Switch[
  Lookup[d,"EvaluationKind",None],
  "ZeroVariableIntegral" |
    "HomogeneousDomainScalingZero" |
    "LinearityOfDomainScaling" |
    "NullPlaneScalingZero" |
    "OneLoopNullScaleZero" |
    "OneLoopScalelessVolumeZero",
      {d["SourceTask"]},
  "SingleCutLaplaceExact",
      {laplaceCutSourceTask[d["SourceKernel"]]},
  "TwoRealLaplaceExact",
      (#[[2,"SourceTask"]]&) /@ d["SourceKernels"],
  "ScalarEndpointMeromorphicSum",
      (#[[2,"SourceRadialReduction",2,"SourceFourierReduction",2,
          "SourceParameterization",2,"SourceTask"]]&) /@
        d["SourceScalarEndpoints"],
  _,
      analyticEvaluationFailure[
        "ExplicitEvaluationSourceReconstructionRequired",
        <|"Kind"->Lookup[d,"EvaluationKind",None]|>
      ]
];

(* Reconstruct source order only from retained evaluation chains. No source is
   recovered from disk, hashes, success labels, or an expanded descendant. *)
integralCollectionSourceTasks[data_Association] := Module[
  {sources,ids,order,permutation},
  If[
    !ListQ[Lookup[data,"Evaluations",None]] ||
      !AssociationQ[Lookup[data,"Derivation",None]],
    Return[analyticEvaluationFailure["CollectionEvaluationEvidenceRequired"]]
  ];
  sources=integralEvaluationSourceTasks/@data["Evaluations"];
  If[!FreeQ[sources,_Failure] || !AllTrue[sources,ListQ],
    Return[analyticEvaluationFailure["CollectionSourceChainsIncomplete"]]
  ];
  sources=Flatten[sources,1];
  ids=First/@sources;
  order=Lookup[data["Derivation"],"SourceIDs",None];
  If[
    !ListQ[order] ||
      !DuplicateFreeQ[ids] ||
      !DuplicateFreeQ[order] ||
      Sort[order]=!=Sort[ids],
    Return[analyticEvaluationFailure["CollectionSourceOrderMismatch"]]
  ];
  permutation=First@FirstPosition[ids,#,{},{1}]&/@order;
  sources[[permutation]]
];

AnalyticEvaluationSources[e_AnalyticIntegralEvaluationIR] :=
  integralEvaluationSourceTasks[e];
AnalyticEvaluationSources[___] :=
  analyticEvaluationFailure["AnalyticEvaluationRequired"];

(* Only exact completed mathematics may cross this boundary. A special
   function with an explicit definition is not an unevaluated integral. *)
bareIntegratedExpressionQ[expression_] := FreeQ[
  expression,
  _IRDeclaredIntegral | _IRIteratedIntegral | _IBPIntegralIR | _Integrate |
    _Inactive | _Series | _SeriesData | _SeriesCoefficient | _Limit |
    _Failure | _Missing | $Failed | $Aborted | Indeterminate | _DirectedInfinity | _Real
];

(* Validate the target before doing any integration. Completeness of graph
   enumeration remains the source builder's obligation, not a list heuristic. *)
bareSourceCollectionCheck[tasks_List] := Module[{targets, problems, metadata, orders},
  targets = #[[2,"CalculationTarget"]] & /@ tasks;
  If[tasks === {} || !SameQ@@targets ||
      Lookup[First[targets],"Stage",None] =!= "Bare" ||
      Lookup[First[targets],"Renormalization",Missing["NotSpecified"]] =!= None,
    Return[analyticEvaluationFailure["CommonBareCalculationTargetRequired"]]
  ];
  metadata = #[[2,"ContributionIdentity","ContributionMetadata"]] & /@ tasks;
  If[! AllTrue[tasks, #[[2,"RegionExpansion"]] === None &] ||
      ! AllTrue[metadata, Lookup[#, "SubtractionRegion", None] === "None" &],
    Return[analyticEvaluationFailure["UnsubtractedBareSourcesRequired"]]
  ];
  orders = Lookup[metadata, "PerturbativeOrder", None];
  If[! AllTrue[orders, AssociationQ] || !SameQ@@(KeySort /@ orders),
    Return[analyticEvaluationFailure["CommonBarePerturbativeOrderRequired"]]
  ];
  problems = #[[2,"ContributionIdentity","ProblemID"]] & /@ tasks;
  If[! SameQ@@problems,
    Return[analyticEvaluationFailure["CommonBareSourceProblemRequired"]]
  ];
  True
];

bareIntegralEvaluationQ[
  AnalyticIntegralEvaluationIR[_,d_Association]
] := Lookup[d,"BareRegulatorStatus",None] === "Retained" &&
  MatchQ[Lookup[d,"CalculationTarget",None],_Association] &&
  Lookup[d["CalculationTarget"],"Stage",None] === "Bare" &&
  Lookup[d["CalculationTarget"],"Renormalization",Missing["NotSpecified"]] === None &&
  KeyExistsQ[d,"Expression"] &&
  bareIntegratedExpressionQ[d["Expression"]];
bareIntegralEvaluationQ[_] := False;

bareMatrixElementData[tasks_List,evaluations_List] := Module[
  {
    validated,sourceLists,sources,inputIDs,resultIDs,permutation,result,
    identities,targets
  },
  If[
    tasks==={} || evaluations==={} ||
      !AllTrue[tasks,MatchQ[#,_IntegralTaskIR]&] ||
      !AllTrue[evaluations,MatchQ[#,_AnalyticIntegralEvaluationIR]&],
    Return[
      analyticEvaluationFailure[
        "NonemptyExplicitTaskAndEvaluationListsRequired"
      ],
      Module
    ]
  ];
  validated=ValidateIntegralTaskIR/@tasks;
  If[!FreeQ[validated,_Failure],
    Return[FirstCase[validated,f_Failure:>f],Module]
  ];
  validated=bareSourceCollectionCheck[tasks];
  If[FailureQ[validated],Return[validated,Module]];
  inputIDs=First/@tasks;
  If[!DuplicateFreeQ[inputIDs],
    Return[analyticEvaluationFailure["DuplicateCollectionInputIdentity"],Module]
  ];
  sourceLists=integralEvaluationSourceTasks/@evaluations;
  If[!FreeQ[sourceLists,_Failure] || !AllTrue[sourceLists,ListQ],
    Return[
      analyticEvaluationFailure[
        "IntegralEvaluationSourcesUnresolved",
        <|"Sources"->sourceLists|>
      ],
      Module
    ]
  ];
  sources=Flatten[sourceLists,1];
  resultIDs=First/@sources;
  If[
    !DuplicateFreeQ[resultIDs] ||
      Length[resultIDs]=!=Length[inputIDs] ||
      Sort[resultIDs]=!=Sort[inputIDs],
    Return[
      analyticEvaluationFailure[
        "IntegralCollectionCoverageMismatch",
        <|"ExpectedIDs"->inputIDs,"EvaluatedIDs"->resultIDs|>
      ],
      Module
    ]
  ];
  permutation=
    First@FirstPosition[resultIDs,#,Missing["NotFound"],{1}]&/@inputIDs;
  If[sources[[permutation]]=!=tasks,
    Return[
      analyticEvaluationFailure[
        "IntegralCollectionSourceContentMismatch"
      ],
      Module
    ]
  ];
  validated=ValidateAnalyticIntegralEvaluationIR/@evaluations;
  If[!FreeQ[validated,_Failure],
    Return[FirstCase[validated,f_Failure:>f],Module]
  ];
  If[!AllTrue[evaluations,bareIntegralEvaluationQ],
    Return[
      analyticEvaluationFailure[
        "IntegratedBareContributionRequired",
        <|
          "EvaluationKinds"->
            (Lookup[#[[2]],"EvaluationKind",None]&/@evaluations)
        |>
      ],
      Module
    ]
  ];
  targets=#[[2,"CalculationTarget"]]&/@tasks;
  If[
    !SameQ@@targets ||
      Lookup[First[targets],"Stage",None]=!="Bare" ||
      Lookup[First[targets],"Renormalization",Missing["NotSpecified"]]=!=None,
    Return[
      analyticEvaluationFailure[
        "CommonBareCalculationTargetRequired"
      ],
      Module
    ]
  ];
  result=canonicalizeIR[IRSum[#[[2,"Expression"]]&/@evaluations]];
  If[
    !bareIntegratedExpressionQ[result],
    Return[
      analyticEvaluationFailure[
        "BareMatrixElementContainsUnevaluatedIntegral"
      ],
      Module
    ]
  ];
  identities=#[[2,"ContributionIdentity"]]&/@tasks;
  <|
    "Evaluations"->evaluations,
    "Expression"->result,
    "BareRegulatorStatus"->"Retained",
    "ContributionIdentity"-><|"SourceIdentities"->identities|>,
    "CalculationTarget"->First[targets],
    "Derivation"-><|
      "SourceCoverage"->
        "Exact one-to-one identity and full source-content matching; every supplied bare source is integrated exactly once.",
      "SourceIDs"->inputIDs,
      "EvaluationSourceIDs"->resultIDs,
      "SourcePermutation"->permutation,
      "BareBoundary"->
        "All integrations are complete. Regulator dependence and meromorphic poles are retained exactly; no regulator limit, asymptotic/Laurent expansion, subtraction or renormalization is part of this object.",
      "Scope"->
        "Completeness is established for the supplied current integral-task list. The caller must construct that list from the complete current graph/cut/realization enumeration."
    |>
  |>
];

AssembleBareMatrixElement[tasks_List,evaluations_List] := Module[{data},
  data=bareMatrixElementData[tasks,evaluations];
  If[
    FailureQ[data],
    data,
    BareMatrixElementIR[
      {First/@tasks,"IntegratedBareMatrixElement"},
      data
    ]
  ]
];
AssembleBareMatrixElement[___] :=
  analyticEvaluationFailure["TaskAndEvaluationListsRequired"];

BareMatrixElementSources[
  object:BareMatrixElementIR[_,data_Association]
] := Module[{validated,sources},
  validated=ValidateBareMatrixElementIR[object];
  If[FailureQ[validated],Return[validated,Module]];
  sources=integralCollectionSourceTasks[data];
  sources
];
BareMatrixElementSources[___] :=
  analyticEvaluationFailure["BareMatrixElementRequired"];

ValidateBareMatrixElementIR[
  object:BareMatrixElementIR[_,data_Association]
] := Module[{sources,rebuilt},
  If[
    !ContainsAll[
      Keys[data],
      {
        "Evaluations","Expression","BareRegulatorStatus",
        "ContributionIdentity","CalculationTarget","Derivation"
      }
    ],
    Return[
      analyticEvaluationFailure[
        "IncompleteBareMatrixElementIR"
      ],
      Module
    ]
  ];
  If[data["BareRegulatorStatus"] =!= "Retained",
    Return[
      analyticEvaluationFailure[
        "BareMatrixElementRegulatorDependenceMustBeRetained"
      ],
      Module
    ]
  ];
  sources=integralCollectionSourceTasks[data];
  If[FailureQ[sources],Return[sources,Module]];
  rebuilt=AssembleBareMatrixElement[sources,data["Evaluations"]];
  If[
    FailureQ[rebuilt],
    rebuilt,
    If[
      SameQ[object,rebuilt],
      object,
      analyticEvaluationFailure[
        "BareMatrixElementReconstructionMismatch"
      ]
    ]
  ]
];
ValidateBareMatrixElementIR[_] :=
  analyticEvaluationFailure["InvalidBareMatrixElementIR"];
