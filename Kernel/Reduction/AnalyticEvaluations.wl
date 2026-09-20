(* Generic reconstruction validation for analytic integral evaluation objects.
   This layer owns no integral formula and does not choose a production
   evaluation route.  It only re-invokes the evaluator identified by the source
   data already stored in a completed AnalyticIntegralEvaluationIR and requires
   exact reconstruction of the complete object. *)

ClearAll[analyticEvaluationFailure, ValidateAnalyticIntegralEvaluationIR];

analyticEvaluationFailure[tag_, data_Association : <||>] := Failure[tag, data];

ValidateAnalyticIntegralEvaluationIR[
  object : AnalyticIntegralEvaluationIR[_, data_Association]
] := Module[{rebuilt},
  rebuilt = Which[
    Lookup[data,"EvaluationKind",None] === "ZeroVariableIntegral" && KeyExistsQ[data,"SourceTask"],
      EvaluateZeroVariableIntegral[data["SourceTask"]],
    Lookup[data,"EvaluationKind",None] === "SingleCutLaplaceExact" &&
        ContainsAll[Keys[data],{"SourceKernel","Requirements"}],
      EvaluateSingleCutLaplaceIntegral[data["SourceKernel"],data["Requirements"]],
    Lookup[data,"EvaluationKind",None] === "TwoRealLaplaceExact" &&
        ContainsAll[Keys[data],{"SourceKernels","Requirements"}],
      ReduceTwoCutUnitEndpointLaplaceIntegral[
        data["SourceKernels"],
        data["Requirements"]
      ],
    Lookup[data, "EvaluationKind", None] === "LinearityOfDomainScaling" &&
        ContainsAll[Keys[data], {"SourceTask", "Actions"}],
      EvaluateDomainScalingIntegral[data["SourceTask"], data["Actions"]],
    Lookup[data, "EvaluationKind", None] === "HomogeneousDomainScalingZero" &&
        ContainsAll[Keys[data], {"SourceTask", "Action"}],
      EvaluateDomainScalingIntegral[data["SourceTask"], data["Action"]],
    Lookup[data, "EvaluationKind", None] === "NullPlaneScalingZero" &&
        KeyExistsQ[data, "SourceTask"],
      EvaluateNullPlaneScalingIntegral[data["SourceTask"]],
    Lookup[data, "EvaluationKind", None] === "ScalarEndpointMeromorphicSum" &&
        ContainsAll[Keys[data], {"SourceScalarEndpoints", "Requirements"}],
      EvaluateScalarEndpointIntegrals[
        data["SourceScalarEndpoints"], data["Requirements"]
      ],
    MemberQ[
        {"OneLoopNullScaleZero", "OneLoopScalelessVolumeZero"},
        Lookup[data, "EvaluationKind", None]
      ] && KeyExistsQ[data, "SourceTask"],
      EvaluateOneLoopNullScaleIntegral[data["SourceTask"]],
    ContainsAll[Keys[data], {"Problem", "Integral", "Requirements"}],
      EvaluateOneLoopEulerIntegral[
        data["Problem"], data["Integral"], data["Requirements"]
      ],
    True,
      Return[analyticEvaluationFailure[
        "IncompleteAnalyticIntegralEvaluationIR"
      ], Module]
  ];
  If[FailureQ[rebuilt], Return[rebuilt, Module]];
  If[
    SameQ[object, rebuilt],
    object,
    analyticEvaluationFailure[
      "AnalyticIntegralEvaluationReconstructionMismatch"
    ]
  ]
];

ValidateAnalyticIntegralEvaluationIR[_] := analyticEvaluationFailure[
  "InvalidAnalyticIntegralEvaluationIR"
];
