(* Continue an already reduced source when newly available mathematical
   capabilities can evaluate at least one of its remaining masters. The Kira
   reductions and completed master values are reused exactly. *)

ClearAll[
  ibpSourceMasterEvaluationPrepare,
  ibpSourceMasterEvaluationEvaluate
];

DefineIntegralReduction["IBPSourceMasterEvaluation", <|
  "Input" -> IBPSourceEvaluationRemainderIR,
  "Priority" -> 50,
  "Prepare" -> ibpSourceMasterEvaluationPrepare,
  "Evaluate" -> ibpSourceMasterEvaluationEvaluate
|>];

ibpSourceMasterEvaluationPrepare[
  input_IBPSourceEvaluationRemainderIR,
  context_Association
] := Module[
  {validated, data, previous, updated, failure, remainder},
  validated = ValidateIBPSourceEvaluationRemainderIR[input];
  If[FailureQ[validated], Return[validated, Module]];
  data = validated[[2]];
  previous = data["MasterResults"];
  updated = Map[
    If[MatchQ[#, _IBPMasterEvaluationRemainderIR],
      EvaluateIBPMasters[
        #,
        KeyTake[context, {"IBPBackend", "AnalyticBackend"}]
      ],
      #
    ] &,
    previous
  ];
  failure = SelectFirst[updated, FailureQ, None];
  If[FailureQ[failure], Return[failure, Module]];
  If[updated === previous, Return[None, Module]];
  If[! FreeQ[updated, _IBPMasterEvaluationRemainderIR, {1}],
    remainder = IBPSourceEvaluationRemainderIR[
      validated[[1]],
      Join[data, <|"MasterResults" -> updated|>]
    ];
    remainder = ValidateIBPSourceEvaluationRemainderIR[remainder];
    If[FailureQ[remainder], Return[remainder, Module]];
    Return[<|"Remainder" -> remainder|>, Module]
  ];
  <|"Remainder" -> validated, "MasterResults" -> updated|>
];

ibpSourceMasterEvaluationEvaluate[prepared_Association] := Module[
  {remainder, data},
  remainder = prepared["Remainder"];
  If[! KeyExistsQ[prepared, "MasterResults"],
    Return[IntegralReductionRemainder[remainder], Module]
  ];
  data = remainder[[2]];
  ibpFinishSourceEvaluation[
    data["Projection"],
    data["Reductions"],
    prepared["MasterResults"],
    data["RemainingIntegralData"]
  ]
];
