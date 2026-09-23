(* Structural validation for source results assembled from exact family reductions and already evaluated masters. *)
ClearAll[ibpSourceEvaluationFailure,ValidateIBPSourceEvaluationIR];
ibpSourceEvaluationFailure[tag_,data_Association:<||>] := Failure[tag,data];

ValidateIBPSourceEvaluationIR[
  object:IBPSourceEvaluationIR[id_,data_Association]
] := Module[{required,expression},
  required={
    "SourceIntegratedExpression","AnalyticDomain"
  };
  If[
    Sort[Keys[data]]=!=Sort[required],
    Return[
      ibpSourceEvaluationFailure[
        "InvalidIBPSourceEvaluationIRData",
        <|
          "MissingKeys"->Complement[required,Keys[data]],
          "UnknownKeys"->Complement[Keys[data],required]
        |>
      ],
      Module
    ]
  ];
  expression=data["SourceIntegratedExpression"];
  If[
    !MatchQ[id,{_,"IBPSourceEvaluation"}] ||
      !ibpReductionExplicitQ[id] ||
      !ListQ[data["AnalyticDomain"]] ||
      !AllTrue[data["AnalyticDomain"],AssociationQ[#] &&
        Sort[Keys[#]]===Sort[{"ConvergenceDomain","KinematicConditions","AnalyticContinuation"}] &] ||
      !analyticExpressionStructureQ[expression] ||
      !FreeQ[data,_Failure|$Failed|$Aborted],
    Return[
      ibpSourceEvaluationFailure[
        "InconsistentIBPSourceEvaluationIR"
      ],
      Module
    ]
  ];
  object
];

ValidateIBPSourceEvaluationIR[_] :=
  ibpSourceEvaluationFailure[
    "InvalidIBPSourceEvaluationIR"
  ];
