(* Structural validation of an already assembled Bare result; no integration or source reconstruction. *)
ClearAll[ValidateBareMatrixElementIR];

ValidateBareMatrixElementIR[
  object:BareMatrixElementIR[
    "IntegratedBareMatrixElement",
    data_Association
  ]
] := Module[{target},
  If[
    Sort[Keys[data]]=!=
      Sort[
        {
          "Expression",
          "AnalyticContext",
          "BareRegulatorStatus",
          "CalculationTarget"
        }
      ] || !bareAnalyticContextQ[data["AnalyticContext"]],
    Return[
      bareEvaluationFailure[
        "IncompleteBareMatrixElementIR"
      ],
      Module
    ]
  ];

  If[
    data["BareRegulatorStatus"]=!="Retained",
    Return[
      bareEvaluationFailure[
        "BareMatrixElementRegulatorDependenceMustBeRetained"
      ],
      Module
    ]
  ];

  target=data["CalculationTarget"];
  If[
    !AssociationQ[target] ||
      Lookup[target,"Stage",None]=!="Bare" ||
      Lookup[
        target,
        "Renormalization",
        Missing["NotSpecified"]
      ]=!=None,
    Return[
      bareEvaluationFailure[
        "CommonBareCalculationTargetRequired"
      ],
      Module
    ]
  ];

  If[
    !bareAnalyticExpressionQ[data["Expression"],data["AnalyticContext"]],
    Return[
      bareEvaluationFailure[
        "BareMatrixElementContainsUnevaluatedIntegral"
      ],
      Module
    ]
  ];

  object
];

ValidateBareMatrixElementIR[_] :=
  bareEvaluationFailure[
    "InvalidBareMatrixElementIR"
  ];
