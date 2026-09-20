(* Exact integrated-bare reduction of a supplied source collection. Graph
   enumeration and field rules do not enter this layer. The currently completed
   scope is zero-variable sources, homogeneous/scaleless virtual sources, and
   one-real-emission sources with at most one null-transfer virtual loop.
   Regulator limits and series expansions are deliberately outside this stage.
   Two-real-emission sources in the current unit-transverse endpoint family
   are integrated at generic regulator parameters into exact hypergeometric
   and Kampé de Fériet functions. *)
ClearAll[EvaluateLaplaceIntegralCollection];

EvaluateLaplaceIntegralCollection[
  tasks_List,
  frame_Association,
  requirements_Association
] := Catch[Module[
  {
    check,basis,actions,evaluations={},twoRealSources={},scalar,integrated,
    evaluation
  },
  check[value_,stage_] := If[
    !FreeQ[value,_Failure|$Failed|$Aborted],
    Throw[
      Failure[
        "BareIntegralCollectionReductionFailed",
        <|"Stage"->stage,"Cause"->value|>
      ],
      laplaceCollectionReductionTag
    ],
    value
  ];
  If[
    tasks==={} ||
      !AllTrue[tasks,MatchQ[#,_IntegralTaskIR]&] ||
      !DuplicateFreeQ[First/@tasks],
    Return[
      Failure["NonemptyDistinctIntegralSourceCollectionRequired",<||>],
      Module
    ]
  ];
  check[ValidateIntegralTaskIR/@tasks,"SourceValidation"];
  check[bareSourceCollectionCheck[tasks],"BareSourceBoundary"];
  basis=check[phaseSpaceLightConeBasisData[frame],"Frame"];
  actions={
    <|"Kind"->"Dilation"|>,
    <|
      "Kind"->"NullAnisotropicScaling",
      "Basis"->frame,
      "FixedDirection"->basis["ProjectionDirection"]
    |>,
    <|
      "Kind"->"NullAnisotropicScaling",
      "Basis"->frame,
      "FixedDirection"->basis["ConjugateDirection"]
    |>
  };

  Do[
    Which[
      task[[2,"Integration","Variables"]]==={},
        evaluation=check[
          EvaluateZeroVariableIntegral[task],
          "ZeroVariableIntegral"
        ];
        AppendTo[evaluations,evaluation],

      task[[2,"Cut","Particles"]]==={},
        evaluation=check[
          EvaluateDomainScalingIntegral[task,actions],
          "FullVirtualHomogeneity"
        ];
        AppendTo[evaluations,evaluation],

      True,
        scalar=check[
          BuildLightConeScalarKernel[task,frame],
          "ScalarCoordinates"
        ];
        Which[
          scalar[[2,"CutCount"]]===2 && scalar[[2,"LoopCount"]]===0,
            AppendTo[twoRealSources,scalar],

          scalar[[2,"CutCount"]]===1 &&
            MemberQ[{0,1},scalar[[2,"LoopCount"]]],
            If[
              scalar[[2,"LoopCount"]]===1,
              scalar=check[
                ReduceNullEikonalLoop[scalar],
                "VirtualLoopIntegration"
              ]
            ];
            integrated=check[
              EvaluateSingleCutLaplaceIntegral[scalar,requirements],
              "ExactOneRealBareIntegration"
            ];
            AppendTo[evaluations,integrated],

          True,
            Throw[
              Failure[
                "UnsupportedBareIntegralCollectionDomain",
                <|"SourceTask"->task|>
              ],
              laplaceCollectionReductionTag
            ]
        ]
    ],
    {task,tasks}
  ];

  If[
    twoRealSources=!={},
    evaluation=check[
      ReduceTwoCutUnitEndpointLaplaceIntegral[
        twoRealSources,
        requirements
      ],
      "ExactTwoRealBareIntegration"
    ];
    AppendTo[evaluations,evaluation]
  ];

  check[
    AssembleBareMatrixElement[tasks,evaluations],
    "CompleteIntegratedBareMatrixElement"
  ]
],laplaceCollectionReductionTag];

EvaluateLaplaceIntegralCollection[___] :=
  Failure["IntegralSourcesFrameAndBareRequirementsRequired",<||>];
