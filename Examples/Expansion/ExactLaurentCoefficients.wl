(* Pure-mathematics acceptance fixture for ExactLaurentCoefficients.

   The user declares only the mathematical local problem: expression,
   expansion variable, center, requested through-order and any branch
   assumptions.  The engine returns exact Laurent/Taylor coefficients and does
   not know about Bare objects, regulators, processes or renormalization. *)

Needs["EFTrix`"];
ClearAll[ExactLaurentCoefficientsExample];

ExactLaurentCoefficientsExample[] := Module[
  {
    gammaPower,rational,logarithm,branchSafe,depthCompensation,
    ambiguousBranch,unsupportedHead,expectedFinite
  },

  gammaPower=ExactLaurentCoefficients[
    Exp[EulerGamma eps] Gamma[-eps] x^eps,
    {eps,0,2},
    Assumptions->x>0
  ];
  If[FailureQ[gammaPower],Return[gammaPower,Module]];
  If[
    gammaPower["LowestPower"]=!=-1 ||
      !TrueQ[Lookup[gammaPower["Coefficients"],-1]===-1] ||
      !TrueQ[
        FullSimplify[
          Lookup[gammaPower["Coefficients"],0]+
            2 EulerGamma+Log[x],
          Assumptions->x>0
        ]===0
      ],
    Return[
      Failure[
        "ExactLaurentGammaPowerMismatch",
        <|"Result"->gammaPower|>
      ],
      Module
    ]
  ];

  rational=ExactLaurentCoefficients[
    (1+2 eps)/(eps^2 (1-eps)),
    {eps,0,2}
  ];
  If[FailureQ[rational],Return[rational,Module]];
  If[
    !And@@Map[
      TrueQ[
        FullSimplify[
          Lookup[rational["Coefficients"],First[#],0]-Last[#]
        ]===0
      ]&,
      {{-2,1},{-1,3},{0,3},{1,3},{2,3}}
    ],
    Return[
      Failure[
        "ExactLaurentRationalMismatch",
        <|"Result"->rational|>
      ],
      Module
    ]
  ];

  logarithm=ExactLaurentCoefficients[
    Log[1+eps],
    {eps,0,3}
  ];
  If[FailureQ[logarithm],Return[logarithm,Module]];
  If[
    !And@@Map[
      TrueQ[
        FullSimplify[
          Lookup[logarithm["Coefficients"],First[#],0]-Last[#]
        ]===0
      ]&,
      {{1,1},{2,-1/2},{3,1/3}}
    ],
    Return[
      Failure[
        "ExactLaurentLogMismatch",
        <|"Result"->logarithm|>
      ],
      Module
    ]
  ];

  branchSafe=ExactLaurentCoefficients[
    Sqrt[a+eps],
    {eps,0,2},
    Assumptions->a>0
  ];
  If[FailureQ[branchSafe],Return[branchSafe,Module]];
  If[
    !TrueQ[
      FullSimplify[
        Lookup[branchSafe["Coefficients"],0]-Sqrt[a],
        Assumptions->a>0
      ]===0
    ] ||
      !TrueQ[
        FullSimplify[
          Lookup[branchSafe["Coefficients"],1]-1/(2 Sqrt[a]),
          Assumptions->a>0
        ]===0
      ] ||
      !TrueQ[
        FullSimplify[
          Lookup[branchSafe["Coefficients"],2]+1/(8 a^(3/2)),
          Assumptions->a>0
        ]===0
      ],
    Return[
      Failure[
        "ExactLaurentBranchSafePowerMismatch",
        <|"Result"->branchSafe|>
      ],
      Module
    ]
  ];

  (* Gamma[-eps]^2 starts at eps^-2.  Requesting only through eps^0 still
     requires the regular Exp[c eps] factor through eps^2.  The user does not
     request that internal depth; the complete-expression exact series supplies
     it automatically. *)
  depthCompensation=ExactLaurentCoefficients[
    Gamma[-eps]^2 Exp[c eps],
    {eps,0,0}
  ];
  If[FailureQ[depthCompensation],
    Return[depthCompensation,Module]
  ];
  expectedFinite=
    c^2/2+2 c EulerGamma+2 EulerGamma^2+Pi^2/6;
  If[
    !TrueQ[
      FullSimplify[
        Lookup[depthCompensation["Coefficients"],0]-expectedFinite
      ]===0
    ],
    Return[
      Failure[
        "ExactLaurentDepthCompensationMismatch",
        <|
          "Result"->depthCompensation,
          "ExpectedFiniteCoefficient"->expectedFinite
        |>
      ],
      Module
    ]
  ];

  ambiguousBranch=ExactLaurentCoefficients[
    Sqrt[a+eps],
    {eps,0,2}
  ];
  If[!FailureQ[ambiguousBranch],
    Return[
      Failure[
        "ExactLaurentAmbiguousBranchAccepted",
        <|"Result"->ambiguousBranch|>
      ],
      Module
    ]
  ];

  unsupportedHead=ExactLaurentCoefficients[
    Sin[eps],
    {eps,0,2}
  ];
  If[!FailureQ[unsupportedHead],
    Return[
      Failure[
        "ExactLaurentUnsupportedHeadAccepted",
        <|"Result"->unsupportedHead|>
      ],
      Module
    ]
  ];

  <|
    "GammaPower"->gammaPower,
    "Rational"->rational,
    "Logarithm"->logarithm,
    "BranchSafePower"->branchSafe,
    "GammaPoleDepthCompensation"->depthCompensation,
    "AmbiguousBranchRejected"->FailureQ[ambiguousBranch],
    "UnsupportedHeadRejected"->FailureQ[unsupportedHead]
  |>
];
