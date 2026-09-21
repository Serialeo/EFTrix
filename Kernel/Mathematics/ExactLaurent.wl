(* Exact finite local Laurent/Taylor coefficient extraction for a deliberately
   bounded analytic class.

   The engine is pure mathematics.  It does not know about Bare objects,
   regulators, processes, counterterms or operator bases.  It validates that
   every variable-dependent node belongs to the supported class and that local
   branch data are sufficient, then asks the Wolfram kernel for the exact
   finite Series of the complete validated expression.  The public result is a
   deterministic coefficient map rather than a SeriesData object. *)

ClearAll[
  exactLaurentFailure,
  exactLaurentAssumptions,
  exactLaurentDecision,
  exactLaurentLocalValue,
  exactLaurentFiniteLocalValueQ,
  exactLaurentPositiveLocalValueQ,
  exactLaurentValidateExpression,
  exactLaurentSeriesTerms,
  exactLaurentReconstruct,
  ExactLaurentCoefficients
];

Options[ExactLaurentCoefficients]={Assumptions->True};

exactLaurentFailure[tag_,data_:<||>] := Failure[tag,data];

exactLaurentAssumptions[value_] := Which[
  value===True,True,
  value===False,False,
  ListQ[value],And@@value,
  True,value
];

exactLaurentDecision[relation_,assumptions_] := TrueQ[
  Quiet@Check[
    FullSimplify[relation,Assumptions->assumptions],
    False
  ]
];

exactLaurentLocalValue[expression_,variable_Symbol,center_,assumptions_] :=
  Quiet@Check[
    FullSimplify[
      expression/.variable->center,
      Assumptions->assumptions
    ],
    $Failed
  ];

exactLaurentFiniteLocalValueQ[value_] := Module[{held},
  If[value===$Failed,Return[False,Module]];
  held=HoldComplete[value];
  FreeQ[held,_DirectedInfinity,Infinity] &&
    FreeQ[held,Indeterminate,Infinity] &&
    FreeQ[held,ComplexInfinity,Infinity] &&
    FreeQ[held,Infinity,Infinity] &&
    FreeQ[held,-Infinity,Infinity]
];

exactLaurentPositiveLocalValueQ[
  expression_,
  variable_Symbol,
  center_,
  assumptions_
] := Module[{value},
  value=exactLaurentLocalValue[
    expression,variable,center,assumptions
  ];
  exactLaurentFiniteLocalValueQ[value] &&
    exactLaurentDecision[value>0,assumptions]
];

exactLaurentValidateExpression[
  expression_,
  variable_Symbol,
  center_,
  assumptions_
] := Module[
  {head,args,base,exponent,value,checks,failure},

  If[
    FreeQ[Unevaluated[expression],variable],
    Return[
      If[
        exactLaurentFiniteLocalValueQ[expression],
        True,
        exactLaurentFailure[
          "ExactLaurentNonfiniteCoefficient",
          <|"Coefficient"->HoldForm[expression]|>
        ]
      ],
      Module
    ]
  ];

  If[SameQ[Unevaluated[expression],variable],Return[True,Module]];

  head=Head[Unevaluated[expression]];
  args=List@@Unevaluated[expression];

  Switch[
    head,

    Plus|Times,
      checks=exactLaurentValidateExpression[
        #,variable,center,assumptions
      ]&/@args;
      failure=SelectFirst[checks,FailureQ,Missing["NotFound"]];
      If[FailureQ[failure],failure,True],

    Power,
      base=args[[1]];
      exponent=args[[2]];

      checks={
        exactLaurentValidateExpression[
          base,variable,center,assumptions
        ],
        exactLaurentValidateExpression[
          exponent,variable,center,assumptions
        ]
      };
      failure=SelectFirst[checks,FailureQ,Missing["NotFound"]];
      If[FailureQ[failure],Return[failure,Module]];

      Which[
        FreeQ[exponent,variable] &&
          IntegerQ[exponent] &&
          exponent>=0,
          True,

        FreeQ[exponent,variable] &&
          IntegerQ[exponent] &&
          exponent<0,
          value=exactLaurentLocalValue[
            base,variable,center,assumptions
          ];
          Which[
            SameQ[value,0],
              True,
            exactLaurentFiniteLocalValueQ[value] &&
              exactLaurentDecision[value!=0,assumptions],
              True,
            True,
              exactLaurentFailure[
                "ExactLaurentNegativePowerLocalZeroUndetermined",
                <|
                  "Expression"->HoldForm[expression],
                  "LocalBaseValue"->value,
                  "Variable"->HoldForm[variable],
                  "Center"->center,
                  "Assumptions"->assumptions
                |>
              ]
          ],

        !FreeQ[exponent,variable] &&
          !exactLaurentFiniteLocalValueQ[
            exactLaurentLocalValue[
              exponent,variable,center,assumptions
            ]
          ],
          exactLaurentFailure[
            "ExactLaurentPowerExponentNotFinite",
            <|
              "Expression"->HoldForm[expression],
              "Variable"->HoldForm[variable],
              "Center"->center
            |>
          ],

        exactLaurentPositiveLocalValueQ[
          base,variable,center,assumptions
        ],
          True,

        True,
          exactLaurentFailure[
            "ExactLaurentPowerBranchUndetermined",
            <|
              "Expression"->HoldForm[expression],
              "Variable"->HoldForm[variable],
              "Center"->center,
              "Assumptions"->assumptions
            |>
          ]
      ],

    Exp,
      failure=exactLaurentValidateExpression[
        First[args],variable,center,assumptions
      ];
      If[FailureQ[failure],Return[failure,Module]];
      value=exactLaurentLocalValue[
        First[args],variable,center,assumptions
      ];
      If[
        exactLaurentFiniteLocalValueQ[value],
        True,
        exactLaurentFailure[
          "ExactLaurentEssentialExponentialUnsupported",
          <|
            "Expression"->HoldForm[expression],
            "Variable"->HoldForm[variable],
            "Center"->center
          |>
        ]
      ],

    Log,
      failure=exactLaurentValidateExpression[
        First[args],variable,center,assumptions
      ];
      If[FailureQ[failure],Return[failure,Module]];
      If[
        exactLaurentPositiveLocalValueQ[
          First[args],variable,center,assumptions
        ],
        True,
        exactLaurentFailure[
          "ExactLaurentLogBranchUndetermined",
          <|
            "Expression"->HoldForm[expression],
            "Variable"->HoldForm[variable],
            "Center"->center,
            "Assumptions"->assumptions
          |>
        ]
      ],

    Gamma,
      failure=exactLaurentValidateExpression[
        First[args],variable,center,assumptions
      ];
      If[FailureQ[failure],Return[failure,Module]];
      value=exactLaurentLocalValue[
        First[args],variable,center,assumptions
      ];
      If[
        !exactLaurentFiniteLocalValueQ[value],
        Return[
          exactLaurentFailure[
            "ExactLaurentGammaArgumentNotFinite",
            <|
              "Expression"->HoldForm[expression],
              "Variable"->HoldForm[variable],
              "Center"->center
            |>
          ],
          Module
        ]
      ];
      Which[
        IntegerQ[value] && value<=0,
          True,
        exactLaurentDecision[
          Not[Element[value,Integers] && value<=0],
          assumptions
        ],
          True,
        True,
          exactLaurentFailure[
            "ExactLaurentGammaPoleStatusUndetermined",
            <|
              "Expression"->HoldForm[expression],
              "LocalArgumentValue"->value,
              "Variable"->HoldForm[variable],
              "Center"->center,
              "Assumptions"->assumptions
            |>
          ]
      ],

    _,
      exactLaurentFailure[
        "ExactLaurentUnsupportedVariableDependentHead",
        <|
          "Head"->head,
          "Expression"->HoldForm[expression],
          "Variable"->HoldForm[variable]
        |>
      ]
  ]
];

exactLaurentSeriesTerms[
  series_,
  variable_Symbol,
  center_,
  assumptions_
] := Module[
  {coefficients,min,max,den,powers,terms},

  Which[
    Head[series]===SeriesData &&
      Length[series]===6 &&
      SameQ[series[[1]],variable] &&
      SameQ[series[[2]],center] &&
      ListQ[series[[3]]] &&
      IntegerQ[series[[4]]] &&
      IntegerQ[series[[5]]] &&
      IntegerQ[series[[6]]],

      {coefficients,min,max,den}={
        series[[3]],series[[4]],series[[5]],series[[6]]
      };

      If[
        den=!=1,
        Return[
          exactLaurentFailure[
            "ExactLaurentIntegerPowersRequired",
            <|"Series"->series|>
          ],
          Module
        ]
      ];

      powers=If[
        coefficients==={},
        {},
        min+Range[0,Length[coefficients]-1]
      ];

      terms=MapThread[
        <|"Power"->#1,"Coefficient"->#2|>&,
        {powers,coefficients}
      ],

    FreeQ[series,variable],
      terms={
        <|"Power"->0,"Coefficient"->series|>
      },

    True,
      Return[
        exactLaurentFailure[
          "ExactLaurentUnexpectedSeriesRepresentation",
          <|"Series"->series|>
        ],
        Module
      ]
  ];

  terms=Select[
    terms,
    !TrueQ[
      Quiet@Check[
        FullSimplify[
          #["Coefficient"]==0,
          Assumptions->assumptions
        ],
        False
      ]
    ]&
  ];

  If[
    AnyTrue[terms,!FreeQ[#["Coefficient"],variable]&],
    Return[
      exactLaurentFailure[
        "ExactLaurentCoefficientDependsOnVariable",
        <|"Terms"->terms|>
      ],
      Module
    ]
  ];

  terms
];

exactLaurentReconstruct[
  terms_List,
  variable_Symbol,
  center_
] := If[
  terms==={},
  0,
  Total[
    Function[term,
      term["Coefficient"]*
        (variable-center)^term["Power"]
    ]/@terms
  ]
];

ExactLaurentCoefficients[
  expression_,
  {variable_Symbol,center_,through_Integer},
  OptionsPattern[]
] := Module[
  {
    assumptions,validation,series,terms,coefficients,
    lowest,reconstructed
  },

  assumptions=exactLaurentAssumptions[OptionValue[Assumptions]];

  If[
    !FreeQ[center,variable],
    Return[
      exactLaurentFailure[
        "ExactLaurentCenterMustBeVariableIndependent",
        <|
          "Variable"->HoldForm[variable],
          "Center"->center
        |>
      ],
      Module
    ]
  ];

  validation=exactLaurentValidateExpression[
    expression,variable,center,assumptions
  ];
  If[FailureQ[validation],Return[validation,Module]];

  series=Quiet@Check[
    Series[
      expression,
      {variable,center,through},
      Assumptions->assumptions
    ],
    $Failed
  ];

  If[
    series===$Failed ||
      !FreeQ[series,_Series|_SeriesCoefficient|$Failed],
    Return[
      exactLaurentFailure[
        "ExactLaurentSeriesEvaluationFailed",
        <|
          "Expression"->HoldForm[expression],
          "Variable"->HoldForm[variable],
          "Center"->center,
          "ThroughOrder"->through
        |>
      ],
      Module
    ]
  ];

  terms=exactLaurentSeriesTerms[
    series,variable,center,assumptions
  ];
  If[FailureQ[terms],Return[terms,Module]];

  coefficients=Association[
    (Lookup[#,"Power"]->Lookup[#,"Coefficient"])&/@terms
  ];

  lowest=If[
    terms==={},
    Infinity,
    Min[Lookup[terms,"Power"]]
  ];

  reconstructed=exactLaurentReconstruct[
    terms,variable,center
  ];

  <|
    "Variable"->variable,
    "Center"->center,
    "ThroughOrder"->through,
    "LowestPower"->lowest,
    "Coefficients"->coefficients,
    "Terms"->terms,
    "Expression"->reconstructed,
    "Assumptions"->assumptions,
    "Backend"->"ExactLaurentCoefficients",
    "Strategy"->"SupportedExactWholeSeries"
  |>
];

ExactLaurentCoefficients[_,spec_,OptionsPattern[]] :=
  exactLaurentFailure[
    "ExactLaurentExpansionSpecificationRequired",
    <|"Specification"->HoldForm[spec]|>
  ];
