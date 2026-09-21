(* Principal-part projection of an already-computed finite Laurent
   expression.

   This is deliberately a small mathematical operation. It does not compute
   a series, take limits, inspect Bare objects, infer counterterms, or know
   about operator bases. The selected variable is a commuting scalar Laurent
   coordinate. Any expression free of that variable—including native
   FeynCalc Lorentz/color/Dirac/vector structures—is an opaque coefficient.

   A SeriesData object is accepted only when it is already an integer-power
   series about zero and its explicit range reaches O(1) or higher, so every
   negative-power term is present. Normal is then only a representation
   conversion; no new expansion is computed. *)

ClearAll[
  principalPartFailure,
  principalPartNormalize,
  principalPartTermPower,
  PrincipalPart
];

principalPartFailure[tag_,data_:<||>] := Failure[tag,data];

principalPartNormalize[
  expression_,
  variable_Symbol
] := Module[{source=expression,data,normalized},
  If[Head[source]===SeriesData,
    data=List@@source;
    If[
      Length[data]=!=6 ||
        !SameQ[data[[1]],variable] ||
        !SameQ[data[[2]],0] ||
        !IntegerQ[data[[5]]] ||
        data[[5]]<0 ||
        data[[6]]=!=1,
      Return[
        principalPartFailure[
          "CompleteIntegerLaurentSeriesRequired",
          <|
            "Variable"->HoldForm[variable],
            "Series"->HoldForm[expression]
          |>
        ],
        Module
      ]
    ];
    source=Normal[source]
  ];

  normalized=Quiet@Check[Expand[source,variable],$Failed];
  If[
    normalized===$Failed,
    principalPartFailure[
      "PrincipalPartAlgebraicNormalizationFailed",
      <|"Variable"->HoldForm[variable]|>
    ],
    normalized
  ]
];

principalPartTermPower[
  term_,
  variable_Symbol
] := Module[{power,coefficient},
  If[FreeQ[Unevaluated[term],variable],Return[0,Module]];

  power=Quiet@Check[Exponent[term,variable],$Failed];
  If[
    !IntegerQ[power],
    Return[
      principalPartFailure[
        "NonLaurentDependence",
        <|
          "Variable"->HoldForm[variable],
          "OffendingExpression"->HoldForm[term]
        |>
      ],
      Module
    ]
  ];

  coefficient=Quiet@Check[term/variable^power,$Failed];
  If[
    coefficient===$Failed || !FreeQ[coefficient,variable],
    Return[
      principalPartFailure[
        "NonLaurentDependence",
        <|
          "Variable"->HoldForm[variable],
          "OffendingExpression"->HoldForm[term]
        |>
      ],
      Module
    ]
  ];

  power
];

PrincipalPart[
  expression_,
  variable_Symbol
] := Module[{normalized,terms,powers,failure},
  normalized=principalPartNormalize[expression,variable];
  If[FailureQ[normalized],Return[normalized,Module]];

  terms=If[Head[normalized]===Plus,List@@normalized,{normalized}];
  powers=principalPartTermPower[#,variable]&/@terms;
  failure=SelectFirst[powers,FailureQ,Missing["NotFound"]];
  If[FailureQ[failure],Return[failure,Module]];

  Total@Pick[terms,powers,_Integer?Negative]
];

PrincipalPart[_,variable_] :=
  principalPartFailure[
    "PrincipalPartScalarVariableSymbolRequired",
    <|"Variable"->HoldForm[variable]|>
  ];
