(* Principal-part projection of an already-computed finite Laurent
   expression.

   This is deliberately a small mathematical operation.  It does not call
   Series, take limits, inspect Bare objects, infer counterterms, or know about
   operator bases.  The selected variable is treated as a commuting scalar
   Laurent coordinate.  Any expression free of that variable—including native
   FeynCalc Lorentz/color/Dirac/vector structures—is an opaque coefficient. *)

ClearAll[
  principalPartFailure,
  principalPartMonomialData,
  principalPartTermData,
  principalPartNormalizedTerms,
  PrincipalPart
];

principalPartFailure[tag_,data_:<||>] := Failure[tag,data];

principalPartMonomialData[expression_,variable_Symbol] := Module[
  {factors,parts,failure},
  Which[
    FreeQ[Unevaluated[expression],variable],
      <|"Power"->0,"Coefficient"->expression|>,

    SameQ[Unevaluated[expression],variable],
      <|"Power"->1,"Coefficient"->1|>,

    MatchQ[Unevaluated[expression],Power[variable,_Integer]],
      <|
        "Power"->Unevaluated[expression][[2]],
        "Coefficient"->1
      |>,

    Head[Unevaluated[expression]]===Times,
      factors=List@@Unevaluated[expression];
      parts=principalPartMonomialData[#,variable]&/@factors;
      failure=SelectFirst[parts,FailureQ,Missing["NotFound"]];
      If[FailureQ[failure],Return[failure,Module]];
      <|
        "Power"->Total[Lookup[parts,"Power"]],
        "Coefficient"->Times@@Lookup[parts,"Coefficient"]
      |>,

    True,
      principalPartFailure[
        "NonLaurentDependence",
        <|
          "Variable"->HoldForm[variable],
          "OffendingExpression"->HoldForm[expression]
        |>
      ]
  ]
];

principalPartTermData[term_,variable_Symbol] := Module[{data},
  data=principalPartMonomialData[term,variable];
  If[FailureQ[data],Return[data,Module]];
  If[
    !IntegerQ[data["Power"]] ||
      !FreeQ[data["Coefficient"],variable],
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
  data
];

principalPartNormalizedTerms[expression_,variable_Symbol] := Module[
  {normalized,terms,data,failure},
  normalized=Quiet@Check[Expand[expression,variable],$Failed];
  If[normalized===$Failed,
    Return[
      principalPartFailure[
        "PrincipalPartAlgebraicNormalizationFailed",
        <|"Variable"->HoldForm[variable]|>
      ],
      Module
    ]
  ];
  terms=If[Head[normalized]===Plus,List@@normalized,{normalized}];
  data=principalPartTermData[#,variable]&/@terms;
  failure=SelectFirst[data,FailureQ,Missing["NotFound"]];
  If[FailureQ[failure],Return[failure,Module]];
  MapThread[
    Append[#1,"Term"->#2]&,
    {data,terms}
  ]
];

PrincipalPart[expression_,variable_Symbol] := Module[{terms},
  terms=principalPartNormalizedTerms[expression,variable];
  If[FailureQ[terms],Return[terms,Module]];
  Total[
    Lookup[
      Select[terms,#["Power"]<0&],
      "Term",
      {}
    ]
  ]
];

PrincipalPart[_,variable_] :=
  principalPartFailure[
    "PrincipalPartScalarVariableSymbolRequired",
    <|"Variable"->HoldForm[variable]|>
  ];
