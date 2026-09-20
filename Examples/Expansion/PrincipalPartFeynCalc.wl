(* PrincipalPart on standard FeynCalc expressions.

   The Laurent variable is an ordinary commuting scalar symbol.  Lorentz,
   color and Dirac structures that do not contain that symbol are coefficients
   and must pass through unchanged. *)

Needs["EFTrix`"];
Needs["FeynCalc`"];

ClearAll[PrincipalPartFeynCalcExample];

PrincipalPartFeynCalcExample[] := Module[
  {
    pair,momentum,diracGamma,sunF,
    lorentzCoefficient,diracCoefficient,colorCoefficient,
    expression,expected,principal,invalid
  },

  pair=Symbol["FeynCalc`Pair"];
  momentum=Symbol["FeynCalc`Momentum"];
  diracGamma=Symbol["FeynCalc`DiracGamma"];
  sunF=Symbol["FeynCalc`SUNF"];

  lorentzCoefficient=
    pair[momentum[b],momentum[p]];
  diracCoefficient=
    Dot[
      diracGamma[momentum[p]],
      diracGamma[momentum[q]]
    ];
  colorCoefficient=sunF[a,bAdj,c];

  expression=
    lorentzCoefficient/rho^2+
      diracCoefficient/rho+
      colorCoefficient/(sigma rho)+
      pair[momentum[b],momentum[b]]+
      rho diracCoefficient;

  expected=
    lorentzCoefficient/rho^2+
      diracCoefficient/rho+
      colorCoefficient/(sigma rho);

  principal=PrincipalPart[expression,rho];
  If[
    FailureQ[principal] ||
      !TrueQ[Expand[principal-expected]===0],
    Return[
      Failure[
        "PrincipalPartFeynCalcMismatch",
        <|"Actual"->principal,"Expected"->expected|>
      ],
      Module
    ]
  ];

  invalid=PrincipalPart[Gamma[rho]/rho,rho];
  If[!FailureQ[invalid],
    Return[
      Failure[
        "PrincipalPartAcceptedNonLaurentDependence",
        <|"Expression"->Gamma[rho]/rho|>
      ],
      Module
    ]
  ];

  <|
    "InputExpression"->expression,
    "Variable"->rho,
    "PrincipalPart"->principal,
    "LorentzCoefficientPreserved"->
      !FreeQ[principal,lorentzCoefficient],
    "DiracCoefficientPreserved"->
      !FreeQ[principal,diracCoefficient],
    "ColorCoefficientPreserved"->
      !FreeQ[principal,colorCoefficient],
    "OtherScalarRetained"->
      !FreeQ[principal,sigma],
    "NonLaurentDependenceRejected"->FailureQ[invalid]
  |>
];
