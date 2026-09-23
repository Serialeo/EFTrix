(* Structural contract for the actual coefficient-domain representation. *)

ClearAll[
  coefficientDomainContractFailure,
  coefficientDomainCategoryQ,
  ValidateCoefficientDomainIR
];

coefficientDomainContractFailure[tag_, data_Association] := Failure[tag, data];

coefficientDomainCategoryQ[value_] := MemberQ[
  {
    "RationalFunction",
    "AlgebraicExtension",
    "GeneralPowerExponential",
    "SpecialFunction",
    "Distributional",
    "UnsupportedStructure",
    "Inexact"
  },
  value
];

ValidateCoefficientDomainIR[
  object : CoefficientDomainIR[category_, data_Association]
] := Module[{required, missing},
  required = {
    "Expression",
    "Variables",
    "Parameters",
    "Exact",
    "Features",
    "UndeclaredSymbols"
  };
  missing = Select[required, ! KeyExistsQ[data, #] &];
  If[
    ! coefficientDomainCategoryQ[category] || missing =!= {} ||
      ! ListQ[data["Variables"]] || ! ListQ[data["Parameters"]] ||
      ! BooleanQ[data["Exact"]] || ! ListQ[data["Features"]] ||
      ! ListQ[data["UndeclaredSymbols"]],
    coefficientDomainContractFailure[
      "InvalidCoefficientDomainIR",
      <|"Category" -> category, "MissingKeys" -> missing|>
    ],
    object
  ]
];

ValidateCoefficientDomainIR[object_] := coefficientDomainContractFailure[
  "InvalidCoefficientDomainIR",
  <|"Object" -> HoldForm[object]|>
];
