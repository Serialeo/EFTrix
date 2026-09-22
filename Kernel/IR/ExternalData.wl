(* Minimal generic semantic IR objects.
   Structural heads remain inert. Validation is explicit and separate, so IR
   patterns never acquire hidden constructor behavior. This file performs no
   EFT-specific inference or calculation-stage work. *)

ClearAll[
  irMissingRequiredKeys,
  irScalarParameterValidation,
  irExternalVectorValidation,
  ValidateIRScalarParameter,
  ValidateIRExternalVector,
  irScalarParameterExpressionResolved,
  IRScalarParameterExpression
];

irMissingRequiredKeys[data_Association, required_List] := Select[
  required,
  ! KeyExistsQ[data, #] || MissingQ[data[#]] &
];

irScalarParameterValidation[data_Association] := Module[{missing},
  missing = irMissingRequiredKeys[
    data,
    {"Expression", "Domain", "Assumptions", "MassDimension"}
  ];
  Which[
    KeyExistsQ[data,"Presentation"] && (!irPresentationQ[data["Presentation"]] ||
      !ContainsAll[Keys[data["Presentation"]],{"TeX","Name"}]),
      Failure["InvalidDeclaredPresentation",<||>],
    missing =!= {},
      Failure["IncompleteIRScalarParameter", <|"MissingKeys" -> missing|>],
    ! MatchQ[data["Expression"], _IRScalar],
      Failure[
        "InvalidIRScalarParameterExpression",
        <|"Expression" -> data["Expression"]|>
      ],
    ! ListQ[data["Assumptions"]],
      Failure[
        "InvalidIRScalarParameterAssumptions",
        <|"Assumptions" -> data["Assumptions"]|>
      ],
    True,
      True
  ]
];

ValidateIRScalarParameter[
  parameter : IRScalarParameter[_, data_Association]
] := Module[{valid},
  valid = irScalarParameterValidation[data];
  If[FailureQ[valid], valid, parameter]
];

ValidateIRScalarParameter[parameter_] := Failure[
  "InvalidIRScalarParameter",
  <|"Parameter" -> HoldForm[parameter]|>
];

irScalarParameterExpressionResolved[
  IRScalarParameter[_, data_Association]
] := data["Expression"];

IRScalarParameterExpression[parameter_] := Module[{validated},
  validated = ValidateIRScalarParameter[parameter];
  If[
    FailureQ[validated],
    validated,
    irScalarParameterExpressionResolved[validated]
  ]
];

irExternalVectorValidation[space_, data_Association] := Module[{missing},
  missing = irMissingRequiredKeys[
    data,
    {"GeometricRole", "Domain", "MassDimension"}
  ];
  Which[
    KeyExistsQ[data,"Presentation"] && (!irPresentationQ[data["Presentation"]] ||
      !ContainsAll[Keys[data["Presentation"]],{"TeX","Name"}]),
      Failure["InvalidDeclaredPresentation",<||>],
    ! MatchQ[space, _IRAlgebraSpace],
      Failure["InvalidIRExternalVectorSpace", <|"Space" -> space|>],
    missing =!= {},
      Failure["IncompleteIRExternalVector", <|"MissingKeys" -> missing|>],
    True,
      True
  ]
];

ValidateIRExternalVector[
  vector : IRExternalVector[_, space_, data_Association]
] := Module[{valid},
  valid = irExternalVectorValidation[space, data];
  If[FailureQ[valid], valid, vector]
];

ValidateIRExternalVector[vector_] := Failure[
  "InvalidIRExternalVector",
  <|"Vector" -> HoldForm[vector]|>
];
