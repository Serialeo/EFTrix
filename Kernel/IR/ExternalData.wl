(* External declaration schemas: notation, scalar parameters and vectors. *)

(* Declared notation *)
(* Notation belongs to the declaring mathematical/physical object. It has no
   effect on its algebra, admissibility or evaluation. *)
ClearAll[irPresentationQ,irPresentationSymbolQ];
irPresentationSymbolQ[a_Association] :=
  Sort[Keys[a]]===Sort[{"Expression","TeX","Name"}] &&
  StringQ[a["TeX"]] && StringLength[a["TeX"]]>0 &&
  StringQ[a["Name"]] && StringLength[a["Name"]]>0;
irPresentationSymbolQ[_] := False;
irPresentationQ[a_Association] :=
  Complement[Keys[a],{"TeX","Name","Description","Definitions","Symbols"}]==={} &&
  AllTrue[Values[KeyTake[a,{"TeX","Name","Description"}]],StringQ] &&
  AllTrue[Values[KeyTake[a,{"TeX","Name"}]],StringLength[#]>0&] &&
  MatchQ[Lookup[a,"Definitions",{}],{___String}] &&
  ListQ[Lookup[a,"Symbols",{}]] && AllTrue[Lookup[a,"Symbols",{}],irPresentationSymbolQ];
irPresentationQ[_] := False;

(* Parameter declarations and external-input validation *)
(* Scalar parameters and external vectors are declaration records.
   Validation is explicit and separate, so a record pattern never acquires
   hidden constructor behavior. This file performs no EFT-specific inference
   or calculation-stage work. *)

ClearAll[
  irMissingRequiredKeys,
  irScalarParameterValidation,
  irExternalVectorValidation,
  ValidateScalarParameter,
  ValidateExternalVector,
  ScalarParameterExpression,
  irExplicitValueQ,irParameterDeclarations,irValidateParameterDeclarations,
  irParameterDeclarationKey,irParameterDeclarationFacts,irParameterDeclarationsAgree
];

irExplicitValueQ[value_] := FreeQ[value,
  _Failure|_Missing|$Failed|$Aborted|Indeterminate|_DirectedInfinity];
irParameterDeclarations[values_] := DeleteDuplicates@Cases[values,
  (_?(RecordQ["ScalarParameter"]))|(_?(RecordQ["ExternalVector"])),{0,Infinity}];
irParameterDeclarationKey[p_?(RecordQ["ScalarParameter"])] := {"ScalarParameter",ObjectPart[p, 2, "Expression"]};
irParameterDeclarationKey[v_?(RecordQ["ExternalVector"])] := {"ExternalVector",ObjectPart[v, 1],ObjectPart[v, 2]};
irParameterDeclarationFacts[p_] := KeySort@KeyTake[p["Declaration"],
  {"Domain","Assumptions","MassDimension"}];

(* New external declarations are checked once; repeated objects supplied by
   the same invocation reuse the declarations already accepted at its boundary. *)
irValidateParameterDeclarations[values_,known_List:{}] := Module[{declarations,checked,failure},
  declarations=irParameterDeclarations[values];
  checked=Map[If[ExpressionForm[#]==="ScalarParameter",ValidateScalarParameter[#],ValidateExternalVector[#]]&,
    Select[declarations,!MemberQ[known,#]&]];
  failure=SelectFirst[checked,FailureQ,None];
  If[FailureQ[failure],failure,declarations]
];
irParameterDeclarationsAgree[declarations_List] := Module[{groups,conflicts},
  groups=Join[GatherBy[declarations,irParameterDeclarationKey],
    GatherBy[declarations,{ExpressionForm[#],FirstArgument[#]}&]];
  conflicts=Select[groups,Length[DeleteDuplicates[
    {irParameterDeclarationKey[#],irParameterDeclarationFacts[#]}&/@#]]>1&];
  If[conflicts==={},True,Failure["ConflictingParameterDeclarations",<|"Declarations"->conflicts|>]]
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
    ! MatchQ[data["Expression"], (_?ordinaryCoefficientQ)] || !irExplicitValueQ[data["Expression"]],
      Failure[
        "InvalidIRScalarParameterExpression",
        <|"Expression" -> data["Expression"]|>
      ],
    ! ListQ[data["Assumptions"]] || !irExplicitValueQ[data["Assumptions"]],
      Failure[
        "InvalidIRScalarParameterAssumptions",
        <|"Assumptions" -> data["Assumptions"]|>
      ],
    !irExplicitValueQ[data["Domain"]] || !irExplicitValueQ[data["MassDimension"]],
      Failure["ExplicitIRScalarParameterFactsRequired",<||>],
    True,
      True
  ]
];

ValidateScalarParameter[
  parameter : (KeyValuePattern[{"ParameterID" -> _, "Declaration" -> data_Association}]?(RecordQ["ScalarParameter"]))
] := Module[{valid},
  valid = irScalarParameterValidation[data];
  If[FailureQ[valid], valid, parameter]
];

ValidateScalarParameter[parameter_] := Failure[
  "InvalidIRScalarParameter",
  <|"Parameter" -> HoldForm[parameter]|>
];

(* Declarations are validated once where the user supplies them. *)
ScalarParameterExpression[(KeyValuePattern[{"ParameterID" -> _, "Declaration" -> data_Association}]?(RecordQ["ScalarParameter"]))] := data["Expression"];

ScalarParameterExpression[parameter_] := Failure[
  "InvalidIRScalarParameter",
  <|"Parameter" -> HoldForm[parameter]|>
];

irExternalVectorValidation[space_, data_Association] := Module[{missing},
  missing = irMissingRequiredKeys[
    data,
    {"Domain", "MassDimension"}
  ];
  Which[
    KeyExistsQ[data,"Presentation"] && (!irPresentationQ[data["Presentation"]] ||
      !ContainsAll[Keys[data["Presentation"]],{"TeX","Name"}]),
      Failure["InvalidDeclaredPresentation",<||>],
    ! MatchQ[space, (KeyValuePattern[{"SpaceName" -> _String}]?(RecordQ["AlgebraSpace"]))],
      Failure["InvalidIRExternalVectorSpace", <|"Space" -> space|>],
    missing =!= {},
      Failure["IncompleteIRExternalVector", <|"MissingKeys" -> missing|>],
    !irExplicitValueQ[data["Domain"]] || !irExplicitValueQ[data["MassDimension"]],
      Failure["ExplicitIRExternalVectorFactsRequired",<||>],
    True,
      True
  ]
];

ValidateExternalVector[
  vector : (KeyValuePattern[{"ExternalVector" -> _, "VectorSpace" -> space_, "Declaration" -> data_Association}]?(RecordQ["ExternalVector"]))
] := Module[{valid},
  valid = irExternalVectorValidation[space, data];
  If[FailureQ[valid], valid, vector]
];

ValidateExternalVector[vector_] := Failure[
  "InvalidIRExternalVector",
  <|"Vector" -> HoldForm[vector]|>
];
