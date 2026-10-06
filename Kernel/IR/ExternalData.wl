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
  IRScalarParameterExpression,
  irExplicitValueQ,irParameterDeclarations,irValidateParameterDeclarations,
  irParameterDeclarationKey,irParameterDeclarationFacts,irParameterDeclarationsAgree
];

irExplicitValueQ[value_] := FreeQ[value,
  _Failure|_Missing|$Failed|$Aborted|Indeterminate|_DirectedInfinity];
irParameterDeclarations[values_] := DeleteDuplicates@Cases[values,
  _IRScalarParameter|_IRExternalVector,{0,Infinity}];
irParameterDeclarationKey[p_IRScalarParameter] := {IRScalarParameter,p[[2,"Expression"]]};
irParameterDeclarationKey[v_IRExternalVector] := {IRExternalVector,v[[1]],v[[2]]};
irParameterDeclarationFacts[p_] := KeySort@KeyTake[Last[p],
  {"Domain","Assumptions","MassDimension"}];

(* New external declarations are checked once; repeated objects supplied by
   the same invocation reuse the declarations already accepted at its boundary. *)
irValidateParameterDeclarations[values_,known_List:{}] := Module[{declarations,checked,failure},
  declarations=irParameterDeclarations[values];
  checked=Map[If[Head[#]===IRScalarParameter,ValidateIRScalarParameter[#],ValidateIRExternalVector[#]]&,
    Select[declarations,!MemberQ[known,#]&]];
  failure=SelectFirst[checked,FailureQ,None];
  If[FailureQ[failure],failure,declarations]
];
irParameterDeclarationsAgree[declarations_List] := Module[{groups,conflicts},
  groups=Join[GatherBy[declarations,irParameterDeclarationKey],
    GatherBy[declarations,{Head[#],First[#]}&]];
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
    ! MatchQ[data["Expression"], IRScalar[_]] || !irExplicitValueQ[data["Expression"]],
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

(* Declarations are validated once where the user supplies them. *)
IRScalarParameterExpression[IRScalarParameter[_, data_Association]] := data["Expression"];

IRScalarParameterExpression[parameter_] := Failure[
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
    ! MatchQ[space, IRAlgebraSpace[_String]],
      Failure["InvalidIRExternalVectorSpace", <|"Space" -> space|>],
    missing =!= {},
      Failure["IncompleteIRExternalVector", <|"MissingKeys" -> missing|>],
    !irExplicitValueQ[data["Domain"]] || !irExplicitValueQ[data["MassDimension"]],
      Failure["ExplicitIRExternalVectorFactsRequired",<||>],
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
