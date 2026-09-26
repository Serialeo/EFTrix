(* Backend-neutral IBP reduction problem/result contracts.  A problem is an
   explicitly declared loop-integral family plus reduction targets.  It is not
   an IntegralTaskIR-to-IBP transformation, and a reduction result is not
   an evaluated master integral. *)

ClearAll[
  ibpReductionFailure,
  ibpReductionExplicitQ,
  ibpSymbolicBaseVector,
  ibpIntegralEffectivePowers,
  ibpIntegralValidation,
  ValidateIBPIntegralIR,
  ibpProblemRequiredKeys,
  ibpProblemOptionalKeys,
  ibpProblemRuleListQ,
  ibpProblemCutEnergyMomentumQ,
  ibpProblemValidation,
  ValidateIBPReductionProblemIR,
  ibpResultRequiredKeys,
  ibpResultValidation,
  ValidateIBPReductionResultIR,
  ibpFamilyProjectionRequiredKeys,
  ibpFamilyParameterIntegralQ,
  ibpFamilyIntegralPolynomialQ,
  ibpFamilyProjectionValidation,
  ValidateIBPFamilyProjectionIR,
  IBPFamilyProjectionProblems,
  IBPFamilyProjectionProblem
];

ibpReductionFailure[tag_, data_Association : <||>] := Failure[tag, data];

ibpReductionExplicitQ[value_] := FreeQ[
  HoldComplete[value],
  _Missing | _Failure | $Failed | Indeterminate | _DirectedInfinity
];

(* Integral labels are integer lattice offsets.  Kira's symbolic_ibp entries
   supply the algebraic base powers carried by selected family lines. *)
ibpSymbolicBaseVector[data_Association] := Module[{count, result},
  count = Length[data["Propagators"]];
  result = ConstantArray[0, count];
  KeyValueMap[(result[[#1]] = #2) &, data["SymbolicIBP"]];
  result
];

ibpIntegralEffectivePowers[
  IBPIntegralIR[family_String, powers_List],
  data_Association
] /; family === data["Family"] && Length[powers] === Length[data["Propagators"]] :=
  powers + ibpSymbolicBaseVector[data];

ibpIntegralValidation[family_String, powers_List] := If[
  StringTrim[family] =!= "" && powers =!= {} && AllTrue[powers, IntegerQ],
  True,
  ibpReductionFailure[
    "InvalidIBPIntegralIR",
    <|"Family" -> family, "Powers" -> powers|>
  ]
];

ibpIntegralValidation[family_, powers_] := ibpReductionFailure[
  "InvalidIBPIntegralIR",
  <|"Family" -> HoldForm[family], "Powers" -> HoldForm[powers]|>
];

ValidateIBPIntegralIR[integral : IBPIntegralIR[family_String, powers_List]] :=
  Module[{validation = ibpIntegralValidation[family, powers]},
    If[FailureQ[validation], validation, integral]
  ];

ValidateIBPIntegralIR[integral_] := ibpReductionFailure[
  "InvalidIBPIntegralIR",
  <|"Integral" -> HoldForm[integral]|>
];

ibpProblemRequiredKeys = {
  "Family",
  "Dimension",
  "Propagators",
  "LoopMomenta",
  "ExternalMomenta",
  "MomentumConservation",
  "ScalarProducts",
  "TopSector",
  "NumericRules",
  "Cut",
  "Prescription",
  "SymbolicIBP",
  "Targets",
  "PreferredIntegrals",
  "Parameters"
};

(* Optional metadata shared by backends without forcing every backend to use it. *)
(* For a cut line, CutEnergyMomenta[[i]] is the momentum q in
   theta(q^0) delta(Propagators[[i]]). An uncut line has entry 0.
   Kira uses Cut for formal IBP; master evaluation uses this support. *)
ibpProblemOptionalKeys = {
  "KinematicInvariantDimensions",
  "CutEnergyMomenta",
  "BranchConditions"
};

ibpProblemRuleListQ[value_] := ListQ[value] && AllTrue[value, MatchQ[#, _Rule] &];

ibpProblemCutEnergyMomentumQ[
  momentum_, loopMomenta_List, externalMomenta_List, parameters_List
] := Module[{variables, symbols, rules},
  variables = Join[loopMomenta, externalMomenta];
  If[! ibpReductionExplicitQ[momentum] ||
      ! FreeQ[HoldComplete[momentum], _Real] ||
      ! PolynomialQ[momentum, variables] ||
      FreeQ[momentum, Alternatives @@ loopMomenta],
    Return[False, Module]
  ];
  symbols = DeleteDuplicates@Cases[
    HoldComplete[momentum],
    symbol_Symbol /; Context[Unevaluated[symbol]] =!= "System`" :>
      Unevaluated[symbol],
    Infinity
  ];
  rules = Quiet@Check[CoefficientRules[Expand[momentum], variables], $Failed];
  ContainsAll[Join[variables, parameters], symbols] &&
    ListQ[rules] && rules =!= {} &&
    Max[Total /@ rules[[All, 1]]] <= 1
];

ibpProblemValidation[id_, data_Association] := Module[
  {
    missing,
    unknown,
    family,
    propagators,
    loopMomenta,
    externalMomenta,
    topSector,
    cut,
    prescription,
    symbolicIBP,
    symbolicPositions,
    symbolicValues,
    symbolicSymbols,
    targets,
    preferred,
    parameters,
    kinematicInvariantDimensions,
    cutEnergyMomenta
  },
  missing = Select[ibpProblemRequiredKeys, ! KeyExistsQ[data, #] &];
  If[missing =!= {},
    Return[ibpReductionFailure[
      "IncompleteIBPReductionProblemIR",
      <|"ID" -> id, "MissingKeys" -> missing|>
    ]]
  ];
  unknown = Complement[Keys[data], Join[ibpProblemRequiredKeys, ibpProblemOptionalKeys]];
  If[unknown =!= {},
    Return[ibpReductionFailure[
      "UnknownIBPReductionProblemIRFields",
      <|"ID" -> id, "Fields" -> unknown|>
    ]]
  ];
  If[! ibpReductionExplicitQ[id],
    Return[ibpReductionFailure["InvalidIBPReductionProblemID", <|"ID" -> HoldForm[id]|>]]
  ];
  family = data["Family"];
  propagators = data["Propagators"];
  loopMomenta = data["LoopMomenta"];
  externalMomenta = data["ExternalMomenta"];
  topSector = data["TopSector"];
  cut = data["Cut"];
  prescription = data["Prescription"];
  symbolicIBP = data["SymbolicIBP"];
  symbolicPositions = If[AssociationQ[symbolicIBP], Keys[symbolicIBP], {}];
  symbolicValues = If[AssociationQ[symbolicIBP], Values[symbolicIBP], {}];
  symbolicSymbols = DeleteDuplicates@Cases[
    symbolicValues,
    symbol_Symbol /; Context[Unevaluated[symbol]] =!= "System`" :>
      Unevaluated[symbol],
    Infinity
  ];
  targets = data["Targets"];
  preferred = data["PreferredIntegrals"];
  parameters = data["Parameters"];
  kinematicInvariantDimensions = Lookup[
    data,
    "KinematicInvariantDimensions",
    <||>
  ];
  cutEnergyMomenta = Lookup[data, "CutEnergyMomenta", {}];
  If[
    ! StringQ[family] || StringTrim[family] === "" ||
      ! ListQ[propagators] || propagators === {} ||
      ! ListQ[loopMomenta] || loopMomenta === {} ||
      ! ListQ[externalMomenta] ||
      ! AllTrue[Join[loopMomenta, externalMomenta, parameters], MatchQ[#, _Symbol] &] ||
      ! DuplicateFreeQ[Join[loopMomenta, externalMomenta, parameters]] ||
      ! ibpProblemRuleListQ[data["MomentumConservation"]] ||
      ! ibpProblemRuleListQ[data["ScalarProducts"]] ||
      ! ibpProblemRuleListQ[data["NumericRules"]] ||
      ! ListQ[topSector] || Length[topSector] =!= Length[propagators] ||
      ! AllTrue[topSector, MemberQ[{0, 1}, #] &] ||
      ! ListQ[cut] || Length[cut] =!= Length[propagators] ||
      ! AllTrue[cut, MemberQ[{0, 1}, #] &] ||
      (MemberQ[cut, 1] &&
        (! ListQ[cutEnergyMomenta] ||
          Length[cutEnergyMomenta] =!= Length[propagators] ||
          ! And @@ MapThread[
            Function[{flag, momentum},
              If[flag === 0,
                momentum === 0,
                ibpProblemCutEnergyMomentumQ[
                  momentum, loopMomenta, externalMomenta, parameters
                ]
              ]
            ],
            {cut, cutEnergyMomenta}
          ])) ||
      (cut === ConstantArray[0, Length[cut]] &&
        cutEnergyMomenta =!= {} &&
        cutEnergyMomenta =!= ConstantArray[0, Length[cut]]) ||
      ! ListQ[prescription] || Length[prescription] =!= Length[propagators] ||
      ! AllTrue[prescription, MemberQ[{-1, 0, 1}, #] &] ||
      ! AssociationQ[symbolicIBP] ||
      ! AllTrue[symbolicPositions, IntegerQ[#] && 1 <= # <= Length[propagators] &] ||
      symbolicPositions =!= Sort[symbolicPositions] ||
      ! AllTrue[symbolicValues,
        ibpReductionExplicitQ[#] && FreeQ[HoldComplete[#], _Real] &&
          ! IntegerQ[#] && coefficientDomainRationalQ[#, parameters] &] ||
      ! ContainsAll[parameters, symbolicSymbols] ||
      AnyTrue[symbolicPositions,
        topSector[[#]] =!= 1 || cut[[#]] =!= 0 &] ||
      ! ListQ[targets] || targets === {} ||
      ! ListQ[preferred] || ! ListQ[parameters] ||
      ! AssociationQ[kinematicInvariantDimensions] ||
      ! ContainsAll[parameters, Keys[kinematicInvariantDimensions]] ||
      ! AllTrue[Values[kinematicInvariantDimensions], IntegerQ] ||
      AnyTrue[
        Select[symbolicSymbols, KeyExistsQ[kinematicInvariantDimensions, #] &],
        kinematicInvariantDimensions[#] =!= 0 &
      ] ||
      ! ListQ[Lookup[data, "BranchConditions", {}]] ||
      ! analyticConditionStructureQ[Lookup[data, "BranchConditions", {}]] ||
      MemberQ[Lookup[data, "BranchConditions", {}], False] ||
      ! ibpReductionExplicitQ[data["Dimension"]],
    Return[ibpReductionFailure[
      "InvalidIBPReductionProblemData",
      <|"ID" -> id, "Data" -> data|>
    ]]
  ];
  If[
    ! AllTrue[Join[targets, preferred],
      MatchQ[#, IBPIntegralIR[family, powers_List] /; Length[powers] === Length[propagators]] &],
    Return[ibpReductionFailure[
      "IBPReductionIntegralFamilyMismatch",
      <|"Family" -> family, "Targets" -> targets, "PreferredIntegrals" -> preferred|>
    ]]
  ];
  If[
    ! AllTrue[Join[targets, preferred], ! FailureQ[ValidateIBPIntegralIR[#]] &],
    Return[ibpReductionFailure[
      "InvalidIBPReductionProblemIntegrals",
      <|"Targets" -> targets, "PreferredIntegrals" -> preferred|>
    ]]
  ];
  IBPReductionProblemIR[id, data]
];

ibpProblemValidation[id_, data_] := ibpReductionFailure[
  "InvalidIBPReductionProblemIRData",
  <|"ID" -> HoldForm[id], "Data" -> HoldForm[data]|>
];

ValidateIBPReductionProblemIR[
  problem : IBPReductionProblemIR[id_, data_Association]
] := ibpProblemValidation[id, data];

ValidateIBPReductionProblemIR[problem_] := ibpReductionFailure[
  "InvalidIBPReductionProblemIR",
  <|"Problem" -> HoldForm[problem]|>
];

ibpResultRequiredKeys = {
  "ProblemID",
  "Results",
  "Masters",
  "Backend",
  "ProblemSignature"
};

ibpResultValidation[id_, data_Association] := Module[{missing, unknown},
  missing = Select[ibpResultRequiredKeys, ! KeyExistsQ[data, #] &];
  unknown = Complement[Keys[data], ibpResultRequiredKeys];
  If[
    missing =!= {} || unknown =!= {} ||
      ! ListQ[data["Results"]] || ! ListQ[data["Masters"]] ||
      ! AssociationQ[data["Backend"]] ||
      ! IntegerQ[data["ProblemSignature"]] ||
      ! ibpReductionExplicitQ[data["ProblemID"]],
    ibpReductionFailure[
      "InvalidIBPReductionResultIRData",
      <|"ID" -> id, "MissingKeys" -> missing, "UnknownKeys" -> unknown|>
    ],
    IBPReductionResultIR[id, data]
  ]
];

ibpResultValidation[id_, data_] := ibpReductionFailure[
  "InvalidIBPReductionResultIRData",
  <|"ID" -> HoldForm[id], "Data" -> HoldForm[data]|>
];

ValidateIBPReductionResultIR[
  result : IBPReductionResultIR[id_, data_Association]
] := ibpResultValidation[id, data];

ValidateIBPReductionResultIR[result_] := ibpReductionFailure[
  "InvalidIBPReductionResultIR",
  <|"Result" -> HoldForm[result]|>
];

(* ExternalKinematics: family symbols standing for external vectors and scalar
   products of outer momenta, with their original covariant expressions. *)
ibpFamilyProjectionRequiredKeys = {
  "Problems", "Components", "FamilyMeasure",
  "BoundaryValueWeights", "ExternalKinematics"
};

ibpFamilyParameterIntegralQ[None] := True;
ibpFamilyParameterIntegralQ[data_Association] :=
  Sort[Keys[data]] === Sort[{"Variables", "Domains", "Properties"}] &&
    ListQ[data["Variables"]] && data["Variables"] =!= {} &&
    AllTrue[data["Variables"], MatchQ[#, _Symbol] &] &&
    ! FailureQ[ValidateIRDeclaredIntegral[IRDeclaredIntegral[
      data["Variables"], data["Domains"], IRScalar[1], data["Properties"]
    ]]];
ibpFamilyParameterIntegralQ[_] := False;

(* A projected source is linear unless its loop measure has been split into
   independently integrated momentum blocks.  The latter is represented by a
   finite polynomial in family integrals: every monomial contains at most one
   integral from each family, and no integral may occur in a coefficient or a
   denominator.  The projection constructor is responsible for proving the
   underlying loop-block independence before emitting such a product. *)
ibpFamilyIntegralPolynomialQ[expression_] := Module[
  {integrals, variables, polynomial, rules, families},
  If[! ibpReductionExplicitQ[expression], Return[False, Module]];
  integrals = DeleteDuplicates@Cases[
    expression, _IBPIntegralIR, {0, Infinity}
  ];
  If[integrals === {}, Return[SameQ[expression, 0], Module]];
  variables = Array[Unique["EFTrix`Private`ibpp$"] &, Length[integrals]];
  polynomial = Quiet@Check[
    Expand[expression /. Thread[integrals -> variables]],
    $Failed
  ];
  If[polynomial === $Failed || ! PolynomialQ[polynomial, variables],
    Return[False, Module]
  ];
  rules = Quiet@Check[CoefficientRules[polynomial, variables], $Failed];
  If[rules === $Failed || rules === {}, Return[False, Module]];
  families = integrals /. IBPIntegralIR[family_String, _List] :> family;
  AllTrue[
    rules,
    Function[rule,
      AllTrue[First[rule], MemberQ[{0, 1}, #] &] &&
        Total[First[rule]] >= 1 &&
        DuplicateFreeQ[Pick[families, First[rule], 1]]
    ]
  ]
];

ibpFamilyProjectionValidation[id_, data_Association] := Module[
  {missing, unknown, problems, problemValidations, components, combinations,
   integrals, families,
   familyCounts, targets, externalKinematics},
  missing = Select[ibpFamilyProjectionRequiredKeys, ! KeyExistsQ[data, #] &];
  unknown = Complement[Keys[data], ibpFamilyProjectionRequiredKeys];
  If[missing =!= {} || unknown =!= {},
    Return[ibpReductionFailure[
      "InvalidIBPFamilyProjectionIRData",
      <|"ID" -> id, "MissingKeys" -> missing, "UnknownKeys" -> unknown|>
    ], Module]
  ];
  If[!MatchQ[id,{_,"IBPFamilyProjection"}] || !ibpReductionExplicitQ[id],
    Return[ibpReductionFailure["InvalidIBPFamilyProjectionID"],Module]];
  problems = data["Problems"];
  If[! ListQ[problems],
    Return[ibpReductionFailure[
      "IBPFamilyProjectionProblemListRequired",
      <|"ID" -> id, "Problems" -> HoldForm[problems]|>
    ], Module]
  ];
  problemValidations = ValidateIBPReductionProblemIR /@ problems;
  If[AnyTrue[problemValidations, FailureQ],
    Return[ibpReductionFailure[
      "InvalidIBPFamilyProjectionProblem",
      <|"ID" -> id,
        "Cause" -> SelectFirst[problemValidations, FailureQ]|>
    ], Module]
  ];
  components = data["Components"];
  externalKinematics = data["ExternalKinematics"];
  If[! ListQ[components] ||
      ! AllTrue[components,
        AssociationQ[#] &&
          Sort[Keys[#]] === Sort[{
            "ExternalFactor", "IntegralCombination", "ParameterIntegral"
          }] &&
          ibpReductionExplicitQ[Values[#]] &&
          ibpFamilyIntegralPolynomialQ[#["IntegralCombination"]] &&
          ibpFamilyParameterIntegralQ[#["ParameterIntegral"]] &] ||
      data["FamilyMeasure"] =!= "MinkowskiDMeasure" ||
      ! MatchQ[data["BoundaryValueWeights"],
        {KeyValuePattern[{"Weight" -> _Symbol, "Denominators" -> _List}] ...}] ||
      ! MatchQ[externalKinematics, {Rule[_Symbol, _] ...}] ||
      ! DuplicateFreeQ[First /@ externalKinematics] ||
      ! AllTrue[
        Last /@ externalKinematics,
        (MatchQ[#, IRScalarProduct[_IRAlgebraSpace, _IRMomentum, _IRMomentum]] ||
          TrueQ[lorentzVectorQ[#]]) &
      ] ||
      ! ibpReductionExplicitQ[externalKinematics],
    Return[ibpReductionFailure["InvalidIBPFamilyProjectionData", <|"ID" -> id|>], Module]
  ];
  families = (#[[2, "Family"]] &) /@ problems;
  If[! DuplicateFreeQ[families],
    Return[ibpReductionFailure[
      "UniqueIBPProjectionFamiliesRequired",
      <|"ID" -> id, "Families" -> families|>
    ], Module]
  ];
  familyCounts = Association@Map[
    #[[2, "Family"]] -> Length[#[[2, "Propagators"]]] &,
    problems
  ];
  combinations = Lookup[components, "IntegralCombination", {}];
  integrals = DeleteDuplicates@Cases[
    combinations,
    _IBPIntegralIR,
    {0, Infinity}
  ];
  targets = DeleteDuplicates@Flatten[
    (#[[2, "Targets"]] &) /@ problems,
    1
  ];
  If[
    (integrals === {} && !(problems === {} &&
        AllTrue[combinations, SameQ[#, 0] &])) ||
      ! AllTrue[
        integrals,
        MatchQ[
          #,
          IBPIntegralIR[family_String, powers_List] /;
            KeyExistsQ[familyCounts, family] &&
              Length[powers] === familyCounts[family] &&
              AllTrue[powers, IntegerQ]
        ] &
      ] ||
      Sort[integrals] =!= Sort[targets],
    Return[ibpReductionFailure[
      "IBPFamilyProjectionTargetMismatch",
      <|"ID" -> id, "Integrals" -> integrals,
        "Targets" -> targets|>
    ], Module]
  ];
  IBPFamilyProjectionIR[id, data]
];

ibpFamilyProjectionValidation[id_, data_] := ibpReductionFailure[
  "InvalidIBPFamilyProjectionIRData",
  <|"ID" -> HoldForm[id], "Data" -> HoldForm[data]|>
];

ValidateIBPFamilyProjectionIR[
  projection : IBPFamilyProjectionIR[id_, data_Association]
] := ibpFamilyProjectionValidation[id, data];

ValidateIBPFamilyProjectionIR[projection_] := ibpReductionFailure[
  "InvalidIBPFamilyProjectionIR",
  <|"Projection" -> HoldForm[projection]|>
];

IBPFamilyProjectionProblems[
  projection : IBPFamilyProjectionIR[_, data_Association]
] := Module[{problems},
  problems = Lookup[data, "Problems", Missing["NotSpecified"]];
  If[
    ListQ[problems] &&
      AllTrue[problems, MatchQ[#, _IBPReductionProblemIR] &],
    problems,
    ibpReductionFailure[
      "InvalidIBPFamilyProjectionProblems",
      <|"Projection" -> HoldForm[projection], "Problems" -> HoldForm[problems]|>
    ]
  ]
];

IBPFamilyProjectionProblems[projection_] := ibpReductionFailure[
  "InvalidIBPFamilyProjectionIR",
  <|"Projection" -> HoldForm[projection]|>
];

IBPFamilyProjectionProblem[
  projection : IBPFamilyProjectionIR[_, data_Association]
] := Module[{problems = IBPFamilyProjectionProblems[projection]},
  If[
    FailureQ[problems],
    problems,
    If[
      Length[problems] === 1,
      First[problems],
      ibpReductionFailure[
        "UniqueIBPFamilyProjectionProblemRequired",
        <|"ProblemIDs" -> (#[[1]] &) /@ problems|>
      ]
    ]
  ]
];

IBPFamilyProjectionProblem[projection_] := ibpReductionFailure[
  "InvalidIBPFamilyProjectionIR",
  <|"Projection" -> HoldForm[projection]|>
];
