(* Mathematical input checks for explicitly declared polynomial loop families and current
   IBP backends.  Each backend narrows the family to its own mathematical scope;
   this layer never manufactures a family from IntegralTaskIR. *)

ClearAll[
  ibpInputFailure,
  ibpInputUserSymbols,
  ibpInputPolynomialQ,
  ibpInputRationalScalarQ,
  ibpInputMomentumRulesQ,
  ibpInputScalarProductRulesQ,
  ibpInputNumericRulesQ,
  ibpBackendHeldOutputSafeQ,
  neatIBPInputReasons,
  ibpInputStructureReasons,
  kiraIBPDimensionParameters,
  kiraIBPKinematicParameters,
  ibpQuadraticPropagatorData,
  ibpKiraPropagatorData,
  ibpKiraLoopDegree,
  kiraIBPInputReasons
];

ibpInputFailure[tag_, data_Association : <||>] := Failure[tag, data];

(* Backend text is parsed under HoldComplete.  Only rational arithmetic,
   reduction rules, lists and the declared family/parameter symbols may be
   released into the parent kernel. *)
ibpBackendHeldOutputSafeQ[held_HoldComplete, aliases_List] := Module[
  {systemSymbols, symbols},
  systemSymbols = {HoldComplete,List,Rule,Plus,Times,Power,
    Integer,Rational};
  If[! AllTrue[aliases, MatchQ[#, _Symbol] &&
      OwnValues[#]==={} && DownValues[#]==={} &&
      UpValues[#]==={} && SubValues[#]==={} &], Return[False]];
  symbols = DeleteDuplicates@Cases[held,
    symbol_Symbol :> HoldComplete[symbol], {0,Infinity}, Heads->True];
  AllTrue[symbols, Replace[#,
    HoldComplete[s_Symbol] :>
      (MemberQ[systemSymbols, Unevaluated[s]] ||
        MemberQ[aliases, Unevaluated[s]])] &]
];
ibpBackendHeldOutputSafeQ[_,_] := False;

ibpInputUserSymbols[expression_] := DeleteDuplicates@Cases[
  HoldComplete[expression],
  symbol_Symbol /; Context[Unevaluated[symbol]] =!= "System`" :> Unevaluated[symbol],
  Infinity
];

ibpInputPolynomialQ[expression_, declarations_List] := Module[
  {expanded, symbols},
  If[! FreeQ[HoldComplete[expression], _Real], Return[False]];
  expanded = Quiet@Check[Expand[expression], $Failed];
  If[expanded === $Failed, Return[False]];
  symbols = ibpInputUserSymbols[expanded];
  ContainsAll[declarations, symbols] &&
    coefficientDomainRationalPolynomialQ[expanded, declarations]
];

ibpInputRationalScalarQ[expression_, parameters_List] := Module[
  {together, symbols},
  If[! FreeQ[HoldComplete[expression], _Real], Return[False]];
  together = Quiet@Check[Together[expression], $Failed];
  If[together === $Failed, Return[False]];
  symbols = ibpInputUserSymbols[together];
  ContainsAll[parameters, symbols] &&
    coefficientDomainRationalQ[together, parameters]
];

ibpInputMomentumRulesQ[
  rules_List,
  externalMomenta_List,
  parameters_List
] := AllTrue[
  rules,
  MatchQ[#, Rule[left_Symbol, right_] /;
    MemberQ[externalMomenta, left] &&
      ibpInputPolynomialQ[right, Join[externalMomenta, parameters]]] &
];

ibpInputScalarProductRulesQ[
  rules_List,
  externalMomenta_List,
  parameters_List
] := AllTrue[
  rules,
  MatchQ[#, Rule[left_, right_] /;
    ibpInputPolynomialQ[left, externalMomenta] &&
      ibpInputRationalScalarQ[right, parameters]] &
];

ibpInputNumericRulesQ[rules_List, parameters_List] := Module[{lhs},
  lhs = rules /. Rule[left_, _] :> left;
  DuplicateFreeQ[lhs] && ContainsAll[parameters, lhs] && AllTrue[
    rules,
    MatchQ[#, Rule[left_Symbol, right_] /;
      MemberQ[parameters, left] && (IntegerQ[right] || MatchQ[right, _Rational])] &
  ]
];

neatIBPInputReasons[
  problem : IBPReductionProblemIR[_, data_Association]
] := Module[
  {reasons, loopCount, externalCount, scalarDimension},
  reasons = ibpInputStructureReasons[problem];
  (* NeatIBP introduces its own formal dimension d; the source-task dimension
     is substituted back only after the exact reduction has been parsed. *)
  reasons = Select[reasons, Lookup[#, "Code", None] =!= "InvalidIBPDimensionField" &];
  If[data["SymbolicIBP"] =!= <||>,
    AppendTo[reasons, <|"Code" -> "NeatIBPSymbolicIBPUnsupported"|>]];
  If[MemberQ[data["Cut"], 1],
    AppendTo[reasons, <|"Code" -> "NeatIBPPhysicalCutFamilyNotSupported"|>]];
  loopCount = Length[data["LoopMomenta"]];
  externalCount = Length[data["ExternalMomenta"]];
  scalarDimension = loopCount (loopCount + 1)/2 + loopCount externalCount;
  If[
    Length[data["Propagators"]] =!= scalarDimension,
    AppendTo[reasons, <|
      "Code" -> "NeatIBPScalarProductCoordinateCountMismatch",
      "PropagatorCount" -> Length[data["Propagators"]],
      "RequiredCount" -> scalarDimension,
      "LoopMomentumCount" -> loopCount,
      "ExternalMomentumCount" -> externalCount
    |>]
  ];
  If[data["MomentumConservation"] =!= {},
    AppendTo[reasons, <|
      "Code" -> "NeatIBPMomentumConservationMustBeResolved",
      "RequiredRepresentation" -> "Independent external momenta and explicit scalar products"
    |>]
  ];
  reasons
];

ibpInputStructureReasons[
  problem : IBPReductionProblemIR[_, data_Association]
] := Module[
  {
    reasons = {},
    declarations,
    loopMomenta,
    externalMomenta,
    parameters
  },
  loopMomenta = data["LoopMomenta"];
  externalMomenta = data["ExternalMomenta"];
  parameters = data["Parameters"];
  declarations = Join[loopMomenta, externalMomenta, parameters];
  If[
    ! AllTrue[data["Propagators"], ibpInputPolynomialQ[#, declarations] &],
    AppendTo[reasons, <|
      "Code" -> "NonPolynomialIBPPropagator",
      "RequiredRepresentation" -> "Exact polynomial propagators"
    |>]
  ];
  If[
    ! ibpInputRationalScalarQ[data["Dimension"], parameters],
    AppendTo[reasons, <|"Code" -> "InvalidIBPDimensionField"|>]
  ];
  If[
    ! ibpInputMomentumRulesQ[
      data["MomentumConservation"], externalMomenta, parameters
    ],
    AppendTo[reasons, <|"Code" -> "InvalidIBPMomentumConservation"|>]
  ];
  If[
    ! ibpInputScalarProductRulesQ[
      data["ScalarProducts"], externalMomenta, parameters
    ],
    AppendTo[reasons, <|"Code" -> "InvalidIBPScalarProductField"|>]
  ];
  If[
    ! ibpInputNumericRulesQ[data["NumericRules"], parameters],
    AppendTo[reasons, <|"Code" -> "InvalidIBPNumericRules"|>]
  ];
  reasons
];

kiraIBPDimensionParameters[
  IBPReductionProblemIR[_, data_Association]
] := Select[data["Parameters"], ! FreeQ[data["Dimension"], #] &];

kiraIBPKinematicParameters[
  problem : IBPReductionProblemIR[_, data_Association]
] := Module[{dimensionParameters},
  dimensionParameters = kiraIBPDimensionParameters[problem];
  Select[data["Parameters"], ! MemberQ[dimensionParameters, #] &]
];

(* Exact rank-one quadratic reconstruction, independent of expression layout.
   The mass term is read modulo the declared external scalar products, so
   (l+e)^2 with e^2=0 is the massless shell it is.  A positive rational overall
   factor preserves the line's prescription; the renderer retains it for
   conversion of the returned reduction rules. *)
ibpQuadraticPropagatorData[
  denominator_, momenta_List, scalarRules_List, parameters_List
] := Module[{expanded, matrix, pivot, factor, weights, momentum, massSquared},
  expanded = Expand[denominator];
  matrix = Table[D[expanded, momenta[[i]], momenta[[j]]]/2,
    {i, Length[momenta]}, {j, Length[momenta]}];
  If[! AllTrue[Flatten[matrix], IntegerQ[#] || MatchQ[#, _Rational] &],
    Return[Failure["NonRationalQuadraticMomentumForm", <|"Denominator" -> denominator|>]]];
  pivot = SelectFirst[Range[Length[momenta]], TrueQ[matrix[[#, #]] > 0] &,
    Missing["NotFound"]];
  If[MissingQ[pivot], Return[Failure["PositiveQuadraticNormalizationRequired",
    <|"Denominator" -> denominator, "Reason" -> "Preserve the line's prescription"|>]]];
  factor = matrix[[pivot, pivot]];
  weights = matrix[[pivot]]/factor;
  momentum = weights . momenta;
  massSquared = Expand[Expand[factor momentum^2 - expanded] /. scalarRules]/factor;
  If[! FreeQ[massSquared, Alternatives @@ momenta] ||
      ! ibpInputRationalScalarQ[massSquared, parameters],
    Return[Failure["QuadraticPropagatorReconstructionFailed", <|
      "Denominator" -> denominator, "MassSquared" -> massSquared|>]]];
  <|"Momentum" -> momentum, "MassSquared" -> massSquared, "Factor" -> factor|>
];

(* Kira's general-propagator syntax accepts scalar products that are linear
   in the integration momenta.  Keep their polynomial exactly as declared:
   no sign or normalization is inferred from the eikonal prescription.  A
   physical cut still needs an ordinary positive quadratic shell. *)
ibpKiraLoopDegree[polynomial_, loops_List] := Module[{rules},
  rules = Quiet@Check[CoefficientRules[Expand[polynomial], loops], $Failed];
  If[rules === $Failed || rules === {}, Return[Infinity]];
  Max[Total /@ rules[[All, 1]]]
];

ibpKiraPropagatorData[
  denominator_, loops_List, external_List, scalarRules_List, parameters_List,
  topSector_, cut_, prescription_
] := Module[{quadratic, degree},
  quadratic = ibpQuadraticPropagatorData[
    denominator, Join[loops, external], scalarRules, parameters
  ];
  If[!FailureQ[quadratic],
    Return[Join[quadratic, <|"Kind" -> "Quadratic"|>]]
  ];
  degree = ibpKiraLoopDegree[denominator, loops];
  If[cut === 1,
    Return[Failure["KiraCutShellQuadraticRequired", <|
      "Propagator" -> denominator, "Cause" -> quadratic|>]]
  ];
  If[!IntegerQ[degree] || degree < 1 ||
      !(degree === 1 || (topSector === 0 && prescription === 0 && degree <= 2)) ||
      !ibpInputPolynomialQ[
        denominator, Join[loops, external, parameters]],
    Return[Failure["KiraGeneralPropagatorUnsupported", <|
      "Propagator" -> denominator, "LoopDegree" -> degree,
      "QuadraticCause" -> quadratic|>]]
  ];
  <|"Kind" -> "General", "Expression" -> denominator, "Factor" -> 1|>
];

kiraIBPInputReasons[
  problem : IBPReductionProblemIR[_, data_Association],
  propagatorData_List
] := Module[
  {
    reasons,
    dimensions,
    dimensionParameters,
    kinematicParameters,
    standardPrescriptionQ
  },
  reasons = ibpInputStructureReasons[problem];
  (* Kira's cut_propagators supplies the reverse-unitarity sector rule.
     Positive-energy directions remain part of the problem contract. *)
  If[MemberQ[data["Cut"], 1] &&
      (!AllTrue[MapThread[List, {data["Cut"], data["TopSector"]}],
         #[[1]] === 0 || #[[2]] === 1 &] ||
       !AllTrue[data["Targets"],
         And @@ MapThread[If[#1 === 1, #2 > 0, True] &,
           {data["Cut"], #[[2]]}] &]),
    AppendTo[reasons, <|
      "Code" -> "KiraCutSectorOrTargetUnsupported",
      "RequiredRepresentation" ->
        "Top-sector cut lines and positive cut powers in every target"
    |>]
  ];
  dimensions = Lookup[data, "KinematicInvariantDimensions", <||>];
  dimensionParameters = kiraIBPDimensionParameters[problem];
  kinematicParameters = kiraIBPKinematicParameters[problem];
  (* IBP relations carry no i0.  Kira's symmetries map the propagator set onto
     itself and are valid when the lines carrying an i0 share it: all +i0, or
     all -i0 (the conjugate branch).  A zero declares a line that needs none.
     Cut shells and ISPs carry no prescription. *)
  standardPrescriptionQ = Module[{uncutTopQ},
    uncutTopQ = MapThread[#1 === 1 && #2 =!= 1 &, {data["TopSector"], data["Cut"]}];
    AllTrue[Pick[data["Prescription"], uncutTopQ, False], # === 0 &] &&
      MatchQ[DeleteDuplicates@DeleteCases[Pick[data["Prescription"], uncutTopQ], 0],
        {} | {1} | {-1}]
  ];
  If[data["ExternalMomenta"] === {},
    AppendTo[reasons, <|
      "Code" -> "KiraExternalMomentumRequiredInCurrentAdapter",
      "RequiredRepresentation" -> "At least one independent external momentum"
    |>]
  ];
  If[data["MomentumConservation"] =!= {},
    AppendTo[reasons, <|
      "Code" -> "KiraMomentumConservationUnsupportedInCurrentAdapter",
      "RequiredRepresentation" -> "Independent external momenta"
    |>]
  ];
  If[data["PreferredIntegrals"] =!= {},
    AppendTo[reasons, <|
      "Code" -> "KiraPreferredMastersUnsupportedInCurrentAdapter",
      "RequiredRepresentation" -> "PreferredIntegrals -> {}"
    |>]
  ];
  If[! standardPrescriptionQ,
    AppendTo[reasons, <|
      "Code" -> "KiraNonstandardPrescriptionUnsupported",
      "RequiredPrescription" ->
        "A common +i0 or -i0 on the prescribed uncut top-sector lines; zero-prescription cut shells and ISPs"
    |>]
  ];
  If[AnyTrue[propagatorData, FailureQ],
    AppendTo[reasons, <|"Code" -> "KiraPropagatorNormalizationFailed",
      "Causes" -> Select[propagatorData, FailureQ]|>]];
  If[
    Sort[Keys[dimensions]] =!= Sort[kinematicParameters],
    AppendTo[reasons, <|
      "Code" -> "KiraKinematicInvariantDimensionsRequired",
      "ExpectedInvariants" -> kinematicParameters,
      "DeclaredDimensions" -> dimensions
    |>]
  ];
  If[
    ! FreeQ[
      {data["Propagators"], Last /@ data["ScalarProducts"]},
      Alternatives @@ dimensionParameters
    ],
    AppendTo[reasons, <|
      "Code" -> "KiraDimensionParameterInKinematicsUnsupported",
      "DimensionParameters" -> dimensionParameters
    |>]
  ];
  reasons
];
