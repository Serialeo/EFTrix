(* Mathematical input checks for explicitly declared polynomial loop families and current
   IBP backends.  Each backend narrows the family to its own mathematical scope;
   this layer never manufactures a family from MathematicalIntegral. *)

ClearAll[
  ibpInputUserSymbols,
  ibpInputPolynomialQ,
  ibpInputRationalScalarQ,
  ibpInputMomentumRulesQ,
  ibpInputScalarProductRulesQ,
  ibpInputNumericRulesQ,
  ibpBackendHeldOutputSafeQ,
  ibpInputPolynomialFamilyQ,
  ibpInputStructureQ,
  kiraIBPDimensionParameters,
  kiraIBPKinematicParameters,
  ibpQuadraticPropagatorData,
  ibpKiraPropagatorData,
  ibpKiraLoopDegree,
  kiraIBPInputQ
];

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

(* Routing predicates describe the representations consumed by each backend. *)
ibpInputPolynomialFamilyQ[(KeyValuePattern[{"Specification"->data_Association}]?(RecordQ["IBPProblem"]))] := With[
  {external=data["ExternalMomenta"], parameters=data["Parameters"],
   declarations=Join[data["LoopMomenta"],data["ExternalMomenta"],data["Parameters"]]},
  AllTrue[data["Propagators"],ibpInputPolynomialQ[#,declarations]&] &&
    ibpInputMomentumRulesQ[data["MomentumConservation"],external,parameters] &&
    ibpInputScalarProductRulesQ[data["ScalarProducts"],external,parameters] &&
    ibpInputNumericRulesQ[data["NumericRules"],parameters]
];

ibpInputStructureQ[problem:(KeyValuePattern[{"Specification"->data_Association}]?(RecordQ["IBPProblem"]))] :=
  ibpInputPolynomialFamilyQ[problem] &&
    ibpInputRationalScalarQ[data["Dimension"],data["Parameters"]];

kiraIBPDimensionParameters[
  (KeyValuePattern[{"Specification"->data_Association}]?(RecordQ["IBPProblem"]))
] := Select[data["Parameters"], ! FreeQ[data["Dimension"], #] &];

kiraIBPKinematicParameters[
  problem : (KeyValuePattern[{"Specification"->data_Association}]?(RecordQ["IBPProblem"]))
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
    Return[None]];
  pivot = SelectFirst[Range[Length[momenta]], TrueQ[matrix[[#, #]] > 0] &,
    Missing["NotFound"]];
  If[MissingQ[pivot], Return[None]];
  factor = matrix[[pivot, pivot]];
  weights = matrix[[pivot]]/factor;
  momentum = weights . momenta;
  massSquared = Expand[Expand[factor momentum^2 - expanded] /. scalarRules]/factor;
  If[! FreeQ[massSquared, Alternatives @@ momenta] ||
      ! ibpInputRationalScalarQ[massSquared, parameters],
    Return[None]];
  <|"Momentum" -> momentum, "MassSquared" -> massSquared, "Factor" -> factor|>
];

(* Kira's general-propagator syntax represents quadratic scalar polynomials,
   including parameter-dependent quadratic forms and scalar cuts. Positive
   rational normalization factors are carried back into the reduction rules;
   no sign is inferred from a cut or an eikonal prescription. *)
ibpKiraLoopDegree[polynomial_, loops_List] := Module[{rules},
  rules = Quiet@Check[CoefficientRules[Expand[polynomial], loops], $Failed];
  If[rules === $Failed || rules === {}, Return[Infinity]];
  Max[Total /@ rules[[All, 1]]]
];

ibpKiraPropagatorData[
  denominator_, loops_List, external_List, scalarRules_List, parameters_List
] := Module[{quadratic, degree, diagonal, factor},
  quadratic = ibpQuadraticPropagatorData[
    denominator, Join[loops, external], scalarRules, parameters
  ];
  If[quadratic =!= None,
    Return[Join[quadratic, <|"Kind" -> "Quadratic"|>]]
  ];
  degree = ibpKiraLoopDegree[denominator, loops];
  If[!MemberQ[{1,2},degree] ||
      !ibpInputPolynomialQ[denominator, Join[loops, external, parameters]],
    Return[None]];
  (* General entries are scalar polynomials, not unsquared momentum flows.
     Every momentum monomial is a scalar product; scalar coefficients can
     depend on the declared parameters. Kira parses a bare flow as its square. *)
  If[!AllTrue[CoefficientRules[Expand[denominator],Join[loops,external]],
      MemberQ[{0,2},Total[First[#]]]&],Return[None]];
  (* Kira also tries to reconstruct an unsquared momentum for general entries.
     An inconsistent square ansatz can divide by zero before Kira falls back
     to its general-polynomial path. Give the first loop-square coefficient
     nonsquare rational content to select that path directly. A positive
     constant leaves cut support and the i0 side unchanged. *)
  diagonal = Coefficient[Expand[denominator], First[loops], 2];
  factor = If[diagonal === 0, 1, Abs[First[FactorTermsList[diagonal]]]/2];
  <|"Kind" -> "General", "Expression" -> Expand[denominator/factor],
    "Factor" -> factor|>
];

kiraIBPInputQ[problem:(KeyValuePattern[{"Specification"->data_Association}]?(RecordQ["IBPProblem"]))] := Module[
  {uncutTop, dimensionParameters, kinematicParameters},
  If[data["MomentumConservation"] =!= {} || data["PreferredIntegrals"] =!= {} ||
      !ibpInputStructureQ[problem], Return[False]];
  (* Physical cuts occupy the top sector and positive target powers. *)
  If[!AllTrue[MapThread[List,{data["Cut"],data["TopSector"]}],
      #[[1]] === 0 || #[[2]] === 1 &] ||
      !AllTrue[data["Targets"],And@@MapThread[
        If[#1===1,#2>0,True]&,{data["Cut"],#[[1,"Powers"]]}]&], Return[False]];
  (* Cut shells and ISPs carry zero i0. IBP relations do not depend on the
     prescriptions of the uncut lines; mixed prescriptions only disable the
     symmetry maps that could exchange them (kiraRenderJobs). *)
  uncutTop=MapThread[#1===1 && #2=!=1&,{data["TopSector"],data["Cut"]}];
  If[!AllTrue[Pick[data["Prescription"],uncutTop,False],#===0&] ||
      !SubsetQ[{-1,0,1},Pick[data["Prescription"],uncutTop]], Return[False]];
  dimensionParameters=kiraIBPDimensionParameters[problem];
  kinematicParameters=kiraIBPKinematicParameters[problem];
  Sort[Keys[data["KinematicInvariantDimensions"]]] === Sort[kinematicParameters] &&
    FreeQ[{data["Propagators"],Last/@data["ScalarProducts"]},Alternatives@@dimensionParameters]
];
