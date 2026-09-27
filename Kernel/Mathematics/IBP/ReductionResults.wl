(* Exact linear combinations over a declared rational coefficient field and
   complete target/master closure. Backend adapters own parsing and convert
   their native payloads to these current mathematical rules. *)
ClearAll[
  ibpManifestRationalFunctionQ,
  ibpAffineMasterDecomposition,
  ibpExpandedAffineMasterDecomposition,
  ibpReductionExpressionQ,
  ibpValidateReductionRules
];

(* Exact rational functions are closed under addition, multiplication and
   integer powers. Recognize that manifest structure without first combining
   a large numerator and denominator. Expressions outside this structural
   form still use the complete coefficient-domain classifier below. *)
ibpManifestRationalFunctionQ[_Integer | _Rational, _List] := True;
ibpManifestRationalFunctionQ[symbol_Symbol, parameters_List] :=
  MemberQ[parameters, symbol];
ibpManifestRationalFunctionQ[sum_Plus, parameters_List] :=
  AllTrue[List @@ sum, ibpManifestRationalFunctionQ[#, parameters] &];
ibpManifestRationalFunctionQ[product_Times, parameters_List] :=
  AllTrue[List @@ product, ibpManifestRationalFunctionQ[#, parameters] &];
ibpManifestRationalFunctionQ[
  Power[base_, exponent_Integer], parameters_List
] := ibpManifestRationalFunctionQ[base, parameters] &&
  (exponent >= 0 || ! TrueQ[PossibleZeroQ[base]]);
ibpManifestRationalFunctionQ[_, _List] := False;

(* Decompose an expression as constant + Sum[coefficient_i master_i] without
   distributing scalar parameter expressions. A product is affine only when
   at most one factor depends on the master variables; all remaining factors
   stay together as its scalar coefficient. *)
ibpAffineMasterDecomposition[expression_, variables_List] := Module[
  {count, zero, variablePattern, walk},
  count = Length[variables];
  zero = ConstantArray[0, count];
  variablePattern = Alternatives @@ variables;
  walk[value_] := Module[
    {position, parts, factors, dependent, scalar, part},
    position = FirstPosition[variables, value, Missing["NotFound"], {1}];
    If[! MissingQ[position],
      Return[{0, UnitVector[count, First[position]]}, Module]
    ];
    If[FreeQ[value, variablePattern], Return[{value, zero}, Module]];
    Switch[Head[value],
      Plus,
        parts = walk /@ (List @@ value);
        If[MemberQ[parts, $Failed], Return[$Failed, Module]];
        {
          Total[parts[[All, 1]]],
          Total /@ Transpose[parts[[All, 2]]]
        },
      Times,
        factors = List @@ value;
        dependent = Select[factors, ! FreeQ[#, variablePattern] &];
        If[Length[dependent] =!= 1, Return[$Failed, Module]];
        scalar = Times @@ Select[factors, FreeQ[#, variablePattern] &];
        part = walk[First[dependent]];
        If[part === $Failed, Return[$Failed, Module]];
        {scalar part[[1]], scalar # & /@ part[[2]]},
      Power,
        If[value[[2]] =!= 1, Return[$Failed, Module]];
        walk[value[[1]]],
      _,
        $Failed
    ]
  ];
  walk[expression]
];

(* Preserve the algebraic contract for expressions whose written form is not
   affine but whose nonlinear master dependence cancels exactly. This path is
   deliberately reached only after the structure-preserving walker fails, so
   ordinary Kira output never pays for global expansion or CoefficientRules. *)
ibpExpandedAffineMasterDecomposition[expression_, variables_List] := Module[
  {expanded, monomials, count, constant, coefficients},
  expanded = Quiet@Check[Expand[expression], $Failed];
  If[expanded === $Failed || ! PolynomialQ[expanded, variables],
    Return[$Failed, Module]
  ];
  monomials = Quiet@Check[CoefficientRules[expanded, variables], $Failed];
  If[! ListQ[monomials] ||
      AnyTrue[monomials, Total[First[#]] > 1 &],
    Return[$Failed, Module]
  ];
  count = Length[variables];
  constant = Total@Cases[
    monomials, (powers_ -> coefficient_) /; Total[powers] === 0 :> coefficient
  ];
  coefficients = Table[
    Total@Cases[
      monomials, (powers_ -> coefficient_) /;
        powers === UnitVector[count, index] :> coefficient
    ],
    {index, count}
  ];
  {constant, coefficients}
];

ibpReductionExpressionQ[
  expression_,
  family_String,
  propagatorCount_Integer,
  parameters_List
] := Module[{integrals, variables, converted, decomposition, constant, coefficients},
  If[! FreeQ[HoldComplete[expression], _Real | _Missing | _Failure | $Failed],
    Return[False]
  ];
  integrals = DeleteDuplicates@Cases[expression, _IBPIntegralIR, {0, Infinity}];
  If[
    ! AllTrue[integrals, MatchQ[#, IBPIntegralIR[family, p_List] /;
      Length[p] === propagatorCount && AllTrue[p, IntegerQ]] &],
    Return[False]
  ];
  If[integrals === {}, Return[TrueQ[PossibleZeroQ[expression]], Module]];
  variables = Table[Unique["ibpMaster",{Temporary}], Length[integrals]];
  converted = expression /. Thread[integrals -> variables];
  decomposition = ibpAffineMasterDecomposition[converted, variables];
  If[decomposition === $Failed,
    decomposition = ibpExpandedAffineMasterDecomposition[converted, variables]
  ];
  If[decomposition === $Failed, Return[False, Module]];
  constant = decomposition[[1]];
  coefficients = decomposition[[2]];
  If[! TrueQ[PossibleZeroQ[constant]], Return[False, Module]];
  AllTrue[
    coefficients,
    (ibpManifestRationalFunctionQ[#, parameters] ||
      coefficientDomainRationalQ[#, parameters]) &
  ]
];

ibpValidateReductionRules[
  rules_,
  masters_List,
  problem : IBPReductionProblemIR[_, problemData_Association]
] := Module[{targets, family, count, parameters, left, right, integrals},
  targets = problemData["Targets"];
  family = problemData["Family"];
  count = Length[problemData["Propagators"]];
  parameters = problemData["Parameters"];
  If[
    ! ListQ[rules] || ! AllTrue[rules, MatchQ[#, _Rule] &] ||
      !DuplicateFreeQ[First/@rules] || !ContainsAll[First/@rules,targets],
    Return[Failure[
      "IBPReductionTargetsMismatch",
      <|"ExpectedTargets" -> targets, "Rules" -> HoldForm[rules]|>
    ]]
  ];
  If[
    ! AllTrue[masters, MatchQ[#, IBPIntegralIR[family, p_List] /;
      Length[p] === count && AllTrue[p, IntegerQ]] &],
    Return[Failure[
      "IBPMasterStructureInvalid",
      <|"Masters" -> HoldForm[masters]|>
    ]]
  ];
  Do[
    left = rule[[1]];
    right = rule[[2]];
    If[
      ! ibpReductionExpressionQ[right, family, count, parameters],
      Return[Failure[
        "IBPReductionCoefficientStructureInvalid",
        <|"Target" -> left, "RightHandSide" -> HoldForm[right]|>
      ], Module]
    ];
    integrals = DeleteDuplicates@Cases[right, _IBPIntegralIR, {0, Infinity}];
    If[! ContainsAll[masters, integrals],
      Return[Failure[
        "IBPReductionUsesUndeclaredMaster",
        <|"Target" -> left, "Integrals" -> integrals, "Masters" -> masters|>
      ], Module]
    ],
    {rule, rules}
  ];
  <|"Results" -> rules, "Masters" -> masters|>
];
