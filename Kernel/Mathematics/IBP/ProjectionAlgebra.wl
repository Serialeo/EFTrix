(* Exact source-integral-to-family construction. Source integrals and algebraic scratch data are consumed here; the result retains only reduction inputs and
   the coefficients needed to reconstruct the source integral. *)

ClearAll[ibpIntegralMonomialFactorQ,ibpNonzeroIntegralMonomials,
  ibpProjectionParameterTerms,
  ibpProjectionComponentData,
  ibpProjectionLoopSupport,
  ibpProjectionPositiveQuadraticQ,
  ibpProjectionIndependentLoopBlockData,
  ibpProjectionFactorIndependentLoopBlocks,
  ibpProjectionCollectComponents];

ibpProjectionParameterTerms[combination_, markers_List] := Select[
  If[markers === {}, {{} -> combination}, CoefficientRules[combination, markers]],
  Last[#] =!= 0 &
];

ibpProjectionComponentData[
  externalFactors_List,
  combinations_List,
  bindings_List,
  parameterData_List
] := Module[
  {markers, distinctCombinations, decompositions, termsByCombination,
   components = {}, powers, coefficient, selected, merged},
  markers = Lookup[parameterData, "Marker", {}];
  (* Parameter terms depend on the combination and its markers. External
     factors and existing parameter bindings still belong to each source. *)
  distinctCombinations = DeleteDuplicates[combinations];
  decompositions = ibpProjectionParameterTerms[#, markers] & /@ distinctCombinations;
  termsByCombination = AssociationThread[distinctCombinations, decompositions];
  Do[
    Do[
      powers = First[rule];
      coefficient = Last[rule];
      selected = Pick[parameterData, powers, 1];
      merged = Fold[scalarMergeBindings, bindings[[i]],
        Lookup[selected, "ParameterIntegral", {}]];
      AppendTo[components, <|
        "ExternalFactor" -> externalFactors[[i]],
        "IntegralCombination" -> coefficient,
        "ParameterIntegral" -> merged
      |>],
      {rule, termsByCombination[combinations[[i]]]}
    ],
    {i, Length[combinations]}
  ];
  components
];

ibpProjectionLoopSupport[polynomial_, loops_List] :=
  Select[loops, ! FreeQ[polynomial, #] &];

(* This is only an orientation test.  Full propagator reconstruction remains
   the backend input adapter's responsibility.  Requiring an exact rank-one
   form and a positive diagonal pivot selects the same sign convention used
   for ordinary quadratic propagators without treating a general quadratic
   ISP as a shell. *)
ibpProjectionPositiveQuadraticQ[polynomial_, momenta_List] := Module[
  {matrix},
  matrix = Quiet@Check[
    Table[D[Expand[polynomial], momenta[[i]], momenta[[j]]]/2,
      {i, Length[momenta]}, {j, Length[momenta]}],
    $Failed
  ];
  ListQ[matrix] &&
    AllTrue[Flatten[matrix], IntegerQ[#] || MatchQ[#, _Rational] &] &&
    MatrixRank[matrix] === 1 &&
    AnyTrue[Diagonal[matrix], TrueQ[# > 0] &]
];

(* Split a completed family only when its actual target integrands prove an
   exact product measure.  Lines used by a target, top sector, cut or symbolic
   base power create loop-momentum connectivity.  A cross-block auxiliary line
   may be dropped only when every target gives it zero power.  Each resulting
   block must itself be a complete scalar-product coordinate basis.

   A prescribed linear line may then be reversed inside its own block:
     (P+i s 0)^(-n) = (-1)^n (-P-i s 0)^(-n).
   Quadratic shells and symbolic base powers are never reversed here. *)
ibpProjectionIndependentLoopBlockData[
  problem : IBPProblem[problemID_, data_Association]
] := Module[
  {
    loops, external, propagators, count, family, targets, preferred,
    integralRows, supports, activeIndices, activeSupports, edges, blocks,
    lineBlocks, descriptors = {}, block, indices, blockLoops,
    coordinates, prescribed, quadraticPrescribed, quadraticSigns,
    targetPrescription, flips, newFamily, newData, newTargets, newPreferred,
    newSymbolic, cutEnergy, oldIntegrals, rules,
    mapped, powers
  },
  loops = data["LoopMomenta"];
  external = data["ExternalMomenta"];
  propagators = data["Propagators"];
  count = Length[propagators];
  family = data["Family"];
  targets = data["Targets"];
  preferred = data["PreferredIntegrals"];
  integralRows = Join[targets, preferred] /.
    FamilyIntegral[family, row_List] :> row;
  supports = ibpProjectionLoopSupport[#, loops] & /@ propagators;
  activeIndices = Select[
    Range[count],
    Function[index,
      data["TopSector"][[index]] === 1 ||
        data["Cut"][[index]] === 1 ||
        KeyExistsQ[data["SymbolicIBP"], index] ||
        AnyTrue[integralRows, #[[index]] =!= 0 &]
    ]
  ];
  activeSupports = supports[[activeIndices]];
  If[MemberQ[activeSupports, {}],
    Return[<|"Problems" -> {problem}, "Rules" -> {}|>, Module]
  ];
  edges = DeleteDuplicates@Flatten[
    (UndirectedEdge @@ # &) /@ Subsets[#, {2}] & /@ activeSupports
  ];
  blocks = ConnectedComponents[Graph[loops, edges]];
  blocks = SortBy[
    blocks,
    Min[Flatten[FirstPosition[loops, #] & /@ #]] &
  ];
  If[Length[blocks] < 2,
    Return[<|"Problems" -> {problem}, "Rules" -> {}|>, Module]
  ];
  lineBlocks = Map[
    Function[support,
      If[support === {}, 0,
        SelectFirst[
          Range[Length[blocks]],
          ContainsAll[blocks[[#]], support] &,
          0
        ]
      ]
    ],
    supports
  ];
  Do[
    block = blocks[[blockIndex]];
    indices = Flatten@Position[lineBlocks, blockIndex];
    blockLoops = Select[loops, MemberQ[block, #] &];
    If[indices === {} ||
        AnyTrue[integralRows, AllTrue[#[[indices]], SameQ[#, 0] &] &],
      Return[<|"Problems" -> {problem}, "Rules" -> {}|>, Module]
    ];
    coordinates = ibpPropagatorCoordinates[
      propagators[[indices]], blockLoops, external, data["ScalarProducts"]
    ];
    If[FailureQ[coordinates],
      Return[<|"Problems" -> {problem}, "Rules" -> {}|>, Module]
    ];
    prescribed = Select[
      indices,
      data["TopSector"][[#]] === 1 &&
        data["Cut"][[#]] === 0 &&
        data["Prescription"][[#]] =!= 0 &
    ];
    quadraticPrescribed = Select[
      prescribed,
      ibpProjectionPositiveQuadraticQ[
        propagators[[#]], Join[blockLoops, external]
      ] &
    ];
    quadraticSigns = DeleteDuplicates[
      data["Prescription"][[quadraticPrescribed]]
    ];
    If[Length[quadraticSigns] > 1,
      Return[<|"Problems" -> {problem}, "Rules" -> {}|>, Module]
    ];
    targetPrescription = Which[
      Length[quadraticSigns] === 1, First[quadraticSigns],
      prescribed =!= {}, data["Prescription"][[First[prescribed]]],
      True, 0
    ];
    flips = If[targetPrescription === 0, {},
      Select[
        prescribed,
        data["Prescription"][[#]] === -targetPrescription &
      ]
    ];
    If[Intersection[flips, quadraticPrescribed] =!= {} ||
        AnyTrue[flips, KeyExistsQ[data["SymbolicIBP"], #] &],
      Return[<|"Problems" -> {problem}, "Rules" -> {}|>, Module]
    ];
    newFamily = family <> "_loopblock_" <> ToString[blockIndex];
    newTargets = DeleteDuplicates[
      FamilyIntegral[newFamily, #[[indices]]] & /@ integralRows[[;; Length[targets]]]
    ];
    newPreferred = If[preferred === {}, {},
      DeleteDuplicates[
        FamilyIntegral[newFamily, #[[indices]]] & /@
          integralRows[[Length[targets] + 1 ;;]]
      ]
    ];
    newSymbolic = Association@DeleteCases[
      MapIndexed[
        If[KeyExistsQ[data["SymbolicIBP"], #1],
          First[#2] -> data["SymbolicIBP"][#1],
          Nothing
        ] &,
        indices
      ],
      Nothing
    ];
    newData = Join[data, <|
      "Family" -> newFamily,
      "Propagators" -> MapThread[
        If[MemberQ[flips, #2], -#1, #1] &,
        {propagators[[indices]], indices}
      ],
      "LoopMomenta" -> blockLoops,
      "TopSector" -> data["TopSector"][[indices]],
      "Cut" -> data["Cut"][[indices]],
      "Prescription" -> MapThread[
        If[MemberQ[flips, #2], -#1, #1] &,
        {data["Prescription"][[indices]], indices}
      ],
      "SymbolicIBP" -> newSymbolic,
      "Targets" -> newTargets,
      "PreferredIntegrals" -> newPreferred
    |>];
    If[KeyExistsQ[data, "CutEnergyMomenta"],
      cutEnergy = data["CutEnergyMomenta"];
      newData = Join[newData, <|
        "CutEnergyMomenta" -> If[cutEnergy === {}, {}, cutEnergy[[indices]]]
      |>]
    ];
    AppendTo[descriptors, <|
      "Problem" -> IBPProblem[
        {problemID, "IndependentLoopBlock", blockIndex},
        newData
      ],
      "Family" -> newFamily,
      "Indices" -> indices,
      "Flips" -> flips
    |>],
    {blockIndex, Length[blocks]}
  ];
  oldIntegrals = targets;
  rules = Map[
    Function[integral,
      powers = integral[[2]];
      mapped = Times @@ Map[
        Function[descriptor,
          (-1)^Total[powers[[descriptor["Flips"]]]] *
            FamilyIntegral[
              descriptor["Family"],
              powers[[descriptor["Indices"]]]
            ]
        ],
        descriptors
      ];
      integral -> mapped
    ],
    oldIntegrals
  ];
  <|
    "Problems" -> Lookup[descriptors, "Problem"],
    "Rules" -> rules
  |>
];

ibpProjectionFactorIndependentLoopBlocks[
  problems_List,
  components_List
] := Module[{factorizations, rules, transformed},
  factorizations = ibpProjectionIndependentLoopBlockData /@ problems;
  rules = Flatten[Lookup[factorizations, "Rules", {}], 1];
  transformed = If[rules === {},
    components,
    Map[
      Join[#, <|
        "IntegralCombination" -> Expand[#["IntegralCombination"] /. rules]
      |>] &,
      components
    ]
  ];
  <|
    "Problems" -> Flatten[Lookup[factorizations, "Problems", {}], 1],
    "Components" -> transformed
  |>
];

(* Split a collected polynomial in family integrals into integral monomials and
   their coefficients, and drop exactly the monomials whose coefficient
   vanishes. Coefficients are tested, not replaced by their canonical form. *)
ibpIntegralMonomialFactorQ[factor_] := MatchQ[factor,_FamilyIntegral|Power[_FamilyIntegral,_Integer?Positive]];
ibpNonzeroIntegralMonomials[expression_] := Module[{terms,pairs},
  terms=If[Head[expression]===Plus,List@@expression,{expression}];
  pairs=Map[Function[term,With[{factors=If[Head[term]===Times,List@@term,{term}]},
    {Times@@Select[factors,ibpIntegralMonomialFactorQ],Times@@Select[factors,!ibpIntegralMonomialFactorQ[#]&]}]],terms];
  pairs={#[[1,1]],Total[#[[All,2]]]}&/@GatherBy[pairs,First];
  Total[Times@@@Select[pairs,!identicallyZeroQ[Last[#]]&]]
];

(* Add only coefficients with exactly the same external factor and bound
   parameter integral. This is finite linearity inside one source, never a
   cancellation between independently reported physical cuts. Zero targets
   are removed before any family inventory or native backend is constructed. *)

ibpProjectionCollectComponents[projection_IntegralFamilyProjection] := Module[
  {data=projection[[2]],components,groups,combined,used,problems},
  components=data["Components"];
  groups=GatherBy[components,{#["ExternalFactor"],#["ParameterIntegral"]}&];
  (* Components with the same outer factor and parameter binding are added per
     integral monomial; exactly vanishing monomials are removed and the other
     coefficients are kept as exact sums, not brought to one fraction. *)
  combined=Map[Function[group,With[{coefficient=ibpNonzeroIntegralMonomials[
      Collect[Total[Lookup[group,"IntegralCombination"]],_FamilyIntegral]]},
    If[coefficient===0,Nothing,
      Append[First[group],"IntegralCombination"->coefficient]]]],groups];
  used=DeleteDuplicates@Cases[Lookup[combined,"IntegralCombination",{}],_FamilyIntegral,{0,Infinity}];
  problems=Map[Function[problem,With[{targets=Select[problem[[2,"Targets"]],MemberQ[used,#]&]},
    If[targets==={},Nothing,IBPProblem[problem[[1]],
      Append[problem[[2]],"Targets"->targets]]]]],data["Problems"]];
  IntegralFamilyProjection[projection[[1]],Join[data,<|"Problems"->problems,"Components"->combined|>]]
];
