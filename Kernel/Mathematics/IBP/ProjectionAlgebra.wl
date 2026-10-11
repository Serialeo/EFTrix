(* Exact source-integral-to-family construction. Source integrals and algebraic scratch data are consumed here; the result retains only reduction inputs and
   the coefficients needed to reconstruct the source integral. *)

ClearAll[ibpIntegralMonomialFactorQ,ibpNonzeroIntegralMonomials,
  ibpProjectionLoopSupport,
  ibpProjectionPositiveQuadraticQ,
  ibpProjectionIndependentLoopBlockData,
  ibpProjectionFactorIndependentLoopBlocks,
  ibpProjectionCollectComponents];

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
  problem : (KeyValuePattern[{"ProblemID"->problemID_,"Specification"->data_Association}]?(RecordQ["IBPProblem"]))
] := Module[
  {
    loops, external, propagators, count, family, targets, preferred,
    integralRows, supports, activeIndices, activeSupports, edges, blocks,
    lineBlocks, descriptors = {}, block, indices, blockLoops,
    prescribed, quadraticPrescribed, quadraticSigns,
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
    Inactive[Integrate][(KeyValuePattern[{"Family"->family,"Powers"->row_List}]?(RecordQ["FamilyIntegral"]))] :> row;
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
    If[!ibpCompletePropagatorBasisQ[
      propagators[[indices]], blockLoops, external, data["ScalarProducts"]
    ],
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
      Inactive[Integrate][<|"Family"->newFamily,"Powers"->#[[indices]]|>] & /@ integralRows[[;; Length[targets]]]
    ];
    newPreferred = If[preferred === {}, {},
      DeleteDuplicates[
        Inactive[Integrate][<|"Family"->newFamily,"Powers"->#[[indices]]|>] & /@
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
      "Problem" -> <|"ProblemID"->{problemID, "IndependentLoopBlock", blockIndex},"Specification"->newData|>,
      "Family" -> newFamily,
      "Indices" -> indices,
      "Flips" -> flips
    |>],
    {blockIndex, Length[blocks]}
  ];
  oldIntegrals = targets;
  rules = Map[
    Function[integral,
      powers = integral[[1, "Powers"]];
      mapped = Times @@ Map[
        Function[descriptor,
          (-1)^Total[powers[[descriptor["Flips"]]]] *
            Inactive[Integrate][<|"Family"->descriptor["Family"],"Powers"->powers[[descriptor["Indices"]]]|>]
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
] := Module[{factorizations, rules, split, transformed},
  factorizations = ibpProjectionIndependentLoopBlockData /@ problems;
  rules = Flatten[Lookup[factorizations, "Rules", {}], 1];
  split = Association[Thread[First /@ rules -> True]];
  (* Only a combination containing a split integral changes; products of
     block integrals are distributed over the integrals alone, so scalar
     coefficients keep their form. *)
  transformed = Map[
    If[NoneTrue[Cases[#["IntegralCombination"], Inactive[Integrate][_?(RecordQ["FamilyIntegral"])], {0, Infinity}],
        KeyExistsQ[split, #] &],
      #,
      Join[#, <|
        "IntegralCombination" -> Expand[#["IntegralCombination"] /. rules,
          Inactive[Integrate][_?(RecordQ["FamilyIntegral"])]]
      |>]] &,
    components
  ];
  <|
    "Problems" -> Flatten[Lookup[factorizations, "Problems", {}], 1],
    "Components" -> transformed
  |>
];

(* Split a collected polynomial in family integrals into integral monomials and
   their coefficients, and drop exactly the monomials whose coefficient
   vanishes. Coefficients are tested, not replaced by their canonical form. *)
ibpIntegralMonomialFactorQ[factor_] := MatchQ[factor,Inactive[Integrate][_?(RecordQ["FamilyIntegral"])]|Power[Inactive[Integrate][_?(RecordQ["FamilyIntegral"])],_Integer?Positive]];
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

ibpProjectionCollectComponents[projection_?(RecordQ["IntegralFamilyProjection"])] := Module[
  {data=projection[[2]],components,groups,combined,used,problems},
  components=data["Components"];
  groups=GatherBy[components,{#["ExternalFactor"],#["ParameterIntegral"]}&];
  (* Components with the same outer factor and parameter binding are added per
     integral monomial; exactly vanishing monomials are removed and the other
     coefficients are kept as exact sums, not brought to one fraction. *)
  combined=Map[Function[group,With[{coefficient=ibpNonzeroIntegralMonomials[
      Collect[Total[Lookup[group,"IntegralCombination"]],Inactive[Integrate][_?(RecordQ["FamilyIntegral"])]]]},
    If[coefficient===0,Nothing,
      Append[First[group],"IntegralCombination"->coefficient]]]],groups];
  used=DeleteDuplicates@Cases[Lookup[combined,"IntegralCombination",{}],Inactive[Integrate][_?(RecordQ["FamilyIntegral"])],{0,Infinity}];
  problems=Map[Function[problem,With[{targets=Select[problem[[2,"Targets"]],MemberQ[used,#]&]},
    If[targets==={},Nothing,<|"ProblemID"->problem[[1]],"Specification"->Append[problem[[2]],"Targets"->targets]|>]]],data["Problems"]];
  <|"ProjectionID"->projection[[1]],"Projection"->Join[data,<|"Problems"->problems,"Components"->combined|>]|>
];
