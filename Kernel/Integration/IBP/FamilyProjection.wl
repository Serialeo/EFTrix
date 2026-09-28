(* Exact source-integral-to-family construction. Source integrals and algebraic scratch data are consumed here; the result retains only reduction inputs and
   the coefficients needed to reconstruct the source integral. *)

ClearAll[ibpIntegralMonomialFactorQ,ibpNonzeroIntegralMonomials,
  ibpProjectionIneligible,
  ibpMergeParameterIntegralBindings,
  ibpProjectionParameterTerms,
  ibpProjectionComponentData,
  ibpProjectionLoopSupport,
  ibpProjectionPositiveQuadraticQ,
  ibpProjectionIndependentLoopBlockData,
  ibpProjectionFactorIndependentLoopBlocks,
  ibpFamilyProjection,
  ibpProjectionCollectComponents,
  BuildIBPFamilyProjection
];

ibpProjectionIneligible[tag_String, data_Association : <||>] :=
  loopScalarFailure[tag, data];

ibpMergeParameterIntegralBindings[None, binding_] := binding;
ibpMergeParameterIntegralBindings[binding_, None] := binding;
ibpMergeParameterIntegralBindings[
  left_Association,
  right_Association
] := Module[{variables, properties},
  If[left["Properties"]["Measure"] =!= right["Properties"]["Measure"],
    Return[ibpProjectionIneligible[
      "IBPProjectionParameterMeasureMismatch"
    ], Module]
  ];
  variables = Join[left["Variables"], right["Variables"]];
  If[! DuplicateFreeQ[variables],
    Return[ibpProjectionIneligible[
      "IBPProjectionDuplicateFeynmanParameter",
      <|"Variables" -> variables|>
    ], Module]
  ];
  properties = <|
    "VariableDimensions" -> Join[
      left["Properties"]["VariableDimensions"],
      right["Properties"]["VariableDimensions"]
    ],
    "Measure" -> left["Properties"]["Measure"],
    "ConvergenceConditions" -> DeleteDuplicates@Join[
      Lookup[left["Properties"], "ConvergenceConditions", {}],
      Lookup[right["Properties"], "ConvergenceConditions", {}]
    ],
    "AnalyticContinuation" ->
      "MeromorphicContinuationFromJointConvergenceDomain"
  |>;
  <|
    "Variables" -> variables,
    "Domains" -> Join[left["Domains"], right["Domains"]],
    "Properties" -> properties
  |>
];

ibpProjectionParameterTerms[combination_, markers_List] := Module[
  {rules, invalid},
  (* CoefficientRules can leave a non-polynomial marker inside a coefficient. *)
  If[markers =!= {} && ! PolynomialQ[combination, markers],
    Return[ibpProjectionIneligible[
      "IBPProjectionParameterComponentDecompositionFailed"
    ], Module]
  ];
  rules = If[markers === {},
    {{} -> combination},
    Quiet@Check[CoefficientRules[combination, markers], $Failed]
  ];
  If[rules === $Failed || ! ListQ[rules],
    Return[ibpProjectionIneligible[
      "IBPProjectionParameterComponentDecompositionFailed"
    ], Module]
  ];
  rules = Select[rules, Last[#] =!= 0 &];
  invalid = SelectFirst[rules,
    Function[rule, ! AllTrue[First[rule], MemberQ[{0, 1}, #] &]],
    Missing["NotFound"]
  ];
  If[! MissingQ[invalid],
    Return[ibpProjectionIneligible[
      "IBPProjectionParameterMarkerPowerUnsupported",
      <|"Powers" -> First[invalid]|>
    ], Module]
  ];
  rules
];

ibpProjectionComponentData[
  externalFactors_List,
  combinations_List,
  bindings_List,
  parameterData_List
] := Module[
  {markers, distinctCombinations, decompositions, termsByCombination, failure,
   components = {}, powers, coefficient, selected, merged},
  markers = Lookup[parameterData, "Marker", {}];
  (* Parameter terms depend on the combination and its markers. External
     factors and existing parameter bindings still belong to each source. *)
  distinctCombinations = DeleteDuplicates[combinations];
  decompositions = ibpProjectionParameterTerms[#, markers] & /@ distinctCombinations;
  failure = SelectFirst[decompositions, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  termsByCombination = AssociationThread[distinctCombinations, decompositions];
  Do[
    Do[
      powers = First[rule];
      coefficient = Last[rule];
      selected = Pick[parameterData, powers, 1];
      merged = Fold[
        ibpMergeParameterIntegralBindings,
        bindings[[i]],
        Lookup[selected, "ParameterIntegral", {}]
      ];
      If[FailureQ[merged], Return[merged, Module]];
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
  problem : IBPReductionProblemIR[problemID_, data_Association]
] := Module[
  {
    loops, external, propagators, count, family, targets, preferred,
    integralRows, supports, activeIndices, activeSupports, edges, blocks,
    lineBlocks, dropped, descriptors = {}, block, indices, blockLoops,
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
    IBPIntegralIR[family, row_List] :> row;
  If[! AllTrue[integralRows, ListQ[#] && Length[#] === count &],
    Return[<|"Problems" -> {problem}, "Rules" -> {}|>, Module]
  ];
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
  dropped = Flatten@Position[lineBlocks, 0];
  If[Intersection[activeIndices, dropped] =!= {},
    Return[<|"Problems" -> {problem}, "Rules" -> {}|>, Module]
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
      IBPIntegralIR[newFamily, #[[indices]]] & /@ integralRows[[;; Length[targets]]]
    ];
    newPreferred = If[preferred === {}, {},
      DeleteDuplicates[
        IBPIntegralIR[newFamily, #[[indices]]] & /@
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
      "Problem" -> IBPReductionProblemIR[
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
            IBPIntegralIR[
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
ibpIntegralMonomialFactorQ[factor_] := MatchQ[factor,_IBPIntegralIR|Power[_IBPIntegralIR,_Integer?Positive]];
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

ibpProjectionCollectComponents[projection_IBPFamilyProjectionIR] := Module[
  {data=projection[[2]],components,groups,combined,used,problems},
  components=data["Components"];
  groups=GatherBy[components,{#["ExternalFactor"],#["ParameterIntegral"]}&];
  (* Components with the same outer factor and parameter binding are added per
     integral monomial; exactly vanishing monomials are removed and the other
     coefficients are kept as exact sums, not brought to one fraction. *)
  combined=Map[Function[group,With[{coefficient=ibpNonzeroIntegralMonomials[
      Collect[Total[Lookup[group,"IntegralCombination"]],_IBPIntegralIR]]},
    If[coefficient===0,Nothing,
      Append[First[group],"IntegralCombination"->coefficient]]]],groups];
  used=DeleteDuplicates@Cases[Lookup[combined,"IntegralCombination",{}],_IBPIntegralIR,{0,Infinity}];
  problems=Map[Function[problem,With[{targets=Select[problem[[2,"Targets"]],MemberQ[used,#]&]},
    If[targets==={},Nothing,IBPReductionProblemIR[problem[[1]],
      Append[problem[[2]],"Targets"->targets]]]]],data["Problems"]];
  IBPFamilyProjectionIR[projection[[1]],Join[data,<|"Problems"->problems,"Components"->combined|>]]
];

(* The mathematical input of a source integral (as consumed by integral
   reduction modules) determines the projection; the task boundary converts
   once. *)
BuildIBPFamilyProjection[task_IntegralTaskIR] :=
  ibpFamilyProjection[integralTaskMathematicalInput[task, bareEvaluationSourceBinding[task]]];

(* The loop context (loop and cut momenta, external factor, loop integrand) is
   normally derived from the input itself; a caller that has already separated
   an exact non-family factor supplies the remaining context. *)
ibpFamilyProjection[input_Association] := loopScalarWithOrientationTable[Module[{projection},
  Do[projection=loopScalarProjectionScope[Module[{data=loopScalarDistributionData[input,liftPowers]},
    If[data===None || FailureQ[data],data,ibpFamilyProjection[data["Input"],data["Context"]]]]];
    If[projection=!=None,Return[projection,Module]],{liftPowers,{False,True}}];
  None
]];

ibpFamilyProjection[input_Association, context_Association] := Module[
  {
    sourceID, loops, externalFactor, loopIntegrand, loopSymbols,
    factorComponents, componentMarkers, componentExternalFactors,
    componentPowerKeys, componentParameters, parameterGroups, sharedParameter,
    parameterizedComponents, parameterBindings, extraParameterDimensions,
    extraAssumptions, precomputedSymbolicData, projectionInput,
    componentCombinations, componentIntegralRows, componentIntegralGroups,
    componentIntegralIndex, components,
    markedComponentIntegrands,
    decompositionParameters, parameterMarkers,
    failure,
    externalData, externalRecords, scalarRules, uVariables, denominatorRecords,
    decompositionData, rawSubfamilies,
    subfamilies, dimension, parameters, excludedSymbols,
    parameterDimensions, dimensionSymbols, kinematicParameters,
    kinematicDimensions,
    problems, blockFactorization, projection,
    projectionValidation,
    branchConditions, externalMomenta, familyPolynomials,
    boundaryWeights,
    cutBases, cutMomenta, invariants
  },
  sourceID = input["SourceBinding"]["ID"];
  loops = context["Loops"];
  cutBases = Lookup[context, "CutBases", {}];
  cutMomenta = Lookup[context, "CutMomenta", {}];
  externalFactor = context["ExternalFactor"];
  loopIntegrand = context["LoopIntegrand"];
  factorComponents = loopScalarFactorLoopComponents[loopIntegrand, loops];
  If[FailureQ[factorComponents], Return[factorComponents, Module]];
  componentExternalFactors =
    loopScalarProduct[{externalFactor, #["ExternalFactor"]}] & /@ factorComponents;
  loopSymbols = Array[
    Unique["EFTrix`Private`ibpl$", {Temporary}] &,
    Length[loops]
  ];
  externalData = loopScalarExternalData[input, loops, loopIntegrand];
  If[FailureQ[externalData], Return[externalData, Module]];
  externalRecords = externalData["Records"];
  invariants = Select[externalData["Invariants"], MatchQ[#["Value"], _Symbol] &];
  scalarRules = loopScalarExternalScalarRules[externalRecords, externalData["Invariants"]];
  If[FailureQ[scalarRules], Return[scalarRules, Module]];
  uVariables = Array[
    Unique["EFTrix`Private`ibpu$", {Temporary}] &,
    loopScalarScalarCoordinateCount[loops, externalRecords]
  ];
  componentPowerKeys = loopScalarSymbolicPowerKey[
      #["LoopIntegrand"], loops
    ] & /@ factorComponents;
  componentParameters = ConstantArray[Automatic, Length[factorComponents]];
  parameterGroups = GatherBy[Range[Length[factorComponents]],
    componentPowerKeys[[#]] &];
  Do[
    If[Length[componentPowerKeys[[First[group]]]] === 2,
      sharedParameter = Unique["EFTrix`Private`ibpx$", {Temporary}];
      componentParameters[[group]] = sharedParameter
    ],
    {group, parameterGroups}
  ];
  parameterizedComponents = MapThread[
    loopScalarParameterizeDependentSymbolicPowers[
      #1["LoopIntegrand"], loops, externalRecords, uVariables, input,
      cutMomenta, #2
    ] &,
    {factorComponents, componentParameters}
  ];
  failure = SelectFirst[
    parameterizedComponents, FailureQ, Missing["NotFound"]
  ];
  If[FailureQ[failure], Return[failure, Module]];
  parameterBindings = ibpMergeParameterIntegralBindings[Lookup[context,"ParameterIntegral",None],#]& /@
    Lookup[parameterizedComponents, "ParameterIntegral"];
  extraParameterDimensions = If[
    parameterizedComponents === {},
    <||>,
    Merge[Prepend[Lookup[parameterizedComponents, "ParameterDimensions"],
      Lookup[context,"ParameterDimensions",<||>]], First]
  ];
  extraAssumptions = DeleteDuplicates@Flatten[
    Prepend[Lookup[parameterizedComponents, "Assumptions"],Lookup[context,"Assumptions",{}]],
    1
  ];
  precomputedSymbolicData = Flatten[
    Lookup[parameterizedComponents, "SymbolicPowerData", {}],
    1
  ];
  projectionInput = Join[input, <|
    "LocalParameterAssumptions" -> extraAssumptions
  |>];
  componentMarkers = Array[
    Unique["EFTrix`Private`ibpc$", {Temporary}] &,
    Length[factorComponents]
  ];
  markedComponentIntegrands = MapThread[
    loopScalarProduct[{IRScalar[#1], #2["LoopIntegrand"]}] &,
    {componentMarkers, parameterizedComponents}
  ];
  loopIntegrand = loopScalarSum[markedComponentIntegrands];
  denominatorRecords = loopScalarDenominatorRecords[
    loopIntegrand, loops, loopSymbols, externalRecords, uVariables, projectionInput,
    cutBases, cutMomenta, precomputedSymbolicData
  ];
  If[FailureQ[denominatorRecords], Return[denominatorRecords, Module]];
  decompositionData = ibpFamilyDecomposeDenominators[
    markedComponentIntegrands,
    loops,
    loopSymbols,
    externalRecords,
    uVariables,
    denominatorRecords,
    scalarRules,
    componentMarkers
  ];
  If[FailureQ[decompositionData], Return[decompositionData, Module]];
  rawSubfamilies = decompositionData["Subfamilies"];
  (* The decomposition checks the zero-kernel boundary before returning an empty list. *)
  If[! ListQ[rawSubfamilies],
    Return[ibpProjectionIneligible[
      "IBPProjectionNonemptySubfamilyDecompositionRequired"
    ], Module]
  ];
  (* Integral labels distinguish subfamilies within this projection. Reduction
     results are bound to the complete problem definition and target set. *)
  subfamilies = MapIndexed[
    Function[{subfamily, index},
      Module[{family, componentIntegralData, integralData},
        family = "eftrix_ibp_" <> ToString[First[index]];
        componentIntegralData = ibpFamilyIntegralCombinations[
          subfamily["ComponentCoefficients"],
          subfamily["ScalarUBasis"],
          uVariables,
          subfamily["FamilyData"],
          family
        ];
        If[FailureQ[componentIntegralData],
          Return[componentIntegralData, Module]
        ];
        integralData = <|
          "Targets" -> DeleteDuplicates@Flatten[
            Lookup[componentIntegralData["Components"], "Targets", {}],
            1
          ],
          "BranchConditions" -> componentIntegralData["BranchConditions"]
        |>;
        Join[
          KeyDrop[subfamily, {"ComponentCoefficients", "ScalarUBasis"}],
          <|
            "Family" -> family,
            "IntegralData" -> integralData,
            "ComponentIntegralCombinations" ->
              KeyTake[
                componentIntegralData["Components"],
                {"Marker", "Combination"}
              ]
          |>
        ]
      ]
    ],
    rawSubfamilies
  ];
  If[AnyTrue[subfamilies, FailureQ],
    Return[SelectFirst[subfamilies, FailureQ], Module]
  ];
  (* A subfamily whose integrals all vanish on the cut contributes zero. *)
  subfamilies = Select[subfamilies, #["IntegralData"]["Targets"] =!= {} &];
  componentIntegralRows = Flatten[
    Lookup[subfamilies, "ComponentIntegralCombinations", {}],
    1
  ];
  componentIntegralGroups = GatherBy[
    componentIntegralRows,
    #["Marker"] &
  ];
  componentIntegralIndex = Association@Map[
    First[#]["Marker"] -> Total[Lookup[#, "Combination"]] &,
    componentIntegralGroups
  ];
  componentCombinations = Lookup[
    componentIntegralIndex,
    componentMarkers,
    0
  ];
  If[! FreeQ[componentCombinations, Alternatives @@ componentMarkers],
    Return[ibpProjectionIneligible[
      "IBPProjectionComponentMarkerEliminationFailed"
    ], Module]
  ];
  decompositionParameters = Lookup[
    decompositionData, "ParameterIntegrals", {}
  ];
  parameterMarkers = Lookup[decompositionParameters, "Marker", {}];
  components = ibpProjectionComponentData[
    componentExternalFactors,
    componentCombinations,
    parameterBindings,
    decompositionParameters
  ];
  If[FailureQ[components], Return[components, Module]];
  components = DeleteCases[
    components, KeyValuePattern["IntegralCombination" -> 0]
  ];
  extraParameterDimensions = Merge[
    Join[
      {extraParameterDimensions},
      Lookup[decompositionParameters, "ParameterDimensions", {}]
    ],
    First
  ];
  extraAssumptions = DeleteDuplicates@Join[
    extraAssumptions,
    Flatten[Lookup[decompositionParameters, "Assumptions", {}], 1]
  ];
  dimension = coefficientDomainToOrdinary[input["Integration"]["Dimension"]];
  If[MissingQ[dimension],
    Return[ibpProjectionIneligible[
      "IBPProjectionDimensionUnsupported",
      <|"Dimension" -> HoldForm[input["Integration"]["Dimension"]]|>
    ], Module]
  ];
  externalMomenta = loopScalarExternalBackendMomenta[externalRecords];
  boundaryWeights = Lookup[
    decompositionData["BoundaryValueWeights"], "Weight", {}
  ];
  excludedSymbols = Join[
    loopSymbols, externalMomenta, boundaryWeights, parameterMarkers
  ];
  familyPolynomials = Flatten[
    (#["FamilyData"]["ProblemPolynomials"] &) /@ subfamilies,
    1
  ];
  parameters = With[{used = {
      dimension,
      familyPolynomials,
      extraAssumptions,
      Lookup[components, "IntegralCombination", {}],
      Last /@ scalarRules,
      Values /@ Lookup[Lookup[subfamilies, "FamilyData"], "SymbolicIBP"]
    }},
    Sort@DeleteDuplicates@Join[
      loopScalarUserSymbols[used, excludedSymbols],
      Select[loopScalarDeclaredSymbols[input], ! FreeQ[used, #] &]]];
  parameterDimensions = loopScalarParameterDimensions[
    Complement[parameters, Join[
      Lookup[invariants, "Value", {}], Keys[extraParameterDimensions]
    ]], projectionInput];
  If[AssociationQ[parameterDimensions],
    parameterDimensions = Join[parameterDimensions,
      AssociationThread[Lookup[invariants, "Value", {}],
        Lookup[invariants, "MassDimension", {}]],
      extraParameterDimensions]];
  If[FailureQ[parameterDimensions], Return[parameterDimensions, Module]];
  dimensionSymbols = Select[parameters, ! FreeQ[dimension, #] &];
  kinematicParameters = Select[parameters, ! MemberQ[dimensionSymbols, #] &];
  kinematicDimensions = KeyTake[parameterDimensions, kinematicParameters];
  branchConditions = DeleteDuplicates@Join[
    externalData["BranchConditions"],
    extraAssumptions,
    Flatten[Lookup[denominatorRecords, "BranchConditions"], 1],
    decompositionData["BranchConditions"],
    Flatten[
      (#["IntegralData"]["BranchConditions"] &) /@ subfamilies,
      1
    ]
  ];
  problems = MapIndexed[
    Function[{subfamily, index},
      Module[{familyData, integralData, topSector, cut, active,
        cutEnergyMomenta, base, position, loopPosition},
        familyData = subfamily["FamilyData"];
        integralData = subfamily["IntegralData"];
        topSector = familyData["TopSector"];
        cut = familyData["Cut"];
        active = subfamily["ActiveDenominatorIndices"];
        cutEnergyMomenta = ConstantArray[0, Length[cut]];
        Do[
          If[cut[[i]] === 1,
            If[i > Length[active],
              Return[ibpProjectionIneligible[
                "IBPProjectionCutAuxiliaryLine",
                <|"Family" -> subfamily["Family"], "Index" -> i|>
              ], Module]
            ];
            base = denominatorRecords[[active[[i]], "SourceBase"]];
            If[MatchQ[base,_IRScalarPropagatorDenominator],Continue[]];
            position = FirstPosition[cutBases, base, Missing["NotFound"]];
            If[MissingQ[position],
              Return[ibpProjectionIneligible[
                "IBPProjectionCutSourceMismatch",
                <|"Family" -> subfamily["Family"], "Index" -> i|>
              ], Module]
            ];
            loopPosition = loopScalarVectorBackendExpression[
              cutMomenta[[First[position]]], loops, loopSymbols, externalRecords
            ];
            If[FailureQ[loopPosition], Return[loopPosition, Module]];
            cutEnergyMomenta[[i]] = loopPosition
          ],
          {i, Length[cut]}
        ];
        IBPReductionProblemIR[
          {sourceID, "IBPFamilyProjection", First[index]},
          Join[<|
            "Family" -> subfamily["Family"],
            "Dimension" -> dimension,
            "Propagators" -> familyData["ProblemPolynomials"],
            "LoopMomenta" -> loopSymbols,
            "ExternalMomenta" -> externalMomenta,
            "MomentumConservation" -> {},
            "ScalarProducts" -> scalarRules,
            "TopSector" -> topSector,
            "NumericRules" -> {},
            "Cut" -> cut,
            "Prescription" -> familyData["Prescription"],
            "SymbolicIBP" -> familyData["SymbolicIBP"],
            "Targets" -> integralData["Targets"],
            "PreferredIntegrals" -> {},
            "Parameters" -> parameters,
            "BranchConditions" -> branchConditions,
            "KinematicInvariantDimensions" -> kinematicDimensions
          |>, If[cutMomenta === {}, <||>,
            <|"CutEnergyMomenta" -> cutEnergyMomenta|>]]
        ]
      ]
    ],
    subfamilies
  ];
  If[AnyTrue[problems, FailureQ],
    Return[SelectFirst[problems, FailureQ], Module]
  ];
  blockFactorization = ibpProjectionFactorIndependentLoopBlocks[
    problems, components
  ];
  problems = blockFactorization["Problems"];
  components = blockFactorization["Components"];
  projection = IBPFamilyProjectionIR[
    {sourceID, "IBPFamilyProjection"},
    <|
      "Problems" -> problems,
      "Components" -> components,
      "FamilyMeasure" -> "MinkowskiDMeasure",
      "BoundaryValueWeights" -> decompositionData["BoundaryValueWeights"],
      "ExternalKinematics" -> Join[
        Thread[Lookup[invariants, "Value", {}] -> Lookup[invariants, "Expression", {}]],
        (#1["BackendMomentum"] -> canonicalizeIR[IRProduct[{
          IRScalar[#1["Scale"]], #1["Primitive"]}]] & /@ externalRecords)]
    |>
  ];
  ibpProjectionCollectComponents[projection]
];

BuildIBPFamilyProjection[task_] := loopScalarFailure[
  "InvalidIBPFamilyProjectionInput",
  <|"Task" -> HoldForm[task]|>
];

integralPipelineContract[BuildIBPFamilyProjection] = {{IntegralTaskIR},IBPFamilyProjectionIR,0};
