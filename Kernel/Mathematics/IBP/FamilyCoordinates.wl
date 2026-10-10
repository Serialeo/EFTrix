(* Complete affine denominator coordinates and assemble a finite family combination. Scalarization and polynomial algorithms have separate owners. *)

ClearAll[
  ibpFamilyExactZeroQ,
  ibpFamilyNormalizeAffineRelation,
  ibpFamilyPartialFractionRelation,
  ibpFamilyCombineLaurentTerms,
  ibpFamilyDenominatorKey,
  ibpFamilyUnitNumerator,
  ibpFamilyRestoreNumerator,
  ibpFamilySplitComponentTerms,
  ibpFamilyDecomposeLaurentTerm,
  ibpFamilyDecomposeLaurentTerms,
  ibpFamilyIndependentDenominatorSetQ,
  ibpFamilyGroupIndependentTerms,
  ibpFamilyMonomialBasis,
  ibpFamilyAffineExpansion,
  ibpFamilyPartnerConstant,
  ibpFamilySymbolicLines,
  ibpFamilyFlipRecords,
  ibpFamilyDecomposeDenominators,
  ibpFamilyCompleteCoordinates,
  ibpFamilyIntegralCombinations
];

(* A combination polynomial in its family integrals vanishes exactly when every
   integral-monomial coefficient vanishes; testing them separately avoids a
   common denominator across unrelated integrals. Other expressions are
   brought to canonical rational form as a whole. *)
ibpFamilyExactZeroQ[expression_] := TrueQ@Quiet@Check[
  Module[{integrals = DeleteDuplicates@Cases[expression, Inactive[Integrate][_?(RecordQ["FamilyIntegral"])], {0, Infinity}]},
    If[integrals =!= {} && PolynomialQ[expression, integrals],
      AllTrue[Last /@ CoefficientRules[expression, integrals], identicallyZeroQ],
      identicallyZeroQ[expression]]],
  False
];

ibpFamilyNormalizeAffineRelation[coefficients_List, constant_] := Module[
  {togetherConstant, normalized, denominators, constantNumerator,
   conditionExpressions, branchConditions},
  togetherConstant = Together[constant];
  normalized = Cancel[Together[#/togetherConstant]] & /@ coefficients;
  denominators = DeleteDuplicates@DeleteCases[
    Denominator[Together[#]] & /@ Join[coefficients, {togetherConstant}],
    1 | -1
  ];
  constantNumerator = Numerator[togetherConstant];
  conditionExpressions = DeleteDuplicates@Join[
    Select[denominators, ! NumericQ[#] &],
    If[NumericQ[constantNumerator], {}, {constantNumerator}]
  ];
  branchConditions = (# != 0 &) /@ conditionExpressions;
  <|
    "Coefficients" -> normalized,
    "BranchConditions" -> branchConditions
  |>
];

(* A dependent active set is split by an affine relation sum_i c_i d_i = 1.
   Such a relation forbids the d_i from vanishing together, and with their i0
   it reads 1 + i0 sum_i c_i s_i, which tends to 1: the partial-fraction
   identity holds for any prescriptions.  A set admitting only homogeneous
   relations has no such identity. *)
ibpFamilyPartialFractionRelation[dependency_Association] := Module[
  {basis, constants, candidate,
   coefficients, constant, normalized},
  basis = dependency["NullSpaceBasis"];
  constants = dependency["RelationConstants"];
  candidate = SelectFirst[
    Range[Length[basis]],
    ! ibpFamilyExactZeroQ[constants[[#]]] &,
    Missing["NotFound"]
  ];
  If[MissingQ[candidate], Return[None, Module]];
  coefficients = Cancel[Together[#]] & /@ basis[[candidate]];
  constant = Cancel[Together[constants[[candidate]]]];
  normalized = ibpFamilyNormalizeAffineRelation[
    coefficients,
    constant
  ];
  normalized
];

(* Terms are combined per monomial and per component marker: markers are
   independent symbols, so coefficients of different markers never cancel
   and need no common denominator. *)
ibpFamilyCombineLaurentTerms[terms_List, markers_List:{}] := Module[{groups, combined, markerSet},
  markerSet = AssociationThread[markers, True];
  groups = GatherBy[
    terms,
    Append[Lookup[#, {"UPowers", "DenominatorPowers"}],
      Union@Cases[#["Coefficient"], m_Symbol /; KeyExistsQ[markerSet, m], {0, Infinity}, Heads -> True]] &
  ];
  combined = Map[
    Function[group,
      Join[
        First[group],
        <|"Coefficient" -> Cancel[Together[Total[Lookup[group, "Coefficient"]]]]|>
      ]
    ],
    groups
  ];
  Select[combined, ! ibpFamilyExactZeroQ[#["Coefficient"]] &]
];

(* Denominator decomposition is linear in the numerator monomial and in every
   component marker. Terms with the same integer denominator powers share one
   denominator decomposition. Derive it
   with unit coefficient and unit numerator, then restore the numerator of
   each source term without repeating the recursive partial-fraction tree. *)
ibpFamilyDenominatorKey[term_Association] := term["DenominatorPowers"];

ibpFamilyUnitNumerator[term_Association] := <|
    "Coefficient" -> 1,
    "UPowers" -> ConstantArray[0, Length[term["UPowers"]]],
    "DenominatorPowers" -> term["DenominatorPowers"]
  |>;

ibpFamilyRestoreNumerator[
  term_Association,
  result_Association
] := Module[{apply},
  apply[denominatorTerm_Association] := Join[
    term,
    KeyDrop[denominatorTerm, {"Coefficient", "UPowers"}],
    <|"Coefficient" -> Cancel@Together[
      term["Coefficient"] denominatorTerm["Coefficient"]
    ]|>
  ];
  Join[result, <|
    "Terms" -> (apply /@ result["Terms"])
  |>]
];

(* Every coefficient is linear in the markers; only the markers it contains
   are extracted. *)
ibpFamilySplitComponentTerms[
  terms_List,
  componentMarkers_List
] := With[{markerSet = AssociationThread[componentMarkers, True]},
  Flatten[Map[Function[term, With[{expanded = Expand[term["Coefficient"]]},
      Cases[{#, Coefficient[expanded, #]} & /@
          Union@Cases[expanded, m_Symbol /; KeyExistsQ[markerSet, m], {0, Infinity}, Heads -> True],
        {marker_, coefficient_} /; coefficient =!= 0 :>
          Join[term, <|"Coefficient" -> coefficient, "ComponentMarker" -> marker|>]]]],
    terms], 1]];

ibpFamilyDecomposeLaurentTerm[
  term_Association,
  denominatorRecords_List,
  uVariables_List
] := Module[{decompose, decomposeUnit, stateCache=<||>, dependencyCache=<||>},
  decompose[current_Association] := Module[{key=ibpFamilyDenominatorKey[current],value},
    If[!KeyExistsQ[stateCache,key],
      value=decomposeUnit[ibpFamilyUnitNumerator[current]];
      If[value === None || FailureQ[value],Return[value]];
      AssociateTo[stateCache,key->value]];
    ibpFamilyRestoreNumerator[current,stateCache[key]]
  ];
  decomposeUnit[current_Association] := Module[
    {powers, active, dependency, relation, nonzeroPositions, children,
     childPowers, child},
    powers = current["DenominatorPowers"];
    active = Select[
      Range[Length[powers]],
      powers[[#]] < 0 &
    ];
    If[active === {},
      Return[<|"Terms" -> {Join[current, <|"ActiveDenominatorIndices" -> {}|>]},
        "BranchConditions" -> {}|>, Module]
    ];
    If[!KeyExistsQ[dependencyCache,active],AssociateTo[dependencyCache,
      active->polynomialAffineDependencyData[
        Lookup[denominatorRecords[[active]],"UPolynomial"],uVariables]]];
    dependency=dependencyCache[active];
    If[FailureQ[dependency], Return[dependency, Module]];
    If[dependency["Rank"] === Length[active],
      Return[<|
        "Terms" -> {Join[current, <|"ActiveDenominatorIndices" -> active|>]},
        "BranchConditions" -> {}
      |>, Module]
    ];
    relation = ibpFamilyPartialFractionRelation[dependency];
    If[relation === None, Return[None, Module]];
    nonzeroPositions = Select[
      Range[Length[active]],
      ! ibpFamilyExactZeroQ[relation["Coefficients"][[#]]] &
    ];
    children = Map[
      Function[position,
        childPowers = powers;
        childPowers[[active[[position]]]] += 1;
        child = Join[
          current,
          <|
            "Coefficient" -> Cancel@Together[
              current["Coefficient"] relation["Coefficients"][[position]]
            ],
            "DenominatorPowers" -> childPowers
          |>
        ];
        (* A cut line raised to a non-negative power multiplies its delta by
           a power of its own argument: x delta(x) = 0, so the term vanishes. *)
        If[TrueQ[Lookup[denominatorRecords[[active[[position]]]], "CutQ", False]] &&
            childPowers[[active[[position]]]] >= 0,
          <|"Terms" -> {}, "BranchConditions" -> {}|>,
          decompose[child]]
      ],
      nonzeroPositions
    ];
    If[MemberQ[children, None], Return[None, Module]];
    If[AnyTrue[children, FailureQ],
      Return[SelectFirst[children, FailureQ], Module]
    ];
    <|
      "Terms" -> ibpFamilyCombineLaurentTerms[
        Flatten[Lookup[children, "Terms"], 1]
      ],
      "BranchConditions" -> DeleteDuplicates@Flatten[
        Join[{relation["BranchConditions"]}, Lookup[children, "BranchConditions"]],
        1
      ]
    |>
  ];
  decompose[term]
];

ibpFamilyDecomposeLaurentTerms[
  terms_List,
  denominatorRecords_List,
  uVariables_List
] := Module[
  {states, representatives, transformations, failure, position},
  states = PositionIndex[ibpFamilyDenominatorKey /@ terms];
  representatives = terms[[First /@ Values[states]]];
  transformations = ibpFamilyDecomposeLaurentTerm[
      ibpFamilyUnitNumerator[#], denominatorRecords, uVariables
    ] & /@ representatives;
  If[MemberQ[transformations, None], Return[None, Module]];
  failure = SelectFirst[transformations, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  position = AssociationThread[Keys[states], transformations];
  Map[
    Function[term,
      ibpFamilyRestoreNumerator[
        term, position[ibpFamilyDenominatorKey[term]]
      ]
    ],
    terms
  ]
];

ibpFamilyIndependentDenominatorSetQ[
  indices_List,
  denominatorRecords_List,
  uVariables_List
] := Module[{dependency},
  If[indices === {}, Return[True, Module]];
  dependency = polynomialAffineDependencyData[
    Lookup[denominatorRecords[[indices]], "UPolynomial"],
    uVariables
  ];
  ! FailureQ[dependency] && dependency["Rank"] === Length[indices]
];

ibpFamilyGroupIndependentTerms[
  terms_List,
  denominatorRecords_List,
  uVariables_List
] := Module[{ordered, groups = {}, active, position, merged, runs},
  ordered = SortBy[
    terms,
    {(-Length[#["ActiveDenominatorIndices"]]) &,
      ToString[#["ActiveDenominatorIndices"], InputForm] &}
  ];
  (* Terms with one active set are consecutive and join the same group. *)
  runs = SplitBy[ordered, #["ActiveDenominatorIndices"] &];
  Do[
    active = First[run]["ActiveDenominatorIndices"];
    position = SelectFirst[
      Range[Length[groups]],
      Function[index,
        ibpFamilyIndependentDenominatorSetQ[
            Union[groups[[index, "ActiveDenominatorIndices"]], active],
            denominatorRecords,
            uVariables
          ]
      ],
      Missing["NotFound"]
    ];
    If[
      MissingQ[position],
      AppendTo[groups, <|
        "ActiveDenominatorIndices" -> active,
        "Terms" -> run
      |>],
      merged = Union[groups[[position, "ActiveDenominatorIndices"]], active];
      groups[[position]] = <|
        "ActiveDenominatorIndices" -> merged,
        "Terms" -> Join[groups[[position, "Terms"]], run]
      |>
    ],
    {run, runs}
  ];
  groups
];

(* Separate coefficients from coordinate monomials before changing basis.
   Each row contains {basis index, coefficient} pairs for one source marker. *)
ibpFamilyMonomialBasis[
  terms_List, uVariables_List, denominatorRecords_List
] := Module[{powers, basisIndex, basis, componentGroups, coefficientRows},
  powers = DeleteDuplicates[
    Lookup[#, {"UPowers", "DenominatorPowers"}] & /@ terms
  ];
  basisIndex = AssociationThread[powers, Range[Length[powers]]];
  basis = Apply[
    Function[{numeratorPowers, denominatorPowers},
      (Times @@ MapThread[Power, {uVariables, numeratorPowers}]) *
        (Times @@ MapThread[Power,
          {Lookup[denominatorRecords, "UPolynomial"], denominatorPowers}])
    ],
    powers,
    {1}
  ];
  componentGroups = GatherBy[terms, #["ComponentMarker"] &];
  coefficientRows = Map[
    Function[group,
      <|
        "Marker" -> First[group]["ComponentMarker"],
        "Terms" -> Map[
          Function[term,
            {basisIndex[Lookup[term, {"UPowers", "DenominatorPowers"}]],
              term["Coefficient"]}
          ],
          group
        ]
      |>
    ],
    componentGroups
  ];
  <|"ScalarUBasis" -> basis, "ComponentCoefficients" -> coefficientRows|>
];

(* A record polynomial as c0 + sum c_j P_j of the given lines, or None when
   it is independent of them. Record polynomials are affine in u. *)
ibpFamilyAffineExpansion[index_Integer,lines_List,records_List,uVariables_List] := Module[
  {data,rows,constants,coefficients},
  data=polynomialAffineData[Lookup[records[[Append[lines,index]]],"UPolynomial"],uVariables];
  If[FailureQ[data],Return[data]];
  rows=data["Rows"];constants=data["Constants"];
  coefficients=If[lines==={},{},Quiet@Check[LinearSolve[Transpose[Most[rows]],Last[rows]],$Failed]];
  If[coefficients===$Failed || (lines==={} && !AllTrue[Last[rows],#===0&]) ||
      (lines=!={} && !AllTrue[Expand[Transpose[Most[rows]].coefficients-Last[rows]],#===0&]),Return[None]];
  <|"Coefficients"->coefficients,"Constant"->Together[Last[constants]-coefficients.Most[constants]]|>
];

(* The value c0 of d + d' on the support of the cut records, for symbolic
   bases d = normalization P; None when it is not constant there. *)
ibpFamilyPartnerConstant[r_Association,partner_Association,records_List,uVariables_List] := Module[
  {cut=Select[Range[Length[records]],TrueQ[Lookup[records[[#]],"CutQ",False]]&],data,rows,constants,c,sum},
  sum=Expand[r["Normalization"] records[[r["Record"],"UPolynomial"]]+
    partner["Normalization"] records[[partner["Record"],"UPolynomial"]]];
  data=polynomialAffineData[Append[Lookup[records[[cut]],"UPolynomial",{}],sum],uVariables];
  If[FailureQ[data],Return[None]];
  rows=data["Rows"];constants=data["Constants"];
  c=If[cut==={},{},Quiet@Check[LinearSolve[Transpose[Most[rows]],Last[rows]],$Failed]];
  If[c===$Failed || !AllTrue[Expand[If[cut==={},0 Last[rows],Transpose[Most[rows]].c]-Last[rows]],#===0&],Return[None]];
  Together[Last[constants]-If[cut==={},0,c.Most[constants]]]
];

(* Symbolic powers of one subfamily. A symbolic record r is a positive base
   d with d^s = (normalization P_r)^s for its record polynomial P_r, s
   vanishing at the point of the regulator limit; a family index is the
   power of 1/P, so d^s on a line adds -s to its symbolic index. A pole in
   the regulator arises at the zero of an uncut active line carrying its own
   symbolic power (a pole line). Exact: a record among the active lines
   carries its power; a record constant on the support is that constant; a
   record proportional to one line joins its power. A record with a partner,
   another symbolic base d' with d + d' = c0 constant on the support, and
   not itself a pole line, is c0^s: (d/c0)^s with 0 <= d/c0 <= 1 differs
   from 1 at first order in s uniformly in every other variable, and has no
   pole at d = 0 (Approximate). Any other record independent of the lines
   becomes a line with its power; otherwise None.
   {lines, symbolic index by line, marker values, approximation used}. *)
ibpFamilySymbolicLines[active_List,symbolic_List,records_List,uVariables_List,assumptions_] := Module[
  {lines=active,base=<||>,values=<||>,approximate=False,own,poles,pending,expansion,uncut,partner,c0,j,side,flips={}},
  own=Select[symbolic,MemberQ[active,#["Record"]] && !TrueQ[Lookup[records[[#["Record"]]],"CutQ",False]]&];
  poles=DeleteDuplicates[Lookup[own,"Record",{}]];
  Do[base[r["Record"]]=Lookup[base,r["Record"],0]-r["Exponent"];
    values[r["Marker"]]=r["Normalization"]^r["Exponent"],{r,own}];
  pending=Select[symbolic,!MemberQ[poles,#["Record"]]&];
  Do[
    expansion=ibpFamilyAffineExpansion[r["Record"],lines,records,uVariables];
    If[FailureQ[expansion],Return[expansion,Module]];
    uncut=If[expansion===None,None,Select[Transpose[{lines,expansion["Coefficients"]}],
      !TrueQ[Lookup[records[[#[[1]]]],"CutQ",False]] && !ibpFamilyExactZeroQ[#[[2]]]&]];
    partner=SelectFirst[DeleteCases[symbolic,r],ibpFamilyPartnerConstant[r,#,records,uVariables]=!=None&,None];
    Which[
      uncut==={},values[r["Marker"]]=(r["Normalization"] expansion["Constant"])^r["Exponent"],
      (* The positive base d = N c P_j of a symbolic power on line j: when
         N c < 0 the line is negative on the support and is flipped, so that
         d^s = (-N c)^s (-P_j)^s holds with positive bases. *)
      ListQ[uncut] && Length[uncut]===1 && ibpFamilyExactZeroQ[expansion["Constant"]],
        j=uncut[[1,1]];side=Refine[Sign[r["Normalization"] uncut[[1,2]]],assumptions];
        If[!MemberQ[{-1,1},side],Return[None,Module]];
        If[side===-1,flips=Union[flips,{j}]];
        base[j]=Lookup[base,j,0]-r["Exponent"];
        values[r["Marker"]]=(side r["Normalization"] uncut[[1,2]])^r["Exponent"],
      partner=!=None,
        c0=ibpFamilyPartnerConstant[r,partner,records,uVariables];
        values[r["Marker"]]=c0^r["Exponent"];approximate=True,
      expansion===None,
        AppendTo[lines,r["Record"]];base[r["Record"]]=Lookup[base,r["Record"],0]-r["Exponent"];
        values[r["Marker"]]=r["Normalization"]^r["Exponent"],
      True,Return[None,Module]],{r,pending}];
  <|"Lines"->lines,"SymbolicBase"->base,"Values"->values,"Flips"->flips,"Approximate"->approximate|>
];

(* A flipped line: -P with the opposite boundary side. A term P^p becomes
   (-1)^p (-P)^p. *)
ibpFamilyFlipRecords[records_List,{}] := records;
ibpFamilyFlipRecords[records_List,flips_List] := MapAt[
  Join[#,<|"UPolynomial"->-#["UPolynomial"],"ProblemPolynomial"->-#["ProblemPolynomial"],
    "Prescription"->-#["Prescription"]|>]&,records,List/@flips];

ibpFamilyDecomposeDenominators[
  scalarInputs_List,uVariables_List,denominatorRecords_List,coordinates_Association
] := Module[
  {formalDenominators=coordinates["DenominatorVariables"],formalScalars=scalarInputs,
   componentMarkers=coordinates["ComponentMarkers"],
   loopSymbolSpec=coordinates["LoopSymbols"],
   externalRecords=(<|"BackendMomentum"->#|>&/@coordinates["ExternalMomenta"]),
   scalarRules=coordinates["ScalarRules"],symbolic=Lookup[coordinates,"SymbolicRecords",{}],
   laurents,parsedTerms,failure,termDecompositions,
   finalTerms,groups,subfamilies,branchConditions,uCount=Length[uVariables],records=denominatorRecords,
   denominatorCount=Length[denominatorRecords]},
  formalScalars=ibpFamilyCancelUnprescribedFactors[#,uVariables,denominatorRecords,formalDenominators]&/@formalScalars;
  failure=SelectFirst[formalScalars,FailureQ,None];If[FailureQ[failure],Return[failure]];
  laurents = Map[
    polynomialLaurentDecomposition[
      #, Join[uVariables, formalDenominators]
    ] &,
    formalScalars
  ];
  failure = SelectFirst[laurents, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  parsedTerms = Map[
    Function[item,
      With[
        {uPowers = Take[item[[1]], uCount],
         denominatorPowers = Take[
           item[[1]], {uCount + 1, uCount + denominatorCount}
         ]},
        If[
          AnyTrue[uPowers, # < 0 &],
          Return[None,Module],
          <|
            "Coefficient" -> item[[2]],
            "UPowers" -> uPowers,
            "DenominatorPowers" -> denominatorPowers
          |>
        ]
      ]
    ],
    Flatten[Lookup[laurents, "Terms"], 1]
  ];
  termDecompositions = ibpFamilyDecomposeLaurentTerms[
    parsedTerms, records, uVariables
  ];
  If[termDecompositions === None || FailureQ[termDecompositions], Return[termDecompositions, Module]];
  finalTerms = ibpFamilyCombineLaurentTerms[
    Flatten[(#["Terms"] &) /@ termDecompositions, 1], componentMarkers
  ];
  groups = ibpFamilyGroupIndependentTerms[
    finalTerms, records, uVariables
  ];
  (* Symbolic powers are resolved per subfamily; a line that carries only a
     symbolic power is outside the top sector of integer indices. *)
  subfamilies = Map[
    Function[group,
      Module[{active, resolved, lines, lineRecords, componentTerms, basis, familyData},
        active = group["ActiveDenominatorIndices"];
        resolved = ibpFamilySymbolicLines[active, symbolic, records, uVariables, coordinates["Assumptions"]];
        If[resolved === None, Return[None, Module]];
        lines = resolved["Lines"];
        lineRecords = ibpFamilyFlipRecords[records, resolved["Flips"]];
        componentTerms = ibpFamilySplitComponentTerms[
          Map[Append[#, "Coefficient" -> Cancel[Together[
              (-1)^Total[#["DenominatorPowers"][[resolved["Flips"]]]] #["Coefficient"] /. resolved["Values"]]]] &,
            group["Terms"]], componentMarkers
        ];
        basis = ibpFamilyMonomialBasis[componentTerms, uVariables, lineRecords];
        familyData = ibpFamilyCompleteCoordinates[
          lineRecords[[lines]], loopSymbolSpec, externalRecords, uVariables, scalarRules
        ];
        If[familyData === None || FailureQ[familyData], Return[familyData, Module]];
        familyData["TopSector"] = MapIndexed[If[First[#2] <= Length[lines] && !MemberQ[active, lines[[First[#2]]]], 0, #1] &,
          familyData["TopSector"]];
        Join[<|
          "ActiveDenominatorIndices" -> lines,
          "FamilyData" -> familyData,
          "SymbolicIBP" -> Association[KeyValueMap[First@FirstPosition[lines, #1] -> #2 &, resolved["SymbolicBase"]]],
          "Approximate" -> resolved["Approximate"]
        |>, basis]
      ]
    ],
    groups
  ];
  If[MemberQ[subfamilies, None], Return[None, Module]];
  failure = SelectFirst[subfamilies, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  branchConditions = DeleteDuplicates@Flatten[
    Lookup[termDecompositions,"BranchConditions"],
    1
  ];
  <|
    "BranchConditions" -> branchConditions,
    "Subfamilies" -> subfamilies
  |>
];

ibpFamilyCompleteCoordinates[
  denominatorRecords_List,
  loopSymbolSpec_,
  externalRecords_List,
  uVariables_List,
  scalarRules_List
] := Module[
  {loopSymbols, loopCount, externalCount, count, denominatorCount, rows, rank,
   candidates, selected = {}, selectedRows, targetRank, row, newRank,
   polynomials, uPolynomials, prescriptions, cuts, affine, loopPairs},
  loopSymbols = ibpLoopList[loopSymbolSpec];
  loopCount = Length[loopSymbols];
  externalCount = Length[externalRecords];
  count = Length[uVariables];
  denominatorCount = Length[denominatorRecords];
  If[denominatorCount > count, Return[None, Module]];
  affine = polynomialAffineData[
    Lookup[denominatorRecords, "UPolynomial", {}], uVariables
  ];
  If[FailureQ[affine], Return[affine, Module]];
  rows = affine["Rows"];
  rank = If[rows === {}, 0, MatrixRank[rows]];
  If[rank < Length[rows], Return[None, Module]];
  loopPairs = ibpLoopPairs[loopCount];
  candidates = Join[
    Map[
      Function[pair,
        Module[{i, j, ii, jj, ij},
          i = pair[[1]];
          j = pair[[2]];
          ii = ibpLoopCoordinateIndex[i, i, loopCount];
          If[
            i === j,
            <|
              "ProblemPolynomial" -> loopSymbols[[i]]^2,
              "UPolynomial" -> uVariables[[ii]],
              "Prescription" -> 0
            |>,
            jj = ibpLoopCoordinateIndex[j, j, loopCount];
            ij = ibpLoopCoordinateIndex[i, j, loopCount];
            <|
              "ProblemPolynomial" -> Expand[(loopSymbols[[i]] - loopSymbols[[j]])^2],
              "UPolynomial" -> Expand[
                uVariables[[ii]] - 2 uVariables[[ij]] + uVariables[[jj]]
              ],
              "Prescription" -> 0
            |>
          ]
        ]
      ],
      loopPairs
    ],
    Flatten@Table[
      With[
        {
          ii = ibpLoopCoordinateIndex[i, i, loopCount],
          ie = ibpExternalCoordinateIndex[
            i, externalIndex, loopCount, externalCount
          ],
          externalMomentum = externalRecords[[externalIndex, "BackendMomentum"]],
          scalar = Expand[
            externalRecords[[externalIndex, "BackendMomentum"]]^2 /. scalarRules
          ]
        },
        <|
          "ProblemPolynomial" -> Expand[(loopSymbols[[i]] - externalMomentum)^2],
          "UPolynomial" -> Expand[
            uVariables[[ii]] - 2 uVariables[[ie]] + scalar
          ],
          "Prescription" -> 0
        |>
      ],
      {i, loopCount}, {externalIndex, externalCount}
    ]
  ];
  candidates = Select[
    candidates,
    ! MemberQ[Lookup[denominatorRecords, "UPolynomial", {}], #["UPolynomial"]] &
  ];
  selectedRows = rows;
  targetRank = count;
  Do[
    If[rank >= targetRank, Break[]];
    row = Coefficient[candidate["UPolynomial"], uVariables];
    newRank = MatrixRank[Append[selectedRows, row]];
    If[newRank > rank,
      AppendTo[selected, candidate];
      AppendTo[selectedRows, row];
      rank = newRank
    ],
    {candidate, candidates}
  ];
  If[rank =!= targetRank, Return[None, Module]];
  polynomials = Join[
    Lookup[denominatorRecords, "ProblemPolynomial", {}],
    Lookup[selected, "ProblemPolynomial", {}]
  ];
  uPolynomials = Join[
    Lookup[denominatorRecords, "UPolynomial", {}],
    Lookup[selected, "UPolynomial", {}]
  ];
  prescriptions = Join[
    Lookup[denominatorRecords, "Prescription", {}],
    Lookup[selected, "Prescription", {}]
  ];
  cuts = Boole[TrueQ[Lookup[#, "CutQ", False]]] & /@
    Join[denominatorRecords, selected];
  <|
    "ProblemPolynomials" -> polynomials,
    "UPolynomials" -> uPolynomials,
    "TopSector" -> Join[
      ConstantArray[1, denominatorCount],
      ConstantArray[0, Length[selected]]
    ],
    "Cut" -> cuts,
    "Prescription" -> prescriptions
  |>
];

(* Negative denominator powers are coordinates of this completed family;
   numerator powers are nonnegative. Each basis element is therefore Laurent
   on its own. Its exact coordinate conversion and reconstruction apply to
   every scalar-weighted source row by linearity. *)
ibpFamilyIntegralCombinations[
  componentData_List, scalarUBasis_List, uVariables_List,
  familyData_Association, family_String
] := Module[
  {zVariables, coordinateMap, decompositions, basisTerms, combineRow,
   normalizeCoefficient, integralCombination, rows, rowIndex, integralRows,
   coefficients, normalizedCoefficients, combinations, components, failure},
  zVariables = Array[
    executionSymbol["ibpz"] &,
    Length[familyData["UPolynomials"]]
  ];
  coordinateMap = polynomialAffineCoordinateMap[
    familyData["UPolynomials"], uVariables, zVariables
  ];
  If[FailureQ[coordinateMap], Return[coordinateMap, Module]];
  decompositions = polynomialLaurentDecomposition[
      # /. coordinateMap["InverseRules"], zVariables
    ] & /@ scalarUBasis;
  failure = SelectFirst[decompositions, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  basisTerms = Lookup[decompositions, "Terms"];
  combineRow[row_List] := Module[{terms, groups},
    terms = Flatten[Apply[
      Function[{basisIndex, coefficient},
        Function[{powers, basisCoefficient},
          {powers, coefficient basisCoefficient}
        ] @@@ basisTerms[[basisIndex]]
      ],
      row,
      {1}
    ], 1];
    groups = GatherBy[terms, First];
    Map[
      Function[group,
        {First[group][[1]], Total[group[[All, 2]]]}
      ],
      groups
    ]
  ];
  normalizeCoefficient[coefficient_] := Module[{normalized},
    normalized = Cancel@Together[coefficient];
    If[ibpFamilyExactZeroQ[normalized], 0, normalized]
  ];
  integralCombination[row_List] := Module[{pairs},
    pairs = Function[{powers, coefficient},
      {Inactive[Integrate][<|"Family"->family,"Powers"->-powers|>], normalizedCoefficients[coefficient]}
    ] @@@ row;
    pairs = Select[pairs, Last[#] =!= 0 &];
    (* A cut line with non-positive index carries (k^2)^n delta(k^2) with
       n >= 1, which vanishes identically as a distribution. *)
    pairs = Select[
      pairs,
      ! MemberQ[
        Pick[#[[1, 1, "Powers"]], familyData["Cut"], 1], _?NonPositive
      ] &
    ];
    <|
      "Combination" -> Total[Times @@@ pairs],
      "Targets" -> DeleteDuplicates[First /@ pairs]
    |>
  ];
  (* Identical coefficient rows have the same image under this linear map,
     even when their external factors and source markers differ. This table
     belongs to the current coordinate map only. Restore every marker in the
     original component order; no source rows are combined or discarded. *)
  rows = DeleteDuplicates[Lookup[componentData, "Terms"]];
  rowIndex = AssociationThread[rows, Range[Length[rows]]];
  integralRows = combineRow /@ rows;
  (* Different rows can also contain identical coefficient sums. Normalize
     and check each distinct sum once within this coordinate conversion. *)
  coefficients = DeleteDuplicates[Last /@ Flatten[integralRows, 1]];
  normalizedCoefficients = AssociationThread[
    coefficients, normalizeCoefficient /@ coefficients
  ];
  combinations = integralCombination /@ integralRows;
  components = Map[
    Function[component,
      Join[KeyTake[component, {"Marker"}],
        combinations[[rowIndex[component["Terms"]]]]]
    ],
    componentData
  ];
  <|
    "Components" -> components,
    "BranchConditions" -> coordinateMap["BranchConditions"]
  |>
];
