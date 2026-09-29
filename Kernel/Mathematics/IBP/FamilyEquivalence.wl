(* Exact reduction-family coordinate mapping under dummy loop/external
   relabeling and propagator reordering. *)

ClearAll[
  ibpFamilyEquivalenceFailure,
  ibpFamilyCanonicalLoop,
  ibpFamilyCanonicalExternal,
  ibpFamilyCanonicalString,
  ibpFamilyCanonicalExpression,
  ibpFamilyCanonicalRuleList,
  ibpFamilyReductionCoreData,
  ibpFamilyReductionCore,
  ibpFamilyCanonicalCandidate,
  ibpFamilyNextPermutation,
  ibpFamilyCanonicalDataFromCore,
  ibpFamilyCanonicalCoreKey,
  ibpFamilyLoopColors,
  ibpFamilySignedMomentumSymbol,
  ibpFamilyInverseMomentumRules,
  ibpFamilyCanonicalIndexMap,
  ibpFamilyMapPowers,
  ibpFamilyMapIntegrals,
  ibpFamilyDirectionMap,
  ibpFamilyCompareCanonicalData,
  ibpIntegralCanonicalForm,
  ibpIntegralCanonicalCandidate
];

ibpFamilyEquivalenceFailure[tag_, data_Association : <||>] := Failure[tag, data];

ibpFamilyCanonicalString[value_] := ToString[FullForm[Unevaluated[value]], InputForm];

ibpFamilyCanonicalExpression[expression_] := Quiet@Check[
  Expand[Cancel[Together[expression]]],
  $Failed
];

ibpFamilyCanonicalRuleList[rules_List, variableRules_List] := Module[
  {pairs},
  pairs = Map[
    Function[rule,
      {
        ibpFamilyCanonicalExpression[First[rule] /. variableRules],
        ibpFamilyCanonicalExpression[Last[rule] /. variableRules]
      }
    ],
    rules
  ];
  If[! FreeQ[pairs, $Failed], Return[$Failed, Module]];
  SortBy[pairs, ibpFamilyCanonicalString]
];

ibpFamilyReductionCoreData[data_Association] := <|
  "Family" -> data["Family"],
  "Dimension" -> data["Dimension"],
  "Propagators" -> data["Propagators"],
  "LoopMomenta" -> data["LoopMomenta"],
  "ExternalMomenta" -> data["ExternalMomenta"],
  "MomentumConservation" -> data["MomentumConservation"],
  "ScalarProducts" -> data["ScalarProducts"],
  "TopSector" -> data["TopSector"],
  "NumericRules" -> data["NumericRules"],
  "Cut" -> data["Cut"],
  "CutEnergyMomenta" -> Lookup[data, "CutEnergyMomenta",
    ConstantArray[0, Length[data["Cut"]]]],
  "Prescription" -> data["Prescription"],
  "SymbolicIBP" -> data["SymbolicIBP"],
  "Targets" -> data["Targets"],
  "PreferredIntegrals" -> data["PreferredIntegrals"],
  "Parameters" -> data["Parameters"],
  "BranchConditions" -> Lookup[data, "BranchConditions", {}],
  "KinematicInvariantDimensions" -> Lookup[
    data, "KinematicInvariantDimensions", <||>
  ]
|>;

ibpFamilyReductionCore[
  problem : IBPReductionProblemIR[_, data_Association]
] := ibpFamilyReductionCoreData[data];

ibpFamilyCanonicalCandidate[
  core_Association,
  loopPermutation_List,
  externalPermutation_List,
  loopSigns_List,
  externalIdentities_List
] := Module[
  {
    loops, external, loopCanonical, externalCanonical, variableRules,
    dimension, propagators, cutEnergyMomenta, momentumConservation,
    scalarProducts, numericRules,
    parameters, parameterDimensions, branchConditions, records, recordKeys, order,
    sortedRecords, loopSourceToCanonical, externalSourceToCanonical,
    propagatorSourceToCanonical, signature, signatureString
  },
  loops = core["LoopMomenta"];
  external = core["ExternalMomenta"];
  loopCanonical = Table[ibpFamilyCanonicalLoop[i], {i, Length[loops]}];
  externalCanonical = Table[ibpFamilyCanonicalExternal[i], {i, Length[external]}];
  variableRules = Join[
    Thread[loops[[loopPermutation]] -> (loopSigns[[loopPermutation]] loopCanonical)],
    Thread[external[[externalPermutation]] -> externalCanonical]
  ];
  dimension = Expand[core["Dimension"] /. variableRules];
  propagators = Expand[# /. variableRules] & /@
    core["Propagators"];
  cutEnergyMomenta = Expand[# /. variableRules] & /@
    core["CutEnergyMomenta"];
  momentumConservation = ibpFamilyCanonicalRuleList[
    core["MomentumConservation"], variableRules
  ];
  scalarProducts = ibpFamilyCanonicalRuleList[
    core["ScalarProducts"], variableRules
  ];
  numericRules = ibpFamilyCanonicalRuleList[
    core["NumericRules"], variableRules
  ];
  If[
    MemberQ[{dimension, momentumConservation, scalarProducts, numericRules}, $Failed] ||
      ! FreeQ[{propagators, cutEnergyMomenta}, $Failed],
    Return[ibpFamilyEquivalenceFailure[
      "IBPFamilyCanonicalAlgebraFailed"
    ], Module]
  ];
  parameters = SortBy[core["Parameters"], ibpFamilyCanonicalString];
  parameterDimensions = SortBy[
    Normal[core["KinematicInvariantDimensions"]],
    ibpFamilyCanonicalString[First[#]] &
  ];
  branchConditions = SortBy[
    core["BranchConditions"] /. variableRules,
    ibpFamilyCanonicalString
  ];
  records = MapIndexed[
    <|
      "SourceIndex" -> First[#2],
      "Polynomial" -> #1,
      "Prescription" -> core["Prescription"][[First[#2]]],
      "TopSector" -> core["TopSector"][[First[#2]]],
      "Cut" -> core["Cut"][[First[#2]]],
      "SymbolicBase" -> Lookup[core["SymbolicIBP"], First[#2], 0],
      "CutEnergyMomentum" -> cutEnergyMomenta[[First[#2]]]
    |> &,
    propagators
  ];
  recordKeys = ibpFamilyCanonicalString[KeyDrop[#, "SourceIndex"]] & /@ records;
  order = Ordering[recordKeys];
  sortedRecords = KeyDrop[#, "SourceIndex"] & /@ records[[order]];
  loopSourceToCanonical = Table[
    First@FirstPosition[loopPermutation, i],
    {i, Length[loops]}
  ];
  externalSourceToCanonical = Table[
    First@FirstPosition[externalPermutation, i],
    {i, Length[external]}
  ];
  propagatorSourceToCanonical = Table[
    First@FirstPosition[order, i],
    {i, Length[records]}
  ];
  signature = <|
    "LoopCount" -> Length[loops],
    "ExternalMomentumCount" -> Length[external],
    "ExternalMomenta" -> externalIdentities[[externalPermutation]],
    "Dimension" -> dimension,
    "Parameters" -> parameters,
    "KinematicInvariantDimensions" -> parameterDimensions,
    "MomentumConservation" -> momentumConservation,
    "ScalarProducts" -> scalarProducts,
    "NumericRules" -> numericRules,
    "PropagatorRecords" -> sortedRecords,
    "BranchConditions" -> branchConditions
  |>;
  signatureString = ibpFamilyCanonicalString[signature];
  <|
    "CanonicalString" -> signatureString,
    "LoopSourceToCanonical" -> loopSourceToCanonical,
    "LoopSourceSigns" -> loopSigns,
    "ExternalSourceToCanonical" -> externalSourceToCanonical,
    "ExternalIdentities" -> externalIdentities,
    "PropagatorSourceToCanonical" -> propagatorSourceToCanonical
  |>
];

(* Lexicographic successor of a permutation of consecutive integers.
   Empty and singleton permutations both have no successor. *)
ibpFamilyNextPermutation[permutation_List] := Module[{next, pivot, successor},
  next = permutation;
  pivot = Length[next] - 1;
  While[pivot >= 1 && next[[pivot]] >= next[[pivot + 1]], pivot--];
  If[pivot < 1, Return[None, Module]];
  successor = Length[next];
  While[next[[successor]] <= next[[pivot]], successor--];
  next[[{pivot, successor}]] = next[[{successor, pivot}]];
  Join[Take[next, pivot], Reverse[Drop[next, pivot]]]
];

(* A cheap request-local key removes only dummy loop names and fields that
   do not define the family. External momentum identities are not dummy data. *)
ibpFamilyCanonicalCoreKey[core_Association] := KeyDrop[core,
    {"Family","Targets","PreferredIntegrals"}] /.
  Thread[core["LoopMomenta"] -> Array[ibpFamilyCanonicalLoop,Length[core["LoopMomenta"]]]];

(* These colors are invariant under signed loop permutations. They only
   partition the search; equality still uses the complete transformed core. *)
ibpFamilyLoopColors[core_Association] := Module[{terms,loops=core["LoopMomenta"]},
  terms=Quiet@Check[CoefficientRules[#,loops]& /@ core["Propagators"],$Failed];
  If[terms===$Failed || !AllTrue[terms,ListQ],
    Return[ibpFamilyEquivalenceFailure["IBPFamilyPolynomialCoordinatesRequired"]]];
  Table[ibpFamilyCanonicalString@Sort@MapIndexed[
    Function[{rows,index}, {core["Cut"][[First[index]]],
      core["Prescription"][[First[index]]],core["TopSector"][[First[index]]],
      Lookup[core["SymbolicIBP"],First[index],0],
      Sort[({First[#][[i]],Sort[Delete[First[#],i]],
        Cancel[Together[Last[#]^2]]}& /@ rows)]}],terms],
    {i,Length[loops]}]
];

ibpFamilyCanonicalDataFromCore[core_Association] :=
  ibpFamilyCanonicalDataFromCore[core,core["ExternalMomenta"]];
ibpFamilyCanonicalDataFromCore[core_Association,externalIdentities_List] := Module[
  {normalized=core,colors,groups,externalPermutation,search,candidate,
   best=None,loopCount=Length[core["LoopMomenta"]],signs},
  (* Rational normal forms are independent of the dummy-coordinate permutation. *)
  Do[normalized[field]=ibpFamilyCanonicalExpression /@ core[field],
    {field,{"Propagators","CutEnergyMomenta"}}];
  normalized["Dimension"]=ibpFamilyCanonicalExpression[core["Dimension"]];
  If[!FreeQ[normalized,$Failed],Return[ibpFamilyEquivalenceFailure["IBPFamilyCanonicalAlgebraFailed"]]];
  externalPermutation=Ordering[ibpFamilyCanonicalString /@ externalIdentities];
  (* Color order must not depend on arbitrary external alias spellings. *)
  colors=ibpFamilyLoopColors[Append[normalized,"Propagators"->
    (normalized["Propagators"] /. Thread[
      core["ExternalMomenta"][[externalPermutation]] ->
      Array[ibpFamilyCanonicalExternal,Length[externalPermutation]]])]];
  If[FailureQ[colors],Return[colors]];
  groups=SortBy[GatherBy[Range[loopCount],colors[[#]]&],colors[[First[#]]]&];
  (* Fixed external identities remove E! entirely. Enumerate only loop
     permutations within equal colors, retaining no factorial candidate table.
     Signed changes have unit absolute Jacobian; cut-energy polynomials and
     all conditions transform together with the denominators. *)
  search[level_Integer,prefix_List] := Module[{permutation,group},
    If[level>Length[groups],
      Do[signs=1-2 IntegerDigits[mask,2,loopCount];
        candidate=ibpFamilyCanonicalCandidate[normalized,prefix,externalPermutation,signs,externalIdentities];
        If[FailureQ[candidate],Return[candidate,Module]];
        If[best===None || OrderedQ[{candidate["CanonicalString"],best["CanonicalString"]}],best=candidate],
        {mask,0,2^loopCount-1}];Return[True]];
    group=groups[[level]];permutation=Range[Length[group]];
    While[permutation=!=None,
      With[{result=search[level+1,Join[prefix,group[[permutation]]]]},
        If[FailureQ[result],Return[result,Module]]];
      permutation=ibpFamilyNextPermutation[permutation]];
    True
  ];
  With[{result=search[1,{}]},If[FailureQ[result],result,best]]
];

ibpFamilyCanonicalIndexMap[left_List, right_List] := Table[
  First@FirstPosition[right, left[[i]]],
  {i, Length[left]}
];

ibpFamilyMapPowers[powers_List, indexMap_List] := Module[{mapped},
  If[
    Length[powers] =!= Length[indexMap] ||
      Sort[indexMap] =!= Range[Length[indexMap]],
    Return[$Failed, Module]
  ];
  mapped = ConstantArray[0, Length[powers]];
  Do[mapped[[indexMap[[i]]]] = powers[[i]], {i, Length[powers]}];
  mapped
];

ibpFamilyMapIntegrals[
  integrals_List,
  sourceFamily_String,
  targetFamily_String,
  indexMap_List
] := Module[{mapped},
  If[
    ! AllTrue[integrals,
      MatchQ[#, IBPIntegralIR[sourceFamily, powers_List] /;
        Length[powers] === Length[indexMap] && AllTrue[powers, IntegerQ]] &],
    Return[$Failed, Module]
  ];
  mapped = integrals /. IBPIntegralIR[sourceFamily, powers_List] :>
    IBPIntegralIR[targetFamily, ibpFamilyMapPowers[powers, indexMap]];
  If[! FreeQ[mapped, $Failed], $Failed, mapped]
];

ibpFamilyDirectionMap[
  sourceCore_Association,
  targetCore_Association,
  sourceCanonical_Association,
  targetCanonical_Association
] := Module[
  {loopIndexMap, externalIndexMap, propagatorIndexMap, mappedTargets, mappedPreferred},
  loopIndexMap = ibpFamilyCanonicalIndexMap[
    sourceCanonical["LoopSourceToCanonical"],
    targetCanonical["LoopSourceToCanonical"]
  ];
  externalIndexMap = ibpFamilyCanonicalIndexMap[
    sourceCanonical["ExternalSourceToCanonical"],
    targetCanonical["ExternalSourceToCanonical"]
  ];
  propagatorIndexMap = ibpFamilyCanonicalIndexMap[
    sourceCanonical["PropagatorSourceToCanonical"],
    targetCanonical["PropagatorSourceToCanonical"]
  ];
  mappedTargets = ibpFamilyMapIntegrals[
    sourceCore["Targets"],
    sourceCore["Family"],
    targetCore["Family"],
    propagatorIndexMap
  ];
  mappedPreferred = ibpFamilyMapIntegrals[
    sourceCore["PreferredIntegrals"],
    sourceCore["Family"],
    targetCore["Family"],
    propagatorIndexMap
  ];
  If[MemberQ[{mappedTargets, mappedPreferred}, $Failed],
    Return[ibpFamilyEquivalenceFailure[
      "IBPFamilyIntegralMapFailed"
    ], Module]
  ];
  <|
    "LoopMomentumRules" -> Thread[
      sourceCore["LoopMomenta"] -> (sourceCanonical["LoopSourceSigns"] *
        targetCanonical["LoopSourceSigns"][[loopIndexMap]] *
        targetCore["LoopMomenta"][[loopIndexMap]])
    ],
    "ExternalMomentumRules" -> Thread[
      sourceCore["ExternalMomenta"] -> targetCore["ExternalMomenta"][[externalIndexMap]]
    ],
    "PropagatorIndexMap" -> propagatorIndexMap,
    "MappedTargets" -> mappedTargets,
    "MappedPreferredIntegrals" -> mappedPreferred
  |>
];

ibpFamilyCompareCanonicalData[
  leftCore_Association,
  rightCore_Association,
  leftCanonical_Association,
  rightCanonical_Association
] := Module[{},
  If[leftCanonical["CanonicalString"] =!= rightCanonical["CanonicalString"],
    Return[ibpFamilyEquivalenceFailure[
      "NoExactCoordinateCanonicalMatch"
    ], Module]
  ];
  ibpFamilyDirectionMap[leftCore, rightCore, leftCanonical, rightCanonical]
];

(* Reverse a signed coordinate bijection, not the syntactic Rule expression. *)
ibpFamilySignedMomentumSymbol[value_] := Replace[value,{
  s_Symbol :> s, Times[-1,s_Symbol] :> s}];
ibpFamilyInverseMomentumRules[rules_List] := Map[
  Function[rule,With[{symbol=ibpFamilySignedMomentumSymbol[Last[rule]]},
    symbol -> If[SameQ[symbol,Last[rule]],First[rule],-First[rule]]]],rules];

(* Canonical form of ONE integral of a family: its active propagators with
   effective powers, cut flags, prescriptions and cut energy momenta, the
   scalar products of the externals they use, and the domain conditions on
   their symbols. Loop momenta are rewritten in a unimodular basis of cut
   energy momenta (all unimodular sign/permutation bases without cuts), and
   every other non-System symbol is renamed in order of appearance. Equal
   keys therefore define the same integral under the bijection of the
   returned symbol lists. Pure inequalities only exclude measure-zero points
   and do not enter the key. A tie in the sorting order can only leave two
   equal integrals apart, never identify different ones. *)
ibpIntegralCanonicalCandidate[records_List,dimension_,rules_List,scalars_List,conditions_List] := Module[
  {mapped,placeholder,symbols,renamed,local,rename,products,domain,key},
  local=Function[expression,DeleteDuplicates@Cases[expression,
    s_Symbol/;Context[s]=!="System`",{0,Infinity},Heads->False]];
  placeholder=Function[expression,expression/.
    s_Symbol/;Context[s]=!="System`" && s=!=ibpCanonicalLoopMomentum:>ibpCanonicalSymbol];
  rename=Function[expression,expression/.Thread[symbols->(ibpCanonicalSymbol/@Range[Length[symbols]])]];
  mapped=Map[Function[record,MapAt[Expand[#/.rules]&,record,{{1},{5}}]],records];
  mapped=SortBy[mapped,ToString[placeholder[#],InputForm]&];
  symbols=local[{dimension,mapped}];
  products=Select[scalars,SubsetQ[symbols,local[First[#]]]&];
  products=SortBy[products,ToString[rename[First[#]],InputForm]&];
  symbols=Join[symbols,Select[local[Last/@products],Function[symbol,!MemberQ[symbols,symbol]]]];
  domain=Select[conditions,Head[#]=!=Unequal && SubsetQ[symbols,local[#]]&];
  renamed=Thread[symbols->(ibpCanonicalSymbol/@Range[Length[symbols]])];
  key=ToString[{rename[dimension],mapped/.renamed,Sort[ToString[#,InputForm]&/@(products/.renamed)],
    Sort[ToString[#,InputForm]&/@(domain/.renamed)]},InputForm];
  <|"Key"->key,"Symbols"->symbols|>
];

ibpIntegralCanonicalForm[problem_IBPReductionProblemIR,integral_IBPIntegralIR,conditions_List] := Module[
  {data=problem[[2]],powers,active,loops,energy,records,momenta,subsets,candidates,canonical,bases},
  powers=ibpIntegralEffectivePowers[integral,data];
  active=Union[Flatten@Position[data["Cut"],1],Flatten@Position[powers,p_/;p=!=0,{1},Heads->False]];
  loops=data["LoopMomenta"];
  energy=Lookup[data,"CutEnergyMomenta",ConstantArray[0,Length[data["Propagators"]]]];
  records=Table[{data["Propagators"][[i]],powers[[i]],data["Cut"][[i]],data["Prescription"][[i]],energy[[i]]},{i,active}];
  canonical=Table[ibpCanonicalLoopMomentum[i],{i,Length[loops]}];
  momenta=DeleteDuplicates@Select[Expand/@energy[[active]],#=!=0 && !FreeQ[#,Alternatives@@loops]&];
  subsets=Select[Flatten[Permutations/@Subsets[momenta,{Length[loops]}],1],
    Abs[Det[Outer[Coefficient,#,loops]]]===1&];
  bases=If[subsets=!={},
    Map[Function[subset,With[{m=Outer[Coefficient,subset,loops],shift=Expand[subset/.Thread[loops->0]]},
      Thread[loops->Expand[Inverse[m].(canonical-shift)]]]],subsets],
    Map[Thread[loops->#.canonical]&,Select[Tuples[{-1,0,1},{Length[loops],Length[loops]}],
      Abs[Det[#]]===1&]]];
  candidates=ibpIntegralCanonicalCandidate[records,data["Dimension"],#,data["ScalarProducts"],conditions]&/@bases;
  First@SortBy[candidates,#["Key"]&]
];
