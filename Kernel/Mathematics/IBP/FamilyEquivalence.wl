(* Exact reduction-family coordinate mapping under dummy loop/external
   relabeling and propagator reordering. *)

ClearAll[
  ibpFamilyCanonicalString,
  ibpFamilyCanonicalExpression,
  ibpFamilyCanonicalRuleList,
  ibpFamilyReductionCoreData,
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
  ibpIntegralCanonicalForms,
  ibpIntegralCanonicalCandidate,
  ibpLineMomentum,
  ibpUnimodularSignMatrices
];

ibpFamilyCanonicalString[value_] := ToString[FullForm[Unevaluated[value]], InputForm];

ibpFamilyCanonicalExpression[expression_] := Expand[Cancel[Together[expression]]];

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
  "FutureDirections" -> Lookup[data, "FutureDirections", {}],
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

ibpFamilyCanonicalCandidate[
  core_Association,
  loopPermutation_List,
  externalPermutation_List,
  loopSigns_List,
  externalIdentities_List
] := Module[
  {
    loops, external, loopCanonical, externalCanonical, variableRules,
    dimension, propagators, cutEnergyMomenta, futureDirections, momentumConservation,
    scalarProducts, numericRules,
    parameters, parameterDimensions, branchConditions, records, recordKeys, order,
    sortedRecords, loopSourceToCanonical, externalSourceToCanonical,
    propagatorSourceToCanonical, signature, signatureString
  },
  loops = core["LoopMomenta"];
  external = core["ExternalMomenta"];
  loopCanonical = Table[Indexed["FamilyLoop",i], {i, Length[loops]}];
  externalCanonical = Table[Indexed["FamilyExternal",i], {i, Length[external]}];
  variableRules = Join[
    Thread[loops[[loopPermutation]] -> (loopSigns[[loopPermutation]] loopCanonical)],
    Thread[external[[externalPermutation]] -> externalCanonical]
  ];
  dimension = Expand[core["Dimension"] /. variableRules];
  propagators = Expand[# /. variableRules] & /@
    core["Propagators"];
  cutEnergyMomenta = Expand[# /. variableRules] & /@
    core["CutEnergyMomenta"];
  futureDirections = SortBy[ibpFamilyCanonicalExpression[Expand[# /. variableRules]] & /@
    core["FutureDirections"], ibpFamilyCanonicalString];
  momentumConservation = ibpFamilyCanonicalRuleList[
    core["MomentumConservation"], variableRules
  ];
  scalarProducts = ibpFamilyCanonicalRuleList[
    core["ScalarProducts"], variableRules
  ];
  numericRules = ibpFamilyCanonicalRuleList[
    core["NumericRules"], variableRules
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
      "Polynomial" -> #1,
      "Prescription" -> core["Prescription"][[First[#2]]],
      "TopSector" -> core["TopSector"][[First[#2]]],
      "Cut" -> core["Cut"][[First[#2]]],
      "SymbolicBase" -> Lookup[core["SymbolicIBP"], First[#2], 0],
      "CutEnergyMomentum" -> cutEnergyMomenta[[First[#2]]]
    |> &,
    propagators
  ];
  recordKeys = ibpFamilyCanonicalString /@ records;
  order = Ordering[recordKeys];
  sortedRecords = records[[order]];
  loopSourceToCanonical = Ordering[loopPermutation];
  externalSourceToCanonical = Ordering[externalPermutation];
  propagatorSourceToCanonical = Ordering[order];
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
    "FutureDirections" -> futureDirections,
    "BranchConditions" -> branchConditions
  |>;
  signatureString = ibpFamilyCanonicalString[signature];
  <|
    "CanonicalString" -> signatureString,
    "LoopSourceToCanonical" -> loopSourceToCanonical,
    "LoopSourceSigns" -> loopSigns,
    "ExternalSourceToCanonical" -> externalSourceToCanonical,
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
  Thread[core["LoopMomenta"] -> Table[Indexed["FamilyLoop",i],{i,Length[core["LoopMomenta"]]}]];

(* These colors are invariant under signed loop permutations. They only
   partition the search; equality still uses the complete transformed core. *)
ibpFamilyLoopColors[core_Association] := Module[{terms,loops=core["LoopMomenta"]},
  terms=CoefficientRules[#,loops]& /@ core["Propagators"];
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
    {field,{"Propagators","CutEnergyMomenta","FutureDirections"}}];
  normalized["Dimension"]=ibpFamilyCanonicalExpression[core["Dimension"]];
  externalPermutation=Ordering[ibpFamilyCanonicalString /@ externalIdentities];
  (* Color order must not depend on arbitrary external alias spellings. *)
  colors=ibpFamilyLoopColors[Append[normalized,"Propagators"->
    (normalized["Propagators"] /. Thread[
      core["ExternalMomenta"][[externalPermutation]] ->
      Table[Indexed["FamilyExternal",i],{i,Length[externalPermutation]}]])]];
  groups=SortBy[GatherBy[Range[loopCount],colors[[#]]&],colors[[First[#]]]&];
  (* Fixed external identities remove E! entirely. Enumerate only loop
     permutations within equal colors, retaining no factorial candidate table.
     Signed changes have unit absolute Jacobian; cut-energy polynomials and
     all conditions transform together with the denominators. *)
  search[level_Integer,prefix_List] := Module[{permutation,group},
    If[level>Length[groups],
      Do[signs=1-2 IntegerDigits[mask,2,loopCount];
        candidate=ibpFamilyCanonicalCandidate[normalized,prefix,externalPermutation,signs,externalIdentities];
        If[best===None || OrderedQ[{candidate["CanonicalString"],best["CanonicalString"]}],best=candidate],
        {mask,0,2^loopCount-1}];Return[True]];
    group=groups[[level]];permutation=Range[Length[group]];
    While[permutation=!=None,
      search[level+1,Join[prefix,group[[permutation]]]];
      permutation=ibpFamilyNextPermutation[permutation]];
    True
  ];
  search[1,{}];
  best
];

ibpFamilyCanonicalIndexMap[left_List, right_List] := Ordering[right][[left]];

ibpFamilyMapPowers[powers_List, indexMap_List] := powers[[Ordering[indexMap]]];

ibpFamilyMapIntegrals[
  integrals_List,
  sourceFamily_String,
  targetFamily_String,
  indexMap_List
] := integrals /. Inactive[Integrate][(KeyValuePattern[{"Family"->sourceFamily,"Powers"->powers_List}]?(RecordQ["FamilyIntegral"]))] :>
  Inactive[Integrate][<|"Family"->targetFamily,"Powers"->ibpFamilyMapPowers[powers, indexMap]|>];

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

(* Reverse a signed coordinate bijection, not the syntactic Rule expression. *)
ibpFamilySignedMomentumSymbol[value_] := Replace[value,{
  s_Symbol :> s, Times[-1,s_Symbol] :> s}];
ibpFamilyInverseMomentumRules[rules_List] := Map[
  Function[rule,With[{symbol=ibpFamilySignedMomentumSymbol[Last[rule]]},
    symbol -> If[SameQ[symbol,Last[rule]],First[rule],-First[rule]]]],rules];

(* Canonical forms of integrals of one family: each integral's active
   propagators with effective powers, cut flags, prescriptions and cut
   energy momenta, the scalar products of the externals they use, and the
   domain conditions on their symbols. Loop momenta are rewritten in the
   unimodular bases of the integral's own lines: cut energy momenta for the
   space they span, and the momenta of its other quadratic lines, of either
   sign, for the virtual loops, which fixes their shifts by cut and external
   momenta. Without such a basis all unimodular sign/permutation bases are
   taken. Every other non-System symbol is renamed in
   order of appearance; each integral takes the least key over the bases.
   Equal keys therefore define the same integral under the bijection of the
   returned symbol lists. Pure inequalities only exclude measure-zero points
   and do not enter the key. A tie in the sorting order can only leave two
   equal integrals apart, never identify different ones. The bases of the
   integrals' cut energy momenta and the family's propagators and cut
   energy momenta in each basis are formed once for all of them. *)
ibpIntegralCanonicalCandidate[records_List,dimension_,scalars_List,conditions_List,directions_List] := Module[
  {mapped=records,placeholder,symbols,renamed,local,rename,products,domain,key},
  local=Function[expression,DeleteDuplicates@Cases[expression,
    s_Symbol/;Context[s]=!="System`",{0,Infinity},Heads->False]];
  placeholder=Function[expression,expression/.
    s_Symbol/;Context[s]=!="System`":>Indexed["IntegralSymbol",-1]];
  rename=Function[expression,expression/.Thread[symbols->(Indexed["IntegralSymbol",#]& /@Range[Length[symbols]])]];
  mapped=SortBy[mapped,ToString[placeholder[#],InputForm]&];
  symbols=local[{dimension,mapped,directions}];
  products=Select[scalars,SubsetQ[symbols,local[First[#]]]&];
  products=SortBy[products,ToString[rename[First[#]],InputForm]&];
  symbols=Join[symbols,Select[local[Last/@products],Function[symbol,!MemberQ[symbols,symbol]]]];
  domain=Select[conditions,Head[#]=!=Unequal && SubsetQ[symbols,local[#]]&];
  renamed=Thread[symbols->(Indexed["IntegralSymbol",#]& /@Range[Length[symbols]])];
  key=ToString[{rename[dimension],mapped/.renamed,Sort[ToString[#,InputForm]&/@(directions/.renamed)],
    Sort[ToString[#,InputForm]&/@(products/.renamed)],
    Sort[ToString[#,InputForm]&/@(domain/.renamed)]},InputForm];
  <|"Key"->key,"Symbols"->symbols|>
];

(* The unimodular matrices with entries -1, 0, 1. *)
ibpUnimodularSignMatrices[n_Integer] := ibpUnimodularSignMatrices[n]=Select[Tuples[{-1,0,1},{n,n}],Abs[Det[#]]===1&];

(* The momentum l of a quadratic line l^2 + c, c free of loop momenta, or None. *)
ibpLineMomentum[line_,loops_List,externals_List] := Module[
  {first=SelectFirst[loops,Coefficient[line,#,2]===1&,None],momentum},
  If[first===None,Return[None]];
  momentum=first+Total[Coefficient[line,first #]/2 #&/@DeleteCases[Join[loops,externals],first]];
  If[FreeQ[Expand[line-momentum^2],Alternatives@@loops],momentum,None]];

ibpIntegralCanonicalForms[problem_?(RecordQ["IBPProblem"]),integrals_List,conditions_List] := Module[
  {data=problem[[2]],loops,energy,lines,canonical,bases=<||>,transformed=<||>,basesOf,transformedIn},
  loops=data["LoopMomenta"];
  lines=ibpLineMomentum[Expand[#],loops,data["ExternalMomenta"]]&/@data["Propagators"];
  energy=Lookup[data,"CutEnergyMomenta",ConstantArray[0,Length[data["Propagators"]]]];
  canonical=Table[Indexed["IntegralLoop",i],{i,Length[loops]}];
  basesOf[momenta_,virtual_] := Lookup[bases,Key[{momenta,virtual}],bases[{momenta,virtual}]=With[{subsets=Module[
      {rank=If[momenta==={},0,MatrixRank[Outer[Coefficient,momenta,loops]]],ordered},
      ordered[list_,n_] := Flatten[Permutations/@Subsets[list,{n}],1];
      Select[Flatten[Outer[Join,ordered[momenta,rank],Flatten[Outer[Times,Tuples[{1,-1},Length[loops]-rank],
          ordered[virtual,Length[loops]-rank],1],1],1],1],
        Abs[Det[Outer[Coefficient,#,loops]]]===1&]]},
    If[subsets=!={},
      Map[Function[subset,With[{m=Outer[Coefficient,subset,loops],shift=Expand[subset/.Thread[loops->0]]},
        Thread[loops->Expand[Inverse[m].(canonical-shift)]]]],subsets],
      Map[Thread[loops->#.canonical]&,ibpUnimodularSignMatrices[Length[loops]]]]]];
  (* the propagators and cut energy momenta of the family in a basis *)
  transformedIn[rules_] := Lookup[transformed,Key[rules],transformed[rules]=
    {Expand[#/.rules]&/@data["Propagators"],Expand[#/.rules]&/@energy}];
  Map[Function[integral,Module[{powers,active,momenta,virtual},
    powers=ibpIntegralEffectivePowers[integral,data];
    active=Union[Flatten@Position[data["Cut"],1],Flatten@Position[powers,p_/;p=!=0,{1},Heads->False]];
    momenta=DeleteDuplicates@Select[Expand/@energy[[active]],#=!=0 && !FreeQ[#,Alternatives@@loops]&];
    virtual=DeleteDuplicates@DeleteCases[lines[[Select[active,data["Cut"][[#]]=!=1&]]],None];
    First@SortBy[Map[Function[rules,With[{t=transformedIn[rules]},
        ibpIntegralCanonicalCandidate[Table[{t[[1,i]],powers[[i]],data["Cut"][[i]],data["Prescription"][[i]],t[[2,i]]},{i,active}],
          data["Dimension"],data["ScalarProducts"],conditions,Lookup[data,"FutureDirections",{}]]]],
      basesOf[momenta,virtual]],#["Key"]&]]],integrals]
];
