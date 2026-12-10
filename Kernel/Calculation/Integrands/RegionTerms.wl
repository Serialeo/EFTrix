(* Region terms of one materialized cut integrand, decided before any
   integration: the integrand itself and its zero-bin subtractions.

   The model's power counting declares, for each parent mode, the mode of its
   zero-bin ("ZeroBins": parent -> limit). Every line of a parent mode (cut
   particle or virtual propagator) supplies its momentum as a candidate small
   combination. A region chooses, for each parent mode, a span of such
   combinations; it scales that span by the relative weights limit - parent
   while every other momentum keeps its own scaling. The subtracted integrand
   is the sum over strict region chains r1 < ... < rk of
       (-1)^k T_rk ... T_r1 I,
   with T_r the algebraic region expansion of the whole density (constraints,
   measurement weights, regulators and denominators) against its Fourier kernel.
   Fourier phases are exact test kernels of the region distributions. They
   are combined on the complete integrand and are not Taylor-expanded in
   isolation. The algebraic region expansion is followed by the support and
   homogeneity calculation of that complete object. A symbolic degree, its
   sign, or whether a parameter is a regulator does not decide that integral.
   A chain term vanishes only through empty support or the implemented
   homogeneity/scaleless-subintegral calculation.
   The decisions are returned as records for the stage report. *)

ClearAll[regionModeWeights, regionDirectionWeights, regionCutContext, regionLines, regionSpanQ, regionContainedQ, regionList, regionLess,
  regionFlagBasis, regionFlagBasisValue, regionDecision, regionChainTerm, regionIntegrandTerms];

(* The (n.k, nbar.k, transverse) weights of a declared mode, in the order of
   the light-cone basis. *)
regionModeWeights[definition_Association, basis_Association, mode_] := Module[
  {convention = definition["MomentumComponentConvention"], scaling = definition["ModeScalings"][mode]["Momentum"]},
  Which[
    convention["NDot"] === basis["ProjectionDirection"] && convention["NBarDot"] === basis["ConjugateDirection"],
      {scaling["NDot"], scaling["NBarDot"], scaling["Transverse"]},
    convention["NDot"] === basis["ConjugateDirection"] && convention["NBarDot"] === basis["ProjectionDirection"],
      {scaling["NBarDot"], scaling["NDot"], scaling["Transverse"]},
    True, Failure["LightConeConventionMismatch", <|"Convention" -> convention, "Basis" -> basis|>]]
];

(* The power of y = k_T/(n.k) in each declared mode. *)
regionDirectionWeights[problem_] := Module[{specification, definition, basis},
  specification = ObjectPart[problem, 2, "CalculationSpecification", 2];
  definition = specification["PowerCounting"];
  basis = ObjectPart[problem, 2, "LightConeBasis"];
  AssociationMap[With[{weights = regionModeWeights[definition, basis, #]}, weights[[3]] - weights[[1]]] &,
    Keys[definition["ModeScalings"]]]
];

(* Per cut: the parent-mode lines in the routing names and the declared
   relative weights. *)
regionCutContext[problem_, (KeyValuePattern[{"CutID" -> _, "Cut" -> cutData_Association}]?(RecordQ["CutGraph"])), (KeyValuePattern[{"RoutingID" -> _, "MomentumRouting" -> routingData_Association}]?(RecordQ["MomentumRouting"]))] := Module[
  {specification, definition, basis, weights, relative, indexed, fields, edges, lines},
  specification = ObjectPart[problem, 2, "CalculationSpecification", 2];
  definition = specification["PowerCounting"];
  basis = ObjectPart[problem, 2, "LightConeBasis"];
  weights = AssociationMap[regionModeWeights[definition, basis, #] &, Keys[definition["ModeScalings"]]];
  If[AnyTrue[weights, FailureQ], Return[SelectFirst[Values[weights], FailureQ]]];
  relative = Association@KeyValueMap[(#1 -> weights[#2] - weights[#1]) &, Lookup[definition, "ZeroBins", <||>]];
  indexed = assemblyIndexedCutData[cutData];
  fields = Association[Cases[assemblyForwardData[cutData["ForwardGraph"]]["Edges"],
    (KeyValuePattern[{"EdgeID" -> id_, "Properties" -> data_Association}]?(RecordQ["GraphEdge"])) :>
      (calculationIndexKey[assemblyCanonicalLabel[indexed["AssemblyEdgeLabels"], id]] -> data["Field"])]];
  (* Lines are named by their edge in the forward graph, as in the reports. *)
  edges = Association[cutData["ForwardEdgeRelabeling"] /. (KeyValuePattern[{"ObjectID" -> id_, "CanonicalLabel" -> label_}]?(RecordQ["CanonicalGraphLabel"])) :> (calculationIndexKey[label] -> id)];
  lines = Cases[routingData["EdgeMomentumMap"], (KeyValuePattern[{"EdgeID" -> label_, "MomentumAssignment" -> assignment_Association}]?(RecordQ["EdgeMomentumAssignment"])) :>
    With[{field = fields[calculationIndexKey[label]]},
      <|"Label" -> label, "Edge" -> edges[calculationIndexKey[label]], "Field" -> field,
        "Mode" -> definition["FieldScalings"][field]["Mode"], "Momentum" -> assignment["Momentum"]|>]];
  <|"Lines" -> Select[lines, KeyExistsQ[relative, #["Mode"]] &], "Relative" -> relative, "Edges" -> edges,
    "ModeWeights" -> weights, "LineModes" -> Association[(calculationIndexKey[#["Label"]] -> #["Mode"]) & /@ lines],
    "TransverseDimension" -> algebraSpaceData[basis["TransverseSpace"]]["Dimension"],
    "RoutingBases" -> KeyTake[routingData, {"CutMomentumBasis", "TLoopMomentumBasis", "AntiTLoopMomentumBasis"}]|>
];

(* Lines as rows of coefficients over the integrand's integration momenta. *)
regionLines[context_Association, data_Association, sys_Association] := Module[{rename},
  rename = Flatten[Table[Cases[context["RoutingBases"][key], (KeyValuePattern[{"BasisEdge" -> edge_, "BasisMomentum" -> momentum_}]?(RecordQ["MomentumBasisElement"])) :>
    (momentum -> FirstCase[data[key], (KeyValuePattern[{"BasisEdge" -> edge, "BasisMomentum" -> q_}]?(RecordQ["MomentumBasisElement"])) :> q])],
    {key, Keys[context["RoutingBases"]]}]];
  Map[Function[line, With[{linear = lcLinear[sys, line["Momentum"] /. rename]},
    If[linear === $Failed || linear === <||> || ! AllTrue[Keys[linear], IntegerQ], Nothing,
      Append[line, "Row" -> Table[Lookup[linear, j, 0], {j, Length[sys["Momenta"]]}]]]]], context["Lines"]]
];

regionSpanQ[row_List, span_List] := span =!= {} && MatrixRank[Append[span, row]] === Length[span];
regionContainedQ[small_List, large_List] := small === {} || MatrixRank[Join[large, small]] === Length[large];

(* Each region is one span per parent mode, not all empty, the spans jointly
   independent. Its label lists the lines whose momenta lie in it. Choices
   are extended mode by mode, in the order of Tuples, and a prefix whose
   spans are already dependent is not extended. *)
regionList[lines_List] := Module[{modes, flats, choices},
  modes = Union[Lookup[lines, "Mode", {}]];
  If[modes === {}, Return[{}]];
  flats = Association[Table[mode -> regionSubtractionFlats[Lookup[Select[lines, #["Mode"] === mode &], "Row"]],
    {mode, modes}]];
  choices = Fold[Function[{prefixes, options}, Flatten[Table[
      If[option === {} || MatrixRank[Join[Last[prefix], option]] === Length[Last[prefix]] + Length[option],
        {Append[First[prefix], option], Join[Last[prefix], option]}, Nothing],
      {prefix, prefixes}, {option, options}], 1]],
    {{{}, {}}}, Prepend[#, {}] & /@ Values[flats]];
  choices = DeleteCases[First /@ choices, {{} ..}];
  Map[Function[choice, With[{spans = AssociationThread[modes, choice]},
    <|"Spans" -> spans,
      "Label" -> Sort[{#["Edge"], #["Field"]} & /@ Select[lines, regionSpanQ[#["Row"], spans[#["Mode"]]] &]]|>]],
    choices]
];

regionLess[r_Association, s_Association] := r =!= s &&
  AllTrue[Keys[r["Spans"]], regionContainedQ[r["Spans"][#], s["Spans"][#]] &];

(* A basis adapted to the flag r1 < ... < rk, with the mode of each region row,
   completed by unit vectors; the first rows span r1, then r2, ... *)
regionFlagBasis[chain_List, m_Integer] := regionFlagBasisValue[chain, m];
regionFlagBasisValue[chain_List, m_Integer] := Module[{rows = {}, modes = {}, dims = {}},
  Do[KeyValueMap[Function[{mode, span}, Do[
      If[! regionSpanQ[row, rows], AppendTo[rows, row]; AppendTo[modes, mode]], {row, span}]],
      region["Spans"]];
    AppendTo[dims, Length[rows]], {region, chain}];
  Do[If[! regionSpanQ[unit, rows], AppendTo[rows, unit]; AppendTo[modes, None]], {unit, IdentityMatrix[m]}];
  <|"Matrix" -> rows, "Modes" -> modes, "Dimensions" -> dims|>
];

(* The decision on one leading-power region term; Records are returned when
   the term is kept for a longer chain. *)
regionDecision[records_List, matrix_?MatrixQ, weights_List, context_Association, lead_] := Module[
  {dT=context["TransverseDimension"],full,scaling,maps,rules,power},
  full=lcRegionLeading[records,matrix,weights,dT,lead];
  If[FailureQ[full] || full["Outcome"]==="EmptySupport",Return[full]];
  maps=lcScalingMaps[matrix,weights];
  rules=lcScalingRules[Length[matrix],maps];
  power=Together[full["Power"]];
  If[power=!=0 && AllTrue[full["Records"],lcExactKernelInvariantQ[#,rules,maps]&],
    Return[<|"Outcome"->"Scaleless","Scaling"->weights,"Degree"->power,
      "RegionHomogeneous"->True,"Records"->full["Records"]|>]];
  scaling=lcHomogeneousScaling[lcChangeBasis[full["Records"],matrix],Length[matrix],dT];
  If[scaling===None,
    scaling=lcScalelessSubintegral[full["Records"],context["Loops"],context["Normalization"]]];
  Which[
    scaling===None,<|"Outcome"->"Retained","Records"->full["Records"]|>,
    KeyExistsQ[scaling,"Momenta"],<|"Outcome"->"Scaleless","Scaling"->"Subintegral",
      "Records"->full["Records"]|>,
    True,<|"Outcome"->"Scaleless","Scaling"->scaling["Weights"],"Degree"->scaling["Degree"],
      "Records"->full["Records"]|>]
];

(* All steps of one chain are diagonal in the same flag basis. A nonzero
   homogeneity degree under one of these maps survives subsequent commuting
   leading operations (or the term becomes zero). General scaleless proofs
   need not commute with them, so only RegionHomogeneous stops a chain here.
   An extended chain can change the flag basis and is still visited below. *)
regionChainTerm[records_List, chain_List, context_Association, decide_] := Module[
  {m = Length[context["Momenta"]], flag, current = records, decision, weights},
  flag = regionFlagBasis[chain, m];
  Do[
    weights = Table[If[l <= ObjectPart[flag["Dimensions"], i], context["Relative"][ObjectPart[flag["Modes"], l]], {0, 0, 0}], {l, m}];
    decision = decide[current, flag["Matrix"], weights];
    If[FailureQ[decision] || ! KeyExistsQ[decision, "Records"] ||
        TrueQ[Lookup[decision,"RegionHomogeneous",False]], Return[decision, Module]];
    current = decision["Records"], {i, Length[chain]}];
  decision
];

(* The integrands that remain from one materialized integrand, and the
   records of every decision. *)
regionIntegrandTerms[integrand : (KeyValuePattern[{"IntegrandID" -> id_, "CutPhaseSpaceIntegrand" -> data_Association}]?(RecordQ["CutPhaseSpaceIntegrand"])), cutContext_Association] := Block[
  {lcValue, lcDot, lcRational, lcMatrixInverse, lcScalingMaps, lcScalingRules, lcDiagonalScalingWeights, lcLeadingMapsInfo, lcPolyMonomialData,
   lcThetaSupportQ, lcChangeBasisRational, lcChangeBasisRecord, lcPolynomialWeight, lcPolyWeightPacked,
   lcLeadingRationalDiag, lcLeadingRationalMaps, lcRegionCheapSupport, lcRegionDenominatorLeading,
   lcEliminateTemplate, lcTemplateHomogeneousSystem,
   lcEliminateConstraints, lcApplySubRulesRational, lcConstraintHomogeneousSystem, lcNullSpace,
   lcScalelessSubintegral, lcScalelessSubintegralCached, regionFlagBasis},
  (* One region analysis meets the same products and rational values many
     times: memoize the light-cone conversions and pure region helpers for this call only. *)
  lcValue[sys_Association, e_] := lcValue[sys, e] = lcValueValue[sys, e];
  lcDot[sys_Association, space_, x_, y_] := lcDot[sys, space, x, y] = lcDotValue[sys, space, x, y];
  lcRational[value_] := lcRational[value] = lcRationalValue[value];
  lcMatrixInverse[matrix_?MatrixQ] := lcMatrixInverse[matrix] = Inverse[matrix];
  lcScalingMaps[matrix_?MatrixQ, weights_List] := lcScalingMaps[matrix, weights] = lcScalingMapsValue[matrix, weights];
  lcScalingRules[m_Integer, maps_List] := lcScalingRules[m, maps] = lcScalingRulesValue[m, maps];
  lcDiagonalScalingWeights[m_Integer, maps_List] := lcDiagonalScalingWeights[m, maps] = lcDiagonalScalingWeightsValue[m, maps];
  lcLeadingMapsInfo[m_Integer, maps_List] := lcLeadingMapsInfo[m, maps] = lcLeadingMapsInfoValue[m, maps];
  lcPolyMonomialData[p_] := lcPolyMonomialData[p] = lcPolyMonomialDataValue[p];
  lcThetaSupportQ[forms_List] := lcThetaSupportQ[forms] = lcThetaSupportQValue[forms];
  lcChangeBasisRational[rat_, matrix_?MatrixQ] := lcChangeBasisRational[rat, matrix] = lcChangeBasisRationalValue[rat, matrix];
  lcChangeBasisRecord[record_Association, matrix_?MatrixQ] := lcChangeBasisRecord[record, matrix] = lcChangeBasisRecordValue[record, matrix];
  lcPolynomialWeight[p_, lcWeightU] := lcPolynomialWeight[p, lcWeightU] = lcPolynomialWeightValue[p, lcWeightU];
  lcPolyWeightPacked[p_, m_Integer] := lcPolyWeightPacked[p, m] = lcPolyWeightPackedValue[p, m];
  lcLeadingRationalDiag[rat_, diagW_List] := lcLeadingRationalDiag[rat, diagW] = lcLeadingRationalDiagValue[rat, diagW];
  lcLeadingRationalMaps[rat_, maps_List] := lcLeadingRationalMaps[rat, maps] = lcLeadingRationalMapsValue[rat, maps];
  lcRegionCheapSupport[cheapRecords_List, maps_List, d_] := lcRegionCheapSupport[cheapRecords, maps, d] = lcRegionCheapSupportValue[cheapRecords, maps, d];
  lcRegionDenominatorLeading[denomRecords_List, maps_List, d_] := lcRegionDenominatorLeading[denomRecords, maps, d] = lcRegionDenominatorLeadingValue[denomRecords, maps, d];
  lcEliminateTemplate[template_List] := lcEliminateTemplate[template] = lcEliminateTemplateValue[template];
  lcTemplateHomogeneousSystem[templateReduced_List, eliminated_List, m_Integer, d_] :=
    lcTemplateHomogeneousSystem[templateReduced, eliminated, m, d] =
      lcTemplateHomogeneousSystemValue[templateReduced, eliminated, m, d];
  lcEliminateConstraints[constraints_List] := lcEliminateConstraints[constraints] = lcEliminateConstraintsValue[constraints];
  lcApplySubRulesRational[rat_, subKey_List] := lcApplySubRulesRational[rat, subKey] = lcApplySubRulesRationalValue[rat, subKey];
  lcConstraintHomogeneousSystem[reducedConstraints_List, eliminated_List, m_Integer, d_] :=
    lcConstraintHomogeneousSystem[reducedConstraints, eliminated, m, d] =
      lcConstraintHomogeneousSystemValue[reducedConstraints, eliminated, m, d];
  lcNullSpace[system_List] := lcNullSpace[system] = lcNullSpaceValue[system];
  lcScalelessSubintegralCached[stripped_List, loops_List, normalization_] :=
    lcScalelessSubintegralCached[stripped, loops, normalization] =
      lcScalelessSubintegralValue[stripped, loops, normalization];
  lcScalelessSubintegral[input_List, loops_List, normalization_] :=
    lcScalelessSubintegralCached[
      Map[If[#["Kind"] === "Value", <|"Kind" -> "Value", "Rational" -> {1, ObjectPart[#["Rational"], 2]}|>, #] &,
        lcRecordFactors[input]],
      loops, normalization];
  regionFlagBasis[chain_List, m_Integer] := regionFlagBasis[chain, m] = regionFlagBasisValue[chain, m];
  Module[
  {momenta = data["IntegrationMomenta"], context, sys, factors, originals, scalings, records = {}, lines,
   regions, nextMap, visit, survivors = <||>, kept, integrands = {}, failure = None, dT, edges,
   leadingRecords = <||>, decisions = <||>, scalingDecisions = <||>, lead, decide, parentModes, parentWeights, parentRules},
  If[data["Expression"] === (0), Return[<|"Integrands" -> {integrand}, "Records" -> {}|>]];
  dT = cutContext["TransverseDimension"];
  sys = lcSystem[data["LightConeBasis"], momenta, dT];
  context = Join[cutContext, <|"Momenta" -> momenta, "Normalization" -> sys["N"],
    "Loops" -> Cases[Join @@ Lookup[data, {"TLoopMomentumBasis", "AntiTLoopMomentumBasis"}],
      (KeyValuePattern[{"BasisEdge" -> _, "BasisMomentum" -> momentum_}]?(RecordQ["MomentumBasisElement"])) :> sys["Index"][momentum]]|>];
  factors = lcTerms[sys, data["Expression"]];
  parentModes = Association@Cases[Join @@ Lookup[data, {"CutMomentumBasis", "TLoopMomentumBasis", "AntiTLoopMomentumBasis"}],
    (KeyValuePattern[{"BasisEdge" -> edge_, "BasisMomentum" -> momentum_}]?(RecordQ["MomentumBasisElement"])) :>
      (momentum -> cutContext["LineModes"][calculationIndexKey[edge]])];
  parentWeights = Lookup[cutContext["ModeWeights"], Lookup[parentModes, momenta]];
  parentRules = lcScalingRules[Length[momenta], lcScalingMaps[IdentityMatrix[Length[momenta]], parentWeights]];
  originals = lcRecords[sys, #, parentRules] & /@ factors;
  (* A term is scaleless under a scaling of all its momenta, or through a
     scaleless loop subintegral at fixed remaining momenta. *)
  scalings = Function[term, With[{scaling = lcHomogeneousScaling[term, Length[momenta], dT]},
    If[scaling =!= None, scaling, lcScalelessSubintegral[term, context["Loops"], sys["N"]]]]] /@ originals;
  (* A scaling is reported on the lines that carry the integration momenta. *)
  edges = Association[Cases[Join @@ Lookup[data, {"CutMomentumBasis", "TLoopMomentumBasis", "AntiTLoopMomentumBasis"}],
    (KeyValuePattern[{"BasisEdge" -> label_, "BasisMomentum" -> momentum_}]?(RecordQ["MomentumBasisElement"])) :> (momentum -> cutContext["Edges"][calculationIndexKey[label]])]];
  Do[AppendTo[records, Which[
      ObjectPart[scalings, i] === None, <|"Chain" -> {}, "Outcome" -> "Retained"|>,
      KeyExistsQ[ObjectPart[scalings, i], "Momenta"], <|"Chain" -> {}, "Outcome" -> "Scaleless",
        "Subintegral" -> Lookup[edges, ObjectPart[momenta, ObjectPart[scalings, i]["Momenta"]]]|>,
      True, <|"Chain" -> {}, "Outcome" -> "Scaleless", "Degree" -> ObjectPart[scalings, i]["Degree"],
        "Scaling" -> Association[DeleteCases[MapThread[Lookup[edges, #1, #1] -> #2 &,
          {momenta, ObjectPart[scalings, i]["Weights"]}], _ -> {0, 0, 0}]]|>]], {i, Length[originals]}];
  (* Terms share factors and chains share steps: each leading record under
     one scaling, and each decision, is computed once for this integrand. *)
  lead[record_, rules_, maps_, d_] := With[{key = {record, maps}},
    If[KeyExistsQ[leadingRecords, key], leadingRecords[key],
      leadingRecords[key] = lcLeadingRecord[record, rules, maps, d]]];
  (* Support and homogeneity under the actual region map do not depend on
     which flag basis represents that map. General scaleless proofs still
     use their own basis-dependent key. *)
  decide[current_, matrix_, weights_] := Module[{maps=lcScalingMaps[matrix,weights],key,scalingKey,value},
    scalingKey={current,maps};
    If[KeyExistsQ[scalingDecisions,scalingKey],
      value=scalingDecisions[scalingKey];
      Return[If[TrueQ[Lookup[value,"RegionHomogeneous",False]],Append[value,"Scaling"->weights],value]]];
    key={current,matrix,weights};
    If[KeyExistsQ[decisions,key],Return[decisions[key]]];
    value=regionDecision[current,matrix,weights,context,lead];
    If[AssociationQ[value] && (value["Outcome"]==="EmptySupport" || TrueQ[Lookup[value,"RegionHomogeneous",False]]),
      scalingDecisions[scalingKey]=value,decisions[key]=value];
    value];
  lines = regionLines[cutContext, data, sys];
  regions = regionList[lines];
  nextMap = AssociationMap[Function[r, Select[regions, regionLess[r, #] &]], regions];
  (* Chains grow only through steps that are not zero by their own region. *)
  visit[term_Integer, chain_List] := Module[{next, decision, extended},
    next = If[chain === {}, regions, nextMap[Last[chain]]];
    Do[
      extended = Append[chain, region];
      decision = regionChainTerm[ObjectPart[originals, term], extended, context, decide];
      If[FailureQ[decision], failure = decision; Return[Null, Module]];
      AppendTo[records, Join[<|"Chain" -> Lookup[extended, "Label"], "Outcome" -> decision["Outcome"]|>,
        KeyTake[decision, {"Degree"}],
        If[KeyExistsQ[decision, "Scaling"], <|"Scaling" -> Replace[decision["Scaling"], Except["Subintegral"] -> "Other"]|>, <||>]]];
      If[decision["Outcome"] === "Retained",
        survivors[Lookup[extended, "Label"]] = Append[Lookup[survivors, Key[Lookup[extended, "Label"]], {}],
          lcTermIR[sys, ObjectPart[originals, term], decision["Records"], (-1)^Length[extended]]]];
      If[MemberQ[{"Retained", "Scaleless"}, decision["Outcome"]],
        visit[term, extended]];
      If[failure =!= None, Return[Null, Module]],
      {region, next}]];
  Do[visit[term, {}]; If[failure =!= None, Break[]], {term, Length[originals]}];
  If[failure =!= None, Return[Failure["CutRegionTermsFailed", <|"Integrand" -> id, "Cause" -> failure|>]]];
  If[AnyTrue[Flatten[Values[survivors]], FailureQ],
    Return[SelectFirst[Flatten[Values[survivors]], FailureQ]]];
  kept = Pick[factors, scalings, None];
  Which[
    Length[kept] === Length[factors], AppendTo[integrands, integrand],
    kept =!= {}, AppendTo[integrands, <|"IntegrandID" -> id, "CutPhaseSpaceIntegrand" -> Append[data,
      "Expression" -> canonicalizeIR[Inactive[Total][(Inactive[Apply][Times,#]& /@ kept)]]]|>]];
  KeyValueMap[Function[{chain, terms}, AppendTo[integrands, <|"IntegrandID" -> {id, "ZeroBin", chain}, "CutPhaseSpaceIntegrand" -> Join[data, <|"Expression" -> canonicalizeIR[Inactive[Total][terms]],
      "ZeroBinChain" -> chain|>]|>]], survivors];
  <|"Integrands" -> integrands, "Records" -> records|>
]];
