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
   with T_r the leading-power term of the region expansion of the whole
   integrand (measurement, constraints, regulators and denominators alike).
   A chain term is zero when
     - a leading delta has an empty support;
     - its power depends on a parameter that is not a regulator: it is
       outside the leading-power coefficient, the convention under which the
       measurement is compiled;
     - its power is a positive number: it is power suppressed;
     - its power depends on regulators: the term is homogeneous with that
       nonzero degree under its own region scaling, so it is scaleless, and the
       same scaling annihilates every longer chain through it;
     - it is homogeneous with a nonzero degree under another scaling, or a
       loop subintegral at fixed remaining momenta is scaleless
       (Lee-Pomeransky).
   A negative numeric power is a power-enhanced overlap, and an exponential
   that grows inside a leading-power term cannot be expanded; both are real
   errors. Every distributed term of the integrand itself is kept unless it is
   homogeneous with a nonzero degree under some scaling of its momenta or has
   a scaleless loop subintegral.
   The decisions are returned as records for the stage report. *)

ClearAll[regionModeWeights, CutRegionContext, regionLines, regionSpanQ, regionContainedQ, regionList, regionLess,
  regionFlagBasis, regionDecision, regionChainTerm, CutIntegrandRegionTerms];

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

(* Per cut: the parent-mode lines in the routing names and the declared
   relative weights. *)
CutRegionContext[problem_, CutGraphIR[_, cutData_Association], MomentumRoutingIR[_, routingData_Association]] := Module[
  {specification, definition, basis, relative, indexed, fields, edges, lines},
  specification = problem[[2, "CalculationSpecification", 2]];
  definition = specification["PowerCounting"][[2, "Definition"]];
  basis = problem[[2, "LightConeBasis"]];
  relative = Association@KeyValueMap[Function[{parent, limit},
    With[{p = regionModeWeights[definition, basis, parent], l = regionModeWeights[definition, basis, limit]},
      parent -> If[FailureQ[p], p, If[FailureQ[l], l, l - p]]]], Lookup[definition, "ZeroBins", <||>]];
  If[AnyTrue[relative, FailureQ], Return[SelectFirst[Values[relative], FailureQ]]];
  indexed = assemblyIndexedCutData[cutData];
  fields = Association[Cases[assemblyForwardData[cutData["ForwardGraph"]]["Edges"],
    GraphEdgeIR[id_, data_Association] :>
      (compileIndexKey[assemblyCanonicalLabel[indexed["AssemblyEdgeLabels"], id]] -> data["Field"])]];
  (* Lines are named by their edge in the forward graph, as in the reports. *)
  edges = Association[cutData["ForwardEdgeLabels"] /. CanonicalGraphLabel[id_, label_] :> (compileIndexKey[label] -> id)];
  lines = Cases[routingData["EdgeMomentumMap"], EdgeMomentumAssignment[label_, assignment_Association] :>
    With[{field = fields[compileIndexKey[label]]},
      <|"Label" -> label, "Edge" -> edges[compileIndexKey[label]], "Field" -> field,
        "Mode" -> definition["FieldScalings"][field]["Mode"], "Momentum" -> assignment["Momentum"]|>]];
  <|"Lines" -> Select[lines, KeyExistsQ[relative, #["Mode"]] &], "Relative" -> relative, "Edges" -> edges,
    "Regulators" -> Cases[Lookup[specification, "Regulators", {}], IRScalarParameter[_, d_Association] :> d["Expression"][[1]]],
    "TransverseDimension" -> algebraSpaceData[basis["TransverseSpace"]]["Dimension"],
    "RoutingBases" -> KeyTake[routingData, {"CutMomentumBasis", "TLoopMomentumBasis", "AntiTLoopMomentumBasis"}]|>
];

(* Lines as rows of coefficients over the integrand's integration momenta. *)
regionLines[context_Association, data_Association, sys_Association] := Module[{rename},
  rename = Flatten[Table[Cases[context["RoutingBases"][key], MomentumBasisElement[edge_, momentum_] :>
    (momentum -> FirstCase[data[key], MomentumBasisElement[edge, q_] :> q])],
    {key, Keys[context["RoutingBases"]]}]];
  Map[Function[line, With[{linear = lcLinear[sys, line["Momentum"] /. rename]},
    If[linear === $Failed || linear === <||> || ! AllTrue[Keys[linear], IntegerQ], Nothing,
      Append[line, "Row" -> Table[Lookup[linear, j, 0], {j, Length[sys["Momenta"]]}]]]]], context["Lines"]]
];

regionSpanQ[row_List, span_List] := span =!= {} && MatrixRank[Append[span, row]] === Length[span];
regionContainedQ[small_List, large_List] := small === {} || MatrixRank[Join[large, small]] === Length[large];

(* Each region is one span per parent mode, not all empty. Its label lists
   the lines whose momenta lie in it. *)
regionList[lines_List, relative_Association, m_Integer] := Module[{modes, flats, choices},
  modes = Union[Lookup[lines, "Mode", {}]];
  If[modes === {}, Return[{}]];
  flats = Association[Table[mode -> regionSubtractionFlats[Lookup[Select[lines, #["Mode"] === mode &], "Row"]],
    {mode, modes}]];
  choices = DeleteCases[Tuples[Prepend[#, {}] & /@ Values[flats]], {{} ..}];
  choices = Select[choices, MatrixRank[Join @@ #] === Length[Join @@ #] &];
  Map[Function[choice, With[{spans = AssociationThread[modes, choice]},
    <|"Spans" -> spans,
      "Label" -> Sort[{#["Edge"], #["Field"]} & /@ Select[lines, regionSpanQ[#["Row"], spans[#["Mode"]]] &]]|>]],
    choices]
];

regionLess[r_Association, s_Association] := r =!= s &&
  AllTrue[Keys[r["Spans"]], regionContainedQ[r["Spans"][#], s["Spans"][#]] &];

(* A basis adapted to the flag r1 < ... < rk, with the mode of each region row,
   completed by unit vectors; the first rows span r1, then r2, ... *)
regionFlagBasis[chain_List, m_Integer] := Module[{rows = {}, modes = {}, dims = {}},
  Do[KeyValueMap[Function[{mode, span}, Do[
      If[! regionSpanQ[row, rows], AppendTo[rows, row]; AppendTo[modes, mode]], {row, span}]],
      region["Spans"]];
    AppendTo[dims, Length[rows]], {region, chain}];
  Do[If[! regionSpanQ[unit, rows], AppendTo[rows, unit]; AppendTo[modes, None]], {unit, IdentityMatrix[m]}];
  <|"Matrix" -> rows, "Modes" -> modes, "Dimensions" -> dims|>
];

(* The decision on one leading-power region term; Records are returned when
   the term is kept for a longer chain. *)
regionDecision[records_List, matrix_?MatrixQ, weights_List, context_Association] := Module[
  {dT = context["TransverseDimension"], regulators = context["Regulators"], partial, power, other, full, scaling},
  partial = lcRegionLeading[records, matrix, weights, dT, False];
  If[FailureQ[partial] || partial["Outcome"] === "EmptySupport", Return[partial]];
  power = Together[partial["SymbolicPower"]];
  other = Complement[Variables[power], regulators];
  Which[
    other =!= {}, Return[<|"Outcome" -> "OutsideLeadingPower", "Power" -> power|>],
    partial["Essential"] =!= {},
      Return[Failure["UnexpandedRegionExponential", <|"Factors" -> partial["Essential"]|>]],
    Variables[power] =!= {},
      Return[<|"Outcome" -> "Scaleless", "Scaling" -> "Region", "Degree" -> power|>]];
  full = lcRegionLeading[records, matrix, weights, dT, True];
  If[FailureQ[full] || full["Outcome"] === "EmptySupport", Return[full]];
  power = full["Power"];
  Which[
    power > 0, <|"Outcome" -> "PowerSuppressed", "Power" -> power|>,
    power < 0, Failure["PowerEnhancedRegionTerm", <|"Power" -> power|>],
    True,
      scaling = lcHomogeneousScaling[lcChangeBasis[full["Records"], matrix], Length[matrix], dT];
      If[scaling === None,
        scaling = lcScalelessSubintegral[full["Records"], context["Loops"], context["Normalization"]]];
      Which[
        scaling === None, <|"Outcome" -> "Retained", "Records" -> full["Records"]|>,
        KeyExistsQ[scaling, "Momenta"], <|"Outcome" -> "Scaleless", "Scaling" -> "Subintegral",
          "Records" -> full["Records"]|>,
        True, <|"Outcome" -> "Scaleless", "Scaling" -> scaling["Weights"], "Degree" -> scaling["Degree"],
          "Records" -> full["Records"]|>]]
];

(* The term of one chain, applied step by step in the chain's flag basis.
   A step that is not kept makes the whole chain zero with that outcome. *)
regionChainTerm[records_List, chain_List, context_Association] := Module[
  {m = Length[context["Momenta"]], flag, current = records, decision, weights},
  flag = regionFlagBasis[chain, m];
  Do[
    weights = Table[If[l <= flag["Dimensions"][[i]], context["Relative"][flag["Modes"][[l]]], {0, 0, 0}], {l, m}];
    decision = regionDecision[current, flag["Matrix"], weights, context];
    If[FailureQ[decision] || ! KeyExistsQ[decision, "Records"], Return[decision, Module]];
    current = decision["Records"], {i, Length[chain]}];
  decision
];

(* The integrands that remain from one materialized integrand, and the
   records of every decision. *)
CutIntegrandRegionTerms[integrand : CutPhaseSpaceIntegrandIR[id_, data_Association], cutContext_Association] := Module[
  {momenta = data["IntegrationMomenta"], context, sys, factors, originals, scalings, records = {}, lines,
   regions, visit, survivors = <||>, kept, integrands = {}, failure = None, dT, edges},
  If[data["Expression"] === IRScalar[0], Return[<|"Integrands" -> {integrand}, "Records" -> {}|>]];
  dT = cutContext["TransverseDimension"];
  sys = lcSystem[data["LightConeBasis"], momenta, dT];
  context = Join[cutContext, <|"Momenta" -> momenta, "Normalization" -> sys["N"],
    "Loops" -> Cases[Join @@ Lookup[data, {"TLoopMomentumBasis", "AntiTLoopMomentumBasis"}],
      MomentumBasisElement[_, momentum_] :> sys["Index"][momentum]]|>];
  factors = lcTerms[sys, data["Expression"]];
  originals = lcRecords[sys, #] & /@ factors;
  (* A term is scaleless under a scaling of all its momenta, or through a
     scaleless loop subintegral at fixed remaining momenta. *)
  scalings = Function[term, With[{scaling = lcHomogeneousScaling[term, Length[momenta], dT]},
    If[scaling =!= None, scaling, lcScalelessSubintegral[term, context["Loops"], sys["N"]]]]] /@ originals;
  (* A scaling is reported on the lines that carry the integration momenta. *)
  edges = Association[Cases[Join @@ Lookup[data, {"CutMomentumBasis", "TLoopMomentumBasis", "AntiTLoopMomentumBasis"}],
    MomentumBasisElement[label_, momentum_] :> (momentum -> cutContext["Edges"][compileIndexKey[label]])]];
  Do[AppendTo[records, Which[
      scalings[[i]] === None, <|"Chain" -> {}, "Outcome" -> "Retained"|>,
      KeyExistsQ[scalings[[i]], "Momenta"], <|"Chain" -> {}, "Outcome" -> "Scaleless",
        "Subintegral" -> Lookup[edges, momenta[[scalings[[i]]["Momenta"]]]]|>,
      True, <|"Chain" -> {}, "Outcome" -> "Scaleless", "Degree" -> scalings[[i]]["Degree"],
        "Scaling" -> Association[DeleteCases[MapThread[Lookup[edges, #1, #1] -> #2 &,
          {momenta, scalings[[i]]["Weights"]}], _ -> {0, 0, 0}]]|>]], {i, Length[originals]}];
  lines = regionLines[cutContext, data, sys];
  regions = regionList[lines, cutContext["Relative"], Length[momenta]];
  (* Chains grow only through steps that are not zero by their own region. *)
  visit[term_Integer, chain_List] := Module[{next, decision, extended},
    next = If[chain === {}, regions, Select[regions, regionLess[Last[chain], #] &]];
    Do[
      extended = Append[chain, region];
      decision = regionChainTerm[originals[[term]], extended, context];
      If[FailureQ[decision], failure = decision; Return[Null, Module]];
      AppendTo[records, Join[<|"Chain" -> Lookup[extended, "Label"], "Outcome" -> decision["Outcome"]|>,
        KeyTake[decision, {"Power", "Degree"}],
        If[KeyExistsQ[decision, "Scaling"], <|"Scaling" -> Replace[decision["Scaling"], Except["Region" | "Subintegral"] -> "Other"]|>, <||>]]];
      If[decision["Outcome"] === "Retained",
        survivors[Lookup[extended, "Label"]] = Append[Lookup[survivors, Key[Lookup[extended, "Label"]], {}],
          lcTermIR[sys, originals[[term]], decision["Records"], (-1)^Length[extended]]]];
      If[MemberQ[{"Retained", "Scaleless"}, decision["Outcome"]] && decision["Scaling"] =!= "Region",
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
    kept =!= {}, AppendTo[integrands, CutPhaseSpaceIntegrandIR[id, Append[data,
      "Expression" -> canonicalizeIR[IRSum[IRProduct /@ kept]]]]]];
  KeyValueMap[Function[{chain, terms}, AppendTo[integrands, CutPhaseSpaceIntegrandIR[{id, "ZeroBin", chain},
    Join[data, <|"Expression" -> canonicalizeIR[IRSum[terms]],
      "ContributionMetadata" -> Append[data["ContributionMetadata"], "ZeroBin" -> chain]|>]]]], survivors];
  <|"Integrands" -> integrands, "Records" -> records|>
];
