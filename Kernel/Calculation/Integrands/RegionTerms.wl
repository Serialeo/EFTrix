(* Region terms of one materialized cut integrand, decided before any
   integration: the integrand itself and its zero-bin subtractions.

   The model's power counting declares, for each parent mode, the mode of its
   zero-bin ("ZeroBins": parent -> limit), with relative weights
   limit - parent. A zero-bin overlap is a pair of flats of line momenta: a
   flat V of zero-bin-mode lines, one span per parent mode, that the relative
   weights scale, and a complementary flat W of lines that keep their
   scaling. The
   pair depends on the graph only, not on the routing or a completion of V.
   Its term is a face of the line-parametric form of each product term of
   the integrand (ParametricFaces.wl): the loop momenta become one
   Lee-Pomeransky parameter per loop denominator, with weight minus the order
   of that denominator; the cut momenta, each in V or in W, keep the
   diagonal weights of their flat. Every zero-bin chain r1 < ... < rk is a
   face of such a face, so when every pair face is zero, all zero-bin
   subtractions are zero; a face not proven zero is a failure of the cut.
   An integrand term itself is zero under a homogeneous scaling of all its
   momenta or through a scaleless loop subintegral. Fourier phases are exact
   test kernels and are not Taylor-expanded. The decisions are returned as
   records for the stage report. *)

ClearAll[regionModeWeights, regionDirectionWeights, regionCutContext, regionLines, regionSpanQ, regionList, regionPairs,
  regionIntegrandTerms];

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

(* Per cut: the lines with their modes in the routing names and the
   declared relative weights. *)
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
  <|"Lines" -> lines, "Relative" -> relative, "Edges" -> edges,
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

(* The zero-bin overlaps of m momenta: flats V of the zero-bin-mode lines,
   one span per parent mode, taken to the zero-bin limit, and flats W of all
   lines, kept (W empty when V is everything), with V + W the whole space and
   each cut momentum in a span of V or in W. A cut momentum then keeps the
   diagonal weights of its flat: the relative weights of its mode in V, none
   in W. Labels list the lines in V and in W. *)
regionPairs[lines_List, relative_Association, m_Integer, cutMomenta_List] := Module[{soft, collinear, cutWeights},
  soft = regionList[Select[lines, KeyExistsQ[relative, #["Mode"]] &]];
  collinear = Prepend[regionSubtractionFlats[Lookup[lines, "Row", {}]], {}];
  Flatten[Table[With[{rows = Join @@ Values[v["Spans"]]},
      cutWeights = Association[Function[j, j -> If[regionSpanQ[UnitVector[m, j], w], {0, 0, 0},
        With[{mode = SelectFirst[Keys[v["Spans"]], regionSpanQ[UnitVector[m, j], v["Spans"][#]] &, None]},
          If[mode === None, None, relative[mode]]]]] /@ cutMomenta];
      If[Length[rows] + Length[w] === m && MatrixRank[Join[rows, w]] === m && FreeQ[Values[cutWeights], None],
        <|"Matrix" -> Join[rows, w],
          "Weights" -> Join[Join @@ KeyValueMap[ConstantArray[relative[#1], Length[#2]] &, v["Spans"]],
            ConstantArray[{0, 0, 0}, Length[w]]],
          "CutWeights" -> cutWeights,
          "Label" -> <|"Limit" -> v["Label"],
            "Kept" -> Sort[{#["Edge"], #["Field"]} & /@ Select[lines, regionSpanQ[#["Row"], w] &]]|>|>,
        Nothing]],
    {v, soft}, {w, collinear}], 1]
];

(* The integrand that remains from one materialized integrand, and the
   records of every decision. *)
regionIntegrandTerms[integrand : (KeyValuePattern[{"IntegrandID" -> id_, "CutPhaseSpaceIntegrand" -> data_Association}]?(RecordQ["CutPhaseSpaceIntegrand"])), cutContext_Association] := Block[
  {lcValue, lcDot, lcRational, lcMatrixInverse, lcScalingMaps, lcScalingRules, lcDiagonalScalingWeights, lcLeadingMapsInfo, lcPolyMonomialData,
   lcThetaSupportQ, lcChangeBasisRational, lcChangeBasisRecord, lcPolynomialWeight, lcPolyWeightPacked,
   lcLeadingRationalDiag, lcLeadingRationalMaps, lcRegionCheapSupport, lcRegionDenominatorLeading,
   lcEliminateConstraints, lcApplySubRulesRational, lcConstraintHomogeneousSystem, lcNullSpace,
   lcScalelessSubintegral, lcScalelessSubintegralCached},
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
  lcEliminateConstraints[constraints_List] := lcEliminateConstraints[constraints] = lcEliminateConstraintsValue[constraints];
  lcApplySubRulesRational[rat_, subKey_List] := lcApplySubRulesRational[rat, subKey] = lcApplySubRulesRationalValue[rat, subKey];
  lcConstraintHomogeneousSystem[reducedConstraints_List, eliminated_List, m_Integer, d_, dimensions_List] :=
    lcConstraintHomogeneousSystem[reducedConstraints, eliminated, m, d, dimensions] =
      lcConstraintHomogeneousSystemValue[reducedConstraints, eliminated, m, d, dimensions];
  lcNullSpace[system_List] := lcNullSpace[system] = lcNullSpaceValue[system];
  lcScalelessSubintegralCached[stripped_List, loops_List, normalization_] :=
    lcScalelessSubintegralCached[stripped, loops, normalization] =
      lcScalelessSubintegralValue[stripped, loops, normalization];
  lcScalelessSubintegral[input_List, loops_List, normalization_] :=
    lcScalelessSubintegralCached[
      Map[If[#["Kind"] === "Value", <|"Kind" -> "Value", "Rational" -> {1, ObjectPart[#["Rational"], 2]}|>, #] &,
        lcRecordFactors[input]],
      loops, normalization];
  Module[
  {momenta = data["IntegrationMomenta"], m, sys, loops, cutMomenta, factors, originals, scalings, records = {}, edges, lines,
   pairs, pieces, leadingRecords = <||>, lead, faces = <||>, faceDecision, faceWeightsDecision, decision, kept, integrands = {}, dT, parentModes, parentWeights, parentRules},
  If[data["Expression"] === (0), Return[<|"Integrands" -> {integrand}, "Records" -> {}|>]];
  dT = cutContext["TransverseDimension"];
  m = Length[momenta];
  sys = lcSystem[data["LightConeBasis"], momenta, dT];
  loops = Cases[Join @@ Lookup[data, {"TLoopMomentumBasis", "AntiTLoopMomentumBasis"}],
    (KeyValuePattern[{"BasisEdge" -> _, "BasisMomentum" -> momentum_}]?(RecordQ["MomentumBasisElement"])) :> sys["Index"][momentum]];
  cutMomenta = Complement[Range[m], loops];
  factors = lcTerms[sys, data["Expression"]];
  parentModes = Association@Cases[Join @@ Lookup[data, {"CutMomentumBasis", "TLoopMomentumBasis", "AntiTLoopMomentumBasis"}],
    (KeyValuePattern[{"BasisEdge" -> edge_, "BasisMomentum" -> momentum_}]?(RecordQ["MomentumBasisElement"])) :>
      (momentum -> cutContext["LineModes"][calculationIndexKey[edge]])];
  parentWeights = Lookup[cutContext["ModeWeights"], Lookup[parentModes, momenta]];
  parentRules = lcScalingRules[m, lcScalingMaps[IdentityMatrix[m], parentWeights]];
  originals = lcRecords[sys, #, parentRules] & /@ factors;
  (* A term is scaleless under a scaling of all its momenta, or through a
     scaleless loop subintegral at fixed remaining momenta. *)
  scalings = Function[term, With[{scaling = lcHomogeneousScaling[term, m, dT, ConstantArray[{1, 1, dT}, m]]},
    If[scaling =!= None, scaling, lcScalelessSubintegral[term, loops, sys["N"]]]]] /@ originals;
  (* A scaling is reported on the lines that carry the integration momenta. *)
  edges = Association[Cases[Join @@ Lookup[data, {"CutMomentumBasis", "TLoopMomentumBasis", "AntiTLoopMomentumBasis"}],
    (KeyValuePattern[{"BasisEdge" -> label_, "BasisMomentum" -> momentum_}]?(RecordQ["MomentumBasisElement"])) :> (momentum -> cutContext["Edges"][calculationIndexKey[label]])]];
  Do[AppendTo[records, Which[
      ObjectPart[scalings, i] === None, <|"ZeroBin" -> None, "Outcome" -> "Retained"|>,
      KeyExistsQ[ObjectPart[scalings, i], "Momenta"], <|"ZeroBin" -> None, "Outcome" -> "Scaleless",
        "Subintegral" -> Lookup[edges, ObjectPart[momenta, ObjectPart[scalings, i]["Momenta"]]]|>,
      True, <|"ZeroBin" -> None, "Outcome" -> "Scaleless", "Degree" -> ObjectPart[scalings, i]["Degree"],
        "Scaling" -> Association[DeleteCases[MapThread[Lookup[edges, #1, #1] -> #2 &,
          {momenta, ObjectPart[scalings, i]["Weights"]}], _ -> {0, 0, 0}]]|>]], {i, Length[originals]}];
  (* Terms share factors and pairs share maps: each leading record under one
     scaling is computed once for this integrand. *)
  lead[record_, rules_, maps_, d_] := With[{key = {record, maps}},
    If[KeyExistsQ[leadingRecords, key], leadingRecords[key],
      leadingRecords[key] = lcLeadingRecord[record, rules, maps, d]]];
  lines = regionLines[cutContext, data, sys];
  pairs = regionPairs[lines, cutContext["Relative"], m, cutMomenta];
  pieces = If[pairs === {}, {}, MapThread[
    If[AssociationQ[#2] && ! KeyExistsQ[#2, "Momenta"], None, pfParametricPieces[#1, loops, m, sys["N"], dT]] &,
    {originals, scalings}]];
  (* The faces of one term under the weights of its cut momenta and minus
     the orders of its loop denominators. Pairs with the same weights have
     the same face. *)
  faceDecision[term_Integer, cutWeights_Association, orders_List] := With[
    {weights = Join[Table[If[MemberQ[loops, j], {0, 0, 0}, cutWeights[j]], {j, m}], {-#, 0, 0} & /@ orders]},
    If[KeyExistsQ[faces, {term, weights}], faces[{term, weights}], faces[{term, weights}] = faceWeightsDecision[term, weights]]];
  faceWeightsDecision[term_Integer, weights_List] := Module[{dimensions, decisions},
    dimensions = Join[Table[If[MemberQ[loops, j], {0, 0, 0}, {1, 1, dT}], {j, m}], ConstantArray[{1, 0, 0}, Length[weights] - m]];
    decisions = pfFaceDecision[#, weights, dimensions, dT, lead] & /@ ObjectPart[pieces, term]["Pieces"];
    Which[
      AnyTrue[decisions, FailureQ], SelectFirst[decisions, FailureQ],
      AllTrue[decisions, #["Outcome"] === "EmptySupport" &], <|"Outcome" -> "EmptySupport"|>,
      AnyTrue[decisions, #["Outcome"] === "Retained" &], <|"Outcome" -> "Retained"|>,
      True, <|"Outcome" -> "Scaleless", "Scaling" ->
        If[AllTrue[Select[decisions, #["Outcome"] === "Scaleless" &], #["Scaling"] === "Face" &], "Face", "Normal"]|>]];
  (* A parametric form proven zero has only zero faces: every overlap of
     that term is zero without its own face. A homogeneous scaling of all
     momenta, with x_e scaled by the inverse degree of D_e, keeps
     Integral[d^D l, Exp[-sum x_e D_e]] = U^(-D/2) Exp[-F/U] homogeneous, so U
     and F/U are, and every parametric piece has the degree of the term. *)
  Do[
    If[AssociationQ[ObjectPart[scalings, term]] && ! KeyExistsQ[ObjectPart[scalings, term], "Momenta"],
      records = Join[records, <|"ZeroBin" -> #["Label"], "Outcome" -> "Scaleless", "Scaling" -> "Integrand"|> & /@ pairs];
      Continue[]];
    If[FailureQ[ObjectPart[pieces, term]],
      Return[Failure["CutRegionTermsFailed", <|"Integrand" -> id, "Cause" -> ObjectPart[pieces, term]|>], Module]];
    decision = faceDecision[term, AssociationThread[cutMomenta, ConstantArray[{0, 0, 0}, Length[cutMomenta]]],
      ConstantArray[0, Length[ObjectPart[pieces, term]["Denominators"]]]];
    If[FailureQ[decision], Return[Failure["CutRegionTermsFailed", <|"Integrand" -> id, "Cause" -> decision|>], Module]];
    If[decision["Outcome"] =!= "Retained",
      records = Join[records, Join[<|"ZeroBin" -> #["Label"], "Outcome" -> decision["Outcome"]|>,
        If[decision["Outcome"] === "Scaleless", <|"Scaling" -> "Integrand"|>, <||>]] & /@ pairs];
      Continue[]];
    Do[
      decision = With[{rules = lcScalingRules[m, lcScalingMaps[pair["Matrix"], pair["Weights"]]]},
        faceDecision[term, pair["CutWeights"], First[lcLeadingPolynomial[#, rules]] & /@ ObjectPart[pieces, term]["Denominators"]]];
      If[FailureQ[decision], Return[Failure["CutRegionTermsFailed", <|"Integrand" -> id, "Cause" -> decision|>], Module]];
      If[decision["Outcome"] === "Retained",
        Return[Failure["CutRegionTermsFailed", <|"Integrand" -> id,
          "Cause" -> Failure["ZeroBinFaceNotScaleless", <|"Term" -> term, "Label" -> pair["Label"]|>]|>], Module]];
      AppendTo[records, Join[<|"ZeroBin" -> pair["Label"]|>, decision]],
      {pair, pairs}],
    {term, If[pairs === {}, {}, Range[Length[originals]]]}];
  kept = Pick[factors, scalings, None];
  Which[
    Length[kept] === Length[factors], AppendTo[integrands, integrand],
    kept =!= {}, AppendTo[integrands, <|"IntegrandID" -> id, "CutPhaseSpaceIntegrand" -> Append[data,
      "Expression" -> canonicalizeIR[Inactive[Total][(Inactive[Apply][Times,#]& /@ kept)]]]|>]];
  <|"Integrands" -> integrands, "Records" -> records|>
]];
