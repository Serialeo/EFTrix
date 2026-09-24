(* Scaleless full-dimensional integrals.

   Map each integration momentum l_i (virtual loops and reverse-unitarity cut
   momenta, each with measure d^D l_i) by l_i -> t^(a_i) Lambda_i l_i, where
   Lambda_i is a Lorentz transformation acting on the external momenta of the
   integrand as p_k -> t^(c_ik) p_k.  Such a Lambda_i exists (Witt's extension
   theorem) when the external Gram matrix is invariant, c_ik + c_im = 0 whenever
   p_k.p_m != 0, and it lies in the identity component, so every positive-energy
   cut support is preserved.  The block-diagonal change of variables has
   Jacobian t^(D sum a_i).  Scalar coordinates then scale as l_i.l_i -> t^(2a_i),
   l_i.p_k -> t^(a_i+c_ik), and a mixed coordinate l_i.l_j that occurs in the
   integrand -> t^(a_i+a_j) with Lambda_i = Lambda_j on the externals.  A phase
   exp(i v.l_i) with v orthogonal to every p_k is invariant when v is fixed and
   a_i = 0.  If every denominator polynomial is homogeneous, each Laurent term
   of the integrand is homogeneous, and its integral obeys I = t^deg I.  A term
   whose deg is not identically zero on the admissible (a, c) is zero as a
   meromorphic regulated integral: R.N. Lee, arXiv:1310.1145, section 3, with
   Lorentz boosts as the scaling maps.  Symbolic denominator powers enter deg
   through their base power; nothing is expanded in a regulator. *)

ClearAll[scalelessIntegralPrepare, scalelessIntegralEvaluate,
  scalelessIntegralContext, scalelessIntegralFixedMomenta, scalelessIntegralPhases, scalelessIntegralPhaseVectors,
  scalelessIntegralMonomialWeight, scalelessIntegralAdmissibleScalings];

DefineIntegralReduction["ScalelessIntegral", <|
  "Structure" -> (<|"CoordinateKinds" -> #|> & /@ DeleteCases[
    Subsets[{"CutIntegration", "Integration", "Outer"}], {}]),
  "Priority" -> 10,
  "Prepare" -> scalelessIntegralPrepare,
  "Prepared" -> Association,
  "Evaluate" -> scalelessIntegralEvaluate
|>];

(* Full-dimensional integration momenta that occur in a non-homogeneous factor
   (constraint delta, theta, delta, special function, a phase whose argument is
   not a fixed-vector scalar product, a non-integer power of a non-propagator)
   are held fixed as external momenta; by Fubini the scaled block is integrated
   at each of their values.  Every other integration momentum is scaled. *)
scalelessIntegralFixedMomenta[input_Association] := Module[{momenta, expression, hard},
  momenta = Lookup[input["Integration"]["Variables"], "Variable"];
  expression = input["Expression"];
  hard = Join[
    Cases[expression, _IRCutStateConstraintDelta | _IRTheta | _IRDelta | _IRAbs | _IRLog |
      _IRBesselJ | _IRBesselK, Infinity],
    Cases[expression, power : IRPower[_, exponent_ /; ! IntegerQ[exponent] &&
        ! IntegerQ[coefficientDomainToOrdinary[exponent]]] /;
      ! phaseSpacePropagatorPowerQ[power, momenta], Infinity],
    Flatten@Cases[expression, IRExp[argument_] :> Join[
      Cases[argument, IRScalarProduct[_, left_, right_] /;
        ! MatchQ[left, _IRExternalVector] && ! MatchQ[right, _IRExternalVector], Infinity],
      Cases[argument, IRPower[_, _], Infinity]], Infinity]];
  Select[momenta, ! FreeQ[hard, #] &]
];

scalelessIntegralContext[input_Association] := Module[{representation, factors},
  representation = loopScalarCovariantCutRepresentation[input,
    {"Integration", "CutIntegration", "Outer"}, scalelessIntegralFixedMomenta[input]];
  If[FailureQ[representation], Return[representation]];
  factors = loopScalarFactorLoopPart[representation["Expression"], representation["Loops"]];
  If[FailureQ[factors], Return[factors]];
  If[! loopScalarExactFactorizationQ[representation["Expression"],
      factors["ExternalFactor"], factors["LoopIntegrand"]],
    Return[Failure["ScalelessIntegralFactorizationFailed", <||>]]];
  Join[KeyDrop[representation, "Expression"], factors]
];

(* Split the loop-dependent exponential factors shared by every additive term
   of the loop integrand; the remainder must be free of loop-dependent phases. *)
scalelessIntegralPhases[integrand_, loops_List] := Module[
  {terms, phaseSets, phases, rest},
  terms = If[MatchQ[integrand, IRSum[_List]], integrand[[1]], {integrand}];
  phaseSets = Sort@Select[loopScalarTopFactors[#],
    MatchQ[#, _IRExp] && loopScalarContainsLoopQ[#, loops] &] & /@ terms;
  If[! SameQ @@ phaseSets, Return[None]];
  phases = First[phaseSets];
  rest = loopScalarSum[Map[Function[term,
    loopScalarProduct[Fold[loopScalarRemoveFactorOnce, loopScalarTopFactors[term], phases]]],
    terms]];
  If[! FreeQ[rest, factor_IRExp /; loopScalarContainsLoopQ[factor, loops]], Return[None]];
  <|"Phases" -> phases, "Rest" -> rest|>
];

(* The fixed vectors v of phases that depend on the loops only through v.l.
   Returns the positions of external primitives not declared orthogonal to
   every such v: a Lambda_i fixing v must also fix them (Gram invariance). *)
scalelessIntegralPhaseVectors[phases_List, loops_List, primitives_List] := Module[
  {products, vectors},
  products = Cases[phases, product_IRScalarProduct /; loopScalarContainsLoopQ[product, loops],
    Infinity];
  If[! FreeQ[phases /. Thread[products -> IRScalar[0]], Alternatives @@ loops] ||
      ! AllTrue[products, Count[{#[[2]], #[[3]]}, side_ /; loopScalarContainsLoopQ[side, loops]] === 1 &],
    Return[None]];
  vectors = DeleteDuplicates@Map[
    SelectFirst[{#[[2]], #[[3]]}, ! loopScalarContainsLoopQ[#, loops] &] &, products];
  If[! AllTrue[vectors, MatchQ[#, IRExternalVector[_, IRAlgebraSpace[_, _Association], _Association]] &],
    Return[None]];
  <|"Vectors" -> vectors, "NonOrthogonal" -> Flatten@Position[primitives,
    primitive_ /; ! AllTrue[vectors, Function[vector,
      MatchQ[primitive, IRMomentum[_IRLightConeDirection, _]] &&
        MemberQ[Lookup[vector[[2, 2]], "OrthogonalTo", {}], primitive[[1]]]]], {1}, Heads -> False]|>
];

(* Weight of a coordinate monomial l_i.l_j or l_i.p_k in the per-momentum
   scaling parameters, and the momentum pair it couples. *)
scalelessIntegralMonomialWeight[exponents_List, loopCount_Integer, a_List, c_List] := Module[
  {loopExponents = Take[exponents, loopCount], externalExponents = Drop[exponents, loopCount],
   loopsIn},
  loopsIn = Flatten[Table[ConstantArray[i, loopExponents[[i]]], {i, loopCount}]];
  If[Total[externalExponents] === 0,
    <|"Weight" -> Total[a[[loopsIn]]], "Pair" -> loopsIn|>,
    <|"Weight" -> a[[First[loopsIn]]] + c[[First[loopsIn]]].externalExponents,
      "Pair" -> {}|>]
];

(* Basis of the admissible scaling parameters: per-momentum Gram invariance,
   homogeneity of every denominator polynomial, a common external action for
   momenta coupled by an occurring mixed coordinate, and a_i = 0 for momenta
   in a fixed-vector phase. *)
scalelessIntegralAdmissibleScalings[records_List, scalarRules_List, coordinates_List,
    uVariables_List, used_List, externalSymbols_List, phaseLoops_List, phaseFixed_List,
    a_List, c_List] := Module[
  {gram, homogeneity, coupling, constraints, unknowns, uWeights, rules, exponents},
  uWeights = Lookup[coordinates, "Weight"];
  gram = Flatten@Table[Map[Function[rule,
      If[TrueQ[Together[rule[[2]]] === 0], Nothing,
        exponents = Exponent[rule[[1]], #] & /@ externalSymbols;
        c[[i]].exponents]], scalarRules], {i, Length[a]}];
  homogeneity = Flatten@Map[Function[polynomial,
    rules = CoefficientRules[Expand[polynomial], uVariables];
    With[{first = rules[[1, 1]].uWeights},
      (#[[1]].uWeights - first) & /@ Rest[rules]]], Lookup[records, "UPolynomial"]];
  coupling = Flatten@Map[Function[index,
      With[{pair = coordinates[[index, "Pair"]]},
        If[Length[pair] === 2 && pair[[1]] =!= pair[[2]], c[[pair[[1]]]] - c[[pair[[2]]]], {}]]],
    Flatten[Position[uVariables, Alternatives @@ used, {1}]]];
  constraints = DeleteCases[Expand@Join[gram, homogeneity, coupling, a[[phaseLoops]],
    Flatten[Table[c[[i, k]], {i, phaseLoops}, {k, phaseFixed}]]], 0];
  unknowns = Join[a, Flatten[c]];
  If[constraints === {}, IdentityMatrix[Length[unknowns]],
    NullSpace[Map[Function[constraint, Coefficient[constraint, #] & /@ unknowns],
      constraints]]]
];

scalelessIntegralPrepare[input_Association, _Association] := Module[
  {context, loops, split, phaseVectors, externalData, records, scalarRules, loopSymbols,
   uVariables, denominatorRecords, formal, markers, markerVariables, scalar, laurent,
   externalSymbols, a, c, coordinates, uWeights, used, phaseLoops, basis, recordWeights,
   dimension, uCount, denominatorCount, degrees},
  context = scalelessIntegralContext[input];
  If[FailureQ[context], Return[None]];
  loops = context["Loops"];
  split = scalelessIntegralPhases[context["LoopIntegrand"], loops];
  If[split === None, Return[None]];
  externalData = loopScalarExternalData[input, loops, split["Rest"]];
  If[FailureQ[externalData], Return[None]];
  records = externalData["Records"];
  phaseVectors = If[split["Phases"] === {}, <|"Vectors" -> {}, "NonOrthogonal" -> {}|>,
    scalelessIntegralPhaseVectors[split["Phases"], loops, Lookup[records, "Primitive", {}]]];
  If[phaseVectors === None, Return[None]];
  scalarRules = loopScalarExternalScalarRules[records];
  If[FailureQ[scalarRules], Return[None]];
  loopSymbols = Array[Unique["EFTrix`Private`scalelessl$"] &, Length[loops]];
  uVariables = Array[Unique["EFTrix`Private`scalelessu$"] &,
    loopScalarScalarCoordinateCount[loops, records]];
  denominatorRecords = loopScalarDenominatorRecords[split["Rest"], loops, loopSymbols,
    records, uVariables, input, Lookup[context, "CutBases", {}],
    Lookup[context, "CutMomenta", {}]];
  If[FailureQ[denominatorRecords], Return[None]];
  formal = Array[Unique["EFTrix`Private`scalelessD$"] &, Length[denominatorRecords]];
  markers = Flatten@MapIndexed[Function[{record, index},
    Join[#, <|"RecordIndex" -> First[index]|>] & /@ Lookup[record, "SymbolicSources", {}]],
    denominatorRecords];
  markerVariables = Array[Unique["EFTrix`Private`scalelessM$"] &, Length[markers]];
  markers = MapThread[Join[#1, <|"Marker" -> #2|>] &, {markers, markerVariables}];
  scalar = loopScalarToCoordinates[split["Rest"], loops, records, uVariables,
    denominatorRecords, formal, markers];
  If[FailureQ[scalar], Return[None]];
  laurent = polynomialLaurentDecomposition[scalar, Join[uVariables, formal, markerVariables]];
  If[FailureQ[laurent] || laurent["Terms"] === {}, Return[None]];
  externalSymbols = loopScalarExternalBackendMomenta[records];
  a = Array[Unique["EFTrix`Private`scalelessa$"] &, Length[loops]];
  c = Array[Unique["EFTrix`Private`scalelessc$"] &, {Length[loops], Length[externalSymbols]}];
  (* Coordinates follow loopScalarProblemBasis: loop-loop pairs, then each
     loop against each external momentum. *)
  coordinates = scalelessIntegralMonomialWeight[
      Exponent[#, Join[loopSymbols, externalSymbols]], Length[loops], a, c] & /@
    loopScalarProblemBasis[loopSymbols, records];
  uWeights = Lookup[coordinates, "Weight"];
  uCount = Length[uVariables]; denominatorCount = Length[denominatorRecords];
  used = Select[uVariables, ! FreeQ[Lookup[denominatorRecords, "UPolynomial"], #] ||
      AnyTrue[laurent["Terms"], Function[term,
        term[[1, First@FirstPosition[uVariables, #]]] =!= 0]] &];
  phaseLoops = Flatten@Position[loops, loop_ /; ! FreeQ[split["Phases"], loop], {1},
    Heads -> False];
  basis = scalelessIntegralAdmissibleScalings[denominatorRecords, scalarRules, coordinates,
    uVariables, used, externalSymbols, phaseLoops, phaseVectors["NonOrthogonal"], a, c];
  If[basis === {}, Return[None]];
  recordWeights = With[{rules = CoefficientRules[Expand[#], uVariables]},
    rules[[1, 1]].uWeights] & /@ Lookup[denominatorRecords, "UPolynomial"];
  dimension = coefficientDomainToOrdinary[input["Integration"]["Dimension"]];
  If[MissingQ[dimension], Return[None]];
  (* Degree of each Laurent term on every admissible basis direction. *)
  degrees = Map[Function[term, With[{
      uPowers = Take[term[[1]], uCount],
      denominatorPowers = Take[term[[1]], {uCount + 1, uCount + denominatorCount}],
      markerPowers = Drop[term[[1]], uCount + denominatorCount]},
    Function[direction, Together[(dimension Total[a] + uPowers.uWeights +
        denominatorPowers.recordWeights -
        Total@MapThread[#1["BasePower"] #2 recordWeights[[#1["RecordIndex"]]] &,
          {markers, markerPowers}]) /.
      Thread[Join[a, Flatten[c]] -> direction]]] /@ basis]], laurent["Terms"]];
  If[! AllTrue[degrees, AnyTrue[#, ! TrueQ[# === 0] &] &], Return[None]];
  <|"TermCount" -> Length[laurent["Terms"]]|>
];

scalelessIntegralEvaluate[_Association] := IntegralReductionValue[IRScalar[0]];
