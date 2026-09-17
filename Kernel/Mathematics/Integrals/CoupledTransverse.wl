(* Exact coupled-vector rational mathematics. Gram symbols below are temporary
   algebra generators, never new integration variables. Indexed spectators and
   pole-bearing nodes are not converted to ordinary scalar polynomials. *)
ClearAll[coupledTransverseFailure, coupledTransverseRationalData];
coupledTransverseFailure[tag_, data_Association : <||>] := Failure[tag, data];

coupledTransverseRationalData[
  expression_, vectors_List, parentSpace_, metricFactor_
] := Catch[Module[
  {pattern, factors, spectatorFactors, activeFactors, spectator, active,
   phases, phase, core, pairs, products, generators, atoms = {}, symbols = {},
   freeze, encode, decode, fail, ordinary, rational, numerator, denominator,
   reconstructed, residual, references, prescribed, form, forms, phaseProducts,
   phaseGenerators, phaseOrdinary, phaseAffine, phaseData, degree, normalized,
   scalarValue, prescribedFactor, prescribedFactors, prescribedQ},
  fail[tag_, data_ : <||>] := Throw[coupledTransverseFailure[tag, data], coupledTransverseTag];
  If[vectors === {} || ! DuplicateFreeQ[vectors] ||
      ! AllTrue[vectors, MatchQ[#, IRMomentum[_, parentSpace]] &] ||
      ! TrueQ[Lookup[algebraSpaceData[parentSpace], "Symmetric", False]] ||
      ! MemberQ[{IRScalar[-1], IRScalar[1]}, metricFactor],
    fail["InvalidCoupledTransverseGeometry"]];
  pattern = Alternatives @@ vectors;
  factors = If[Head[expression] === IRProduct,
    flattenIRProductFactors[expression[[1]]], {expression}];
  spectatorFactors = Select[factors, FreeQ[#, pattern] &];
  activeFactors = Select[factors, ! FreeQ[#, pattern] &];
  spectator = canonicalizeIRProduct[spectatorFactors];
  active = canonicalizeIRProduct[activeFactors];
  (* Every active factor must be a scalar. Thus an indexed/noncommuting
     spectator block has no shared contraction wire with the active block;
     it is kept intact rather than frozen as a commutative indeterminate. *)
  If[algebraIndices[active] =!= {} || ! FreeQ[active,
      _IRNCProduct | _IRTrace | _IRMatrixElement | _IRBoundExpression],
    fail["NonScalarCoupledTransverseActiveBlock"]];
  phases = Select[activeFactors, Head[#] === IRExp &];
  If[phases === {},
    fail["MultiplicativeCoupledFourierPhaseRequired"]];
  (* Independent source/measurement Fourier factors remain exact when their
     exponents are added. Combine only already-multiplicative top-level
     IRExp factors here; nested exponentials remain outside this scope. *)
  phase = canonicalizeIR[IRExp[canonicalizeIRSum[#[[1]] & /@ phases]]];
  If[Head[phase] =!= IRExp,
    fail["NontrivialCoupledFourierPhaseRequired"]];
  prescribedQ[_IRScalarPropagatorDenominator] := True;
  prescribedQ[IRTensor["EikonalScalarDenominator", {}, {_, _IRPolePrescription}, _Association]] := True;
  prescribedQ[IRPower[base_, exponent_]] :=
    IntegerQ[coefficientDomainToOrdinary[exponent]] && prescribedQ[base];
  prescribedQ[_] := False;
  prescribedFactors = Select[activeFactors, prescribedQ];
  prescribedFactor = canonicalizeIRProduct[prescribedFactors];
  core = canonicalizeIRProduct[Select[DeleteCases[activeFactors, _IRExp], ! prescribedQ[#] &]];
  If[! FreeQ[core, _IRExp], fail["NonMultiplicativeCoupledFourierPhase"]];
  If[! FreeQ[core, _IRScalarPropagatorDenominator |
      IRTensor["EikonalScalarDenominator", ___]],
    fail["MultiplicativeCoupledPrescribedFactorsRequired"]];
  pairs = Flatten[Table[Table[{i, j}, {j, i, Length[vectors]}],
    {i, Length[vectors]}], 1];
  products = IRScalarProduct[parentSpace, vectors[[#[[1]]]], vectors[[#[[2]]]]] & /@ pairs;
  generators = Table[Unique["gram$"], {Length[pairs]}];
  freeze[e_] := Module[{index},
    index = SelectFirst[Range[Length[atoms]], SameQ[atoms[[#]], e] &, 0];
    If[index === 0, AppendTo[atoms, e]; AppendTo[symbols, Unique["scalar$"]];
      index = Length[atoms]];
    symbols[[index]]
  ];
  encode[e_IRScalar] := If[! FreeQ[e, pattern],
    fail["HiddenTransverseDependenceInScalar"], e[[1]]];
  encode[e_IRScalarProduct] := Module[{index},
    index = SelectFirst[Range[Length[products]],
      SameQ[products[[#]], e] || SameQ[products[[#]],
        IRScalarProduct[e[[1]], e[[3]], e[[2]]]] &, 0];
    If[index =!= 0, generators[[index]]/metricFactor[[1]],
      If[FreeQ[e, pattern], freeze[e], fail["UnsupportedCoupledScalarProduct", <|"Product" -> e|>]]]
  ];
  encode[IRSum[terms_List]] := Total[encode /@ terms];
  encode[IRProduct[terms_List]] := Times @@ (encode /@ terms);
  encode[IRPower[base_, exponent_]] := Module[{power},
    power = coefficientDomainToOrdinary[exponent];
    If[! IntegerQ[power], fail["IntegerCoupledRationalPowerRequired",
      <|"Base" -> base, "Exponent" -> exponent|>]];
    encode[base]^power
  ];
  encode[e_IRPhaseSpacePlus] := freeze[e];
  encode[e : (_Integer | _Rational | _Complex | _Symbol)] := e;
  encode[e_] := fail["UnsupportedCoupledRationalNode", <|"Node" -> HoldForm[e]|>];
  decode[e_] /; FreeQ[e, Alternatives @@ Join[generators, symbols]] := IRScalar[e];
  decode[e_Symbol] := Module[{index},
    index = FirstPosition[generators, e, None];
    If[index =!= None,
      canonicalizeIRProduct[{metricFactor, products[[First[index]]]}],
      index = FirstPosition[symbols, e, None];
      If[index === None, IRScalar[e], atoms[[First[index]]]]]
  ];
  decode[e_Plus] := canonicalizeIRSum[decode /@ (List @@ e)];
  decode[e_Times] := canonicalizeIRProduct[decode /@ (List @@ e)];
  decode[Power[base_, exponent_]] := canonicalizeIRPower[decode[base], decode[exponent]];
  decode[e_] := fail["UnsupportedCoupledRationalDecoding", <|"Node" -> HoldForm[e]|>];
  ordinary = encode[core];
  If[! polynomialCoordinateExactQ[ordinary], fail["InexactCoupledRationalInput"]];
  rational = Cancel[Together[ordinary]];
  If[! polynomialCoordinateExactQ[rational], fail["CoupledRationalNormalizationFailed"]];
  numerator = Numerator[rational]; denominator = Denominator[rational];
  If[! PolynomialQ[numerator, generators] || ! PolynomialQ[denominator, generators],
    fail["RationalCoupledGramDependenceRequired"]];
  reconstructed = decode[rational];
  residual = Cancel[Together[ordinary - encode[reconstructed]]];
  If[residual =!= 0, fail["CoupledRationalReconstructionFailed"]];
  (* Original negative bases remain domain obligations even if an exact
     rational cancellation removes a factor from the displayed normal form. *)
  references = DeleteDuplicates@Cases[core,
    IRPower[base_, exponent_] /; ! FreeQ[base, pattern] &&
      IntegerQ[coefficientDomainToOrdinary[exponent]] &&
      coefficientDomainToOrdinary[exponent] < 0 :> base, {0, Infinity}];
  prescribed = DeleteDuplicates@Cases[prescribedFactors,
    _IRScalarPropagatorDenominator |
      IRTensor["EikonalScalarDenominator", {}, {_, _IRPolePrescription}, _Association],
    {0, Infinity}];
  scalarValue[IRScalarPropagatorDenominator[value_, _, _]] := value;
  scalarValue[IRTensor["EikonalScalarDenominator", {}, {value_, _}, _]] := value;
  form[value_, source_, kind_] := Module[{polynomial, affine, row, matrix, constant, check},
    polynomial = Cancel[Together[encode[value]]];
    affine = polynomialAffineData[{polynomial}, generators];
    If[FailureQ[affine], fail["QuadraticCoupledDenominatorRequired",
      <|"Source" -> source, "Cause" -> affine|>]];
    row = Factor /@ First[affine["Rows"]]; constant = Factor[First[affine["Constants"]]];
    matrix = ConstantArray[0, {Length[vectors], Length[vectors]}];
    Do[With[{i = pairs[[p, 1]], j = pairs[[p, 2]]},
      matrix[[i, j]] = row[[p]]/If[i === j, 1, 2];
      matrix[[j, i]] = matrix[[i, j]]], {p, Length[pairs]}];
    check = Cancel[Together[polynomial - constant - Total[MapThread[
      Function[{pair, variable}, If[pair[[1]] === pair[[2]], 1, 2] *
        matrix[[pair[[1]], pair[[2]]]] * variable], {pairs, generators}]]]];
    If[check =!= 0, fail["CoupledQuadraticMatrixReconstructionFailed"]];
    <|"Source" -> source, "Kind" -> kind, "ScalarExpression" -> value,
      "Matrix" -> Map[decode, matrix, {2}], "Constant" -> decode[constant],
      "ReconstructionResidual" -> IRScalar[check]|>
  ];
  forms = Join[
    form[#, #, "ReferenceRationalDenominator"] & /@ references,
    form[scalarValue[#], #, "PrescribedDenominator"] & /@ prescribed
  ];
  phaseProducts = DeleteDuplicates@Cases[phase[[1]],
    sp_IRScalarProduct /; ! FreeQ[sp, pattern] :> sp, {0, Infinity}];
  If[phaseProducts === {} || ! AllTrue[phaseProducts, Function[sp,
      SameQ[sp[[1]], parentSpace] &&
      ((MemberQ[vectors, sp[[2]]] && MatchQ[sp[[3]], _IRExternalVector]) ||
       (MemberQ[vectors, sp[[3]]] && MatchQ[sp[[2]], _IRExternalVector]))]],
    fail["LinearExternalCoupledFourierProductsRequired"]];
  phaseGenerators = freeze /@ phaseProducts;
  phaseOrdinary = encode[phase[[1]] /. Thread[phaseProducts -> (IRScalar /@ phaseGenerators)]];
  phaseAffine = polynomialAffineData[{phaseOrdinary}, phaseGenerators];
  If[FailureQ[phaseAffine], fail["NonlinearCoupledFourierPhase"]];
  phaseData = <|"Expression" -> phase,
    "SourceFactors" -> phases,
    "CombinationIdentity" -> "ProductOfExponentialsToExponentialOfSum",
    (* The exponential identity is pointwise on the common source domain:
       every original exponent must be a defined finite complex scalar there.
       Keep this obligation even when addition cancels a source singularity;
       it is not a proof that the entire integration domain satisfies it. *)
    "SourceDomainObligations" -> (<|"SourceFactor" -> #,
      "Expression" -> #[[1]], "RequiredRelation" -> "FiniteComplexScalar"|> & /@ phases),
    "Products" -> phaseProducts,
    "Coefficients" -> (decode /@ First[phaseAffine["Rows"]]),
    "Constant" -> decode[First[phaseAffine["Constants"]]]|>;
  degree = If[numerator === 0, 0,
    Max[Total /@ (First /@ CoefficientRules[numerator, generators])]];
  normalized = canonicalizeIRProduct[{spectator, phase, prescribedFactor, reconstructed}];
  <|"Expression" -> normalized, "SpectatorFactor" -> spectator,
    "PrescribedFactor" -> prescribedFactor,
    "RationalCore" -> reconstructed, "Numerator" -> decode[numerator],
    "Denominator" -> decode[denominator], "GramPairs" -> pairs,
    "GramProducts" -> products, "GramNumeratorDegree" -> degree,
    "EuclideanNormFactor" -> metricFactor, "QuadraticForms" -> forms,
    "FourierPhase" -> phaseData,
    "ReferenceDomainObligations" ->
      (<|"Expression" -> #, "RequiredRelation" -> "Nonzero"|> & /@ references),
    "RationalReconstructionResidual" -> IRScalar[residual]|>
], coupledTransverseTag];
