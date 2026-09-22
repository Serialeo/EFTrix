(* Exact scaling certificates, not tables of integral answers. For a declared
   null plane, a common dilation plus Lorentz boost has weights (2a) on l_i.l_j
   and (a+b,a-b) on the two longitudinal projections. Its measure weight is
   L D a. Solve polynomial homogeneity constraints for (a,b); never infer a
   zero from a graph label, dimensional appearance, or a failed IBP projection.
   Scaleless DR criterion: R.N. Lee, arXiv:1310.1145, section 3. *)
ClearAll[nullPlaneScalingFailure, nullPlaneScalingCertificate,
  nullPlaneScalingSourceContext, nullPlaneScalingData,
  EvaluateNullPlaneScalingIntegral];
nullPlaneScalingFailure[tag_, data_Association : <||>] := Failure[tag, data];

(* Scaling acts on the original source integral, with every remaining
   phase-space coordinate fixed. This is not an IBP-family admission change
   or an exchange of two unevaluated integrations. Require an exact product
   and a virtual kernel independent of all spectator coordinates; unresolved
   subintegrals remain outside this scope. *)
nullPlaneScalingSourceContext[task_IntegralTaskIR] := Module[
  {validation, data, integration, records, virtualRecords, spectators,
   loops, spectatorVariables, invalidRecord, undeclared, semantics,
   independent, factors, context, dimension, spectatorDimension},
  validation = ValidateIntegralTaskIR[task];
  If[FailureQ[validation], Return[validation, Module]];
  data = task[[2]]; integration = data["Integration"];
  records = integration["Variables"];
  virtualRecords = Select[records, #["Role"] === "Integration" &];
  spectators = Select[records, #["Role"] =!= "Integration" &];
  If[virtualRecords === {},
    Return[nullPlaneScalingFailure["FullDimensionalVirtualLoopsRequired",
      <|"IntegrationVariables" -> records|>], Module]];
  If[! AllTrue[spectators, MemberQ[{"Plus", "Transverse"}, #["Role"]] &],
    Return[nullPlaneScalingFailure["ScalingPhaseSpaceSpectatorCoordinatesRequired",
      <|"SpectatorVariableRecords" -> spectators|>], Module]];
  If[spectators === {},
    context = loopScalarFullVirtualFamilyContext[task];
    If[FailureQ[context], Return[context, Module]];
    loops = context["Loops"]; factors = KeyTake[context, {"ExternalFactor", "LoopIntegrand"}],
    invalidRecord = SelectFirst[virtualRecords,
      #["Domain"] =!= "Full" || ! SameQ[#["Dimension"], integration["Dimension"]] &,
      None];
    If[invalidRecord =!= None,
      Return[nullPlaneScalingFailure["FullVirtualLoopDomainAndDimensionRequired",
        <|"VariableRecord" -> invalidRecord,
          "IntegrationDimension" -> integration["Dimension"]|>], Module]];
    loops = Lookup[virtualRecords, "Variable"];
    If[! AllTrue[loops, MatchQ[#, IRMomentum[_IRDummyMomentum, _IRAlgebraSpace]] &],
      Return[nullPlaneScalingFailure["VirtualLoopMomentaRequired",
        <|"LoopMomenta" -> loops|>], Module]];
    dimension = coefficientDomainToOrdinary[integration["Dimension"]];
    invalidRecord = SelectFirst[spectators, Function[record,
      spectatorDimension = coefficientDomainToOrdinary[record["Dimension"]];
      If[record["Role"] === "Plus",
        ! MatchQ[record["Variable"], _IRPhaseSpacePlus] ||
          record["Domain"] =!= "Positive" || record["Dimension"] =!= IRScalar[1],
        ! MatchQ[record["Variable"], IRMomentum[_, _IRAlgebraSpace]] ||
          record["Domain"] =!= "Full" || MissingQ[dimension] ||
          MissingQ[spectatorDimension] ||
          ! TrueQ[Cancel[Together[spectatorDimension - dimension + 2]] === 0]
      ]], None];
    If[invalidRecord =!= None,
      Return[nullPlaneScalingFailure["ScalingPhaseSpaceSpectatorDomainRequired",
        <|"VariableRecord" -> invalidRecord|>], Module]];
    If[integration["DeclaredSubintegrals"] =!= {} ||
        ! FreeQ[data["Expression"], _IRDeclaredIntegral],
      Return[nullPlaneScalingFailure["UnresolvedVirtualSubintegralsNotSupported",
        <|"DeclaredSubintegrals" -> integration["DeclaredSubintegrals"]|>], Module]];
    undeclared = DeleteDuplicates@Cases[data["Expression"],
      momentum : IRMomentum[_IRDummyMomentum, _IRAlgebraSpace] /;
        ! MemberQ[Lookup[records, "Variable"], momentum] :> momentum, Infinity];
    If[undeclared =!= {},
      Return[nullPlaneScalingFailure["UndeclaredVirtualSpectatorMomentaNotSupported",
        <|"UndeclaredVirtualMomenta" -> undeclared|>], Module]];
    factors = loopScalarFactorLoopPart[data["Expression"], loops];
    If[FailureQ[factors], Return[factors, Module]];
    If[! loopScalarExactFactorizationQ[data["Expression"],
        factors["ExternalFactor"], factors["LoopIntegrand"]],
      Return[nullPlaneScalingFailure["VirtualLoopExactFactorizationFailed"], Module]]
  ];
  spectatorVariables = Lookup[spectators, "Variable", {}];
  If[loopScalarContainsLoopQ[factors["LoopIntegrand"], spectatorVariables],
    Return[nullPlaneScalingFailure["ScalingVirtualKernelDependsOnPhaseSpace",
      <|"SpectatorVariables" -> spectatorVariables|>], Module]];
  semantics = <|"Measure" -> integration["Measure"],
    "Support" -> integration["SupportFactors"],
    "CutParticles" -> data["Cut"]["Particles"],
    "CutMeasureData" -> data["Cut"]["MeasureData"],
    "Regulators" -> data["Regulators"]["Factors"],
    "Measurement" -> data["Transforms"]["MeasurementFactors"],
    "SourceMomentumRouting" -> data["Transforms"]["SourceMomentumRouting"]|>;
  If[spectators =!= {}, semantics = Join[semantics,
    <|"SpectatorVariableRecords" -> spectators,
      "OnShellParameterization" -> Lookup[integration, "OnShellParameterization", {}],
      "ConstraintReduction" -> data["Cut"]["ConstraintReduction"],
      "Parameters" -> data["Parameters"],
      "RegulatorPrescription" -> KeyDrop[data["Regulators"], {"Factors"}],
      "RegionExpansion" -> data["RegionExpansion"]|>]];
  independent = (! loopScalarContainsLoopQ[#, loops] &) /@ semantics;
  If[! AllTrue[Values[independent], TrueQ],
    Return[nullPlaneScalingFailure["ExternalSemanticsDependOnVirtualLoop",
      <|"LoopMomenta" -> loops,
        "DependentSemantics" -> Keys[Select[independent, ! TrueQ[#] &]]|>], Module]];
  Join[factors, <|"Loops" -> loops,
    "SourceDomainWitness" -> <|"SourceVariableRecords" -> records,
      "VirtualVariableRecords" -> virtualRecords,
      "SpectatorVariableRecords" -> spectators,
      "SpectatorWeights" -> ConstantArray[0, Length[spectators]],
      "ExactSourceFactorization" -> True,
      "LoopKernelIndependentOfSpectators" -> True,
      "SourceSemanticsIndependentOfLoops" -> independent,
      "DeclaredSubintegrals" -> {},
      "Action" -> "Transform only the full-dimensional virtual loop variables in the complete source integral. All spectator variables, their domains and source semantics are fixed; no integration order is exchanged and no spectator integral is evaluated."|>|>]
];

nullPlaneScalingCertificate[scalar_, variables_List, formal_List,
    polynomials_List, loopCount_Integer, dimension_] := Module[
  {baseWeights, formExponents, formRows, constraints, allWeights, allVariables,
   rational, numeratorExponents, denominatorExponents, basis, generator,
   weights, denominatorWeights, degree, residuals, kernelResidual, support, euler},
  If[loopCount < 1 || Length[variables] =!= loopCount (loopCount + 1)/2 + 2 loopCount ||
      Length[formal] =!= Length[polynomials] ||
      ! DuplicateFreeQ[Join[variables, formal]] ||
      ! polynomialCoordinateExactQ[{scalar, polynomials}] ||
      ! AllTrue[polynomials, PolynomialQ[#, variables] && # =!= 0 &],
    Return[nullPlaneScalingFailure["InvalidNullPlaneScalingPolynomials"], Module]];
  baseWeights = Join[ConstantArray[{2, 0}, loopCount (loopCount + 1)/2],
    Flatten[ConstantArray[{{1, 1}, {1, -1}}, loopCount], 1]];
  support[p_, vars_] := First /@ CoefficientRules[Expand[p], vars];
  formExponents = support[#, variables] & /@ polynomials;
  formRows = (First[#].baseWeights &) /@ formExponents;
  constraints = Flatten[MapThread[
    Function[{exponents, first}, (#.baseWeights - first &) /@ Rest[exponents]],
    {formExponents, formRows}], 1];
  allVariables = Join[variables, formal]; allWeights = Join[baseWeights, formRows];
  rational = Cancel[Together[scalar]];
  If[rational === 0 || ! PolynomialQ[Numerator[rational], allVariables] ||
      ! PolynomialQ[Denominator[rational], allVariables],
    Return[nullPlaneScalingFailure["NonzeroRationalScalingKernelRequired"], Module]];
  numeratorExponents = support[Numerator[rational], allVariables];
  denominatorExponents = support[Denominator[rational], allVariables];
  constraints = Join[constraints,
    ((# - First[numeratorExponents]).allWeights &) /@ Rest[numeratorExponents],
    ((# - First[denominatorExponents]).allWeights &) /@ Rest[denominatorExponents]];
  constraints = DeleteCases[DeleteDuplicates[constraints], {0, 0}];
  basis = If[constraints === {}, IdentityMatrix[2], NullSpace[constraints]];
  generator = SelectFirst[basis, First[#] =!= 0 &, Missing["NotFound"]];
  If[MissingQ[generator], Return[nullPlaneScalingFailure["NoNontrivialDilationBoostScaling"], Module]];
  generator = generator/First[generator]; weights = allWeights.generator;
  denominatorWeights = formRows.generator;
  degree = (First[numeratorExponents] - First[denominatorExponents]).weights;
  euler[p_, vars_, ws_] := Total[MapThread[#1 #2 D[p, #2] &, {ws, vars}]];
  residuals = MapThread[Cancel[Together[euler[#1, variables, baseWeights.generator] - #2 #1]] &,
    {polynomials, denominatorWeights}];
  kernelResidual = Cancel[Together[euler[rational, allVariables, weights] - degree rational]];
  If[! AllTrue[Append[residuals, kernelResidual], # === 0 &],
    Return[nullPlaneScalingFailure["ScalingEulerReconstructionFailed"], Module]];
  <|"GeneratorCoefficients" -> generator, "ScalarWeights" -> baseWeights.generator,
    "DenominatorWeights" -> denominatorWeights, "KernelDegree" -> degree,
    "MeasureDegree" -> loopCount dimension, "IBPCoefficient" -> loopCount dimension + degree,
    "DenominatorEulerResiduals" -> residuals, "KernelEulerResidual" -> kernelResidual|>
];

nullPlaneScalingData[task : IntegralTaskIR[id_, data_Association]] := Module[
  {context, loops, core, external, records, gram, assumptions, dimension,
   loopSymbols, variables, denominators, formal, scalar, certificate,
   proofRules, proofVariables, proofFormal, poles, ratio, sign, nonzeroPairs},
  context = nullPlaneScalingSourceContext[task];
  If[FailureQ[context], Return[context, Module]];
  loops = context["Loops"]; core = context["LoopIntegrand"];
  external = loopScalarExternalData[task, loops, core, loops];
  If[FailureQ[external], Return[external, Module]];
  records = external["Records"];
  If[Length[records] =!= 2 || ! AllTrue[records,
      MatchQ[#["Primitive"], IRMomentum[_IRLightConeDirection, _IRAlgebraSpace]] &],
    Return[nullPlaneScalingFailure["TwoDeclaredRealNullDirectionsRequired"], Module]];
  gram = Table[loopScalarBasisScalarProduct[records[[i,"Primitive"]], records[[j,"Primitive"]]],
    {i,2},{j,2}];
  assumptions = loopScalarParameterAssumptions[task];
  If[gram[[1,1]] =!= 0 || gram[[2,2]] =!= 0 ||
      ! TrueQ[FullSimplify[gram[[1,2]] == gram[[2,1]] &&
        Element[gram[[1,2]], Reals] && gram[[1,2]] != 0,
        Assumptions -> And @@ assumptions]],
    Return[nullPlaneScalingFailure["NondegenerateRealNullPlaneRequired"], Module]];
  dimension = coefficientDomainToOrdinary[data["Integration"]["Dimension"]];
  If[! MatchQ[dimension, _Symbol] || Context[dimension] === "System`",
    Return[nullPlaneScalingFailure["GenericSymbolicDimensionRequired"], Module]];
  loopSymbols = Table[Unique["scalingLoop$"], {Length[loops]}];
  variables = Table[Unique["scalingU$"], {loopScalarScalarCoordinateCount[loops,records]}];
  denominators = loopScalarDenominatorRecords[core, loops, loopSymbols, records, variables, task];
  If[FailureQ[denominators], Return[denominators, Module]];
  formal = Table[Unique["scalingDen$"], {Length[denominators]}];
  scalar = loopScalarToCoordinates[core, loops, records, variables, denominators, formal];
  If[FailureQ[scalar], Return[scalar, Module]];
  (* Every active loop dependence must have entered the scalar coordinates.
     A residual momentum hidden in a coefficient must not acquire weight zero
     merely because the polynomial Euler operator cannot see inside it. *)
  If[loopScalarContainsLoopQ[{scalar, Lookup[denominators,"UPolynomial"]}, loops],
    Return[nullPlaneScalingFailure["IncompleteNullPlaneScalingCoordinates",
      <|"LoopMomenta" -> loops, "ScalarKernel" -> scalar,
        "DenominatorPolynomials" -> Lookup[denominators,"UPolynomial"]|>], Module]];
  scalar = loopScalarCancelUnprescribedFactors[scalar, variables, denominators, formal];
  If[FailureQ[scalar], Return[scalar, Module]];
  poles = Lookup[denominators,"Prescription"];
  (* Do not use this certificate to assign a value to a pinched product of
     coincident poles. Other admission and boundary semantics remain those of
     the original full-domain, dimensionally regularized source task. *)
  nonzeroPairs = Subsets[Select[Range[Length[denominators]], poles[[#]] =!= 0 &],{2}];
  Do[ratio = Cancel[Together[denominators[[pair[[1]],"UPolynomial"]]/
      denominators[[pair[[2]],"UPolynomial"]]]];
    If[FreeQ[ratio, Alternatives @@ variables],
      sign = FullSimplify[Sign[ratio], Assumptions -> And @@ assumptions];
      If[! MemberQ[{-1,1},sign] || poles[[pair[[1]]]] sign =!= poles[[pair[[2]]]],
        Return[nullPlaneScalingFailure["CoincidentPoleScalingNotQualified"], Module]]],
    {pair,nonzeroPairs}];
  certificate = nullPlaneScalingCertificate[scalar, variables, formal,
    Lookup[denominators,"UPolynomial"], Length[loops], dimension];
  If[FailureQ[certificate], Return[certificate, Module]];
  proofVariables = Table[Inactive[Subscript]["u",i],{i,Length[variables]}];
  proofFormal = Table[Inactive[Subscript]["den",i],{i,Length[formal]}];
  proofRules = Join[Thread[variables->proofVariables],Thread[formal->proofFormal]];
  <|"SourceTask" -> task, "EvaluationKind" -> "NullPlaneScalingZero",
    "Expression" -> IRScalar[0], "BareRegulatorStatus" -> "Retained",
    "ExternalFactor" -> context["ExternalFactor"],
    "LoopIntegrand" -> core, "Dimension" -> dimension,
    "Derivation" -> Join[certificate,<|"SourceDomainWitness" -> context["SourceDomainWitness"],
      "ScalarKernel" -> (scalar /. proofRules),
      "DenominatorPolynomials" -> (Lookup[denominators,"UPolynomial"] /. proofRules),
      "Prescriptions" -> poles, "OriginalDenominatorSources" ->
        (Lookup[#, "SourceBases", {Lookup[#, "SourceBase", Missing["NotSpecified"]]}] & /@ denominators),
      "NullDirections" -> Lookup[records,"Primitive"], "NullGramMatrix" -> gram,
      "CoordinateConvention" -> "Loop-loop pairs i<=j, then (loop, first/second external null direction)",
      "Transformation" -> "For rho>0, all virtual loops undergo dilation rho and the same null-plane boost: first/second projections scale with powers 1+b and 1-b; transverse components with power 1. Spectator coordinates are fixed. The boost has unit determinant and the complete source measure scales as rho^(L D).",
      "PrescriptionAction" -> "Each homogeneous denominator is multiplied by the positive real factor rho^w; its original boundary-value sign is preserved. No finite i0 is discarded in a partial-fraction relation.",
      "BoundaryTerms" -> "Scaleless dimensional-regularization scaling identity on the complete original source, not an ordinary absolutely convergent integral or a product of separately evaluated divergent integrals; UV/IR meromorphic continuation is taken according to the source prescription. No finite virtual-loop boundary scale or loop-dependent measurement/support is admitted, and no spectator boundary is moved or discarded."|>],
    "BranchConditions" -> DeleteDuplicates@Join[external["BranchConditions"],
      Flatten[Lookup[denominators,"BranchConditions"],1]],
    "AnalyticContinuation" -> "The nonzero generic-dimensional coefficient (L D + degree) times I is zero. Hence I is identically zero as a meromorphic dimensional-regularization integral, including continuation to exceptional integer dimensions; no fixed-dimension 0/0 division is made.",
    "SourceMeasureMatching" -> "Complete source measure, support, regulator and normalization already included; none reapplied.",
    "ContributionIdentity" -> data["ContributionIdentity"],
    "CalculationTarget" -> data["CalculationTarget"],
    "Provenance" -> <|"Construction" -> "ReconstructedNullPlaneDilationBoostCertificate"|>|>
];

EvaluateNullPlaneScalingIntegral[task_IntegralTaskIR] := Module[{data},
  data = nullPlaneScalingData[task];
  If[
    FailureQ[data],
    data,
    BareIntegralEvaluationIR[
      {task[[1]],"NullPlaneScaling"},
      Join[<|"Sources"->{bareEvaluationSourceBinding[task]},
        "AnalyticContext"->bareAnalyticContext[{task},{},data["BranchConditions"],
          {data["AnalyticContinuation"]},{}]|>,KeyTake[
        data,
        {
          "EvaluationKind","Expression",
          "BareRegulatorStatus","CalculationTarget"
        }
      ]]
    ]
  ]
];
EvaluateNullPlaneScalingIntegral[_] := nullPlaneScalingFailure["IntegralTaskRequiredForScaling"];

integralPipelineContract[EvaluateNullPlaneScalingIntegral] = {{IntegralTaskIR},BareIntegralEvaluationIR,0};
