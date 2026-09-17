(* Exact one-loop Euler components for master/boundary calculations.
   Select by reconstructed Feynman-parameter polynomial, never by family name.
   Current scope: one loop, one or two positive-index quadratic denominators,
   common +i0, no physical cuts or numerator, and F=C x^u (1-x)^v with C>0.
   The Gaussian/Schwinger scale integral and Euler beta integral fix the full
   normalization and homogeneous boundary coefficient. No numerical path. *)

ClearAll[oneLoopEulerFailure, oneLoopEulerData, oneLoopEulerEndpointFactor,
  oneLoopEulerProjectedQuadraticData, oneLoopEulerQuadraticData,
  EvaluateOneLoopEulerIntegral];

oneLoopEulerFailure[tag_, data_Association : <||>] := Failure[tag, data];

oneLoopEulerEndpointFactor[polynomial_, x_Symbol] := Module[
  {poly = Expand[polynomial], u = 0, v = 0, residual, scale},
  If[poly === 0 || ! PolynomialQ[poly, x],
    Return[oneLoopEulerFailure["NonzeroEulerPolynomialRequired"]]];
  While[Exponent[poly, x] > 0 && Together[poly /. x -> 0] === 0,
    poly = Cancel[poly/x]; u++];
  While[Exponent[poly, x] > 0 && Together[poly /. x -> 1] === 0,
    poly = Cancel[poly/(1-x)]; v++];
  If[! FreeQ[poly, x],
    Return[oneLoopEulerFailure["EulerEndpointMonomialNotAvailable"]]];
  scale = Together[poly];
  residual = Together[polynomial - scale x^u (1-x)^v];
  If[residual =!= 0,
    oneLoopEulerFailure["EulerPolynomialFactorizationFailed"],
    <|"ScaleSquared" -> scale, "EndpointPowers" -> {u, v}|>]
];

(* A projected general-polynomial family has already substituted the declared
   external scalar products. Reconstruct a((l+q)^2-m^2) from the l^2 and l.e_i
   coefficients plus those exact scalar-product rules. *)
oneLoopEulerProjectedQuadraticData[
  denominator_, loop_Symbol, externalMomenta_List, scalarRules_List,
  parameters_List
] := Module[
  {expanded, factor, linear, shiftCoefficients, shift, residualLinear,
   shiftSquared, constant, massSquared, reconstructed, residual},
  expanded = Expand[denominator];
  If[Exponent[expanded, loop] =!= 2,
    Return[oneLoopEulerFailure[
      "ProjectedQuadraticLoopDegreeRequired",
      <|"Denominator" -> denominator|>
    ]]
  ];
  factor = Coefficient[expanded, loop, 2];
  If[! (IntegerQ[factor] || MatchQ[factor, _Rational]) ||
      ! TrueQ[factor > 0],
    Return[oneLoopEulerFailure[
      "PositiveProjectedQuadraticNormalizationRequired",
      <|"Denominator" -> denominator, "Factor" -> factor|>
    ]]
  ];
  linear = Expand[Coefficient[expanded, loop, 1]];
  shiftCoefficients = Together[Coefficient[linear, #]/(2 factor)] & /@
    externalMomenta;
  If[! AllTrue[
      shiftCoefficients,
      ibpQualificationRationalScalarQ[#, parameters] &
    ],
    Return[oneLoopEulerFailure[
      "ProjectedQuadraticShiftUnsupported",
      <|"Denominator" -> denominator,
        "ShiftCoefficients" -> shiftCoefficients|>
    ]]
  ];
  shift = Expand[shiftCoefficients . externalMomenta];
  residualLinear = Together[linear - 2 factor shift];
  If[residualLinear =!= 0,
    Return[oneLoopEulerFailure[
      "ProjectedQuadraticLinearReconstructionFailed",
      <|"Denominator" -> denominator, "Residual" -> residualLinear|>
    ]]
  ];
  shiftSquared = Expand[shift^2] /. scalarRules // Expand;
  constant = Expand[expanded /. loop -> 0];
  massSquared = Together[shiftSquared - constant/factor];
  If[! ibpQualificationRationalScalarQ[massSquared, parameters],
    Return[oneLoopEulerFailure[
      "ProjectedQuadraticMassUnsupported",
      <|"Denominator" -> denominator, "MassSquared" -> massSquared|>
    ]]
  ];
  reconstructed = Expand[
    factor (loop^2 + 2 loop shift + shiftSquared - massSquared)
  ];
  residual = Together[expanded - reconstructed];
  If[residual =!= 0,
    Return[oneLoopEulerFailure[
      "ProjectedQuadraticReconstructionFailed",
      <|"Denominator" -> denominator, "Residual" -> residual|>
    ]]
  ];
  <|
    "Momentum" -> Expand[loop + shift],
    "MassSquared" -> massSquared,
    "Factor" -> factor,
    "Representation" -> "ProjectedScalarProductCoordinates"
  |>
];

oneLoopEulerQuadraticData[
  denominator_, loop_Symbol, externalMomenta_List, scalarRules_List,
  parameters_List
] := Module[{direct},
  direct = ibpQuadraticPropagatorData[
    denominator,
    Join[{loop}, externalMomenta],
    parameters
  ];
  If[
    ! FailureQ[direct],
    Join[direct, <|"Representation" -> "ExplicitQuadraticMomentumForm"|>],
    oneLoopEulerProjectedQuadraticData[
      denominator, loop, externalMomenta, scalarRules, parameters
    ]
  ]
];

oneLoopEulerData[problem_IBPReductionProblemIR, integral_IBPIntegralIR,
  requirements_Association] := Module[
  {validated, data, powers, active, reasons, assumptions, normalization,
   momenta, loop, dimension, quadratic, coefficients, shifts, masses,
   factors, totalPower, scalePower, x, invariant, polynomial, factorization,
   scale, endpoints, betaArguments, boundary, expression, convergence,
   positive, prefactor, parameterData, kinematicSymbols, assumptionSymbols},
  validated = ValidateIBPReductionProblemIR[problem];
  If[FailureQ[validated], Return[validated]];
  validated = ValidateIBPIntegralIR[integral];
  If[FailureQ[validated], Return[validated]];
  data = problem[[2]];
  If[Sort[Keys[requirements]] =!= Sort[{"Normalization", "KinematicAssumptions"}],
    Return[oneLoopEulerFailure["ExplicitEulerNormalizationAndAssumptionsRequired"]]];
  normalization = requirements["Normalization"];
  assumptions = requirements["KinematicAssumptions"];
  If[! MemberQ[{"MinkowskiDMeasure", "MinkowskiIPiNormalized"}, normalization] ||
      ! ListQ[assumptions] || ! FreeQ[assumptions, _Real] ||
      ! ibpReductionExplicitQ[assumptions],
    Return[oneLoopEulerFailure["InvalidEulerRequirements"]]];
  reasons = ibpQualificationStructureReasons[problem];
  If[reasons =!= {},
    Return[oneLoopEulerFailure["UnqualifiedEulerFamily", <|"Reasons" -> reasons|>]]];
  If[Length[data["LoopMomenta"]] =!= 1 || data["MomentumConservation"] =!= {},
    Return[oneLoopEulerFailure["OneLoopIndependentExternalMomentaRequired"]]];
  powers = integral[[2]];
  If[integral[[1]] =!= data["Family"] || Length[powers] =!= Length[data["Propagators"]] ||
      ! AllTrue[powers, # >= 0 &],
    Return[oneLoopEulerFailure["EulerFamilyMismatchOrNumeratorUnsupported"]]];
  active = Select[Range[Length[powers]], powers[[#]] > 0 &];
  If[! MemberQ[{1, 2}, Length[active]],
    Return[oneLoopEulerFailure["EulerOneOrTwoActiveDenominatorsRequired"]]];
  If[! AllTrue[data["Prescription"][[active]], # === 1 &] ||
      ! AllTrue[data["Cut"], # === 0 &],
    Return[oneLoopEulerFailure["EulerUncutFeynmanPrescriptionRequired"]]];
  momenta = Join[data["LoopMomenta"], data["ExternalMomenta"]];
  loop = First[data["LoopMomenta"]];
  dimension = data["Dimension"];
  kinematicSymbols = Complement[data["Parameters"], ibpQualificationUserSymbols[dimension]];
  assumptionSymbols = ibpQualificationUserSymbols[assumptions];
  If[! ContainsAll[kinematicSymbols, assumptionSymbols],
    Return[oneLoopEulerFailure["EulerAssumptionsMustBeKinematic"]]];
  assumptions = Block[{$Assumptions = True}, FullSimplify[And @@ assumptions]];
  If[assumptions === False,
    Return[oneLoopEulerFailure["InconsistentEulerKinematicAssumptions"]]];
  quadratic = oneLoopEulerQuadraticData[
      #,
      loop,
      data["ExternalMomenta"],
      data["ScalarProducts"],
      data["Parameters"]
    ] & /@ data["Propagators"][[active]];
  If[AnyTrue[quadratic, FailureQ],
    Return[oneLoopEulerFailure["EulerQuadraticReconstructionRequired",
      <|"Causes" -> Select[quadratic, FailureQ]|>]]];
  coefficients = Coefficient[#["Momentum"], loop] & /@ quadratic;
  If[MemberQ[coefficients, 0],
    Return[oneLoopEulerFailure["EulerLoopDependentDenominatorsRequired"]]];
  shifts = MapThread[Expand[#1["Momentum"]/#2 - loop] &, {quadratic, coefficients}];
  masses = MapThread[Together[#1["MassSquared"]/#2^2] &, {quadratic, coefficients}];
  factors = MapThread[#1["Factor"] #2^2 &, {quadratic, coefficients}];
  totalPower = Total[powers];
  scalePower = dimension/2 - totalPower;
  prefactor = Switch[normalization,
    "MinkowskiDMeasure", I Pi^(dimension/2),
    "MinkowskiIPiNormalized", 1];
  prefactor *= (-1)^totalPower Times @@ MapThread[Power, {factors, -powers[[active]]}];
  If[Length[active] === 1,
    scale = First[masses];
    endpoints = {};
    betaArguments = {};
    parameterData = <|"ConstantPolynomial" -> scale|>;
    boundary = prefactor Gamma[-scalePower]/Gamma[totalPower];
    convergence = 0 < Re[dimension] < 2 totalPower,
    invariant = Together[Expand[(shifts[[1]] - shifts[[2]])^2] /. data["ScalarProducts"]];
    If[! AllTrue[momenta, FreeQ[invariant, #] &],
      Return[oneLoopEulerFailure["EulerExternalInvariantUnresolved"]]];
    polynomial = Expand[x masses[[1]] + (1-x) masses[[2]] - x (1-x) invariant];
    factorization = oneLoopEulerEndpointFactor[polynomial, x];
    If[FailureQ[factorization], Return[factorization]];
    scale = factorization["ScaleSquared"];
    endpoints = factorization["EndpointPowers"];
    betaArguments = powers[[active]] + scalePower endpoints;
    parameterData = <|"PolynomialCoefficients" -> CoefficientList[polynomial, x],
      "EndpointPowers" -> endpoints, "EulerArguments" -> betaArguments|>;
    boundary = prefactor Gamma[-scalePower] Times @@ (Gamma /@ betaArguments)/
      ((Times @@ (Gamma /@ powers[[active]])) Gamma[Total[betaArguments]]);
    convergence = Re[dimension] > 0 && Re[-scalePower] > 0 &&
      And @@ (Re[#] > 0 & /@ betaArguments)
  ];
  positive = Block[{$Assumptions = True},
    FullSimplify[scale > 0 && And @@ (Element[#, Reals] && # >= 0 & /@ masses),
      Assumptions -> assumptions]];
  If[! TrueQ[positive],
    Return[oneLoopEulerFailure["PositiveEulerPolynomialDomainUnproven",
      <|"ScaleSquared" -> scale, "MassSquares" -> masses|>]]];
  expression = boundary scale^scalePower;
  If[! ibpReductionExplicitQ[{expression, boundary}] || ! FreeQ[expression, _Real],
    Return[oneLoopEulerFailure["EulerPoleOrNonExactValueRequiresSymbolicLimit"]]];
  <|"Problem" -> problem, "Integral" -> integral, "Requirements" -> requirements,
    "Expression" -> expression, "Normalization" -> normalization,
    "KinematicConditions" -> assumptions, "ScaleSquared" -> scale,
    "ScalePower" -> scalePower, "BoundaryCoefficient" -> boundary,
    "ConvergenceDomain" -> convergence,
    "AnalyticContinuation" -> "Meromorphic in Dimension from the convergence domain; positive real ScaleSquared, principal power. Poles require explicit symbolic limits.",
    "BoundaryDefinition" -> "Coefficient of ScaleSquared^ScalePower after exact Gaussian/Schwinger and Euler integration; not a numerical initial value or a physical kinematic substitution.",
    "Derivation" -> <|"QuadraticData" -> quadratic,
      "LoopShifts" -> shifts, "DenominatorFactors" -> factors,
      "SchwingerGammaArgument" -> -scalePower,
      "FeynmanParameterData" -> parameterData|>,
    "SourceMeasureMatching" -> "NotPerformed; explicit normalization applies only to the declared family integral.",
    "Provenance" -> <|"ProblemID" -> problem[[1]],
      "Construction" -> "ExactEulerEndpointPolynomialEvaluation"|>|>
];

EvaluateOneLoopEulerIntegral[problem_IBPReductionProblemIR, integral_IBPIntegralIR,
  requirements_Association] := Module[{data},
  data = oneLoopEulerData[problem, integral, requirements];
  If[FailureQ[data], data,
    AnalyticIntegralEvaluationIR[{problem[[1]], integral}, data]]
];
EvaluateOneLoopEulerIntegral[_, _, _] :=
  oneLoopEulerFailure["InvalidOneLoopEulerIntegralInput"];
