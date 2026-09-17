(* Exact positive Mobius charts and finite open support-interval extraction. Domain and assumptions are explicit; no endpoint limit or integration is performed. *)

ClearAll[
  coordinateChartFailure,
  positiveScalarMobiusChartData,
  scalarSupportArgument,
  scalarOpenSupportInterval
];

coordinateChartFailure[tag_, data_Association : <||>] := Failure[tag, data];

positiveScalarMobiusChartData[chart_Association, sourceVariables_List, targets_List] := Module[
  {variable, parameter, scale, scaleData, scalar, assumptions, positive,
   forward, inverse, derivative},
  variable = chart["Variable"];
  parameter = chart["Parameter"];
  scale = chart["Scale"];
  scaleData = scale[[2]];
  If[scaleData["MassDimension"] =!= 1 ||
      ! MatchQ[scaleData["Expression"], IRScalar[_]] ||
      ! FreeQ[scale, _Real] ||
      ! AllTrue[Join[sourceVariables, targets], FreeQ[scale, #] &],
    Return[coordinateChartFailure["InvalidCoordinateScale", <|"Scale" -> scale|>]]];
  scalar = scaleData["Expression"][[1]];
  assumptions = And @@ Join[scaleData["Assumptions"], {Element[scalar, scaleData["Domain"]]}];
  assumptions = Block[{$Assumptions = True}, FullSimplify[assumptions]];
  If[assumptions === False,
    Return[coordinateChartFailure["InconsistentCoordinateScaleAssumptions"]]];
  positive = Block[{$Assumptions = True}, FullSimplify[scalar > 0, Assumptions -> assumptions]];
  If[! TrueQ[positive],
    Return[coordinateChartFailure["CoordinateScalePositivityUnproven", <|"Scale" -> scale|>]]];
  forward = scalar parameter/(1 - parameter);
  inverse = variable/(scalar + variable);
  derivative = D[forward, parameter];
  If[Together[(forward /. parameter -> inverse) - variable] =!= 0 ||
      Together[(inverse /. variable -> forward) - parameter] =!= 0 ||
      Together[derivative - scalar/(1 - parameter)^2] =!= 0,
    Return[coordinateChartFailure["CoordinateChartIdentityFailed"]]];
  <|"Variable" -> variable, "Parameter" -> parameter,
    "ForwardScalar" -> forward, "InverseScalar" -> inverse,
    "JacobianScalar" -> derivative,
    "DomainConditions" -> {scalar > 0, 0 < parameter < 1},
    "Endpoints" -> <|"Zero" -> 0, "PositiveInfinity" -> 1|>|>
];

scalarSupportArgument[IRTheta[argument_]] :=
  coefficientDomainToOrdinary[canonicalizeIR[argument]];
scalarSupportArgument[factor_] := Missing["UnsupportedSupportFactor", factor];

scalarOpenSupportInterval[
  variable_Symbol,
  domain_,
  supportFactors_List,
  assumptions_List
] := Module[
  {arguments, condition, externalAssumptions, reduced, lower, upper, width, positive},
  arguments = scalarSupportArgument /@ supportFactors;
  If[AnyTrue[arguments, MissingQ],
    Return[coordinateChartFailure[
      "ScalarThetaSupportRequired",
      <|"SupportFactors" -> supportFactors|>
    ]]
  ];
  condition = And @@ Join[
    {domain},
    (# > 0 & /@ arguments)
  ];
  (* Do not assume facts that already contain the integration variable.  In
     particular, upstream Fourier-scale reality evidence legitimately records
     the support interior; reusing it here would make support reduction
     circular. *)
  externalAssumptions = Select[assumptions, FreeQ[#, variable] &];
  reduced = Quiet@Check[
    FullSimplify[
      Reduce[condition, variable, Reals],
      Assumptions -> And @@ externalAssumptions
    ],
    $Failed
  ];
  If[reduced === $Failed,
    Return[coordinateChartFailure[
      "ScalarSupportReductionFailed",
      <|"Condition" -> condition|>
    ]]
  ];
  If[
    ! MatchQ[
      reduced,
      Inequality[lower_, Less, v_, Less, upper_] /; SameQ[v, variable]
    ],
    Return[coordinateChartFailure[
      "SingleFiniteOpenSupportIntervalRequired",
      <|"ReducedSupport" -> reduced|>
    ]]
  ];
  lower = reduced[[1]];
  upper = reduced[[5]];
  If[! FreeQ[{lower, upper}, variable],
    Return[coordinateChartFailure[
      "ScalarSupportBoundsMustBeVariableFree",
      <|"Bounds" -> {lower, upper}|>
    ]]
  ];
  width = Together[upper - lower];
  positive = TrueQ@Quiet@Check[
    FullSimplify[width > 0, Assumptions -> And @@ externalAssumptions],
    False
  ];
  If[! positive,
    Return[coordinateChartFailure[
      "PositiveScalarSupportWidthUnproven",
      <|"Bounds" -> {lower, upper}, "Assumptions" -> externalAssumptions|>
    ]]
  ];
  <|
    "Lower" -> lower,
    "Upper" -> upper,
    "Width" -> width,
    "Condition" -> condition,
    "ReducedSupport" -> reduced,
    "SupportArguments" -> arguments,
    "ExternalAssumptions" -> externalAssumptions
  |>
];
