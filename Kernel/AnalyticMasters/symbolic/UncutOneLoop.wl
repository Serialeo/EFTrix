(* The one-loop quadratic data a((l+q)^2-m^2) of a family denominator,
   reconstructed from its coefficients and the declared scalar products. *)
ClearAll[oneLoopEulerProjectedQuadraticData,oneLoopEulerQuadraticData];

(* A projected general-polynomial family has already substituted the declared
   external scalar products. Reconstruct a((l+q)^2-m^2) from the l^2 and l.e_i
   coefficients plus those exact scalar-product rules. *)
oneLoopEulerProjectedQuadraticData[
  denominator_, loop_Symbol, externalMomenta_List, scalarRules_List,
  parameters_List
] := Module[
  {expanded, factor, linear, shiftCoefficients, shift, residualLinear,
   shiftSquared, constant, massSquared},
  expanded = Expand[denominator];
  If[Exponent[expanded, loop] =!= 2,
    Return[Failure[
      "ProjectedQuadraticLoopDegreeRequired",
      <|"Denominator" -> denominator|>
    ]]
  ];
  factor = Coefficient[expanded, loop, 2];
  If[! (IntegerQ[factor] || MatchQ[factor, _Rational]) ||
      ! TrueQ[factor > 0],
    Return[Failure[
      "PositiveProjectedQuadraticNormalizationRequired",
      <|"Denominator" -> denominator, "Factor" -> factor|>
    ]]
  ];
  linear = Expand[Coefficient[expanded, loop, 1]];
  shiftCoefficients = Together[Coefficient[linear, #]/(2 factor)] & /@
    externalMomenta;
  If[! AllTrue[
      shiftCoefficients,
      ibpInputRationalScalarQ[#, parameters] &
    ],
    Return[Failure[
      "ProjectedQuadraticShiftUnsupported",
      <|"Denominator" -> denominator,
        "ShiftCoefficients" -> shiftCoefficients|>
    ]]
  ];
  shift = Expand[shiftCoefficients . externalMomenta];
  residualLinear = Together[linear - 2 factor shift];
  If[residualLinear =!= 0,
    Return[Failure[
      "ProjectedQuadraticLinearReconstructionFailed",
      <|"Denominator" -> denominator, "Residual" -> residualLinear|>
    ]]
  ];
  shiftSquared = Expand[shift^2] /. scalarRules // Expand;
  constant = Expand[expanded /. loop -> 0];
  massSquared = Together[shiftSquared - constant/factor];
  If[! ibpInputRationalScalarQ[massSquared, parameters],
    Return[Failure[
      "ProjectedQuadraticMassUnsupported",
      <|"Denominator" -> denominator, "MassSquared" -> massSquared|>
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
    scalarRules,
    parameters
  ];
  If[
    direct =!= None,
    Join[direct, <|"Representation" -> "ExplicitQuadraticMomentumForm"|>],
    oneLoopEulerProjectedQuadraticData[
      denominator, loop, externalMomenta, scalarRules, parameters
    ]
  ]
];

(* The massless uncut bubble is an endpoint-monomial Euler integral.
   Its Schwinger scale and beta integrals give Gamma functions at full D.
   The common quadratic prescription fixes the two timelike boundary values;
   no expansion or sign inferred from the physical process is used. *)
ClearAll[ibpUncutOneLoopChart,ibpUncutOneLoopInput];

ibpUncutOneLoopChart[problem_IBPProblem,integral_FamilyIntegral] := Module[
  {data=problem[[2]],powers,active,loop,quadratic,coefficients,shifts,factors,
   invariant,dimension,total,exponent,sigma,prefactor,boundary,conditions,
   continuationDimension=executionSymbol["bubbleDimension"]},
  If[Length[data["LoopMomenta"]]=!=1 || AnyTrue[data["Cut"],#=!=0&],Return[None]];
  powers=ibpIntegralEffectivePowers[integral,data];
  active=Select[Range[Length[powers]],powers[[#]]=!=0&];
  If[Length[active]=!=2 || !AllTrue[powers[[active]],IntegerQ[#]&&#>0&],Return[None]];
  sigma=DeleteDuplicates[data["Prescription"][[active]]];
  If[Length[sigma]=!=1 || !MemberQ[{-1,1},First[sigma]],Return[None]];
  sigma=First[sigma];loop=First[data["LoopMomenta"]];
  quadratic=oneLoopEulerQuadraticData[#,loop,data["ExternalMomenta"],
    data["ScalarProducts"],data["Parameters"]]&/@data["Propagators"][[active]];
  If[AnyTrue[quadratic,!AssociationQ[#]&] ||
      AnyTrue[quadratic,Together[#["MassSquared"]]=!=0&],Return[None]];
  coefficients=Coefficient[#["Momentum"],loop]&/@quadratic;
  If[MemberQ[coefficients,0],Return[None]];
  shifts=MapThread[Expand[#1["Momentum"]/#2-loop]&,{quadratic,coefficients}];
  factors=MapThread[Together[#1["Factor"] #2^2]&,{quadratic,coefficients}];
  invariant=Together[Expand[(shifts[[1]]-shifts[[2]])^2]/.data["ScalarProducts"]];
  If[invariant===0 || !FreeQ[invariant,Alternatives@@Join[{loop},data["ExternalMomenta"]]],Return[None]];
  dimension=data["Dimension"];total=Total[powers[[active]]];exponent=dimension/2-total;
  (* Specialization is a value of the JOINT meromorphic Gamma quotient.
     A numeric D can be a removable common pole; do not evaluate its
     individual Gamma factors before taking that value. *)
  prefactor=With[{d=continuationDimension},I sigma (-1)^total Pi^(d/2) *
    Times@@MapThread[Power,{factors,-powers[[active]]}] *
    Gamma[total-d/2] Times@@(Gamma/@(powers[[active]]+d/2-total))/
      (Times@@(Gamma/@powers[[active]]) Gamma[d-total])];
  prefactor=If[NumberQ[dimension],Limit[prefactor,continuationDimension->dimension],
    prefactor/.continuationDimension->dimension];
  boundary=Piecewise[{{(-invariant)^exponent,invariant<0},
    {Exp[-I sigma Pi exponent] invariant^exponent,invariant>0}}];
  conditions=Element[Join[{invariant},factors],Reals] && invariant!=0 && And@@(#>0&/@factors);
  <|"Expression"->prefactor boundary,"Conditions"->conditions,
    "ConvergenceDomain"->Re[dimension]>0 && Re[exponent]<0 &&
      And@@(Re[#]>0&/@(powers[[active]]+exponent))|>
];

ibpUncutOneLoopInput[chart_Association,requirements_Association,backend_] :=
  <|"Input"-><|"Operation"->"MellinBarnes","Form"->
      <|"Factor"->chart["Expression"],"Forms"->{},"Conditions"->chart["Conditions"]|>,
    "SectorConditions"->{},"Conditions"->And@@requirements["KinematicConditions"]|>,
    "Prefactor"->1,"Support"->1,"Backend"->backend,
    "KinematicConditions"->requirements["KinematicConditions"],
    "ConvergenceDomain"->chart["ConvergenceDomain"],
    "AnalyticContinuation"->"MeromorphicContinuationOfTheEulerBubbleWithItsCommonQuadraticPrescription"|>;
