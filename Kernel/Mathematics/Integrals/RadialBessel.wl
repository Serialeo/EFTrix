(* Hankel/Bessel evaluation of exact radial rational normal forms with separate
   prescription and contact-term proofs. Not a general radial integrator. *)

ClearAll[
  radialBesselFailure,
  radialBesselProduct,
  radialBesselSum,
  radialBesselNegative,
  radialBesselOrdinary,
  radialBesselZeroQ,
  radialBesselExactZeroFactorQ,
  radialBesselZeroMonomialQ,
  radialBesselPositiveQ,
  radialBesselRealNonzeroQ,
  radialBesselStandardIntegral,
  radialBesselHomogeneousPowerIntegral,
  radialBesselPrescribedPoleFactorQ,
  radialBesselHomogeneousPoleData,
  radialBesselPoleResolutionData,
  radialBesselRationalPieceAdmission,
  radialBesselEvaluatePiece,
  radialBesselCommonConvergenceStrip,
  radialBesselTermAdmission,
  radialBesselEvaluateTerm
];

radialBesselFailure[tag_, data_Association : <||>] := Failure[tag, data];

radialBesselProduct[factors_List] := canonicalizeIR[IRProduct[factors]];
radialBesselSum[terms_List] := canonicalizeIR[IRSum[terms]];
radialBesselNegative[expression_] := radialBesselProduct[{IRScalar[-1], expression}];

radialBesselOrdinary[expression_] := Module[{prepared},
  (* The Fourier producer expresses its scale as |c| times an explicit
     transverse radius. Keep that radius as the same scalar appearing in the
     assumptions; do not invent a sign or a replacement coordinate. *)
  prepared=canonicalizeIR[expression]/.radius_IRTransverseRadius:>IRScalar[radius];
  prepared=prepared/.IRAbs[value_]:>With[{ordinary=coefficientDomainToOrdinary[value]},
    If[MissingQ[ordinary],ordinary,IRScalar[Abs[ordinary]]]];
  Quiet@Check[coefficientDomainToOrdinary[prepared],Missing["Unsupported"]]
];

radialBesselZeroQ[expression_] := Module[{ordinary},
  ordinary = radialBesselOrdinary[expression];
  ! MissingQ[ordinary] && TrueQ[Together[ordinary] === 0]
];

radialBesselExactZeroFactorQ[factor_] := Module[{exponent},
  Which[
    Head[factor] === IRProduct,
      AnyTrue[
        flattenIRProductFactors[factor[[1]]],
        radialBesselExactZeroFactorQ
      ],
    MatchQ[factor, IRPower[_, _]],
      exponent = radialBesselOrdinary[factor[[2]]];
      IntegerQ[exponent] && exponent > 0 &&
        radialBesselExactZeroFactorQ[factor[[1]]],
    True,
      radialBesselZeroQ[factor]
  ]
];

radialBesselZeroMonomialQ[monomial_] := If[
  Head[monomial] === IRProduct,
  AnyTrue[
    flattenIRProductFactors[monomial[[1]]],
    radialBesselExactZeroFactorQ
  ],
  radialBesselExactZeroFactorQ[monomial]
];

radialBesselPositiveQ[expression_, assumptions_List] := Module[{ordinary},
  ordinary = radialBesselOrdinary[expression];
  If[MissingQ[ordinary], Return[False, Module]];
  TrueQ@Quiet@Check[
    FullSimplify[ordinary > 0, Assumptions -> And @@ assumptions],
    False
  ]
];

radialBesselRealNonzeroQ[expression_, assumptions_List] := Module[{ordinary},
  ordinary = radialBesselOrdinary[expression];
  If[MissingQ[ordinary], Return[False, Module]];
  TrueQ@Quiet@Check[
    FullSimplify[
      Element[ordinary, Reals] && ordinary != 0,
      Assumptions -> And @@ assumptions
    ],
    False
  ]
];

radialBesselStandardIntegral[order_, scale_, mass_, lambda_Integer?Positive] :=
  radialBesselProduct[{
    IRScalar[2^(1 - lambda)/Gamma[lambda]],
    IRPower[scale, IRScalar[lambda - 1]],
    IRPower[
      mass,
      radialBesselSum[{order, IRScalar[1 - lambda]}]
    ],
    IRBesselK[
      radialBesselSum[{order, IRScalar[1 - lambda]}],
      radialBesselProduct[{mass, scale}]
    ]
  }];

radialBesselHomogeneousPowerIntegral[
  order_, scale_, lambda_Integer?Positive
] := radialBesselProduct[{
  IRScalar[1/Gamma[lambda]],
  IRPower[
    IRScalar[2],
    radialBesselSum[{order, IRScalar[1 - 2 lambda]}]
  ],
  IRGamma[radialBesselSum[{order, IRScalar[1 - lambda]}]],
  IRPower[
    scale,
    radialBesselSum[{radialBesselNegative[order], IRScalar[-2 + 2 lambda]}]
  ]
}];

radialBesselPrescribedPoleFactorQ[factor_] := MatchQ[
  factor,
  IRPower[
    IRTensor[
      "EikonalScalarDenominator",
      {},
      {_, IRPolePrescription[-1 | 1]},
      _Association
    ],
    -1 | IRScalar[-1]
  ] |
  IRScalarPropagatorDenominator[_, 1, IRPolePrescription[-1 | 1]]
];

radialBesselHomogeneousPoleData[
  factor_, radial_, assumptions_List
] := Module[
  {scalar, pole, kind, tData, variable, tExpression, coefficientOrdinary,
   coefficient, constant, reconstruction},
  Which[
    MatchQ[
      factor,
      IRPower[
        IRTensor[
          "EikonalScalarDenominator",
          {},
          {_, IRPolePrescription[-1 | 1]},
          _Association
        ],
        -1 | IRScalar[-1]
      ]
    ],
      scalar = factor[[1, 3, 1]];
      pole = factor[[1, 3, 2]];
      kind = "EikonalScalarDenominator",
    MatchQ[
      factor,
      IRScalarPropagatorDenominator[_, 1, IRPolePrescription[-1 | 1]]
    ],
      scalar = factor[[1]];
      pole = factor[[3]];
      kind = "ScalarPropagatorDenominator",
    True,
      Return[radialBesselFailure[
        "UnsupportedPrescribedRadialPoleFactor",
        <|"Factor" -> HoldForm[factor]|>
      ], Module]
  ];
  tData = radialRationalTKernelData[scalar, radial, 0];
  If[FailureQ[tData],
    Return[radialBesselFailure[
      "HomogeneousRadialPoleRequired",
      <|"Factor" -> HoldForm[factor], "Cause" -> tData|>
    ], Module]
  ];
  variable = tData["Variable"];
  tExpression = Cancel[Together[tData["TExpression"]]];
  If[
    ! PolynomialQ[tExpression, variable] ||
      Exponent[tExpression, variable] =!= 1,
    Return[radialBesselFailure[
      "HomogeneousRadialPoleRequired",
      <|"Factor" -> HoldForm[factor],
        "TExpression" -> tExpression|>
    ], Module]
  ];
  coefficientOrdinary = Together[Coefficient[tExpression, variable]];
  constant = Together[tExpression /. variable -> 0];
  If[TrueQ[coefficientOrdinary === 0] || ! TrueQ[constant === 0],
    Return[radialBesselFailure[
      "HomogeneousRadialPoleRequired",
      <|"Factor" -> HoldForm[factor],
        "TExpression" -> tExpression|>
    ], Module]
  ];
  coefficient = canonicalizeIR[IRScalar[coefficientOrdinary]];
  reconstruction = tData["SourceReconstructionResidual"];
  If[! TrueQ[reconstruction === 0],
    Return[radialBesselFailure[
      "HomogeneousRadialPoleReconstructionFailed",
      <|"Factor" -> HoldForm[factor], "Residual" -> reconstruction|>
    ], Module]
  ];
  If[! radialBesselRealNonzeroQ[coefficient, assumptions],
    Return[radialBesselFailure[
      "RealNonzeroHomogeneousRadialPoleCoefficientUnproven",
      <|"Coefficient" -> coefficient, "Assumptions" -> assumptions|>
    ], Module]
  ];
  <|
    "Factor" -> factor,
    "Kind" -> kind,
    "Scalar" -> scalar,
    "Coefficient" -> coefficient,
    "Pole" -> pole
  |>
];

radialBesselPoleResolutionData[
  tData_Association,
  poleData_List,
  orderOrdinary_
] := Module[
  {variable, source, valuation, coefficientDifference, poleValues,
   multiplier = IRScalar[1], effective, resolution = None,
   contactLowerBound = None},
  variable = tData["Variable"];
  source = tData["TExpression"];
  valuation = tData["TValuation"];
  Switch[Length[poleData],
    0,
      effective = source,
    1,
      multiplier = IRPower[poleData[[1, "Coefficient"]], IRScalar[-1]];
      Which[
        valuation >= 1,
          effective = Cancel[Together[source/variable]];
          resolution = <|
            "Kind" -> "RadialSquareZeroCancelsSingleHomogeneousPole",
            "Pole" -> poleData[[1, "Pole"]],
            "Coefficient" -> poleData[[1, "Coefficient"]],
            "SourceTValuation" -> valuation,
            "Proof" ->
              "For t=r^2, a rational kernel with valuation at least one contains an explicit t zero, so t/(c t +/- i0) -> 1/c distributionally before the Hankel theorem is applied."
          |>,
        valuation === 0,
          effective = Cancel[Together[source/variable]];
          contactLowerBound = 0;
          resolution = <|
            "Kind" -> "EndpointContactTermVanishingForRegularRationalKernel",
            "Pole" -> poleData[[1, "Pole"]],
            "Coefficient" -> poleData[[1, "Coefficient"]],
            "SourceTValuation" -> valuation,
            "InitialCondition" -> Re[orderOrdinary] > 0,
            "Proof" ->
              "The prescription-free rational kernel is finite and nonzero at t=0. With t=r^2 the complete Bessel test weight is O(t^Re[nu]) there, so the delta(t) difference of the +/-i0 boundary values vanishes for Re[nu]>0 before meromorphic continuation."
          |>,
        True,
          Return[radialBesselFailure[
            "PrescribedRadialPoleRequiresRegularOrVanishingRationalKernel",
            <|"TValuation" -> valuation, "PoleData" -> poleData|>
          ], Module]
      ],
    2,
      coefficientDifference = radialBesselSum[{
        poleData[[1, "Coefficient"]],
        radialBesselNegative[poleData[[2, "Coefficient"]]]
      }];
      poleValues = (#["Pole"][[1]] &) /@ poleData;
      If[
        ! TrueQ[AlgebraEquivalentQ[coefficientDifference, IRScalar[0]]] ||
          ! MemberQ[{{1, -1}, {-1, 1}}, poleValues],
        Return[radialBesselFailure[
          "MatchedOppositeHomogeneousPolePairRequired",
          <|"PoleData" -> poleData|>
        ], Module]
      ];
      multiplier = radialBesselProduct[{
        IRPower[poleData[[1, "Coefficient"]], IRScalar[-1]],
        IRPower[poleData[[2, "Coefficient"]], IRScalar[-1]]
      }];
      Which[
        valuation >= 2,
          effective = Cancel[Together[source/variable^2]];
          resolution = <|
            "Kind" -> "RadialFourthOrderZeroCancelsOppositePolePair",
            "Poles" -> (#["Pole"] & /@ poleData),
            "Coefficient" -> poleData[[1, "Coefficient"]],
            "SourceTValuation" -> valuation,
            "Proof" ->
              "For t=r^2, a rational kernel with valuation at least two contains t^2, so t^2/((c t+i0)(c t-i0)) -> 1/c^2 distributionally before the ordinary rational normal form is evaluated."
          |>,
        valuation === 1,
          effective = Cancel[Together[source/variable^2]];
          contactLowerBound = 0;
          resolution = <|
            "Kind" -> "RadialQuadraticZeroResolvesOppositePolePairToHomogeneousKernel",
            "Poles" -> (#["Pole"] & /@ poleData),
            "Coefficient" -> poleData[[1, "Coefficient"]],
            "SourceTValuation" -> valuation,
            "InitialCondition" -> Re[orderOrdinary] > 0,
            "Proof" ->
              "For t=r^2, t/((c t+i0)(c t-i0)) tends to 1/(c^2 t) on the complete Bessel test weight for Re[nu]>0; the resulting ordinary homogeneous rational kernel is evaluated before meromorphic continuation."
          |>,
        True,
          Return[radialBesselFailure[
            "OppositeHomogeneousPolePairRequiresRadialQuadraticZero",
            <|"TValuation" -> valuation, "PoleData" -> poleData|>
          ], Module]
      ],
    _,
      Return[radialBesselFailure[
        "TooManyHomogeneousRadialPoleFactors",
        <|"PoleData" -> poleData|>
      ], Module]
  ];
  <|
    "EffectiveTExpression" -> effective,
    "PoleMultiplier" -> multiplier,
    "PoleResolution" -> resolution,
    "ContactLowerBound" -> contactLowerBound
  |>
];

radialBesselRationalPieceAdmission[
  piece_Association,
  orderOrdinary_,
  assumptions_List
] := Module[
  {kind, power, massSquared, massSquaredIR, bounds, convergenceStrip,
   contactResolution = None, kinematicConditions = {}, kernelClass},
  kind = piece["Kind"];
  power = piece["Power"];
  Switch[kind,
    "Polynomial",
      bounds = None;
      convergenceStrip = None;
      contactResolution = <|
        "Kind" -> "PositiveFourierScalePolynomialContactTermVanishing",
        "Power" -> power,
        "Proof" ->
          "The radial Fourier/Hankel transform of a polynomial in t=r^2 is supported at zero Fourier scale. On the explicit positive-scale branch this piece therefore vanishes; no ordinary divergent radial integral is assigned a value."
      |>;
      kernelClass = "PolynomialRadialContact",
    "Homogeneous",
      bounds = {power - 1, 2 power - 1/2};
      convergenceStrip = {
        Re[orderOrdinary] > First[bounds],
        Re[orderOrdinary] < Last[bounds]
      };
      kernelClass = "HomogeneousRationalHankel",
    "Affine",
      massSquared = piece["MassSquared"];
      massSquaredIR = canonicalizeIR[IRScalar[massSquared]];
      If[! radialBesselPositiveQ[massSquaredIR, assumptions],
        Return[radialBesselFailure[
          "PositiveRadialAffineMassSquaredUnproven",
          <|"MassSquared" -> massSquared,
            "NormalFormPiece" -> piece,
            "Assumptions" -> assumptions|>
        ], Module]
      ];
      kinematicConditions = {
        <|
          "Condition" -> "PositiveRadialAffineMassSquared",
          "Expression" -> massSquaredIR,
          "ProofAssumptions" -> assumptions
        |>
      };
      bounds = {-1, 2 power - 1/2};
      convergenceStrip = {
        Re[orderOrdinary] > First[bounds],
        Re[orderOrdinary] < Last[bounds]
      };
      kernelClass = "AffineRationalBesselK",
    _,
      Return[radialBesselFailure[
        "UnsupportedRadialRationalNormalFormPiece",
        <|"Piece" -> piece|>
      ], Module]
  ];
  <|
    "KernelClass" -> kernelClass,
    "NormalFormPiece" -> piece,
    "ConvergenceBounds" -> bounds,
    "ConvergenceStrip" -> convergenceStrip,
    "KinematicConditions" -> kinematicConditions,
    "ContactTermResolution" -> contactResolution
  |>
];

(* All branch and convergence checks have already succeeded. This operation
   applies the admitted Hankel identities without repeating their preparation. *)
radialBesselEvaluatePiece[prepared_Association,order_,scale_] := Module[
  {piece=prepared["NormalFormPiece"],core},
  core=Switch[piece["Kind"],
    "Polynomial",IRScalar[0],
    "Homogeneous",radialBesselHomogeneousPowerIntegral[order,scale,piece["Power"]],
    "Affine",radialBesselStandardIntegral[order,scale,
      IRPower[IRScalar[piece["MassSquared"]],IRScalar[1/2]],piece["Power"]],
    _,Return[radialBesselFailure["UnsupportedRadialRationalNormalFormPiece",<|"Piece"->piece|>]]];
  Append[prepared,"Expression"->radialBesselProduct[{IRScalar[piece["Coefficient"]],core}]]
];

radialBesselCommonConvergenceStrip[
  pieceData_List,
  contactLowerBound_,
  orderOrdinary_
] := Module[{bounds, lower, upper},
  bounds = DeleteCases[Lookup[pieceData, "ConvergenceBounds"], None];
  If[bounds === {}, Return[None, Module]];
  lower = Max[Join[bounds[[All, 1]], If[contactLowerBound === None, {}, {contactLowerBound}]]];
  upper = Min[bounds[[All, 2]]];
  If[! TrueQ[lower < upper],
    Return[radialBesselFailure[
      "CommonRadialConvergenceStripRequired",
      <|"LowerBound" -> lower, "UpperBound" -> upper,
        "PieceBounds" -> bounds|>
    ], Module]
  ];
  {Re[orderOrdinary] > lower, Re[orderOrdinary] < upper}
];

radialBesselTermAdmission[
  monomial_, radial_, assumptions_List
] := Module[
  {factors, radialFactors, bessels, bessel, order, orderOrdinary, argument,
   scale, angularPowers, angularPower, angularExponent, radialPowers,
   radialExponents, remainingRadial, totalRadialExponent,
   expectedRadialExponent, extraRadialExponent, radialPowerOffset,
   prescribedCandidates, poleFactors, ordinaryRadialFactors, ordinaryKernel,
   tData, poleData, poleResolutionData, normalForm, pieceData, failure,
   convergenceStrip, externalCoefficient, contactResolutions,
   rationalSummary},
  factors = If[
    Head[monomial] === IRProduct,
    flattenIRProductFactors[monomial[[1]]],
    {monomial}
  ];
  radialFactors = Select[factors, ! FreeQ[#, radial] &];
  bessels = Select[radialFactors, MatchQ[#, _IRBesselJ] &];
  If[Length[bessels] =!= 1,
    Return[radialBesselFailure[
      "SingleRadialBesselJRequired",
      <|"Monomial" -> HoldForm[monomial], "Bessels" -> bessels|>
    ], Module]
  ];
  bessel = First[bessels];
  order = bessel[[1]];
  orderOrdinary = radialBesselOrdinary[order];
  argument = bessel[[2]];
  scale = phaseSpaceLinearCoefficient[argument, radial];
  If[
    scale === $Failed || ! FreeQ[scale, radial] ||
      ! radialBesselZeroQ[argument /. radial -> IRScalar[0]],
    Return[radialBesselFailure[
      "LinearRadialBesselArgumentRequired",
      <|"Bessel" -> HoldForm[bessel]|>
    ], Module]
  ];
  If[!radialBesselPositiveQ[scale,assumptions],
    Return[radialBesselFailure["PositiveRadialFourierScaleUnproven",<|"Scale"->scale|>]]];
  angularPowers = Select[
    radialFactors,
    MatchQ[#, IRPower[base_, _] /; SameQ[base, argument]] &
  ];
  If[Length[angularPowers] =!= 1,
    Return[radialBesselFailure[
      "FourierAngularPowerRequired",
      <|"Argument" -> HoldForm[argument], "Powers" -> angularPowers|>
    ], Module]
  ];
  angularPower = First[angularPowers];
  angularExponent = radialBesselOrdinary[angularPower[[2]]];
  If[
    MissingQ[angularExponent] || MissingQ[orderOrdinary] ||
      Together[angularExponent + orderOrdinary] =!= 0,
    Return[radialBesselFailure[
      "FourierAngularPowerOrderMismatch",
      <|"BesselOrder" -> order, "AngularExponent" -> angularPower[[2]]|>
    ], Module]
  ];
  radialPowers = Select[
    radialFactors,
    SameQ[#, radial] ||
      MatchQ[#, IRPower[base_, _] /; SameQ[base, radial]] &
  ];
  radialExponents = Map[
    If[SameQ[#, radial], 1, radialBesselOrdinary[#[[2]]]] &,
    radialPowers
  ];
  If[AnyTrue[radialExponents, MissingQ],
    Return[radialBesselFailure[
      "RadialPowerExponentUnsupported",
      <|"Powers" -> radialPowers|>
    ], Module]
  ];
  totalRadialExponent = Total[radialExponents];
  expectedRadialExponent = radialBesselOrdinary[
    radialBesselSum[{
      radialBesselProduct[{IRScalar[2], order}],
      IRScalar[1]
    }]
  ];
  If[MissingQ[expectedRadialExponent],
    Return[radialBesselFailure["RadialPowerExponentUnsupported"], Module]
  ];
  extraRadialExponent = Together[totalRadialExponent - expectedRadialExponent];
  If[
    ! IntegerQ[extraRadialExponent] || ! EvenQ[extraRadialExponent],
    Return[radialBesselFailure[
      "EvenRadialPowerOffsetRequired",
      <|"ExtraPower" -> extraRadialExponent|>
    ], Module]
  ];
  radialPowerOffset = extraRadialExponent/2;
  remainingRadial = DeleteCases[
    radialFactors,
    factor_ /; MemberQ[Join[{bessel, angularPower}, radialPowers], factor]
  ];
  prescribedCandidates = Select[
    remainingRadial,
    ! FreeQ[#, IRPolePrescription[-1 | 1]] &
  ];
  poleFactors = Select[prescribedCandidates, radialBesselPrescribedPoleFactorQ];
  If[Length[poleFactors] =!= Length[prescribedCandidates],
    Return[radialBesselFailure[
      "UnsupportedPrescribedRadialPoleFactor",
      <|"Factors" -> Complement[prescribedCandidates, poleFactors]|>
    ], Module]
  ];
  ordinaryRadialFactors = DeleteCases[
    remainingRadial,
    factor_ /; MemberQ[poleFactors, factor]
  ];
  ordinaryKernel = radialBesselProduct[ordinaryRadialFactors];
  tData = radialRationalTKernelData[
    ordinaryKernel, radial, radialPowerOffset
  ];
  If[FailureQ[tData], Return[tData, Module]];
  poleData = radialBesselHomogeneousPoleData[#, radial, assumptions] & /@
    poleFactors;
  failure = SelectFirst[poleData, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  poleResolutionData = radialBesselPoleResolutionData[
    tData, poleData, orderOrdinary
  ];
  If[FailureQ[poleResolutionData], Return[poleResolutionData, Module]];
  normalForm = radialRationalNormalForm[
    poleResolutionData["EffectiveTExpression"],
    tData["Variable"]
  ];
  If[FailureQ[normalForm], Return[normalForm, Module]];
  pieceData = radialBesselRationalPieceAdmission[
      #, orderOrdinary, assumptions
    ] & /@ normalForm["Pieces"];
  failure = SelectFirst[pieceData, FailureQ, Missing["NotFound"]];
  If[FailureQ[failure], Return[failure, Module]];
  convergenceStrip = radialBesselCommonConvergenceStrip[
    pieceData,
    poleResolutionData["ContactLowerBound"],
    orderOrdinary
  ];
  If[FailureQ[convergenceStrip], Return[convergenceStrip, Module]];
  externalCoefficient = canonicalizeIRProduct[
    Select[factors, FreeQ[#, radial] &]
  ];
  contactResolutions = DeleteCases[
    Lookup[pieceData, "ContactTermResolution"],
    None
  ];
  rationalSummary = <|
    "SourceTValuation" -> tData["TValuation"],
    "RadialPowerOffset" -> tData["RadialPowerOffset"],
    "SourceReconstructionResidual" -> tData["SourceReconstructionResidual"],
    "Pieces" -> normalForm["Pieces"],
    "BranchConditions" -> normalForm["BranchConditions"],
    "ReconstructionResidual" -> normalForm["ReconstructionResidual"]
  |>;
  <|
    "SourceMonomial" -> monomial,
    "ExternalCoefficient" -> externalCoefficient,
    "PoleMultiplier" -> poleResolutionData["PoleMultiplier"],
    "KernelClass" -> "RadialRationalNormalForm",
    "BesselOrder" -> order,
    "FourierScale" -> scale,
    "RadialPowerOffset" -> radialPowerOffset,
    "RationalNormalForm" -> rationalSummary,
    "PieceAdmissions" -> pieceData,
    "PoleResolution" -> poleResolutionData["PoleResolution"],
    "ContactTermResolutions" -> contactResolutions,
    "ConvergenceStrip" -> convergenceStrip,
    "FourierScaleBranch" -> <|
      "Condition" -> "PositiveFourierScale",
      "Expression" -> scale,
      "ZeroScaleStatus" -> "NotEvaluatedByRadialBesselTransform"
    |>
  |>
];

radialBesselEvaluateTerm[prepared_Association] := Module[
  {order=prepared["BesselOrder"],scale=prepared["FourierScale"],pieces,failure,expression},
  pieces=radialBesselEvaluatePiece[#,order,scale]&/@prepared["PieceAdmissions"];
  failure=SelectFirst[pieces,FailureQ,None];If[FailureQ[failure],Return[failure]];
  expression=radialBesselProduct[{prepared["ExternalCoefficient"],prepared["PoleMultiplier"],
    IRPower[scale,radialBesselNegative[order]],radialBesselSum[Lookup[pieces,"Expression"]]}];
  Join[KeyDrop[prepared,{"ExternalCoefficient","PoleMultiplier","PieceAdmissions"}],
    <|"Expression"->expression,"PieceIntegrals"->pieces|>]
];
