(* Exact zero evaluation for full-dimensional one-loop source tasks with no
   physical loop scale.  Two proven structures are currently admitted:
   (1) a loop-independent kernel, whose full-dimensional volume integral is
       scaleless and vanishes by loop dilation plus dimensional meromorphic
       continuation; and
   (2) one massless quadratic propagator times an arbitrary rational function
       of a single null external scalar product, where Lorentz null rescaling
       and loop dilation give (D-2) I = 0.
   These are source-task statements, not fabricated IBP-family projections. *)

ClearAll[
  oneLoopNullScaleFailure,
  oneLoopNullScaleMasslessQuadraticRecordQ,
  oneLoopNullScaleData,
  EvaluateOneLoopNullScaleIntegral
];

oneLoopNullScaleFailure[tag_, data_Association : <||>] := Failure[tag, data];

oneLoopNullScaleMasslessQuadraticRecordQ[
  record_Association,
  firstU_,
  loop_
] := Module[{sources, prescription},
  sources = Lookup[
    record,
    "SourceBases",
    {Lookup[record, "SourceBase", Missing["NotSpecified"]]}
  ];
  prescription = Lookup[record, "Prescription", Missing["NotSpecified"]];
  SameQ[Lookup[record, "UPolynomial", Missing["NotSpecified"]], firstU] &&
    MemberQ[{-1, 1}, prescription] &&
    sources =!= {} &&
    AllTrue[
      sources,
      MatchQ[
        #,
        IRPropagatorDenominator[
          momentum_,
          IRScalar[0],
          1,
          IRPolePrescription[-1 | 1]
        ] /; ! FreeQ[momentum, loop]
      ] &
    ]
];

oneLoopNullScaleData[task : IntegralTaskIR[taskID_, data_Association]] := Module[
  {
    context, integration, loop, externalFactor, loopIntegrand, loopSymbol,
    externalData, externalRecords, uVariables, denominatorRecords, zVariables,
    scalar, usedZ, quadraticIndex, quadraticRecord, remainder, usedU,
    externalIndex, nullRecord, nullNorm, dimension, proofUVars, proofZVars,
    proofRules, scalarProof, nullRecordProof, proofIdentity
  },
  context = loopScalarFullVirtualContext[task];
  If[FailureQ[context],
    If[
      SameQ[context[[1]], "IBPProjectionLoopDependentFactorRequired"],
      integration = data["Integration"];
      loop = First[integration["Variables"]]["Variable"];
      If[! FreeQ[data["Expression"], loop], Return[context]];
      dimension = coefficientDomainToOrdinary[integration["Dimension"]];
      If[MissingQ[dimension],
        Return[oneLoopNullScaleFailure[
          "NullScaleDimensionUnsupported",
          <|"Dimension" -> integration["Dimension"]|>
        ]]
      ];
      Return[<|
        "SourceTask" -> task,
        "EvaluationKind" -> "OneLoopScalelessVolumeZero",
        "Expression" -> IRScalar[0],
        "BareRegulatorStatus" -> "Retained",
        "ContributionIdentity" -> data["ContributionIdentity"],
        "CalculationTarget" -> data["CalculationTarget"],
        "ExternalFactor" -> data["Expression"],
        "LoopIntegrand" -> IRScalar[1],
        "ScalarKernel" -> 1,
        "Dimension" -> dimension,
        "ConvergenceDomain" ->
          "Generic complex Dimension where the full-dimensional dilation total derivative is valid before meromorphic continuation.",
        "AnalyticContinuation" ->
          "Identically zero as a meromorphic function of Dimension after dimensional-regularization continuation.",
        "Derivation" -> <|
          "LoopDilationIBP" -> <|
            "Statement" ->
              "For a loop-independent kernel, the full-dimensional total derivative of l^mu has integral D times the scaleless volume integral. With dimensional-regularization analytic continuation there is no boundary scale, so D I(D)=0 on generic Dimension.",
            "Coefficient" -> dimension,
            "BoundaryTerms" ->
              "Absent by dimensional-regularization analytic continuation on the full loop domain."
          |>,
          "MeromorphicContinuation" ->
            "The identity D I(D)=0 holds on the generic dimensional domain and therefore the scaleless volume integral vanishes identically by meromorphic continuation."
        |>,
        "SourceMeasureMatching" ->
          "The current IntegralTaskIR measure is already included in the expression; no measure or normalization is reapplied.",
        "Provenance" -> <|
          "SourceTaskID" -> taskID,
          "Construction" -> "FullDimensionalScalelessVolumeZero"
        |>
      |>]
    ];
    Return[context]
  ];
  loop = context["Loop"];
  externalFactor = context["ExternalFactor"];
  loopIntegrand = context["LoopIntegrand"];
  externalData = loopScalarExternalData[task, loop, loopIntegrand, {loop}];
  If[FailureQ[externalData], Return[externalData]];
  externalRecords = externalData["Records"];
  uVariables = Array[
    Unique["EFTrix`Private`nullScaleU$"] &,
    Length[externalRecords] + 1
  ];
  denominatorRecords = loopScalarDenominatorRecords[
    loopIntegrand, loop, loopSymbol, externalRecords, uVariables, task
  ];
  If[FailureQ[denominatorRecords], Return[denominatorRecords]];
  zVariables = Array[
    Unique["EFTrix`Private`nullScaleZ$"] &,
    Length[denominatorRecords]
  ];
  scalar = loopScalarToCoordinates[
    loopIntegrand, loop, externalRecords, uVariables,
    denominatorRecords, zVariables
  ];
  If[FailureQ[scalar], Return[scalar]];
  scalar = Quiet@Check[Cancel[Together[scalar]], $Failed];
  If[scalar === $Failed || TrueQ[scalar === 0],
    Return[oneLoopNullScaleFailure[
      "NonzeroNullScaleScalarKernelRequired"
    ]]
  ];
  usedZ = Select[Range[Length[zVariables]], ! FreeQ[scalar, zVariables[[#]]] &];
  If[Length[usedZ] =!= 1,
    Return[oneLoopNullScaleFailure[
      "SingleMasslessQuadraticFactorRequired",
      <|"UsedFamilyCoordinates" -> usedZ|>
    ]]
  ];
  quadraticIndex = First[usedZ];
  quadraticRecord = denominatorRecords[[quadraticIndex]];
  If[
    ! oneLoopNullScaleMasslessQuadraticRecordQ[
      quadraticRecord, First[uVariables], loop
    ],
    Return[oneLoopNullScaleFailure[
      "UnitMasslessQuadraticPropagatorRequired",
      <|"DenominatorRecord" -> quadraticRecord|>
    ]]
  ];
  remainder = Quiet@Check[
    Cancel[Together[scalar zVariables[[quadraticIndex]]]],
    $Failed
  ];
  If[
    remainder === $Failed ||
      ! FreeQ[remainder, Alternatives @@ zVariables] ||
      ! FreeQ[remainder, First[uVariables]],
    Return[oneLoopNullScaleFailure[
      "QuadraticFactorMustSeparateExactly",
      <|"ScalarKernel" -> scalar, "Remainder" -> remainder|>
    ]]
  ];
  usedU = Select[
    Range[2, Length[uVariables]],
    ! FreeQ[remainder, uVariables[[#]]] &
  ];
  If[Length[usedU] =!= 1,
    Return[oneLoopNullScaleFailure[
      "SingleNullScalarProductDependenceRequired",
      <|"UsedScalarProductCoordinates" -> usedU,
        "Remainder" -> remainder|>
    ]]
  ];
  externalIndex = First[usedU] - 1;
  nullRecord = externalRecords[[externalIndex]];
  nullNorm = loopScalarBasisScalarProduct[
    nullRecord["Primitive"], nullRecord["Primitive"]
  ];
  If[FailureQ[nullNorm], Return[nullNorm]];
  If[! TrueQ[Together[nullNorm] === 0],
    Return[oneLoopNullScaleFailure[
      "NullExternalDirectionRequired",
      <|"ExternalRecord" -> nullRecord, "Norm" -> nullNorm|>
    ]]
  ];
  dimension = coefficientDomainToOrdinary[data["Integration"]["Dimension"]];
  If[MissingQ[dimension],
    Return[oneLoopNullScaleFailure[
      "NullScaleDimensionUnsupported",
      <|"Dimension" -> data["Integration"]["Dimension"]|>
    ]]
  ];
  proofUVars = Array[
    Symbol["EFTrix`Private`NullScaleProofU" <> ToString[#]] &,
    Length[uVariables]
  ];
  proofZVars = Array[
    Symbol["EFTrix`Private`NullScaleProofZ" <> ToString[#]] &,
    Length[zVariables]
  ];
  proofRules = Join[
    Thread[uVariables -> proofUVars],
    Thread[zVariables -> proofZVars]
  ];
  scalarProof = scalar /. proofRules;
  nullRecordProof = KeyTake[nullRecord, {"Primitive", "Scale"}];
  proofIdentity = <|
    "LorentzNullRescaling" -> <|
      "Statement" ->
        "A Lorentz boost rescales a single null external direction while preserving the full-dimensional loop measure and all scalar parameters. Since no other loop-dependent external scalar product remains, the integrated derivative with respect to that null scale vanishes.",
      "NullNorm" -> nullNorm,
      "NullScalarProductCoordinate" -> proofUVars[[First[usedU]]]
    |>,
    "LoopDilationIBP" -> <|
      "Statement" ->
        "For a kernel (l^2 +/- i0)^(-1) h(e.l), the full-dimensional dilation total derivative equals (D-2) times the integral plus the null-scale derivative. The latter vanishes by Lorentz null rescaling.",
      "Coefficient" -> dimension - 2,
      "QuadraticPower" -> 1,
      "BoundaryTerms" -> "Absent by dimensional-regularization analytic continuation on the full loop domain."
    |>,
    "MeromorphicContinuation" ->
      "The identity (D-2) I(D)=0 holds on the generic dimensional convergence domain and therefore I(D)=0 identically by meromorphic continuation."
  |>;
  <|
    "SourceTask" -> task,
    "EvaluationKind" -> "OneLoopNullScaleZero",
    "Expression" -> IRScalar[0],
    "BareRegulatorStatus" -> "Retained",
    "ContributionIdentity" -> data["ContributionIdentity"],
    "CalculationTarget" -> data["CalculationTarget"],
    "ExternalFactor" -> externalFactor,
    "LoopIntegrand" -> loopIntegrand,
    "ScalarKernel" -> scalarProof,
    "QuadraticCoordinate" -> proofZVars[[quadraticIndex]],
    "NullScalarProductCoordinate" -> proofUVars[[First[usedU]]],
    "NullExternalRecord" -> nullRecordProof,
    "Dimension" -> dimension,
    "ConvergenceDomain" ->
      "Generic complex Dimension where the full-dimensional total derivatives are valid before meromorphic continuation.",
    "AnalyticContinuation" ->
      "Identically zero as a meromorphic function of Dimension after dimensional-regularization continuation.",
    "Derivation" -> proofIdentity,
    "SourceMeasureMatching" ->
      "The current IntegralTaskIR measure is already included in the expression; no measure or normalization is reapplied.",
    "Provenance" -> <|
      "SourceTaskID" -> taskID,
      "Construction" -> "LorentzNullRescalingAndLoopDilationZero"
    |>
  |>
];

oneLoopNullScaleData[task_] := oneLoopNullScaleFailure[
  "InvalidOneLoopNullScaleIntegralInput",
  <|"Task" -> HoldForm[task]|>
];

EvaluateOneLoopNullScaleIntegral[task_IntegralTaskIR] := Module[{data},
  data = oneLoopNullScaleData[task];
  If[
    FailureQ[data],
    data,
    BareIntegralEvaluationIR[
      {task[[1]], "OneLoopNullScaleZero"},
      Join[<|"Sources"->{bareEvaluationSourceBinding[task]},
        "AnalyticContext"->bareAnalyticContext[{task},{},{},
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

EvaluateOneLoopNullScaleIntegral[task_] := oneLoopNullScaleFailure[
  "InvalidOneLoopNullScaleIntegralInput",
  <|"Task" -> HoldForm[task]|>
];

integralPipelineContract[EvaluateOneLoopNullScaleIntegral] = {{IntegralTaskIR},BareIntegralEvaluationIR,0};
