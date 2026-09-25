(* Exact zero evaluation for full-dimensional one-loop source tasks with no
   physical loop scale.  Two exact structures are currently admitted:
   (1) a loop-independent kernel, whose full-dimensional volume integral is
       scaleless and vanishes by loop dilation plus dimensional meromorphic
       continuation; and
   (2) one massless quadratic propagator times an arbitrary rational function
       of a single null external scalar product, where Lorentz null rescaling
       and loop dilation give (D-2) I = 0.
   A pure massless tadpole is also admitted by the same full-dimensional
   scaleless meromorphic identity.  These are source-task statements, not
   fabricated IBP-family projections. *)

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

oneLoopNullScaleData[task : IntegralTaskIR[_, data_Association]] := Module[
  {
    context, integration, loop, loopIntegrand, loopSymbol,
    externalData, externalRecords, uVariables, denominatorRecords, zVariables,
    scalar, usedZ, quadraticIndex, quadraticRecord, remainder, usedU,
    externalIndex, nullRecord, nullNorm, dimension, source
  },
  source = ValidateIntegralTaskIR[task];
  If[FailureQ[source], Return[source]];
  source = integralTaskMathematicalInput[task, bareEvaluationSourceBinding[task]];
  context = loopScalarFullVirtualContext[source];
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
        "EvaluationKind" -> "OneLoopScalelessVolumeZero",
        "Expression" -> IRScalar[0],
        "BareRegulatorStatus" -> "Retained",
        "CalculationTarget" -> data["CalculationTarget"],
        "AnalyticContinuation" ->
          "Identically zero as a meromorphic function of Dimension after dimensional-regularization continuation."
      |>]
    ];
    Return[context]
  ];
  loop = context["Loop"];
  loopIntegrand = context["LoopIntegrand"];
  externalData = loopScalarExternalData[source, loop, loopIntegrand];
  If[FailureQ[externalData], Return[externalData]];
  externalRecords = externalData["Records"];
  uVariables = Array[
    Unique["EFTrix`Private`nullScaleU$"] &,
    Length[externalRecords] + 1
  ];
  denominatorRecords = loopScalarDenominatorRecords[
    loopIntegrand, loop, loopSymbol, externalRecords, uVariables, source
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
  If[usedU === {},
    dimension = coefficientDomainToOrdinary[data["Integration"]["Dimension"]];
    If[MissingQ[dimension],
      Return[oneLoopNullScaleFailure["NullScaleDimensionUnsupported",
        <|"Dimension" -> data["Integration"]["Dimension"]|>]]];
    Return[<|
      "EvaluationKind" -> "OneLoopMasslessTadpoleZero",
      "Expression" -> IRScalar[0],
      "BareRegulatorStatus" -> "Retained",
      "CalculationTarget" -> data["CalculationTarget"],
      "AnalyticContinuation" ->
        "Identically zero as a meromorphic function of Dimension after dimensional-regularization continuation."
    |>]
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
  <|
    "EvaluationKind" -> "OneLoopNullScaleZero",
    "Expression" -> IRScalar[0],
    "BareRegulatorStatus" -> "Retained",
    "CalculationTarget" -> data["CalculationTarget"],
    "AnalyticContinuation" ->
      "Identically zero as a meromorphic function of Dimension after dimensional-regularization continuation."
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
