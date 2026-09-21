(* Exact angular Fourier integration; retain the current integral and its domain. *)

ClearAll[
  transverseFourierParameterAssumptions,
  transverseFourierAdmission, transverseFourierData,
  ReduceTransverseFourier,
  ValidateTransverseFourierReductionIR
];

transverseFourierParameterAssumptions[data_Association] := Module[
  {records, variableAssumptions, supportFactors, supportAssumptions},
  records = data["Variables"];
  variableAssumptions = Flatten@Map[
    Function[record,
      Switch[record["Domain"],
        "OpenUnitInterval", {0 < record["Variable"] < 1},
        "Positive", {record["Variable"] > 0},
        _, {}
      ]
    ],
    records
  ];
  supportFactors = data["SupportFactors"];
  (* A theta support is used here only on the interior of its support to prove
     the local Fourier scale is real.  The endpoint itself is not removed; it
     remains an endpoint of the target radial/scalar integral and is carried in
     current support for later distribution/regulator treatment. *)
  supportAssumptions = DeleteMissing@Map[
    Function[factor,
      Replace[
        factor,
        IRTheta[argument_] :> With[{
          ordinary = coefficientDomainToOrdinary[argument]
        }, If[MissingQ[ordinary], Missing["Unsupported"], ordinary > 0]],
        {0}
      ]
    ],
    supportFactors
  ];
  DeleteDuplicates@Join[
    data["ParameterAssumptions"],
    variableAssumptions,
    supportAssumptions
  ]
];

transverseFourierAdmission[
  source : PhaseSpaceParameterizationIR[sourceID_, sourceData_Association]
] := Module[
  {validated, sourceIntegral, records, transverseRecords,
   transverseRecord, transverse, dimension, parentSpace, parameterizations,
   parameterization, momentumRule, directions, rules, stabilized, terms, radial,
   positionSpaces, metricFactors, metricFactor, assumptions, termData,
   targetRecords, radialRecord, radialJacobian, targetExpression, sourceMeasure,
   scalarizedMeasure, targetMeasure, targetIntegral, targetValidation, sourceWitnesses,
   supportFactors, regulatorFactors, witnessFailure,
   context},
  validated = ValidatePhaseSpaceParameterizationIR[source];
  If[FailureQ[validated], Return[validated]];
  sourceIntegral = sourceData["Integral"];
  records = sourceData["Variables"];
  transverseRecords = Select[records, #["Role"] === "Transverse" &];
  If[Length[transverseRecords] =!= 1 ||
      transverseRecords[[1, "Domain"]] =!= "Full",
    Return[transverseFourierFailure[
      "SingleFullTransverseIntegrationRequired",
      <|"Variables" -> records|>
    ]]
  ];
  transverseRecord = First[transverseRecords];
  transverse = transverseRecord["Variable"];
  dimension = transverseRecord["Dimension"];
  If[! MatchQ[transverse, IRMomentum[_IRDummyMomentum, parent_IRAlgebraSpace]],
    Return[transverseFourierFailure[
      "TransverseMomentumVariableRequired",
      <|"Variable" -> HoldForm[transverse]|>
    ]]
  ];
  parentSpace = transverse[[2]];
  parameterizations = sourceData["OnShellParameterization"];
  parameterization = SelectFirst[
    parameterizations,
    Lookup[#, "TransverseVariable", Missing["NotSpecified"]] === transverse &,
    Missing["NotFound"]
  ];
  If[MissingQ[parameterization],
    Return[transverseFourierFailure[
      "TransverseOnShellParameterizationRequired"
    ]]
  ];
  (* A region may retain only the leading hard component of the record
     owning the free coordinate.  Its soft recoil can simultaneously appear
     in another (eliminated) momentum's TransverseSolution.  Recover the common
     declared light-cone frame from all records sharing this coordinate,
     never from an assumption about which cut particle owned the pivot. *)
  momentumRule = Lookup[Select[parameterizations,
    SameQ[Lookup[#, "TransverseVariable", None], transverse] ||
      ! FreeQ[Lookup[#, "TransverseSolution", None], transverse] &],
    "MomentumRule", {}];
  directions = DeleteDuplicates@Cases[
    momentumRule,
    m : IRMomentum[_IRLightConeDirection, parentSpace] :> m,
    Infinity
  ];
  If[Length[directions] =!= 2,
    Return[transverseFourierFailure[
      "TwoLightConeDirectionsRequired",
      <|"MomentumRule" -> HoldForm[momentumRule]|>
    ]]
  ];
  rules = transverseFourierOrthogonalityRules[transverse, directions];
  stabilized = transverseScalarNormalize[
    sourceIntegral[[3]], {transverse}, directions, parentSpace, rules
  ];
  If[FailureQ[stabilized], Return[stabilized]];
  If[
    ! FreeQ[
      stabilized,
      (tensor : IRTensor["EikonalLinearDenominator", ___] /;
        ! FreeQ[tensor, transverse]) |
      (propagator : IRPropagatorDenominator[___] /;
        ! FreeQ[propagator, transverse])
    ],
    Return[transverseFourierFailure[
      "UnnormalizedTransverseDenominatorRemains"
    ]]
  ];
  (* The angular transform is linear.  Expose the exact additive terms of
     a summed scalar source before locating its Fourier characters; otherwise
     a factored sum of different phases is mistaken for one nonlinear phase. *)
  stabilized = canonicalizeIR[algebraExpandProducts[stabilized]];
  If[FailureQ[stabilized], Return[stabilized]];
  terms = If[Head[stabilized] === IRSum, stabilized[[1]], {stabilized}];
  (* The target coordinate identity must not itself contain the eliminated
     vector; otherwise a structural FreeQ check would mistake provenance in the
     coordinate label for residual transverse mathematics. *)
  radial = IRRadialCoordinate[{sourceID, "TransverseRadius"}];
  positionSpaces = DeleteDuplicates@Cases[
    stabilized,
    IRExternalVector[_, space_IRAlgebraSpace, data_Association] /;
      data["GeometricRole"] === "Position" :> space,
    Infinity
  ];
  If[positionSpaces === {},
    Return[transverseFourierFailure["FourierPositionSpaceRequired"]]
  ];
  metricFactors = DeleteDuplicates[
    Lookup[#[[2]], "EuclideanNormFactor", Missing["NotSpecified"]] & /@
      positionSpaces
  ];
  If[Length[metricFactors] =!= 1 ||
      ! MemberQ[{IRScalar[-1], IRScalar[1]}, First[metricFactors]],
    Return[transverseFourierFailure[
      "DeclaredEuclideanTransverseMetricRequired",
      <|"PositionSpaces" -> positionSpaces, "MetricFactors" -> metricFactors|>
    ]]
  ];
  metricFactor = First[metricFactors];
  assumptions = transverseFourierParameterAssumptions[sourceData];
  termData = transverseFourierTermAdmission[
      #, transverse, radial, dimension, parentSpace, metricFactor, assumptions
    ] & /@ terms;
  If[AnyTrue[termData, FailureQ], Return[SelectFirst[termData, FailureQ]]];
  radialRecord = <|
    "Variable" -> radial,
    "Dimension" -> IRScalar[1],
    "Domain" -> "NonNegative",
    "Role" -> "Radial",
    "MassDimension" -> 1,
    "SourceVariable" -> transverse
  |>;
  targetRecords = records /. transverseRecord -> radialRecord;
  radialJacobian = IRPower[
    radial,
    transverseFourierSum[{dimension, IRScalar[-1]}]
  ];
  sourceMeasure = sourceIntegral[[4, "Measure"]];
  scalarizedMeasure = transverseScalarNormalize[
    sourceMeasure, {transverse}, directions, parentSpace, rules
  ];
  If[FailureQ[scalarizedMeasure], Return[scalarizedMeasure]];
  scalarizedMeasure = scalarizedMeasure /. First[termData]["SelfScalarProductRule"];
  If[! FreeQ[scalarizedMeasure, transverse],
    Return[transverseFourierFailure[
      "TransverseMeasureNotRadial",
      <|"Measure" -> HoldForm[scalarizedMeasure]|>
    ]]
  ];
  targetMeasure = transverseFourierProduct[{radialJacobian, scalarizedMeasure}];
  sourceWitnesses = sourceData;
  supportFactors = transverseFourierReduceWitness[
      #, transverse, directions, parentSpace, rules,
      First[termData]["SelfScalarProductRule"]
    ] & /@ sourceWitnesses["SupportFactors"];
  regulatorFactors = transverseFourierReduceWitness[
      #, transverse, directions, parentSpace, rules,
      First[termData]["SelfScalarProductRule"]
    ] & /@ sourceWitnesses["RegulatorFactors"];
  witnessFailure = SelectFirst[
    Join[supportFactors, regulatorFactors],
    FailureQ,
    Missing["NotFound"]
  ];
  If[FailureQ[witnessFailure], Return[witnessFailure]];
  Join[KeyTake[sourceData,{"SourceBinding","CalculationTarget","RegulatorParameters",
      "ParameterAssumptions","BindingAssumptions","AnalyticContext"}],
    <|"TermAdmissions"->termData,"Variables"->targetRecords,
      "TransverseDimension"->dimension,"RadialJacobian"->radialJacobian,
      "Measure"->targetMeasure,"SupportFactors"->supportFactors,
      "RegulatorFactors"->regulatorFactors,"Assumptions"->assumptions|>]
];

transverseFourierData[admission_Association] := Module[
  {termData=transverseFourierTerm/@admission["TermAdmissions"],
   targetRecords=admission["Variables"],radialJacobian=admission["RadialJacobian"],
   targetMeasure=admission["Measure"],dimension=admission["TransverseDimension"],
   supportFactors=admission["SupportFactors"],regulatorFactors=admission["RegulatorFactors"],
   assumptions=admission["Assumptions"],sourceData=admission,
   targetExpression,targetIntegral,targetValidation,context},
  targetExpression = transverseFourierProduct[{
    radialJacobian,
    transverseFourierSum[Lookup[termData, "Expression"]]
  }];
  targetIntegral = IRDeclaredIntegral[
    Lookup[targetRecords, "Variable"],
    Lookup[targetRecords, "Domain"],
    targetExpression,
    <|
      "VariableDimensions" -> Lookup[targetRecords, "Dimension"],
      "Measure" -> targetMeasure,
      "MeasureApplication" -> "IncludedInExpression"
    |>
  ];
  targetValidation = ValidateIRDeclaredIntegral[targetIntegral];
  If[FailureQ[targetValidation], Return[targetValidation]];
  context=bareMergeAnalyticContexts[{sourceData["AnalyticContext"],
    bareAnalyticContext[{},{},{},
      {"The transverse angular Fourier integral uses the real Fourier scale and its absolute value; the angular kernel includes its continuous zero-scale extension."},{}]}];
  If[FailureQ[context],Return[context]];
  Join[KeyTake[sourceData,{"SourceBinding","CalculationTarget","RegulatorParameters",
      "ParameterAssumptions","BindingAssumptions"}],
    <|"Integral"->targetIntegral,"Variables"->targetRecords,
      "TransverseDimension"->dimension,"SupportFactors"->supportFactors,
      "RegulatorFactors"->regulatorFactors,"Assumptions"->assumptions,
      "AnalyticContext"->context|>]

];

ReduceTransverseFourier[source_PhaseSpaceParameterizationIR] := Module[{data},
  data = transverseFourierAdmission[source];
  If[FailureQ[data],Return[data]];
  data = transverseFourierData[data];
  If[
    FailureQ[data],
    data,
    TransverseFourierReductionIR[
      {source[[1]], "FourierBesselTransform"},
      data
    ]
  ]
];

ReduceTransverseFourier[source_] := transverseFourierFailure[
  "InvalidTransverseFourierInput",
  <|"Source" -> HoldForm[source]|>
];

ValidateTransverseFourierReductionIR[object:TransverseFourierReductionIR[_,data_Association]] := Module[{valid},
  If[!integralParameterContextQ[data] ||
      !ContainsAll[Keys[data],{"Integral","Variables","TransverseDimension","SupportFactors","RegulatorFactors","Assumptions"}] ||
      !AllTrue[Lookup[data,{"Variables","SupportFactors","RegulatorFactors","Assumptions"}],ListQ] ||
      !AllTrue[data["Variables"],AssociationQ] || !FreeQ[data,_Failure|_Missing|$Failed|$Aborted],
    Return[transverseFourierFailure["InvalidTransverseFourierReductionIRData"]]];
  valid=ValidateIRDeclaredIntegral[data["Integral"]];If[FailureQ[valid],Return[valid]];
  If[data["Integral"][[1]]=!=Lookup[data["Variables"],"Variable"] ||
      data["Integral"][[2]]=!=Lookup[data["Variables"],"Domain"],
    Return[transverseFourierFailure["FourierCoordinateDomainMismatch"]]];
  object
];
ValidateTransverseFourierReductionIR[_] := transverseFourierFailure["InvalidTransverseFourierReductionIR"];
