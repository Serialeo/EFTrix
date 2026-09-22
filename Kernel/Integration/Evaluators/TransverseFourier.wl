(* Exact angular Fourier integration; retain the current integral and its domain. *)

ClearAll[
  transverseFourierParameterAssumptions,
  transverseFourierAdmission, transverseFourierData,reduceAdmittedTransverseFourier,
  integralFourierDisposition,integralAutomaticPhaseSpaceCharts,transverseFourierMethodAdmission,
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

integralPipelineContract[ReduceTransverseFourier] = {{PhaseSpaceParameterizationIR},TransverseFourierReductionIR,0};
integralPipelineContract[reduceAdmittedTransverseFourier] = {{TransverseFourierSourceIR},TransverseFourierReductionIR,0};

reduceAdmittedTransverseFourier[TransverseFourierSourceIR[id_,data_Association]] := Module[{result},
  result=transverseFourierData[data];
  If[FailureQ[result],result,TransverseFourierReductionIR[{id,"TransverseAngularFourier"},result]]
];

integralFourierScopeTagQ[tag_] := MemberQ[
  {
    "PurePhaseSpaceCoordinatesRequired",
    "PositiveLightConeCoordinateDomainRequired",
    "NestedIntegralOrEndpointDistributionNotSupported",
    "UnqualifiedSourcePhaseSpaceEvidence",
    "SingleFullTransverseIntegrationRequired",
    "TransverseMomentumVariableRequired",
    "TransverseOnShellParameterizationRequired",
    "TwoLightConeDirectionsRequired",
    "UnnormalizedTransverseDenominatorRemains",
    "FourierPositionSpaceRequired",
    "DeclaredEuclideanTransverseMetricRequired",
    "SingleTransverseFourierPhasePerTermRequired",
    "SingleLinearTransverseFourierProductRequired",
    "FourierPositionVectorRequired",
    "RealPositionVectorRequired",
    "NonlinearTransverseFourierPhase",
    "FourierScaleCoefficientUnsupported",
    "RealFourierScaleUnproven",
    "NonRadialTransverseDependence",
    "NonRadialTransverseFourierPhaseRemainder",
    "TransverseMeasureNotRadial"
  },
  tag
];

integralFourierDisposition[failure : Failure[tag_, data_Association]] :=
  If[
    integralFourierScopeTagQ[tag],
    integralAdmissionNotApplicable["TransverseFourier", tag, data],
    failure
  ];
integralFourierDisposition[value_] := value;

(* A chart scale is a coordinate convention, not a new physical scale. Select
   the first declared, independent positive mass scale; any such choice gives
   the same bijection of the positive ray. No scale or branch is invented. *)
integralAutomaticPhaseSpaceCharts[input_Association] := Module[
  {records,variables,plus,scales,scale,parameters,proof},
  records=input["Integration"]["Variables"];variables=Lookup[records,"Variable"];
  plus=Select[records,#["Role"]==="Plus"&];
  If[plus==={} || !AllTrue[records,MemberQ[{"Plus","Transverse"},#["Role"]]&],
    Return[integralAdmissionNotApplicable[
      "TransverseFourier","PurePositivePhaseSpaceChartRequired"
    ]]];
  parameters=Table[Unique["phaseSpaceParameter$"],{Length[plus]}];
  scales=DeleteDuplicates@Cases[input["Parameters"],p_IRScalarParameter:>p,Infinity];
  scale=None;
  Do[
    proof=ValidateIRScalarParameter[candidate];
    If[FailureQ[proof],Return[proof,Module]];
    proof=positiveScalarMobiusChartData[
      <|"Variable"->First[plus]["Variable"],"Parameter"->First[parameters],"Scale"->candidate|>,
      variables,parameters];
    If[FailureQ[proof],
      (* A valid declaration need not be a suitable coordinate scale.
         Inconsistent assumptions and failed chart identities are errors. *)
      If[!MemberQ[{"InvalidCoordinateScale","CoordinateScalePositivityUnproven"},proof[[1]]],
        Return[proof,Module]],
      scale=candidate;Break[]],
    {candidate,scales}];
  If[scale===None,
    Return[integralAdmissionNotApplicable[
      "TransverseFourier","DeclaredPositiveCoordinateScaleUnavailable"
    ]]];
  MapThread[<|"Variable"->#1,"Parameter"->#2,"Scale"->scale|>&,
    {Lookup[plus,"Variable"],parameters}]
];

transverseFourierMethodAdmission[input_Association,context_Association,target_Symbol] := Module[
  {charts,source,admission,radial,scalars,positions,distance,radius,conditions,analyticContext},
  If[input["ResidualConstraints"]=!={},
    Return[integralAdmissionNotApplicable[
      "TransverseFourier",
      "ResolvedFourierSourceDomainRequired",
      <|"ResidualConstraints"->input["ResidualConstraints"]|>
    ]]];
  charts=integralAutomaticPhaseSpaceCharts[input];
  If[integralAdmissionTerminalQ[charts],Return[charts]];
  source=integralFourierDisposition[phaseSpaceParameterData[input,charts]];
  If[integralAdmissionTerminalQ[source],Return[source]];
  source=PhaseSpaceParameterizationIR[
    {input["SourceBinding"]["ID"],"PositivePhaseSpaceCompactification"},
    source
  ];
  admission=integralFourierDisposition[transverseFourierAdmission[source]];
  If[integralAdmissionTerminalQ[admission],Return[admission]];
  radial=Lookup[Select[admission["Variables"],#["Role"]==="Radial"&],"Variable"];
  scalars=Select[admission["Variables"],#["Role"]==="ScalarParameter"&];
  If[Length[radial]=!=1 || Length[scalars]=!=1 ||
      !FreeQ[{admission["SupportFactors"],admission["RegulatorFactors"]},First[radial]],
    Return[integralAdmissionNotApplicable[
      "TransverseFourier",
      "SingleScalarEndpointWithRadialIndependentSupportRequired"
    ]]];
  positions=DeleteDuplicates[#["PhaseData"]["Position"]&/@admission["TermAdmissions"]];
  If[Length[positions]=!=1,
    Return[integralAdmissionNotApplicable[
      "TransverseFourier",
      "PerPositionRadiusGeometryRequired",
      <|"Positions"->positions|>
    ]]];
  distance=positiveSquaredDistanceData[KeyTake[context,{"SquaredDistance"}],
    And@@source[[2,"ParameterAssumptions"]]];
  If[FailureQ[distance],Return[distance]];
  radius=IRTransverseRadius[First[positions],First[positions][[2]]];
  conditions={radius>0,radius^2==distance["SquaredDistance"],distance["Assumptions"]};
  analyticContext=bareMergeAnalyticContexts[{admission["AnalyticContext"],
    bareAnalyticContext[{}, {radius^2==distance["SquaredDistance"]},conditions,
      {"The transverse radius is the positive Euclidean norm fixed by the declared squared distance."},
      {distance["DistanceParameter"]}]}];
  If[FailureQ[analyticContext],Return[analyticContext]];
  admission=Join[admission,<|"AnalyticContext"->analyticContext,
    "ParameterAssumptions"->Join[admission["ParameterAssumptions"],conditions],
    "Assumptions"->Join[admission["Assumptions"],conditions]|>];
  <|"Input"->TransverseFourierSourceIR[input["SourceBinding"]["ID"],admission],
    "Steps"->{IntegralPipelineStep[reduceAdmittedTransverseFourier,{}],
      IntegralPipelineStep[integralContinueMethod,{RadialBesselReductionIR}],
      IntegralPipelineStep[integralContinueMethod,{ScalarEndpointParameterizationIR}]},
    "Summation"-><|"Key"->admission["CalculationTarget"],"PreparedHead"->ScalarEndpointParameterizationIR,
      "PreparedKey"->scalarEndpointPreparedKey,"Sources"->scalarEndpointPreparedSources,
      "Steps"->{IntegralPipelineStep[integralEvaluateScalarEndpointCollection,{<|"KinematicAssumptions"->{}|>,target}]}|>|>
];

integralReductionStructureFields[TransverseFourierReductionIR] = {"CoordinateKinds","CoordinateRoles","RadialCount"};
integralReductionStructure[TransverseFourierReductionIR[_,data_Association]] := Module[{roles},
  roles=Lookup[data["Variables"],"Role"];
  <|"CoordinateKinds"->roles,"CoordinateRoles"->roles,"RadialCount"->Count[roles,"Radial"]|>
];
integralDefineRepresentation["TransverseFourier",<|
  "Input"->Association,"Target"->BareIntegralEvaluationIR,
  "Structure"-><|"CoordinateRoles"->{"Plus","Transverse"}|>,
  "Domain"->"A resolved positive phase-space chart with one transverse Fourier coordinate and one scalar endpoint, radial-independent support and a declared positive position-space radius. Subsequent reductions inspect the actually obtained radial and endpoint integrals.",
  "Priority"->30,"Plan"->transverseFourierMethodAdmission|>];
