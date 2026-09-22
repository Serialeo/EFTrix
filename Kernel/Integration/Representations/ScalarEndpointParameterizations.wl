(* Normalize the remaining scalar support of a current radial result. The reusable interval algorithm is in Mathematics/Integrals/CoordinateCharts.wl. *)

ClearAll[
  scalarEndpointFailure,
  scalarEndpointData,scalarEndpointParameterMethodAdmission,
  scalarEndpointPrepareCollection,
  BuildScalarEndpointParameterization,
  ValidateScalarEndpointParameterizationIR,ValidateRadialBesselReductionIR
];

scalarEndpointFailure[tag_, data_Association : <||>] := Failure[tag, data];

scalarEndpointData[
  source : RadialBesselReductionIR[sourceID_, data_Association],
  parameter_Symbol
] := Module[
  {
    validated, records, record, variable, assumptions, supportFactors,
    interval, lower, upper, width, forward, inverse, expression,
    expressionWithoutSupport, remainingTheta, targetExpression,
    regulatorFactors, targetRegulators, targetRecord, targetIntegral,
    targetValidation, context
  },
  validated = ValidateRadialBesselReductionIR[source];
  If[FailureQ[validated], Return[validated]];
  records = data["Variables"];
  If[
    Length[records] =!= 1 ||
      records[[1, "Role"]] =!= "ScalarParameter" ||
      records[[1, "Domain"]] =!= "OpenUnitInterval" ||
      records[[1, "Dimension"]] =!= IRScalar[1] ||
      records[[1, "MassDimension"]] =!= 0,
    Return[scalarEndpointFailure[
      "SingleOpenUnitScalarParameterRequired",
      <|"Variables" -> records|>
    ]]
  ];
  record = First[records];
  variable = record["Variable"];
  If[
    ! MatchQ[variable, _Symbol] || Context[variable] === "System`" ||
      Context[parameter] === "System`" || SameQ[parameter, variable] ||
      ! FreeQ[source, parameter],
    Return[scalarEndpointFailure[
      "FreshScalarEndpointParameterRequired",
      <|"SourceVariable" -> variable, "Parameter" -> parameter|>
    ]]
  ];
  assumptions = data["Assumptions"];
  supportFactors = data["SupportFactors"];
  (* An empty additional-support list means the entire already declared
     open unit interval, not missing domain information. The same interval
     solver proves its endpoints; no boundary is deleted or invented. *)
  If[! AllTrue[supportFactors, MatchQ[#, _IRTheta] &],
    Return[scalarEndpointFailure[
      "ScalarThetaSupportRequired",
      <|"SupportFactors" -> supportFactors|>
    ]]
  ];
  interval = scalarOpenSupportInterval[variable, 0 < variable < 1, supportFactors, assumptions];
  If[FailureQ[interval], Return[interval]];
  lower = interval["Lower"];
  upper = interval["Upper"];
  width = interval["Width"];
  forward = lower + width parameter;
  inverse = Together[(variable - lower)/width];
  If[
    Together[(forward /. parameter -> inverse) - variable] =!= 0 ||
      Together[(inverse /. variable -> forward) - parameter] =!= 0 ||
      Together[D[forward, parameter] - width] =!= 0,
    Return[scalarEndpointFailure[
      "ScalarEndpointChartIdentityFailed"
    ]]
  ];
  expression = data["Expression"];
  If[
    ! FreeQ[
      expression,
      _IRPlusDistribution
    ],
    Return[scalarEndpointFailure[
      "PreexistingEndpointDistributionUnsupported",
      <|"Expression" -> HoldForm[expression]|>
    ]]
  ];
  expressionWithoutSupport = expression /.
    Thread[supportFactors -> ConstantArray[IRScalar[1], Length[supportFactors]]];
  remainingTheta = Cases[expressionWithoutSupport, _IRTheta, Infinity];
  If[remainingTheta =!= {},
    Return[scalarEndpointFailure[
      "UnaccountedScalarThetaFactorsRemain",
      <|"ThetaFactors" -> DeleteDuplicates[remainingTheta]|>
    ]]
  ];
  targetExpression = canonicalizeIR[IRProduct[{
    IRScalar[width],
    expressionWithoutSupport /. variable -> forward
  }]];
  regulatorFactors = data["RegulatorFactors"];
  targetRegulators = regulatorFactors /. variable -> forward;
  If[! FreeQ[targetRegulators, variable],
    Return[scalarEndpointFailure[
      "ScalarRegulatorMappingFailed",
      <|"RegulatorFactors" -> targetRegulators|>
    ]]
  ];
  targetRecord = <|
    "Variable" -> parameter,
    "Dimension" -> IRScalar[1],
    "Domain" -> "OpenUnitInterval",
    "Role" -> "ScalarParameter",
    "MassDimension" -> 0
  |>;
  targetIntegral = IRDeclaredIntegral[
    {parameter},
    {"OpenUnitInterval"},
    targetExpression,
    <|
      "VariableDimensions" -> {IRScalar[1]},
      "Measure" -> IRScalar[1],
      "MeasureApplication" -> "IncludedInExpression"
    |>
  ];
  targetValidation = ValidateIRDeclaredIntegral[targetIntegral];
  If[FailureQ[targetValidation], Return[targetValidation]];
  context=data["AnalyticContext"];
  Join[KeyTake[data,{"SourceBinding","CalculationTarget","RegulatorParameters",
      "ParameterAssumptions","BindingAssumptions"}],
    <|"Integral"->targetIntegral,"Variables"->{targetRecord},"Parameter"->parameter,
      "Assumptions"->(assumptions/.variable->forward),"AnalyticContext"->context|>]

];

BuildScalarEndpointParameterization[
  source_RadialBesselReductionIR,
  parameter_Symbol
] := Module[{data},
  data = scalarEndpointData[source, parameter];
  If[
    FailureQ[data],
    data,
    ScalarEndpointParameterizationIR[
      {source[[1]], "ScalarEndpointSupportParameterization"},
      data
    ]
  ]
];

BuildScalarEndpointParameterization[source_, parameter_] :=
  scalarEndpointFailure[
    "InvalidScalarEndpointParameterizationInput",
    <|"Source" -> HoldForm[source], "Parameter" -> HoldForm[parameter]|>
  ];

ValidateScalarEndpointParameterizationIR[object:ScalarEndpointParameterizationIR[_,data_Association]] := Module[{valid},
  If[!integralParameterContextQ[data] ||
      !ContainsAll[Keys[data],{"Integral","Variables","Parameter","Assumptions"}] ||
      !MatchQ[data["Parameter"],_Symbol] || !ListQ[data["Assumptions"]] ||
      !MatchQ[data["Variables"],{_Association}] || !FreeQ[data,_Failure|_Missing|$Failed|$Aborted],
    Return[scalarEndpointFailure["InvalidScalarEndpointParameterizationIRData"]]];
  valid=ValidateIRDeclaredIntegral[data["Integral"]];If[FailureQ[valid],Return[valid]];
  If[data["Integral"][[1]]=!= {data["Parameter"]} ||
      data["Integral"][[2]]=!= {"OpenUnitInterval"} ||
      Lookup[data["Variables"],"Variable"]=!= {data["Parameter"]},
    Return[scalarEndpointFailure["ScalarEndpointCoordinateDomainMismatch"]]];
  object
];
ValidateScalarEndpointParameterizationIR[_] := scalarEndpointFailure["InvalidScalarEndpointParameterizationIR"];

(* Collection provenance is assembled once before a mathematical endpoint
   method is selected. Conversion and convergence proofs belong to that method. *)
scalarEndpointPrepareCollection[sources_List,requirements_Association] := Module[{valid,origin},
  If[sources==={} || !AllTrue[sources,MatchQ[#,_ScalarEndpointParameterizationIR]&],
    Return[scalarEndpointFailure["ScalarEndpointSourceListRequired"]]];
  valid=ValidateScalarEndpointParameterizationIR/@sources;
  If[AnyTrue[valid,FailureQ],Return[SelectFirst[valid,FailureQ]]];
  origin=integralReductionMergeOrigins[integralReductionOrigin/@sources];
  If[FailureQ[origin],Return[origin]];
  ScalarEndpointCollectionIR[Lookup[origin["Sources"],"ID"],
    Join[origin,<|"Integrals"->sources,"Requirements"->requirements|>]]
];

ValidateRadialBesselReductionIR[object:RadialBesselReductionIR[_,data_Association]] :=
  If[integralParameterContextQ[data] &&
      ContainsAll[Keys[data],{"Expression","Variables","SupportFactors","RegulatorFactors","Assumptions"}] &&
      AllTrue[Lookup[data,{"Variables","SupportFactors","RegulatorFactors","Assumptions"}],ListQ] &&
      AllTrue[data["Variables"],AssociationQ] && FreeQ[data,_Failure|_Missing|$Failed|$Aborted],
    object,radialBesselFailure["InvalidRadialBesselReductionIRData"]];
ValidateRadialBesselReductionIR[_] := radialBesselFailure["InvalidRadialBesselReductionIR"];

integralPipelineContract[BuildScalarEndpointParameterization] = {{RadialBesselReductionIR},ScalarEndpointParameterizationIR,1};

(* Selection belongs to the current radial representation, after its integral
   has actually been evaluated. The selected coordinate map executes once. *)
scalarEndpointParameterMethodAdmission[source_RadialBesselReductionIR,context_Association,_Symbol] :=
  If[!MatchQ[Lookup[context,"Endpoint",None],_Symbol] || Lookup[context,"Endpoint",None]===None,
    Failure["ExplicitScalarEndpointCoordinateRequired",<||>],
    <|"Input"->source,"Steps"->{IntegralPipelineStep[BuildScalarEndpointParameterization,{context["Endpoint"]}]},
      "Summation"->None|>];
integralReductionStructureFields[RadialBesselReductionIR] = {"CoordinateKinds","CoordinateRoles"};
integralReductionStructure[RadialBesselReductionIR[_,data_Association]] := Module[{roles},
  roles=Lookup[data["Variables"],"Role"];
  <|"CoordinateKinds"->roles,"CoordinateRoles"->roles|>
];
integralDefineRepresentation["ScalarEndpointParameterization",<|
  "Input"->RadialBesselReductionIR,"Target"->ScalarEndpointParameterizationIR,
  "Domain"->"One remaining scalar endpoint coordinate whose support reduces to a proved open unit interval, with explicit endpoint orientation, parameter map and Jacobian.",
  "Plan"->scalarEndpointParameterMethodAdmission|>];
