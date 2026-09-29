(* Calculation-side phase-space materialization.
   Generic coordinate, constraint and Jacobian mathematics lives in
   Mathematics/Kinematics/PhaseSpace.wl. *)

ClearAll[
  calculationPhaseSpaceBasis,
  calculationPhaseSpaceBasisMomenta,
  calculationPhaseSpaceVariableData,
  calculationPhaseSpaceContainsAnyMomentumQ,
  calculationPhaseSpacePoleRecords,
  calculationPhaseSpaceBranchPolePrescriptions,
  calculationPhaseSpacePoleData,
  calculationPhaseSpaceAggregationContext,
  calculationPhaseSpaceAggregationMember,
  calculationPhaseSpaceAccumulateMember,
  calculationPhaseSpaceCloseAggregate,
  calculationPhaseSpaceCommonProvenance,
  calculationPhaseSpaceAggregateExpression,
  AggregateOnShellPhaseSpaceContributions,
  calculationPhaseSpaceProvenance,
  calculationPhaseSpaceMeasurementFactors,
  calculationPhaseSpaceRapidityFactors,
  calculationPhaseSpaceSourceData,
  calculationSeparateCutPhaseSpace,
  calculationReduceCutPhaseSpace,
  calculationBuildOnShellPhaseSpaceIR,
  ReduceCutPhaseSpace
];

calculationPhaseSpaceBasis[data_Association] := data["LightConeBasis"];

(* CutPhaseSpaceIntegrandIR is the input to on-shell reduction. *)
calculationPhaseSpaceSourceData[
  CutPhaseSpaceIntegrandIR[_, data_Association]
] := Join[
  data,
  <|
    "Measure" -> bareIntegrandCutMeasure[data["CutMeasureData"]],
    "IntegrationVariables" ->
      phaseSpaceVariablesForMomenta[data["IntegrationMomenta"], {}]
  |>
];

(* R1 measurement separation: one covariant on-shell object per outer
   structure of the integrand; outer and transfer momenta stay covariant and
   no cut momentum is parameterized at this stage. *)
calculationSeparateCutPhaseSpace[
  CutPhaseSpaceIntegrandIR[integrandID_, data_Association]
] := Module[{sourceData, separated, failure},
  sourceData = calculationPhaseSpaceSourceData[
    CutPhaseSpaceIntegrandIR[integrandID, data]
  ];
  separated = phaseSpaceOuterMomentumData[sourceData];
  If[FailureQ[separated], Return[separated]];
  failure = SelectFirst[separated, FailureQ, None];
  If[FailureQ[failure], Return[failure]];
  Map[calculationBuildOnShellPhaseSpaceIR[
      If[Length[separated] === 1, integrandID,
        {integrandID, "OuterMomenta", phaseSpaceMomentumName /@ #["OuterMomenta"]}], #] &,
    separated]
];

calculationReduceCutPhaseSpace[
  CutPhaseSpaceIntegrandIR[integrandID_, data_Association],
  basis_Association
] := Module[{sourceData, reducedData},
  sourceData =
    calculationPhaseSpaceSourceData[
      CutPhaseSpaceIntegrandIR[integrandID, data]
    ];
  reducedData = phaseSpaceReduceData[sourceData, basis];
  If[FailureQ[reducedData], Return[reducedData]];
  calculationBuildOnShellPhaseSpaceIR[integrandID, reducedData]
];

calculationReduceCutPhaseSpace[
  CutPhaseSpaceIntegrandIR[integrandID_, data_Association]
] := Module[{basis, sourceData, reducedData},
  sourceData =
    calculationPhaseSpaceSourceData[
      CutPhaseSpaceIntegrandIR[integrandID, data]
    ];
  basis = calculationPhaseSpaceBasis[data];
  If[
    MissingQ[basis],
    reducedData = phaseSpaceUnparameterizedData[sourceData, {}];
    Return[calculationBuildOnShellPhaseSpaceIR[integrandID, reducedData]]
  ];
  reducedData = phaseSpaceReduceData[sourceData, basis];
  If[FailureQ[reducedData], Return[reducedData]];
  calculationBuildOnShellPhaseSpaceIR[integrandID, reducedData]
];

ReduceCutPhaseSpace[integrand_CutPhaseSpaceIntegrandIR, basis_Association] :=
  calculationReduceCutPhaseSpace[integrand, basis];

ReduceCutPhaseSpace[integrand_CutPhaseSpaceIntegrandIR] :=
  calculationReduceCutPhaseSpace[integrand];
calculationPhaseSpaceBasisMomenta[data_Association] := DeleteDuplicates@Cases[
  Join[
    data["TLoopMomentumBasis"],
    data["AntiTLoopMomentumBasis"]
  ],
  MomentumBasisElement[_, momentum_] :> momentum,
  Infinity
];

calculationPhaseSpaceVariableData[
  variable_IRIntegrationVariable,
  parameterizations_List
] := Module[
  {coordinate, plusParameterization, transverseParameterization},
  coordinate = variable[[1]];
  plusParameterization = SelectFirst[
    parameterizations,
    SameQ[#1["PlusVariable"], coordinate] &,
    Missing["NotFound"]
  ];
  transverseParameterization = SelectFirst[
    parameterizations,
    SameQ[#1["TransverseVariable"], coordinate] &,
    Missing["NotFound"]
  ];
  Which[
    AssociationQ[plusParameterization],
      <|
        "Variable" -> coordinate,
        "Role" -> "Plus",
        "Dimension" -> variable[[2]],
        "Domain" -> variable[[3]],
        "SourceMomentum" -> plusParameterization["OriginalMomentum"]
      |>,
    AssociationQ[transverseParameterization],
      <|
        "Variable" -> coordinate,
        "Role" -> "Transverse",
        "Dimension" -> variable[[2]],
        "Domain" -> variable[[3]],
        "SourceMomentum" -> transverseParameterization["OriginalMomentum"]
      |>,
    True,
      Nothing
  ]
];

calculationPhaseSpaceContainsAnyMomentumQ[expression_, momenta_List] :=
  momenta =!= {} && AnyTrue[momenta, ! FreeQ[expression, #] &];

(* Collect each eligible source occurrence once. Branch queries below inspect
   only this flat list, so nested denominators are neither lost nor revisited
   through an enclosing record. The source search keeps its original levels. *)
calculationPhaseSpacePoleRecords[expression_] := Cases[
  expression,
  IRPropagatorDenominator[_, _, _, _IRPolePrescription] |
    IRScalarPropagatorDenominator[_, _, _IRPolePrescription] |
    IRTensor[
      "EikonalLinearDenominator" | "EikonalScalarDenominator",
      _,
      _List,
      _Association
    ],
  Infinity
];

calculationPhaseSpaceBranchPolePrescriptions[
  records_List,
  momenta_List
] := Module[{poles},
  If[momenta === {}, Return[{}]];
  poles = Join[
    Cases[
      records,
      IRPropagatorDenominator[
        momentumExpression_,
        _,
        _,
        pole_IRPolePrescription
      ] /; calculationPhaseSpaceContainsAnyMomentumQ[
        momentumExpression,
        momenta
      ] :> pole,
      {1}
    ],
    Cases[
      records,
      IRScalarPropagatorDenominator[
        denominator_,
        _,
        pole_IRPolePrescription
      ] /; calculationPhaseSpaceContainsAnyMomentumQ[
        denominator,
        momenta
      ] :> pole,
      {1}
    ],
    Flatten@Cases[
      records,
      tensor : IRTensor[
        "EikonalLinearDenominator" | "EikonalScalarDenominator",
        _,
        arguments_List,
        _Association
      ] /; calculationPhaseSpaceContainsAnyMomentumQ[
        arguments,
        momenta
      ] :> Cases[tensor, _IRPolePrescription, Infinity],
      {1}
    ]
  ];
  (* A set of prescriptions: canonical order, independent of appearance. *)
  Union[poles]
];

calculationPhaseSpacePoleData[data_Association] := Module[
  {expression, allPoles, branchMomenta, records},
  expression = data["Expression"];
  allPoles = Union@Cases[
    {
      expression,
      data["Measure"]
    },
    _IRPolePrescription,
    Infinity
  ];
  branchMomenta = Cases[
      data[#],
      MomentumBasisElement[_, momentum_] :> momentum,
      Infinity
    ] & /@ {"TLoopMomentumBasis", "AntiTLoopMomentumBasis"};
  records = If[
    AllTrue[branchMomenta, # === {} &],
    {},
    calculationPhaseSpacePoleRecords[expression]
  ];
  <|
    "All" -> allPoles,
    "T" -> calculationPhaseSpaceBranchPolePrescriptions[records, branchMomenta[[1]]],
    "AntiT" -> calculationPhaseSpaceBranchPolePrescriptions[records, branchMomenta[[2]]]
  |>
];

(* Build the comparison description once, before any group lookup. Constraint
   systems record the explicit substitution/Jacobian used by each group; term
   histories and diagnostics do not define an integral. Keep one system
   record with each group for subsequent aggregation. *)
calculationPhaseSpaceAggregationContext[data_Association] := Module[
  {fixed,reduction,region,keys},
  keys={
    "OpenIndices","OpenDiracProjection","OpenIndexPairs","Measure",
    "CutParticles","CutMeasureData","CutMomentumBasis","TLoopMomentumBasis",
    "AntiTLoopMomentumBasis","EdgeMomentumMap","SourceMomentumMap","ProblemID",
    "IntegrationMomenta","IntegrationVariables","PhaseSpaceVariables",
    "VirtualLoopMomenta","OnShellParameterization","LightConeBasis","KinematicRules",
    "SupportFactors","MeasurementFactors","RapidityFactors","NoVirtualLoopQ",
    "Dimension","Parameters","PerturbativeOrder","ContributionMetadata",
    "SubtractionRegion","SubtractionTargets","SubtractionOrder","OuterMomenta","TransferMomenta"};
  fixed=KeyTake[data,keys];
  reduction=data["ConstraintReduction"];
  AssociateTo[fixed,"ConstraintReduction"->KeyTake[reduction,{
    "Status","OriginalConstraints","EliminatedConstraints","ResidualConstraints",
    "ConstraintJacobianFactors","CoordinateRules","EliminatedCoordinates",
    "PositiveEnergyProjectionDirections"}]];
  region=Lookup[data,"RegionExpansion",None];
  If[region=!=None,AssociateTo[fixed,"RegionExpansion"->KeyTake[region,{
    "Status","Region","FieldPowers","SupportTreatment","SourceSupportFactors","ExpandedSupportFactors",
    "Kind","SubtractionTargets","SubtractionOrder"}]]];
  <|"Fixed"->fixed,"ConstraintSystems"->Lookup[reduction,"Systems",{}]|>
];

(* Transport and accumulation retain one exact fixed context per compatible
   class. Members carry only mathematics and their identities.
   An accumulator is not an OnShellPhaseSpaceIR and cannot enter integration. *)
calculationPhaseSpaceAggregationMember[OnShellPhaseSpaceIR[id_, data_Association]] :=
  <|"ID"->id,"Expression"->data["Expression"],
    "Provenance"->data["Provenance"],"PolePrescriptions"->data["PolePrescriptions"]|>;

calculationPhaseSpaceAccumulateMember[group_Association,index_Integer,member_Association] :=
 Module[{result=group, members=group["Members"],provenance=member["Provenance"]},
  AssociateTo[result,"Provenance"->If[members===<||>,
    KeyDrop[provenance,"RealizationKey"],
    calculationPhaseSpaceCommonProvenance[{group["Provenance"],KeyDrop[provenance,"RealizationKey"]}]]];
  If[members===<||>,AssociateTo[result,"SinglePoles"->member["PolePrescriptions"]],
    KeyDropFrom[result,"SinglePoles"]];
  AssociateTo[members,index->Join[KeyTake[member,{"ID","Expression"}],
    <|"RealizationKey"->provenance["RealizationKey"]|>]];
  AssociateTo[result,"Members"->members];result
];

(* The caller finalizes this state once every member of the class is present. *)
calculationPhaseSpaceCloseAggregate[group_Association,aggregateSingleton_:False] := Module[
  {members=Values[KeySort[group["Members"]]],ids,expression,data,provenance,combine},
  combine=Length[members]>1 || TrueQ[aggregateSingleton];
  ids=Lookup[members,"ID"];
  provenance=Join[group["Provenance"],<|"RealizationKey"->If[!combine,
    members[[1]]["RealizationKey"],{"Aggregate",Lookup[members,"RealizationKey"]}]|>];
  expression=If[!combine,members[[1]]["Expression"],
    calculationPhaseSpaceAggregateExpression[Lookup[members,"Expression"]]];
  If[FailureQ[expression],Return[expression]];
  data=Join[group["Fixed"],<|"Expression"->expression,"Provenance"->provenance,
    "ConstraintReduction"->Join[group["Fixed"]["ConstraintReduction"],
      <|"Systems"->group["ConstraintSystems"]|>]|>];
  AssociateTo[data,"PolePrescriptions"->If[!combine,group["SinglePoles"],
    calculationPhaseSpacePoleData[data]]];
  OnShellPhaseSpaceIR[If[!combine,First[ids],{"OnShellAggregate",ids}],data]
];

calculationPhaseSpaceCommonProvenance[records_List] := Module[
  {keys, commonKeys},
  If[records === {} || ! AllTrue[records, AssociationQ], Return[<||>]];
  keys = Apply[Intersection, Keys /@ records];
  commonKeys = Select[
    keys,
    Function[key, SameQ @@ Lookup[records, key]]
  ];
  AssociationThread[commonKeys, Lookup[First[records], commonKeys]]
];

calculationPhaseSpaceAggregateExpression[expressions_List] := Module[{sum, reduced},
  sum = canonicalizeIR[IRSum[expressions]];
  reduced = ReduceAlgebraIR[sum];
  If[
    FailureQ[reduced],
    Failure[
      "OnShellAggregationAlgebraReductionFailed",
      <|"Cause" -> reduced, "Expression" -> HoldForm[sum]|>
    ],
    reduced
  ]
];

AggregateOnShellPhaseSpaceContributions[
  sources : {OnShellPhaseSpaceIR[_, _Association] ..}
] := Module[{group},
  group=Join[calculationPhaseSpaceAggregationContext[sources[[1,2]]],<|"Members"-><||>|>];
  Do[group=calculationPhaseSpaceAccumulateMember[group,i,
      calculationPhaseSpaceAggregationMember[sources[[i]]]],
    {i,Length[sources]}];
  calculationPhaseSpaceCloseAggregate[group,True]
];

AggregateOnShellPhaseSpaceContributions[source_OnShellPhaseSpaceIR] := source;
AggregateOnShellPhaseSpaceContributions[sources_] := Failure[
  "InvalidOnShellAggregationInput",
  <|"Sources" -> HoldForm[sources]|>
];

calculationPhaseSpaceProvenance[data_Association] := KeyTake[
  data,
  {
    "CutGraphID",
    "RapidityRegulatorBinding",
    "RapidityRegulatorPrescription",
    "RealizationKey"
  }
];

calculationPhaseSpaceMeasurementFactors[data_Association] := {
  data["MeasurementExpression"]
};

calculationPhaseSpaceRapidityFactors[data_Association] := DeleteCases[
  data["RapidityFactors"],
  IRScalar[1]
];

calculationBuildOnShellPhaseSpaceIR[
  integrandID_,
  data_Association
] := Module[
  {
    reduction,
    parameterizations,
    integrationVariables,
    phaseSpaceVariables,
    virtualLoopMomenta,
    noVirtualLoopQ,
    constraintReductionData,
    openDiracData
  },
  reduction = data["OnShellPhaseSpaceReduction"];
  parameterizations = reduction["Parameterizations"];
  integrationVariables = data["IntegrationVariables"];
  phaseSpaceVariables = DeleteCases[
    calculationPhaseSpaceVariableData[#, parameterizations] & /@
      integrationVariables,
    Nothing
  ];
  virtualLoopMomenta = Select[
    calculationPhaseSpaceBasisMomenta[data],
    MemberQ[data["IntegrationMomenta"], #] &
  ];
  noVirtualLoopQ = virtualLoopMomenta === {};
  constraintReductionData = KeyTake[reduction, {
    "Status", "OriginalConstraints", "EliminatedConstraints", "ResidualConstraints",
    "ConstraintJacobianFactors", "CoordinateRules", "EliminatedCoordinates",
    "Systems", "TopLevelTermCount", "TermReductions",
    "PositiveEnergyProjectionDirections", "Diagnostics"
  }];
  openDiracData = KeyTake[
    data,
    {"OpenDiracProjection", "OpenIndexPairs"}
  ];
  OnShellPhaseSpaceIR[
    integrandID,
    Join[<|
      "Expression" -> data["Expression"],
      "OpenIndices" -> data["OpenIndices"],
      "Measure" -> data["Measure"],
      "CutParticles" -> data["CutParticles"],
      "CutMeasureData" -> data["CutMeasureData"],
      "CutMomentumBasis" -> data["CutMomentumBasis"],
      "TLoopMomentumBasis" -> data["TLoopMomentumBasis"],
      "AntiTLoopMomentumBasis" -> data["AntiTLoopMomentumBasis"],
      "PolePrescriptions" -> calculationPhaseSpacePoleData[data],
      "EdgeMomentumMap" -> data["EdgeMomentumMap"],
      "SourceMomentumMap" -> data["SourceMomentumMap"],
      "ProblemID" -> data["ProblemID"],
      "IntegrationMomenta" -> data["IntegrationMomenta"],
      "IntegrationVariables" -> integrationVariables,
      "PhaseSpaceVariables" -> phaseSpaceVariables,
      "VirtualLoopMomenta" -> virtualLoopMomenta,
      "OnShellParameterization" -> parameterizations,
      "LightConeBasis" -> data["LightConeBasis"],
      "KinematicRules" -> data["KinematicRules"],
      "SupportFactors" -> reduction["SupportFactors"],
      "ConstraintReduction" -> constraintReductionData,
      "MeasurementFactors" -> calculationPhaseSpaceMeasurementFactors[data],
      "RapidityFactors" -> calculationPhaseSpaceRapidityFactors[data],
      "NoVirtualLoopQ" -> noVirtualLoopQ,
      "Dimension" -> data["Dimension"],
      "Parameters" -> data["Parameters"],
      "PerturbativeOrder" -> data["PerturbativeOrder"],
      "ContributionMetadata" -> data["ContributionMetadata"],
      "Provenance" -> calculationPhaseSpaceProvenance[data],
      "OuterMomenta" -> Lookup[data, "OuterMomenta", {}],
      "TransferMomenta" -> Lookup[data, "TransferMomenta", {}]
    |>, openDiracData]
  ]
];

ReduceCutPhaseSpace[integrand_, basis_] := Failure[
  "InvalidCutPhaseSpaceInput",
  <|
    "Integrand" -> HoldForm[integrand],
    "Basis" -> basis,
    "ExpectedHead" -> CutPhaseSpaceIntegrandIR
  |>
];
ReduceCutPhaseSpace[integrand_] := Failure[
  "InvalidCutPhaseSpaceInput",
  <|
    "Integrand" -> HoldForm[integrand],
    "ExpectedHead" -> CutPhaseSpaceIntegrandIR
  |>
];
