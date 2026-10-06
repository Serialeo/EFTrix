(* Calculation-side phase-space materialization.
   Generic coordinate, constraint and Jacobian mathematics lives in
   Mathematics/Kinematics/PhaseSpace.wl. *)

ClearAll[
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
  calculationPhaseSpaceProvenance,
  calculationPhaseSpaceSourceData,
  calculationSeparateCutPhaseSpace,
  calculationBuildOnShellPhaseSpaceIR];

(* CutPhaseSpaceIntegrandIR is the input to on-shell reduction. *)
calculationPhaseSpaceSourceData[
  CutPhaseSpaceIntegrandIR[_, data_Association]
] := Join[
  data,
  <|
    "Measure" -> bareIntegrandCutMeasure[data["CutMeasureData"]],
    "IntegrationVariables" ->
      phaseSpaceVariablesForMomenta[data["IntegrationMomenta"]]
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

calculationPhaseSpaceContainsAnyMomentumQ[expression_, momenta_List] :=
  AnyTrue[momenta, ! FreeQ[expression, #] &];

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

(* Group source expressions only when their mathematical contexts agree. *)
calculationPhaseSpaceAggregationContext[data_Association] := <|
  "Fixed" -> KeyTake[data, {
    "Measure", "CutParticles", "CutMeasureData", "CutMomentumBasis",
    "TLoopMomentumBasis", "AntiTLoopMomentumBasis",
    "SourceMomentumMap", "IntegrationVariables",
    "SupportFactors", "ConstraintReduction",
    "MeasurementFactors", "RapidityFactors", "Dimension", "Parameters",
    "ContributionMetadata", "OuterMomenta"}]
|>;

(* Accumulation retains one exact fixed context per class of integrands
   sharing it. Members carry only mathematics and their identities.
   An accumulator is not an OnShellPhaseSpaceIR and cannot enter integration. *)
calculationPhaseSpaceAggregationMember[OnShellPhaseSpaceIR[id_, data_Association]] :=
  <|"ID"->id,"Expression"->data["Expression"],
    "Provenance"->data["Provenance"]|>;

calculationPhaseSpaceAccumulateMember[group_Association,index_Integer,member_Association] :=
 Module[{result=group, members=group["Members"],provenance=member["Provenance"]},
  AssociateTo[result,"Provenance"->If[members===<||>,
    KeyDrop[provenance,"RealizationKey"],
    calculationPhaseSpaceCommonProvenance[{group["Provenance"],KeyDrop[provenance,"RealizationKey"]}]]];
  AssociateTo[members,index->Join[KeyTake[member,{"ID","Expression"}],
    <|"RealizationKey"->provenance["RealizationKey"]|>]];
  AssociateTo[result,"Members"->members];result
];

(* The caller finalizes this state once every member of the class is present. *)
calculationPhaseSpaceCloseAggregate[group_Association] := Module[
  {members=Values[KeySort[group["Members"]]],ids,expression,data,provenance,combine},
  combine=Length[members]>1;
  ids=Lookup[members,"ID"];
  provenance=Join[group["Provenance"],<|"RealizationKey"->If[!combine,
    members[[1]]["RealizationKey"],{"Aggregate",Lookup[members,"RealizationKey"]}]|>];
  expression=If[!combine,members[[1]]["Expression"],
    calculationPhaseSpaceAggregateExpression[Lookup[members,"Expression"]]];
  If[FailureQ[expression],Return[expression]];
  data=Join[group["Fixed"],<|"Expression"->expression,"Provenance"->provenance|>];
  AssociateTo[data,"PolePrescriptions"->calculationPhaseSpacePoleData[data]];
  OnShellPhaseSpaceIR[If[!combine,First[ids],{"OnShellAggregate",ids}],data]
];

calculationPhaseSpaceCommonProvenance[records_List] := Module[
  {keys, commonKeys},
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

calculationPhaseSpaceProvenance[data_Association] := KeyTake[
  data,
  {
    "CutGraphID",
    "RapidityRegulatorBinding",
    "RapidityRegulatorPrescription",
    "RealizationKey"
  }
];

calculationBuildOnShellPhaseSpaceIR[
  integrandID_,
  data_Association
] := Module[
  {reduction},
  reduction = data["OnShellPhaseSpaceReduction"];
  OnShellPhaseSpaceIR[
    integrandID,
    <|
      "Expression" -> data["Expression"],
      "Measure" -> data["Measure"],
      "CutParticles" -> data["CutParticles"],
      "CutMeasureData" -> data["CutMeasureData"],
      "CutMomentumBasis" -> data["CutMomentumBasis"],
      "TLoopMomentumBasis" -> data["TLoopMomentumBasis"],
      "AntiTLoopMomentumBasis" -> data["AntiTLoopMomentumBasis"],
      "SourceMomentumMap" -> data["SourceMomentumMap"],
      "IntegrationVariables" -> data["IntegrationVariables"],
      "SupportFactors" -> reduction["SupportFactors"],
      "ConstraintReduction" -> KeyDrop[reduction, "SupportFactors"],
      "MeasurementFactors" -> {data["MeasurementExpression"]},
      "RapidityFactors" -> DeleteCases[data["RapidityFactors"], IRScalar[1]],
      "Dimension" -> data["Dimension"],
      "Parameters" -> data["Parameters"],
      "ContributionMetadata" -> data["ContributionMetadata"],
      "Provenance" -> calculationPhaseSpaceProvenance[data],
      "OuterMomenta" -> data["OuterMomenta"]
    |>
  ]
];
