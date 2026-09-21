(* Positive light-cone task parameterization; all current witnesses are mapped with the same chart and Jacobian. *)

ClearAll[
  phaseSpaceParameterFailure,
  phaseSpaceParameterCoordinates,
  phaseSpaceParameterData,
  BuildPhaseSpaceParameterization,
  ValidatePhaseSpaceParameterizationIR
];

phaseSpaceParameterFailure[tag_, data_Association : <||>] := Failure[tag, data];

(* Read coordinates only from the mathematical body, never from declaration
   metadata or provenance.  Pure phase-space tasks have no nested binders at
   this boundary, so every such coordinate must be in the declared measure. *)
phaseSpaceParameterCoordinates[expression_] := Module[{walk, found, tag},
  walk[value : (IRMomentum[_IRDummyMomentum, _] | _IRPhaseSpacePlus)] :=
    (Sow[value, tag]; value);
  walk[value_] := algebraMapChildren[walk, value];
  found = Last[Reap[walk[expression], tag]];
  If[found === {}, {}, DeleteDuplicates[First[found]]]
];

phaseSpaceParameterData[task_IntegralTaskIR, charts_List] := Module[
  {validation, data, integration, records, plusRecords, sourceVariables,
   targets, scales, declarations, groups, evidence, functions, rules,
   jacobian, mappedRecords, mappedMeasure, mappedExpression, integral,
   witnesses, transform, chart, unbound},
  validation = ValidateIntegralTaskIR[task];
  If[FailureQ[validation], Return[validation]];
  data = task[[2]];
  integration = data["Integration"];
  records = integration["Variables"];
  If[records === {} || ! AllTrue[records,
      MemberQ[{"Plus", "Transverse"}, #["Role"]] &],
    Return[phaseSpaceParameterFailure["PurePhaseSpaceCoordinatesRequired"]]];
  plusRecords = Select[records, #["Role"] === "Plus" &];
  If[plusRecords === {} || ! AllTrue[plusRecords,
      MatchQ[#["Variable"], _IRPhaseSpacePlus] &&
      #["Domain"] === "Positive" && #["Dimension"] === IRScalar[1] &] ||
      ! AllTrue[Select[records, #["Role"] === "Transverse" &],
        #["Domain"] === "Full" &],
    Return[phaseSpaceParameterFailure["PositiveLightConeCoordinateDomainRequired"]]];
  If[integration["DeclaredSubintegrals"] =!= {} ||
      ! FreeQ[data["Expression"], _IRDeclaredIntegral | _IRPlusDistribution |
        _IRBoundExpression | _IRDistributionAction | _IRIteratedIntegral |
        _IREndpointDelta | _IREndpointMeromorphicContinuation |
        _Integrate |
        _Sum | _Product | _Function | _Inactive],
    Return[phaseSpaceParameterFailure["NestedIntegralOrEndpointDistributionNotSupported"]]];
  If[charts === {} || ! AllTrue[charts, AssociationQ[#] &&
      Sort[Keys[#]] === Sort[{"Variable", "Parameter", "Scale"}] &],
    Return[phaseSpaceParameterFailure["InvalidPhaseSpaceCoordinateCharts"]]];
  sourceVariables = Lookup[records, "Variable"];
  unbound = Select[
    phaseSpaceParameterCoordinates[{
      data["Expression"], integration["Measure"], integration["SupportFactors"],
      data["Regulators"]["Factors"], data["Transforms"]["MeasurementFactors"]
    }],
    ! MemberQ[sourceVariables, #] &
  ];
  If[unbound =!= {},
    Return[phaseSpaceParameterFailure[
      "UnboundPhaseSpaceCoordinates",
      <|"Coordinates" -> unbound, "DeclaredVariables" -> sourceVariables|>
    ]]
  ];
  If[Sort[Lookup[charts, "Variable"]] =!= Sort[Lookup[plusRecords, "Variable"]],
    Return[phaseSpaceParameterFailure["AllPositiveCoordinatesMustBeMappedOnce"]]];
  targets = Lookup[charts, "Parameter"];
  If[! AllTrue[targets, MatchQ[#, _Symbol] && Context[#] =!= "System`" &] ||
      ! DuplicateFreeQ[targets] ||
      ! AllTrue[targets, FreeQ[task, #] &],
    Return[phaseSpaceParameterFailure["PhaseSpaceParameterCaptureOrInvalidSymbol"]]];
  scales = Lookup[charts, "Scale"];
  If[! AllTrue[scales, MatchQ[#, _IRScalarParameter] &&
      ! FailureQ[ValidateIRScalarParameter[#]] &],
    Return[phaseSpaceParameterFailure["DeclaredCoordinateScalesRequired"]]];
  declarations = Join[Cases[data["Parameters"], p_IRScalarParameter :> p, Infinity], scales];
  groups = GatherBy[declarations, First];
  If[AnyTrue[groups, Length[DeleteDuplicates[#]] > 1 &],
    Return[phaseSpaceParameterFailure["ConflictingCoordinateScaleDeclarations"]]];
  evidence = BuildIntegralTaskTransformEvidence[task];
  If[FailureQ[evidence], Return[evidence]];
  If[AnyTrue[evidence, FailureQ[#] || #[[2, "Status"]] =!= "Qualified" &],
    Return[phaseSpaceParameterFailure["UnqualifiedSourcePhaseSpaceEvidence",
      <|"Evidence" -> evidence|>]]];
  functions = positiveScalarMobiusChartData[#, sourceVariables, targets] & /@ charts;
  If[AnyTrue[functions, FailureQ], Return[SelectFirst[functions, FailureQ]]];
  rules = (#["Variable"] -> IRScalar[#["ForwardScalar"]] &) /@ functions;
  jacobian = IRScalar[Times @@ Lookup[functions, "JacobianScalar"]];
  mappedRecords = Map[Function[record,
    If[record["Role"] === "Plus",
      chart = SelectFirst[charts, #["Variable"] === record["Variable"] &];
      <|"Variable" -> chart["Parameter"], "Dimension" -> record["Dimension"],
        "Domain" -> "OpenUnitInterval", "Role" -> "ScalarParameter",
        "MassDimension" -> 0|>, record]], records];
  mappedExpression = IRProduct[{jacobian, data["Expression"] /. rules}];
  mappedMeasure = IRProduct[{jacobian, integration["Measure"] /. rules}];
  witnesses = <|
    "Measure" -> mappedMeasure, "MeasureApplication" -> "IncludedInExpression",
    "SupportFactors" -> (integration["SupportFactors"] /. rules),
    "SupportApplication" -> "IncludedInExpression",
    "RegulatorFactors" -> (data["Regulators"]["Factors"] /. rules),
    "RegulatorApplication" -> "IncludedInExpression",
    "MeasurementFactors" -> (data["Transforms"]["MeasurementFactors"] /. rules),
    "WeightApplication" -> "IncludedInExpression",
    "SourceMomentumRouting" -> (data["Transforms"]["SourceMomentumRouting"] /. rules),
    "Poles" -> data["Poles"]|>;
  integral = IRDeclaredIntegral[Lookup[mappedRecords, "Variable"],
    Lookup[mappedRecords, "Domain"], mappedExpression,
    <|"VariableDimensions" -> Lookup[mappedRecords, "Dimension"],
      "Measure" -> mappedMeasure, "MeasureApplication" -> "IncludedInExpression"|>];
  validation = ValidateIRDeclaredIntegral[integral];
  If[FailureQ[validation], Return[validation]];
  transform = TransformEvidenceIR[{task[[1]], "PositivePhaseSpaceCompactification"},
    <|"Kind" -> "PositivePhaseSpaceCompactification", "Status" -> "Qualified",
      "SourceRepresentation" -> task, "TargetRepresentation" -> integral,
      "Substitution" -> rules, "Jacobian" -> jacobian,
      "Domain" -> <|"Status" -> "MappedWithSupport", "Source" -> records,
        "Target" -> mappedRecords, "SupportFactors" -> witnesses["SupportFactors"]|>,
      "Orientation" -> <|"Status" -> "Preserved", "Factor" -> IRScalar[1]|>,
      "BranchConditions" -> Flatten[Lookup[functions, "DomainConditions"], 1],
      "BoundaryTerms" -> <|"Status" -> "NotApplicable",
        "Reason" -> "Change of variables on matched truncated open domains; no IBP, endpoint evaluation, limit exchange or convergence claim."|>,
      "Provenance" -> <|"SourceTaskID" -> task[[1]],
        "Construction" -> "PositiveScalarMobiusCharts", "InverseCharts" -> functions|>,
      "Diagnostics" -> {}|>];
  validation = ValidateTransformEvidenceIR[transform];
  If[FailureQ[validation], Return[validation]];
  <|"SourceTask" -> task, "Charts" -> charts, "Integral" -> integral,
    "Variables" -> mappedRecords, "TargetWitnesses" -> witnesses,
    "CoordinateScales" -> DeleteDuplicates[scales], "TransformEvidence" -> transform,
    "ContributionIdentity" -> data["ContributionIdentity"],
    "CalculationTarget" -> data["CalculationTarget"]|>
];

BuildPhaseSpaceParameterization[task_IntegralTaskIR, charts_List] := Module[{data},
  data = phaseSpaceParameterData[task, charts];
  If[FailureQ[data], data,
    PhaseSpaceParameterizationIR[{task[[1]], "PositivePhaseSpaceCompactification"}, data]]
];
BuildPhaseSpaceParameterization[task_, charts_] :=
  phaseSpaceParameterFailure["InvalidPhaseSpaceParameterizationInput"];

(* Structural validation of an already-built parameterization. The source,
   target integral and retained transform evidence must agree, but validation
   never rebuilds the parameterization. *)
ValidatePhaseSpaceParameterizationIR[
  object:PhaseSpaceParameterizationIR[id_,data_Association]
] := Module[
  {required,source,integral,evidence,validated,scales},
  required={
    "SourceTask","Charts","Integral","Variables","TargetWitnesses",
    "CoordinateScales","TransformEvidence","ContributionIdentity",
    "CalculationTarget"
  };
  If[
    Sort[Keys[data]]=!=Sort[required],
    Return[
      phaseSpaceParameterFailure[
        "InvalidPhaseSpaceParameterizationIRData",
        <|
          "MissingKeys"->Complement[required,Keys[data]],
          "UnknownKeys"->Complement[Keys[data],required]
        |>
      ],
      Module
    ]
  ];

  source=data["SourceTask"];
  If[!MatchQ[source,_IntegralTaskIR],
    Return[phaseSpaceParameterFailure["PhaseSpaceSourceTaskRequired"],Module]
  ];
  validated=ValidateIntegralTaskIR[source];
  If[FailureQ[validated],Return[validated,Module]];

  integral=data["Integral"];
  validated=ValidateIRDeclaredIntegral[integral];
  If[FailureQ[validated],Return[validated,Module]];

  evidence=data["TransformEvidence"];
  validated=ValidateTransformEvidenceIR[evidence];
  If[FailureQ[validated],Return[validated,Module]];

  scales=data["CoordinateScales"];
  If[
    !ListQ[data["Charts"]] ||
      !AllTrue[data["Charts"],AssociationQ] ||
      !ListQ[data["Variables"]] ||
      !AllTrue[data["Variables"],AssociationQ] ||
      !AssociationQ[data["TargetWitnesses"]] ||
      !ListQ[scales] ||
      !AllTrue[
        scales,
        MatchQ[#,_IRScalarParameter] &&
          !FailureQ[ValidateIRScalarParameter[#]]&
      ] ||
      !SameQ[id,{source[[1]],"PositivePhaseSpaceCompactification"}] ||
      !SameQ[evidence[[2,"SourceRepresentation"]],source] ||
      !SameQ[evidence[[2,"TargetRepresentation"]],integral] ||
      !SameQ[
        data["ContributionIdentity"],
        source[[2,"ContributionIdentity"]]
      ] ||
      !SameQ[
        data["CalculationTarget"],
        source[[2,"CalculationTarget"]]
      ] ||
      !FreeQ[data,_Failure|$Failed|$Aborted],
    Return[
      phaseSpaceParameterFailure[
        "InconsistentPhaseSpaceParameterizationIR"
      ],
      Module
    ]
  ];

  object
];
ValidatePhaseSpaceParameterizationIR[_] :=
  phaseSpaceParameterFailure["InvalidPhaseSpaceParameterizationIR"];
