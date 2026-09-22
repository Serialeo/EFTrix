(* Positive light-cone coordinates; the density and current domain factors
   are mapped once with the same chart and Jacobian. *)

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

phaseSpaceParameterData[data_Association, charts_List] := Module[
  {validation, integration, records, plusRecords, sourceVariables,
   targets, scales, declarations, groups, evidence, functions, rules,
   jacobian, mappedRecords, mappedMeasure, mappedExpression, integral,
   context, chart, unbound},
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
        _IRBoundExpression |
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
      data["Regulators"]["Factors"], data["MeasurementFactors"]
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
      ! AllTrue[targets, FreeQ[data, #] &],
    Return[phaseSpaceParameterFailure["PhaseSpaceParameterCaptureOrInvalidSymbol"]]];
  scales = Lookup[charts, "Scale"];
  If[! AllTrue[scales, MatchQ[#, _IRScalarParameter] &&
      ! FailureQ[ValidateIRScalarParameter[#]] &],
    Return[phaseSpaceParameterFailure["DeclaredCoordinateScalesRequired"]]];
  declarations = Join[Cases[data["Parameters"], p_IRScalarParameter :> p, Infinity], scales];
  groups = GatherBy[declarations, First];
  If[AnyTrue[groups, Length[DeleteDuplicates[#]] > 1 &],
    Return[phaseSpaceParameterFailure["ConflictingCoordinateScaleDeclarations"]]];
  evidence = integralMathematicalTransformEvidence[data["SourceBinding"]["ID"],integration,
    data["ConstraintReduction"],KeyTake[data,{"MomentumBases"}],
    KeyTake[data,{"SourceMomentumRouting","MeasurementFactors"}]];
  If[FailureQ[evidence], Return[evidence]];
  If[AnyTrue[evidence, FailureQ[#] || #[[2, "Status"]] =!= "Qualified" &],
    Return[phaseSpaceParameterFailure["UnqualifiedSourcePhaseSpaceEvidence",
      <|"Evidence" -> evidence|>]]];
  evidence=.;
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
  integral = IRDeclaredIntegral[Lookup[mappedRecords, "Variable"],
    Lookup[mappedRecords, "Domain"], mappedExpression,
    <|"VariableDimensions" -> Lookup[mappedRecords, "Dimension"],
      "Measure" -> mappedMeasure, "MeasureApplication" -> "IncludedInExpression"|>];
  validation = ValidateIRDeclaredIntegral[integral];
  If[FailureQ[validation], Return[validation]];
  context=integralParameterContext[data,DeleteDuplicates[scales]];
  If[FailureQ[context],Return[context]];
  Join[context,<|"Integral"->integral,"Variables"->mappedRecords,
    "OnShellParameterization"->(integration["OnShellParameterization"]/.rules),
    "SupportFactors"->(integration["SupportFactors"]/.rules),
    "RegulatorFactors"->(data["Regulators"]["Factors"]/.rules)|>]
];

BuildPhaseSpaceParameterization[task_IntegralTaskIR, charts_List] := Module[{data,valid},
  valid=ValidateIntegralTaskIR[task];If[FailureQ[valid],Return[valid]];
  data = phaseSpaceParameterData[integralTaskMathematicalInput[task,bareEvaluationSourceBinding[task]], charts];
  If[FailureQ[data], data,
    PhaseSpaceParameterizationIR[{task[[1]], "PositivePhaseSpaceCompactification"}, data]]
];
BuildPhaseSpaceParameterization[task_, charts_] :=
  phaseSpaceParameterFailure["InvalidPhaseSpaceParameterizationInput"];

(* Validate the current representation only; chart identities were proved
   when the constructor consumed the task. *)
ValidatePhaseSpaceParameterizationIR[object:PhaseSpaceParameterizationIR[_,data_Association]] := Module[{valid},
  If[!integralParameterContextQ[data] ||
      !ContainsAll[Keys[data],{"Integral","Variables","OnShellParameterization","SupportFactors","RegulatorFactors"}] ||
      !AllTrue[Lookup[data,{"Variables","OnShellParameterization","SupportFactors","RegulatorFactors"}],ListQ] ||
      !AllTrue[data["Variables"],AssociationQ] || !FreeQ[data,_Failure|_Missing|$Failed|$Aborted],
    Return[phaseSpaceParameterFailure["InvalidPhaseSpaceParameterizationIRData"]]];
  valid=ValidateIRDeclaredIntegral[data["Integral"]];If[FailureQ[valid],Return[valid]];
  If[data["Integral"][[1]]=!=Lookup[data["Variables"],"Variable"] ||
      data["Integral"][[2]]=!=Lookup[data["Variables"],"Domain"],
    Return[phaseSpaceParameterFailure["PhaseSpaceCoordinateDomainMismatch"]]];
  object
];
ValidatePhaseSpaceParameterizationIR[_] := phaseSpaceParameterFailure["InvalidPhaseSpaceParameterizationIR"];

integralPipelineContract[BuildPhaseSpaceParameterization] = {{IntegralTaskIR},PhaseSpaceParameterizationIR,1};
