(* A full on-shell task to a coupled transverse rational/quadratic representation.
   This is an exact scalarization, not an angular integration or final answer.
   The current vector variables, domain and prescribed denominators remain explicit. *)
ClearAll[coupledTransverseData, BuildCoupledTransverseRepresentation,
  ValidateCoupledTransverseRepresentationIR];

coupledTransverseData[source : IntegralTaskIR[id_, data_Association]] := Module[
  {validated, integration, records, transverseRecords, vectors, parent, dimensions,
   parameterizations, selected, directions, rules, positions, spaces, metricFactors,
   metric, normalized, mathematics, sourceMeasure, measure, support, regulators,
   integral, check, context},
  validated = ValidateIntegralTaskIR[source];
  If[FailureQ[validated], Return[validated, Module]];
  integration = data["Integration"]; records = integration["Variables"];
  transverseRecords = Select[records, #["Role"] === "Transverse" &];
  If[Length[transverseRecords] < 2 ||
      ! AllTrue[transverseRecords, #["Domain"] === "Full" &] ||
      ! AllTrue[records, MemberQ[{"Plus", "Transverse"}, #["Role"]] &] ||
      integration["DeclaredSubintegrals"] =!= {},
    Return[coupledTransverseFailure["FullCoupledOnShellTransverseTaskRequired"], Module]];
  vectors = Lookup[transverseRecords, "Variable"];
  If[! AllTrue[vectors, MatchQ[#, IRMomentum[_, _IRAlgebraSpace]] &],
    Return[coupledTransverseFailure["CoupledTransverseMomentumVariablesRequired"], Module]];
  parent = First[vectors][[2]];
  dimensions = DeleteDuplicates[Lookup[transverseRecords, "Dimension"]];
  If[Length[dimensions] =!= 1 || ! AllTrue[vectors, SameQ[#[[2]], parent] &] ||
      ! TrueQ[Lookup[algebraSpaceData[parent], "Symmetric", False]],
    Return[coupledTransverseFailure["CommonSymmetricTransverseGeometryRequired"], Module]];
  parameterizations = integration["OnShellParameterization"];
  selected = Table[Select[parameterizations,
    Lookup[#, "TransverseVariable", None] === vector &], {vector, vectors}];
  If[! AllTrue[selected, Length[#] === 1 &],
    Return[coupledTransverseFailure["UniqueTransverseParameterizationsRequired"], Module]];
  directions = DeleteDuplicates@Cases[Lookup[First /@ selected, "MomentumRule"],
    m : IRMomentum[_IRLightConeDirection, parent] :> m, Infinity];
  If[Length[directions] =!= 2,
    Return[coupledTransverseFailure["TwoDeclaredLightConeDirectionsRequired"], Module]];
  (* Scope orthogonality to this parent space. Do not rewrite an unrelated
     bilinear product merely because it happens to reuse vector labels. *)
  rules = Flatten[Table[With[{v = vector, d = direction, s = parent}, {
    HoldPattern[IRScalarProduct[s, v, d]] -> IRScalar[0],
    HoldPattern[IRScalarProduct[s, d, v]] -> IRScalar[0]}],
    {vector, vectors}, {direction, directions}]];
  positions = DeleteDuplicates@Cases[data["Expression"],
    p : IRExternalVector[_, _IRAlgebraSpace, _Association] :> p, Infinity];
  positions = Select[positions, Lookup[#[[3]], "GeometricRole", None] === "Position" &];
  If[positions === {} || AnyTrue[positions, FailureQ[ValidateIRExternalVector[#]] &],
    Return[coupledTransverseFailure["DeclaredCoupledFourierPositionRequired"], Module]];
  spaces = DeleteDuplicates[#[[2]] & /@ positions];
  metricFactors = DeleteDuplicates[Lookup[#[[2]], "EuclideanNormFactor", None] & /@ spaces];
  If[Length[metricFactors] =!= 1 ||
      ! MemberQ[{IRScalar[-1], IRScalar[1]}, First[metricFactors]] ||
      ! AllTrue[spaces, Lookup[#[[2]], "ParentSpace", None] === parent &] ||
      ! AllTrue[positions, Lookup[#[[3]], "Domain", None] === Reals &],
    Return[coupledTransverseFailure["DeclaredEuclideanCoupledPositionGeometryRequired"], Module]];
  metric = First[metricFactors];
  normalized = transverseScalarNormalize[data["Expression"], vectors, directions, parent, rules];
  If[FailureQ[normalized], Return[normalized, Module]];
  mathematics = coupledTransverseRationalData[normalized, vectors, parent, metric];
  If[FailureQ[mathematics], Return[mathematics, Module]];
  sourceMeasure = integration["Measure"];
  measure = transverseScalarNormalize[sourceMeasure, vectors, directions, parent, rules];
  If[FailureQ[measure], Return[measure, Module]];
  support = transverseScalarNormalize[#, vectors, directions, parent, rules] & /@
    integration["SupportFactors"];
  check = SelectFirst[support, FailureQ, None];
  If[FailureQ[check], Return[check, Module]];
  regulators=transverseScalarNormalize[#,vectors,directions,parent,rules]&/@data["Regulators"]["Factors"];
  check=SelectFirst[regulators,FailureQ,None];If[FailureQ[check],Return[check]];
  integral = IRDeclaredIntegral[Lookup[records, "Variable"], Lookup[records, "Domain"],
    mathematics["Expression"], <|"VariableDimensions" -> Lookup[records, "Dimension"],
      "Measure" -> measure, "MeasureApplication" -> "IncludedInExpression"|>];
  check = ValidateIRDeclaredIntegral[integral];
  If[FailureQ[check], Return[check, Module]];
  context=integralParameterContext[integralTaskMathematicalInput[source,bareEvaluationSourceBinding[source]],{}];
  If[FailureQ[context],Return[context]];
  Join[context,
    <|"Integral"->integral,"Variables"->records,"TransverseVariables"->vectors,
      "TransverseDimension"->First[dimensions],"Mathematics"->KeyDrop[mathematics,"Expression"],
      "SupportFactors"->support,"RegulatorFactors"->regulators|>]

];

BuildCoupledTransverseRepresentation[source_IntegralTaskIR] := Module[{data},
  data = coupledTransverseData[source];
  If[FailureQ[data], data,
    CoupledTransverseRepresentationIR[{source[[1]], "CoupledTransverseScalarization"}, data]]
];
BuildCoupledTransverseRepresentation[_] := coupledTransverseFailure["InvalidCoupledTransverseTask"];

ValidateCoupledTransverseRepresentationIR[object:CoupledTransverseRepresentationIR[_,data_Association]] := Module[{valid},
  If[!integralParameterContextQ[data] ||
      !ContainsAll[Keys[data],{"Integral","Variables","TransverseVariables","TransverseDimension",
        "Mathematics","SupportFactors","RegulatorFactors"}] ||
      !AllTrue[Lookup[data,{"Variables","TransverseVariables","SupportFactors","RegulatorFactors"}],ListQ] ||
      !AllTrue[data["Variables"],AssociationQ] || !AssociationQ[data["Mathematics"]] ||
      !FreeQ[data,_Failure|_Missing|$Failed|$Aborted],
    Return[coupledTransverseFailure["InvalidCoupledTransverseRepresentationIRData"]]];
  valid=ValidateIRDeclaredIntegral[data["Integral"]];If[FailureQ[valid],Return[valid]];
  If[data["Integral"][[1]]=!=Lookup[data["Variables"],"Variable"] ||
      data["Integral"][[2]]=!=Lookup[data["Variables"],"Domain"],
    Return[coupledTransverseFailure["CoupledCoordinateDomainMismatch"]]];
  object
];
ValidateCoupledTransverseRepresentationIR[_] := coupledTransverseFailure["InvalidCoupledTransverseRepresentationIR"];

integralPipelineContract[BuildCoupledTransverseRepresentation] = {{IntegralTaskIR},CoupledTransverseRepresentationIR,0};
