(* This process owns one finite mathematical batch and all third-party state. *)
Begin["EFTrixAnalyticRunner`Private`"];
$analyticMastersDirectory=DirectoryName[DirectoryName[$InputFileName]];
$ContextPath = {"System`"};
$HistoryLength=0;
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Execution","Progress.wl"}]];
request = Import["request.wxf", "WXF"];
finish[value_, code_] := Module[{event},
  event=executionLogEvent["ProcessFinished",<|"ExitCode"->code|>];
  Export["result.wxf",If[FailureQ[event],event,value],"WXF"];
  Exit[If[FailureQ[event],1,code]]];
If[! AssociationQ[request], finish[Failure["InvalidAnalyticRequest", <||>], 1]];
$executionLogDirectory=Lookup[request,"LogDirectory",None];
$executionLogContext=Join[Lookup[request,"LogContext",<||>],<|
  "RequestDirectory"->Directory[],"CallerPID"->Lookup[request,"CallerPID",Null],
  "CallerSpan"->Replace[Lookup[request,"CallerSpan",None],None->Null]|>];
logStarted=executionLogEvent["ProcessStarted",<||>];
If[FailureQ[logStarted],finish[logStarted,1]];
If[request["Version"] =!= ToString[$VersionNumber, InputForm],
  finish[Failure["WolframVersionMismatch", <|"Actual" -> $VersionNumber|>], 1]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Mathematics","Integrals","Bindings.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Mathematics","Integrals","RealDomains.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Mathematics","Integrals","QuadraticDomains.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Mathematics","Integrals","ScalarDilation.wl"}]];
Get[FileNameJoin[{$analyticMastersDirectory,"common","SpecialFunctions.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Mathematics","Algebra","ZeroTest.wl"}]];
Get[FileNameJoin[{$analyticMastersDirectory,"common","Expansion.wl"}]];
realCells=<||>;
Get[FileNameJoin[{$analyticMastersDirectory,"symbolic","Symbolic.wl"}]];

completeQ[value_] := FreeQ[value, _Integrate | _Sum | _SeriesData | _Real |
  _MellinConvolve | _MellinTransform | _InverseMellinTransform |
  _Inactive | _DifferentialRoot | _InterpolatingFunction | _Failure | _Missing |
  $Failed | $Aborted | Undefined | Indeterminate | _DirectedInfinity];
analyticBatch[evaluate_] := Module[{inputs=request["Inputs"],common=request["CommonInput"],values={},value,item,i},
  If[!ListQ[inputs] || !AssociationQ[common] || !AllTrue[inputs,AssociationQ],
    Return[Failure["InvalidAnalyticBatch",<||>]]];
  Do[
    item=Join[common,inputs[[i]],KeyTake[request,{"Version","Packages"}]];
    value=executionLogSpan["BatchItem",<|"Index"->i,"Count"->Length[inputs]|>,
      analyticOperation[item,evaluate]];
    If[FailureQ[value],Return[Failure["AnalyticBatchFailed",<|
      "Index"->i,"Cause"->value,"Values"->values|>],Module]];
    AppendTo[values,value];item=.;value=.,{i,Length[inputs]}];
  values
];

differentialOperation[operation_String,evaluate_] := Module[{},
  If[!TrueQ[differentialOperationsLoaded],
    Get[FileNameJoin[{$analyticMastersDirectory,"differential","Differential.wl"}]];
    differentialOperationsLoaded=True];
  Switch[operation,"DifferentialEquations",solveDifferential[evaluate],
    "BoundaryDifferentialEquations",boundaryDifferential[evaluate],
    "InvariantMomentumIntegral",invariantMomentumIntegral[evaluate],
    "CutIntegral",differentialCutIntegral[evaluate],
    "RieszCutIntegral",differentialRieszCutIntegral[evaluate]]
];

(* Reset ambient assumptions for every member; mathematical conditions come
   only from its explicit input. No scientific result survives process exit. *)
analyticOperation[input_Association,evaluate_] := Block[{request=input,$Assumptions=True,
    $executionLogContext=Join[$executionLogContext,Lookup[input,"LogContext",<||>]]},
  executionLogSpan["AnalyticOperation",<|"RequestOperation"->input["Operation"]|>,Catch[Module[{value,failure},
    value=Switch[request["Operation"],
      "Integrate",scalarIntegrate[request["Expression"],request["Coordinates"],
        request["Domains"],request["Conditions"],evaluate],
      "CutIntegral",differentialOperation["CutIntegral",evaluate],
      "RieszCutIntegral",differentialOperation["RieszCutIntegral",evaluate],
      "DifferentialEquations",differentialOperation["DifferentialEquations",evaluate],
      "BoundaryDifferentialEquations",differentialOperation["BoundaryDifferentialEquations",evaluate],
      "InvariantMomentumIntegral",differentialOperation["InvariantMomentumIntegral",evaluate],
      "PrepareSymbolic",prepareSymbolic[request["Integral"]],
      "Symbolic",symbolicPreparedValue[request],
      "MellinBarnes",mellinBarnesSectorIntegrate[],
      "Batch",analyticBatch[evaluate],
      "RegulatorExpansion",regulatorExpansion[request["Expression"],request["Entries"],
        request["Orders"],hypergeometricExpansion],
      _,Failure["UnknownAnalyticOperation",<||>]];
    If[FailureQ[value],Return[value,Module]];
    failure=FirstCase[value,item_Failure:>item,None,{0,Infinity}];
    If[FailureQ[failure],Return[failure,Module]];
    If[value===$Failed || value===$Aborted,
      Return[Failure["AnalyticOperationFailed",<|"Cause"->value|>],Module]];
    (* Scalar integration returns its actual expression, including inactive
       residual integrals. The adapter carries them as declared remainders;
       master-value operations still require a completed analytic value. *)
    If[value=!=None && !MemberQ[{"Batch","Integrate","PrepareSymbolic","RegulatorExpansion"},request["Operation"]] && !completeQ[value],
      Return[None,Module]];
    value
  ],operationTag]]
];
result=analyticWithExactOperations[Function[evaluate,
  CheckAbort[analyticOperation[request,evaluate],Failure["AnalyticBackendAborted",<||>]]]];
request=.;
End[];
EFTrixAnalyticRunner`Private`finish[EFTrixAnalyticRunner`Private`result,
  If[FailureQ[EFTrixAnalyticRunner`Private`result],1,0]];
