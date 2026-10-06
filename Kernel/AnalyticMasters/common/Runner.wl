(* This process owns one finite mathematical batch and all third-party state. *)
Begin["EFTrixAnalyticRunner`Private`"];
$analyticMastersDirectory=DirectoryName[DirectoryName[$InputFileName]];
Scan[Symbol["EFTrix`" <> #] &,
  Get[FileNameJoin[{$analyticMastersDirectory,"..","Mathematics","PublicSymbols.wl"}]]];
$ContextPath = {"EFTrix`", "System`"};
$HistoryLength=0;
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Execution","GeneratedSymbols.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Execution","Progress.wl"}]];
request = Import["request.wxf", "WXF"];
finish[value_, code_] := Module[{event},
  event=executionLogEvent["ProcessFinished",<|"ExitCode"->code|>];
  Export["result.wxf",If[FailureQ[event],event,value],"WXF"];
  Exit[If[FailureQ[event],1,code]]];
If[request===$Failed,finish[Failure["AnalyticRequestReadFailed",<||>],1]];
$executionLogDirectory=Lookup[request,"LogDirectory",None];
$executionLogContext=Join[Lookup[request,"LogContext",<||>],<|
  "RequestDirectory"->Directory[],"CallerPID"->Lookup[request,"CallerPID",Null],
  "CallerSpan"->Replace[Lookup[request,"CallerSpan",None],None->Null]|>];
logStarted=executionLogEvent["ProcessStarted",<||>];
If[FailureQ[logStarted],finish[logStarted,1]];
If[request["Version"] =!= ToString[$VersionNumber, InputForm],
  finish[Failure["WolframVersionMismatch", <|"Actual" -> $VersionNumber|>], 1]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Mathematics","Integrals","ScalarExpressions.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Mathematics","Integrals","Domains.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Mathematics","Integrals","PolynomialCoordinates.wl"}]];
Get[FileNameJoin[{$analyticMastersDirectory,"common","SpecialFunctions.wl"}]];
Get[FileNameJoin[{DirectoryName[$InputFileName],"..","..","Mathematics","Algebra","ScalarPredicates.wl"}]];
Get[FileNameJoin[{$analyticMastersDirectory,"symbolic","Symbolic.wl"}]];

completeQ[value_] := FreeQ[value, _Integrate | _Sum | _SeriesData | _Real |
  _MellinConvolve | _MellinTransform | _InverseMellinTransform |
  _Inactive | _DifferentialRoot | _InterpolatingFunction | _Failure | _Missing |
  $Failed | $Aborted | Undefined | Indeterminate | _DirectedInfinity];
analyticBatch[] := Module[{inputs=request["Inputs"],common=request["CommonInput"],values={},value,item,i},
  Do[
    item=Join[common,inputs[[i]],KeyTake[request,{"Version","Packages"}]];
    value=executionLogSpan["BatchItem",<|"Index"->i,"Count"->Length[inputs]|>,
      analyticOperation[item]];
    If[FailureQ[value],Return[Failure["AnalyticBatchFailed",<|
      "Index"->i,"Cause"->value,"Values"->values|>],Module]];
    AppendTo[values,value];item=.;value=.,{i,Length[inputs]}];
  values
];

(* Reset ambient assumptions for every member; mathematical conditions come
   only from its explicit input. No scientific result survives process exit. *)
analyticOperation[input_Association] := Block[{request=input,$Assumptions=True,
    $executionLogContext=Join[$executionLogContext,Lookup[input,"LogContext",<||>]]},
  executionLogSpan["AnalyticOperation",<|"RequestOperation"->input["Operation"]|>,Catch[Module[{value,failure},
    value=Switch[request["Operation"],
      "PrepareSymbolic",prepareSymbolic[request["Integral"]],
      "Symbolic",symbolicPreparedValue[request],
      "MellinBarnes",mellinBarnesSectorIntegrate[],
      "Batch",analyticBatch[],
      _,Failure["UnknownAnalyticOperation",<||>]];
    If[FailureQ[value],Return[value,Module]];
    failure=FirstCase[value,item_Failure:>item,None,{0,Infinity}];
    If[FailureQ[failure],Return[failure,Module]];
    If[value===$Failed || value===$Aborted,
      Return[Failure["AnalyticOperationFailed",<|"Cause"->value|>],Module]];
    (* Master-value operations require a completed analytic value. *)
    If[value=!=None && !MemberQ[{"Batch","PrepareSymbolic"},request["Operation"]] && !completeQ[value],
      Return[None,Module]];
    value
  ],operationTag]]
];
result=CheckAbort[analyticOperation[request],Failure["AnalyticBackendAborted",<||>]];
request=.;
End[];
EFTrixAnalyticRunner`Private`finish[EFTrixAnalyticRunner`Private`result,
  If[FailureQ[EFTrixAnalyticRunner`Private`result],1,0]];
