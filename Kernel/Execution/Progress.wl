(* Explicit diagnostic output, independent of mathematical values and stages.
   Each process owns its JSON-lines file; closing each append makes events
   visible while a native operation is still running. *)
ClearAll[executionLogEvent,executionLogSpan];
$executionLogDirectory=None;
$executionLogContext=<||>;
$executionLogSequence=0;
$executionLogParent=None;

executionLogEvent[event_String,details_Association:<||>] := Module[
  {path,record,stream,written,json},
  If[$executionLogDirectory===None,Return[Null,Module]];
  path=FileNameJoin[{$executionLogDirectory,"progress-"<>ToString[$ProcessID]<>".jsonl"}];
  record=Join[$executionLogContext,details,<|
    "Time"->DateString[{"ISODate","T","Hour",":","Minute",":","Second"}],
    "AbsoluteTime"->N[AbsoluteTime[]],"PID"->$ProcessID,"Event"->event|>];
  (* A value without a JSON form is written as its abbreviated input form. *)
  json=Quiet@ExportString[record,"RawJSON","Compact"->True];
  If[!StringQ[json],json=ExportString[Map[If[StringQ[#] || NumberQ[#] || BooleanQ[#],#,
    ToString[Short[InputForm[#],3]]]&,record],"RawJSON","Compact"->True]];
  AbortProtect[stream=Quiet@Check[OpenAppend[path,CharacterEncoding->"UTF-8"],$Failed]];
  If[!MatchQ[stream,_OutputStream],Return[Failure["ProgressLogOpenFailed",<|"Path"->path|>],Module]];
  written=WithCleanup[
    Quiet@Check[WriteString[stream,json,"\n"];True,False],
    Close[stream]];
  If[TrueQ[written],Null,Failure["ProgressLogWriteFailed",<|"Path"->path|>]]
];

SetAttributes[executionLogSpan,HoldAll];
executionLogSpan[operation_,details_,body_] := If[$executionLogDirectory===None,body,
 Module[{name=operation,data=details,id=++$executionLogSequence,
   parent=$executionLogParent,started=AbsoluteTime[],value,finished=False,aborted=False,event},
  data=Join[data,<|"Operation"->name,"Span"->id,"ParentSpan"->
    If[parent===None,Null,parent]|>];
  event=executionLogEvent["Started",data];If[FailureQ[event],Return[event,Module]];
  WithCleanup[
    CheckAbort[
      value=Block[{$executionLogParent=id},body];finished=True,
      aborted=True;
      event=AbortProtect[executionLogEvent["Aborted",Join[data,
        <|"ElapsedSeconds"->N[AbsoluteTime[]-started]|>]]];Abort[]],
    If[!aborted,event=AbortProtect[executionLogEvent[If[finished,"Returned","Unwound"],
      Join[data,<|"ElapsedSeconds"->N[AbsoluteTime[]-started]|>,
        If[finished,<|"Result"->Which[FailureQ[value],"Failure",value===None,"None",
          value===$Failed,"Failed",True,"Returned"]|>,<||>]]]]]];
  If[FailureQ[event],event,value]
 ]];
