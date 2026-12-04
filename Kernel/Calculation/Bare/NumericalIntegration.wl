(* Explicit stage 07, a branch of stage 02: integrate the integrals I_k of
   stage 02 numerically with pySecDec at a declared point, in the declared
   ordered limits, in groups formed from their parametrization alone. Each
   numerical group is one item; once every group is complete, the
   coefficients of their sum are the numerical ordered expansion of the bare
   contribution. No result of stages 03-06 enters. *)
ClearAll[bareNumericalInput,bareNumericalKey,bareNumericalKeys,bareNumericalWork,bareNumericalCoefficients,
  bareNumericalSummary,bareNumericalStart,bareNumericalPublish,IntegrateBareNumerically];

bareNumericalKey[g_Integer] := "numerical-"<>ToString[g];
bareNumericalKeys[data_Association] := bareNumericalKey/@Range[Length[data["Groups"]]];

bareNumericalInput[assembly_Association,point_List,backend_Association] := Module[{integrals=assembly["Integrals"]},
  Join[KeyTake[assembly,{"Request","Presentation"}],
    <|"NumericalIntegration"-><|"Point"->point,"Backend"->backend|>,
      "Groups"->(<|"IntegralNumbers"->#,"Integrals"->integrals[[#]]|>&/@
        psdIntegralGroups[integrals,assembly["Request"]["OrderedLimits"],point]),
      "Items"-><||>,"Failures"-><||>|>]
];

(* One numerical group. Every outcome, including a failure, is a packet, so
   one group cannot stop the others in the execution queue. No files are
   read here. *)
(* Ship the function body: mathematical workers do not load this stage driver.
   Sending a call of its helper would return unevaluated and run the item on
   the controller when its response is received. *)
bareNumericalWork = Function[packet,Module[{seconds,value,input=packet["Input"]},
  {seconds,value}=AbsoluteTiming[CheckAbort[TimeConstrained[
    EvaluatePySecDecIntegral[input["Integrals"],input["Limits"],input["Point"],input["Backend"]],
    packet["ItemTimeSeconds"],Failure["NumericalItemTimedOut",<|"Seconds"->packet["ItemTimeSeconds"]|>]],
    Failure["NumericalItemAborted",<||>]]];
  <|"Result"->value,"Seconds"->seconds,"Group"->packet["Group"]|>
]];

(* The coefficients of the sum of all groups, or None while a group is
   missing. *)
bareNumericalCoefficients[data_Association] :=
  If[!AllTrue[bareNumericalKeys[data],KeyExistsQ[data["Items"],#]&],None,
    numericalExpansionTotal[#["Result"]["OrderedExpansion"]&/@Lookup[data["Items"],bareNumericalKeys[data]]]];

(* An error estimate within RelativeError times the scale of its coefficient
   meets the integration target. *)
bareNumericalSummary[data_Association] := With[{coefficients=bareNumericalCoefficients[data],
    target=data["NumericalIntegration"]["Backend"]["RelativeError"]},
  <|"Integrals"->Total[Length[#["IntegralNumbers"]]&/@data["Groups"]],"Groups"->Length[data["Groups"]],
    "CompletedGroups"->Count[bareNumericalKeys[data],key_/;KeyExistsQ[data["Items"],key]],
    "Complete"->coefficients=!=None,
    "Coefficients"->If[coefficients===None,0,Length[coefficients]],
    "RequestedAccuracyMet"->If[coefficients===None,0,
      Count[Values[coefficients],c_/;TrueQ[c["Error"]<=target c["Scale"]]]]|>
];

(* A new invocation writes stage 07 again; it supersedes 08 and leaves 01-06
   as they are. Its stage file holds every completed item supplied with it, so
   the item directory it supersedes is replaced only after that file exists;
   the failures of the earlier invocation are retried and removed with it.
   The external jobs work in a directory of the stage, emptied first of the
   workspaces an interrupted invocation left, instead of the system temporary
   directory, which may be held in memory. *)
bareNumericalStart[directory_String,data_Association] := Module[{items,log,failures,jobs,written},
  If[!DirectoryQ[directory],Return[Failure["ExistingStageDirectoryRequired",<|"Directory"->directory|>]]];
  items=FileNameJoin[{directory,"07-numerical-items"}];
  log=FileNameJoin[{directory,"log","07-numerical"}];
  failures=FileNameJoin[{directory,"failures","07-numerical"}];
  jobs=FileNameJoin[{directory,"07-numerical-jobs"}];
  written=WriteBareNumericalResult[FileNameJoin[{directory,"07-numerical.wxf"}],data];
  If[FailureQ[written],Return[written]];
  written=bareStageSupersede[directory,"07-numerical",True];If[FailureQ[written],Return[written]];
  Do[written=bareStageRemoveDirectory[path];If[FailureQ[written],Return[written,Module]],{path,{failures,jobs}}];
  Do[If[!DirectoryQ[path] && !StringQ[Quiet@Check[CreateDirectory[path,CreateIntermediateDirectories->True],$Failed]],
    Return[Failure["StageDirectoryCreationFailed",<|"Directory"->path|>],Module]],{path,{items,log,jobs}}];
  <|"Items"->items,"Log"->log,"Failures"->failures,"Jobs"->jobs|>
];

(* The stage file holds every completed item; it supersedes the item records,
   and the job workspaces are removed with them. *)
bareNumericalPublish[data_Association,directory_String,paths_Association] := Module[{written,links},
  written=WriteBareNumericalResult[FileNameJoin[{directory,"07-numerical.wxf"}],data];
  If[FailureQ[written],Return[written]];
  Do[written=bareStageRemoveDirectory[path];If[FailureQ[written],Return[written,Module]],{path,Lookup[paths,{"Items","Jobs"}]}];
  written=WriteBareNumericalReport[FileNameJoin[{directory,"07-numerical.html"}],data,
    "InputReport"->If[FileExistsQ[FileNameJoin[{directory,"02-assembly.html"}]],"02-assembly.html",None],
    "OverviewReport"->"index.html"];
  If[FailureQ[written],Return[written]];
  links=SortBy[Select[FileNameTake/@FileNames["*.html",directory],bareStageRank[FileBaseName[#]]=!=None&],
    bareStageRank[FileBaseName[#]]&];
  WriteCalculationReport[FileNameJoin[{directory,"index.html"}],data,
    "StageReports"->(<|"Title"->bareStageTitle[#],"URL"->#|>&/@links)]
];

Options[IntegrateBareNumerically]={"StageDirectory"->None,"ParallelWorkers"->2,"ItemTimeSeconds"->Infinity};
IntegrateBareNumerically[assembly_?(RecordQ["AssemblyStage"]),point_List,settings_Association,OptionsPattern[]] :=
 Module[{backend},
  If[!psdPoint[point],Return[Failure["InvalidPySecDecPoint",<|"Point"->point|>]]];
  backend=psdBackend[settings];If[FailureQ[backend],Return[backend]];
  IntegrateBareNumerically[bareNumericalInput[assembly,point,backend],
    "StageDirectory"->OptionValue["StageDirectory"],"ParallelWorkers"->OptionValue["ParallelWorkers"],
    "ItemTimeSeconds"->OptionValue["ItemTimeSeconds"]]
];

IntegrateBareNumerically[input_?(RecordQ["NumericalStage"]),OptionsPattern[]] := Module[
  {data=Join[KeyDrop[input,"Summary"],<|"Failures"-><||>|>],directory=OptionValue["StageDirectory"],workers=OptionValue["ParallelWorkers"],
   seconds=OptionValue["ItemTimeSeconds"],paths=<||>,jobs,prepare,accept,queue,written,outcome},
  If[!IntegerQ[workers] || workers<1,Return[Failure["PositiveParallelWorkerCountRequired",<|"ParallelWorkers"->workers|>]]];
  If[!(seconds===Infinity || (NumberQ[seconds] && seconds>0)),Return[Failure["PositiveItemTimeRequired",<|"ItemTimeSeconds"->seconds|>]]];
  If[directory=!=None && !StringQ[directory],Return[Failure["ExplicitStageDirectoryRequired",<||>]]];
  If[StringQ[directory],paths=bareNumericalStart[directory,data];If[FailureQ[paths],Return[paths]];
    data[["NumericalIntegration","Backend","JobDirectory"]]=paths["Jobs"]];
  jobs=Select[Range[Length[data["Groups"]]],!KeyExistsQ[data["Items"],bareNumericalKey[#]]&];
  prepare=Function[{index,g},Module[{event},
    event=executionLogEvent["ItemStarted",<|"Item"->bareNumericalKey[g]|>];
    If[FailureQ[event],event,<|"Group"->g,"ItemTimeSeconds"->seconds,
      "Input"-><|"Integrals"->data["Groups"][[g]]["Integrals"],"Limits"->data["Request"]["OrderedLimits"],
        "Point"->data["NumericalIntegration"]["Point"],"Backend"->data["NumericalIntegration"]["Backend"]|>|>]]];
  accept=Function[{index,packet},Module[{key=bareNumericalKey[packet["Group"]],value=packet["Result"],
      record=KeyTake[packet,{"Result","Seconds"}],failed,event},
    failed=FailureQ[value] || value===None;
    If[failed,
      AssociateTo[data["Failures"],key->record];
      If[StringQ[directory],
        If[!DirectoryQ[paths["Failures"]] && !StringQ[Quiet@Check[CreateDirectory[paths["Failures"],CreateIntermediateDirectories->True],$Failed]],
          Return[Failure["StageDirectoryCreationFailed",<|"Directory"->paths["Failures"]|>],Module]];
        written=bareStageItemWrite[FileNameJoin[{paths["Failures"],key<>".wxf"}],
          <|"Group"->data["Groups"][[packet["Group"]]],"Result"->record|>];
        If[FailureQ[written],Return[written,Module]]],
      AssociateTo[data["Items"],key->record];
      If[StringQ[directory],written=bareStageItemWrite[FileNameJoin[{paths["Items"],"result-"<>key<>".wxf"}],<|"Key"->key,"Result"->record|>];
        If[FailureQ[written],Return[written,Module]]]];
    event=executionLogEvent[If[failed,"ItemFailed","ItemCompleted"],<|"Item"->key,"Seconds"->packet["Seconds"]|>];event]];
  queue=If[jobs==={},Null,Block[{$executionLogDirectory=Lookup[paths,"Log",None],$executionLogContext=<|"Round"->"07-numerical"|>},
    executionRunBoundedQueue[jobs,bareNumericalWork,workers,prepare,accept]]];
  data=Append[data,"Summary"->bareNumericalSummary[data]];
  outcome=Which[FailureQ[queue],Failure["NumericalIntegrationExecutionFailed",<|"Result"->data,"Cause"->queue|>],
    data["Failures"]=!=<||>,Failure["NumericalItemsIncomplete",<|"Result"->data,"Failures"->data["Failures"]|>],
    True,data];
  If[StringQ[directory],written=bareNumericalPublish[data,directory,paths];
    If[FailureQ[written],Return[Failure["StageReportsIncomplete",<|"Result"->outcome,"Cause"->written|>]]]];
  outcome
];
IntegrateBareNumerically[___] := Failure["NumericalIntegrationInputsRequired",<||>];
