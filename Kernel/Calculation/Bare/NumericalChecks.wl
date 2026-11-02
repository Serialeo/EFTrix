(* Explicit stage 07: independently integrate the assembled integrals, in groups
   formed from their parametrization alone, then compare the sum of all ordered-
   expansion coefficients with the sum of the analytic outcomes once, at the
   declared point. Each numerical group, each analytic outcome and the comparison
   are separate items. *)
ClearAll[bareNumericalInput,bareNumericalKey,bareNumericalKeys,bareNumericalPacket,bareNumericalSummary,
  bareNumericalReset,bareNumericalPublish,CheckBareNumericalResult];

bareNumericalKey[kind_String,group_Integer] := ToLowerCase[kind]<>"-"<>ToString[group];

bareNumericalInput[assembly_Association,analytic_Association,point_List,backend_Association,tolerance_Association] :=
 Module[{tasks=assembly["IntegralTasks"],groups,references},
  groups=<|"Integrals"->#,"Tasks"->tasks[[#]]|>&/@psdIntegralGroups[tasks,assembly["Request"]["OrderedLimits"],point];
  references=Function[outcome,If[outcome["Outcome"]["Kind"]==="Value",outcome["Outcome"]["Expression"],
    outcome["Outcome"]["Integral"]["Expression"]]]/@analytic["Outcomes"];
  Join[KeyTake[assembly,{"Request","Presentation"}],KeyTake[analytic,{"Definitions","Functions"}],
    <|"NumericalCheck"-><|"Point"->point,"Backend"->backend,"Tolerance"->tolerance|>,
      "Groups"->groups,"References"->references,"Items"-><||>,"Failures"-><||>|>]
];

bareNumericalKeys[data_Association,kind_String] := bareNumericalKey[kind,#]&/@Range[If[kind==="Numerical",Length[data["Groups"]],Length[data["References"]]]];

bareNumericalPacket[data_Association,{kind_String,g_Integer},seconds_] := Module[
  {config=data["NumericalCheck"],items=data["Items"],input},
  input=Switch[kind,
    "Numerical",<|"Tasks"->data["Groups"][[g]]["Tasks"],"Limits"->data["Request"]["OrderedLimits"],
      "Point"->config["Point"],"Backend"->config["Backend"]|>,
    "Reference",<|"Expression"->data["References"][[g]],"Functions"->data["Functions"],
      "Definitions"->data["Definitions"],"Limits"->data["Request"]["OrderedLimits"],"Point"->config["Point"],
      "Backend"->config["Backend"]|>,
    "Comparison",<|"Reference"->Lookup[Lookup[items,bareNumericalKeys[data,"Reference"]],"Result"],
      "Numerical"->Lookup[Lookup[items,bareNumericalKeys[data,"Numerical"]],"Result"],"Tolerance"->config["Tolerance"],
      "Accuracy"->KeyTake[config["Backend"],{"RelativeError","AbsoluteError"}]|>];
  <|"Kind"->kind,"Input"->input,"ItemTimeSeconds"->seconds|>
];

bareNumericalSummary[data_Association] := Module[{checks,rows},
  checks=Cases[KeyValueMap[If[StringStartsQ[#1,"comparison-"],#2["Result"],Nothing]&,data["Items"]],_Association];
  rows=Flatten[Lookup[checks,"Coefficients",{}],1];
  <|"Groups"->Length[data["Groups"]],"CompletedGroups"->Count[bareNumericalKeys[data,"Numerical"],key_/;KeyExistsQ[data["Items"],key]],"Sources"->Total[Length[#["Integrals"]]&/@data["Groups"]],
    "Compared"->Length[rows],"Passed"->Count[Lookup[rows,"Passed"],True],
    "RequestedAccuracyMet"->Count[Lookup[rows,"RequestedAccuracyMet"],True],
    "Complete"->(checks=!={}),
    "Agreement"->(checks=!={} && AllTrue[checks,TrueQ[#["Passed"]]&])|>
];

(* A new invocation replaces only stage 07. Explicitly supplied continuation
   data is already in memory before its item directory is rebuilt. *)
bareNumericalReset[directory_String] := Module[{paths,removed,items,log,failures},
  If[!DirectoryQ[directory],Return[Failure["ExistingStageDirectoryRequired",<|"Directory"->directory|>]]];
  items=FileNameJoin[{directory,"07-numerical-items"}];
  log=FileNameJoin[{directory,"log","07-numerical"}];
  failures=FileNameJoin[{directory,"failures","07-numerical"}];
  paths=Join[Select[FileNameJoin[{directory,#}]&/@{"07-numerical.wxf","07-numerical.html"},FileExistsQ],
    Select[{items,log,failures},DirectoryQ]];
  Do[removed=Quiet@Check[If[DirectoryQ[path],DeleteDirectory[path,DeleteContents->True],DeleteFile[path]];True,False];
    If[!TrueQ[removed],Return[Failure["StageOutputCleanupFailed",<|"Path"->path|>],Module]],{path,paths}];
  Do[If[!StringQ[Quiet@Check[CreateDirectory[path,CreateIntermediateDirectories->True],$Failed]],
    Return[Failure["StageDirectoryCreationFailed",<|"Directory"->path|>],Module]],{path,{items,log}}];
  <|"Items"->items,"Log"->log,"Failures"->failures|>
];

bareNumericalPublish[data_Association,directory_String,paths_Association] := Module[{written,links,upstream},
  written=bareStageItemWrite[FileNameJoin[{directory,"07-numerical.wxf"}],data];
  If[FailureQ[written],Return[written]];
  If[data["Summary"]["Complete"],written=bareStageRemoveDirectory[paths["Items"]];If[FailureQ[written],Return[written]]];
  upstream[name_] := If[FileExistsQ[FileNameJoin[{directory,name}]],name,None];
  written=WriteBareNumericalCheckReport[FileNameJoin[{directory,"07-numerical.html"}],data,
    "AssemblyReport"->upstream["02-assembly.html"],"InputReport"->upstream["06-outer.html"],"OverviewReport"->"index.html"];
  If[FailureQ[written],Return[written]];
  links=SortBy[Select[FileNameTake/@FileNames["*.html",directory],bareStageRank[FileBaseName[#]]=!=None&],
    bareStageRank[FileBaseName[#]]&];
  written=If[FileExistsQ[FileNameJoin[{directory,"index.html"}]],
    Quiet@Check[DeleteFile[FileNameJoin[{directory,"index.html"}]];Null,
      Failure["StageOutputCleanupFailed",<|"Path"->FileNameJoin[{directory,"index.html"}]|>]],Null];
  If[FailureQ[written],Return[written]];
  WriteCalculationReport[FileNameJoin[{directory,"index.html"}],data,
    "StageReports"->(<|"Title"->bareStageTitle[#],"URL"->#|>&/@links)]
];

Options[CheckBareNumericalResult]={"StageDirectory"->None,"ParallelWorkers"->2,"ItemTimeSeconds"->Infinity,
  "RelativeTolerance"->10^-5,"AbsoluteTolerance"->10^-10,"ErrorMultiplier"->5};
CheckBareNumericalResult[assembly_?(RecordQ["AssemblyStage"]),analytic_?(RecordQ["ExpansionStage"]),
    point_List,settings_Association,OptionsPattern[]] := Module[{backend,tolerance},
  If[!psdPoint[point],Return[Failure["InvalidPySecDecPoint",<|"Point"->point|>]]];
  backend=psdBackend[settings];If[FailureQ[backend],Return[backend]];
  tolerance=<|"RelativeTolerance"->OptionValue["RelativeTolerance"],"AbsoluteTolerance"->OptionValue["AbsoluteTolerance"],
    "ErrorMultiplier"->OptionValue["ErrorMultiplier"]|>;
  If[!AllTrue[Values[tolerance],NumberQ[#] && TrueQ[#>=0]&],
    Return[Failure["NonnegativeNumericalTolerancesRequired",<|"Tolerance"->tolerance|>]]];
  CheckBareNumericalResult[bareNumericalInput[assembly,analytic,point,backend,tolerance],
    "StageDirectory"->OptionValue["StageDirectory"],"ParallelWorkers"->OptionValue["ParallelWorkers"],
    "ItemTimeSeconds"->OptionValue["ItemTimeSeconds"]]
];

CheckBareNumericalResult[input_?(RecordQ["NumericalCheckStage"]),OptionsPattern[]] := Module[
  {data=Join[KeyDrop[input,"Summary"],<|"Failures"-><||>|>],directory=OptionValue["StageDirectory"],workers=OptionValue["ParallelWorkers"],
   seconds=OptionValue["ItemTimeSeconds"],paths=<||>,jobs,scheduled,ready,prepare,accept,enqueue,queue,written,outcome},
  If[!IntegerQ[workers] || workers<1,Return[Failure["PositiveParallelWorkerCountRequired",<|"ParallelWorkers"->workers|>]]];
  If[!(seconds===Infinity || (NumberQ[seconds] && seconds>0)),Return[Failure["PositiveItemTimeRequired",<|"ItemTimeSeconds"->seconds|>]]];
  If[directory=!=None && !StringQ[directory],Return[Failure["ExplicitStageDirectoryRequired",<||>]]];
  If[StringQ[directory],paths=bareNumericalReset[directory];If[FailureQ[paths],Return[paths]];
    written=WriteBareNumericalCheckResult[FileNameJoin[{directory,"07-numerical.wxf"}],data];If[FailureQ[written],Return[written]]];
  jobs=Select[Join[Table[{"Numerical",g},{g,Length[data["Groups"]]}],Table[{"Reference",k},{k,Length[data["References"]]}]],
    !KeyExistsQ[data["Items"],bareNumericalKey@@#]&];
  scheduled=bareNumericalKey@@#&/@jobs;
  ready[] := With[{key=bareNumericalKey["Comparison",1]},
    If[!MemberQ[scheduled,key] && !KeyExistsQ[data["Items"],key] &&
        AllTrue[Join[bareNumericalKeys[data,"Numerical"],bareNumericalKeys[data,"Reference"]],KeyExistsQ[data["Items"],#]&],
      {{"Comparison",1}},{}]];
  enqueue=Function[{index,accepted},With[{more=ready[]},scheduled=Join[scheduled,bareNumericalKey@@#&/@more];more]];
  jobs=Join[jobs,enqueue[0,Null]];
  prepare=Function[{index,item},Module[{event},
    event=executionLogEvent["ItemStarted",<|"Item"->bareNumericalKey@@item,"Group"->item[[2]]|>];
    If[FailureQ[event],event,Append[bareNumericalPacket[data,item,seconds],"Item"->item]]]];
  accept=Function[{index,packet},Module[{item=packet["Item"],key,value=packet["Result"],record,event},
    key=bareNumericalKey@@item;record=KeyDrop[packet,"Item"];
    If[FailureQ[value] || value===None,
      AssociateTo[data["Failures"],key->record];
      If[StringQ[directory],
        If[!DirectoryQ[paths["Failures"]] && !StringQ[Quiet@Check[CreateDirectory[paths["Failures"],CreateIntermediateDirectories->True],$Failed]],
          Return[Failure["StageDirectoryCreationFailed",<|"Directory"->paths["Failures"]|>],Module]];
        written=bareStageItemWrite[FileNameJoin[{paths["Failures"],key<>".wxf"}],
          <|"Item"->item,"Input"->bareNumericalPacket[data,item,seconds],"Result"->record|>];
        If[FailureQ[written],Return[written,Module]]],
      AssociateTo[data["Items"],key->record];
      If[StringQ[directory],written=bareStageItemWrite[FileNameJoin[{paths["Items"],"result-"<>key<>".wxf"}],<|"Key"->key,"Result"->record|>];
        If[FailureQ[written],Return[written,Module]]]];
    event=executionLogEvent[If[FailureQ[value] || value===None,"ItemFailed","ItemCompleted"],
      <|"Item"->key,"Group"->item[[2]],"Seconds"->packet["Seconds"]|>];event]];
  queue=If[jobs==={},Null,Block[{$executionLogDirectory=Lookup[paths,"Log",None],$executionLogContext=<|"Round"->"07-numerical"|>},
    executionRunBoundedQueue[jobs,Function[packet,Append[numericalCheckWork[packet],"Item"->packet["Item"]]],workers,
      prepare,accept,<|"Enqueue"->enqueue|>]]];
  data=Append[data,"Summary"->bareNumericalSummary[data]];
  outcome=Which[FailureQ[queue],Failure["NumericalCheckExecutionFailed",<|"Result"->data,"Cause"->queue|>],
    data["Failures"]=!=<||>,Failure["NumericalCheckItemsIncomplete",<|"Result"->data,"Failures"->data["Failures"]|>],
    True,data];
  If[StringQ[directory],written=bareNumericalPublish[data,directory,paths];
    If[FailureQ[written],Return[Failure["StageReportsIncomplete",<|"Result"->outcome,"Cause"->written|>]]]];
  outcome
];
CheckBareNumericalResult[___] := Failure["NumericalCheckInputsRequired",<||>];
