(* Items of the round in progress. Each completed item writes only its own new
   result as soon as it is accepted: a completed source outcome, or a shared
   collection item's result under that item's identity. Prepared work is not
   written. A stage directory is read only when it is explicitly supplied for
   continuation: its latest stage file and the items of later rounds form the
   current stage result, the collection item results offered by identity. *)
ClearAll[bareStageItemLabel,bareStageItemWrite,bareStageItemRecorder,bareStageAssemblyRecorder,
  stageItemReference,bareStageItemReference,bareStageItemPayload,bareStageRecordCollection,
  bareStageRank,bareStageItemsRank,bareStageLatest,bareStageRead,bareStageReadItems,bareStageFold,
  bareStageOfferResults,bareStageCoverage,bareStageCompleteCollection,
  ReadBareCalculationStages];

(* Items are named by the integrals I_k of the stage reports. *)
bareStageItemLabel[labels_Association,sources_List] := Module[{numbers},
  numbers=Sort@DeleteDuplicates@Lookup[labels,integralSourceIDs[sources]];
  Which[Length[numbers]<=4,"I"<>StringRiffle[ToString/@numbers,"+I"],
    True,
    "I"<>ToString[FirstArgument[numbers]]<>"+"<>ToString[Length[numbers]-1]<>"more"]];

bareStageItemWrite[path_String,value_] := Module[{written},
  written=stageWriteFile[path,value,"WXF"];
  If[FailureQ[written],Failure["StageItemRecordFailed",<|"Path"->path,"Cause"->written|>],Null]];

(* A continuation indexes each collection item's identity without importing
   its mathematical payload. The writer's uncompressed WXF record starts
   with <|"Key" -> identity, "Result" -> ...|>; the identity's WXF string
   length starts at byte 11. These references live only in the continuing process.
   A requested item is decoded once, when its input is ready to consume it. *)
bareStageItemReference[path_String] := Module[{stream,bytes,length=0,shift=0,byte},
  stream=Quiet@Check[OpenRead[path,BinaryFormat->True],$Failed];
  If[stream===$Failed,Return[Failure["StageItemReadFailed",<|"Path"->path|>]]];
  bytes=WithCleanup[Quiet@Check[SetStreamPosition[stream,11];
      While[IntegerQ[byte=BinaryRead[stream,"Byte"]],
        length+=BitShiftLeft[BitAnd[byte,127],shift];
        If[byte<128,Break[]];shift+=7];
      If[!IntegerQ[byte],$Failed,BinaryReadList[stream,"Byte",length]],$Failed],Close[stream]];
  If[!ListQ[bytes] || Length[bytes]=!=length,
    Failure["StageItemReadFailed",<|"Path"->path|>],
    FromCharacterCode[bytes]->stageItemReference[ExpandFileName[path]]]
];

bareStageItemPayload[stageItemReference[path_String]] :=
  With[{record=stageReadResult[path,"StageItem"]},If[FailureQ[record],record,record["Result"]]];
bareStageItemPayload[value_] := value;

integralItemRestoreResult[input_,stageItemReference[path_String],rules_List] :=
  With[{canonical=bareStageItemPayload[stageItemReference[path]]},
    If[FailureQ[canonical],canonical,integralItemRestoreResult[input,canonical,rules]]];

bareStageRecordCollection[path_String,key_String,result_] :=
  bareStageItemWrite[path,<|"Key"->key,"Result"->result|>];
bareStageRecordCollection[path_String,key_String,stageItemReference[source_String]] :=
  If[ExpandFileName[path]===source,Null,
    With[{record=stageReadResult[source,"StageItem"]},
      If[FailureQ[record],record,bareStageItemWrite[path,record]]]];


(* The recorder of one round. Completed sources are named by their
   integrals, collection item results by their identity. Failures of this
   round are written to the failure directory by their index. *)
bareStageItemRecorder[directory_String,failures_String,labels_Association,round_String] := <|
  "Label"->Function[sources,bareStageItemLabel[labels,sources]],
  "SourceCompleted"->Function[{sources,value},bareStageItemWrite[
    FileNameJoin[{directory,bareStageItemLabel[labels,sources]<>".wxf"}],<|"Replaces"->sources,"Value"->value|>]],
  "CollectionItem"->Function[{key,result},bareStageRecordCollection[
    FileNameJoin[{directory,"result-"<>StringTake[key,UpTo[32]]<>".wxf"}],key,result]],
  "ItemFailed"->Function[{n,entry},If[!DirectoryQ[failures] && !StringQ[Quiet@Check[CreateDirectory[failures],$Failed]],
    Failure["StageItemRecordFailed",<|"Path"->failures|>],
    bareStageItemWrite[FileNameJoin[{failures,round<>"-"<>ToString[n]<>".wxf"}],
      Append[entry,"Label"->bareStageItemLabel[labels,entry["Sources"]]]]]]
|>;

bareStageAssemblyRecorder[directory_String,failures_String] := <|
  "CutCompleted"->Function[{index,item},bareStageItemWrite[
    FileNameJoin[{directory,"cut-"<>ToString[index]<>".wxf"}],Prepend[item,"CutIndex"->index]]],
  "CutFailed"->Function[entry,If[!DirectoryQ[failures] &&
      !StringQ[Quiet@Check[CreateDirectory[failures],$Failed]],
    Failure["StageItemRecordFailed",<|"Path"->failures|>],
    bareStageItemWrite[FileNameJoin[{failures,"02-assembly-"<>ToString[entry["CutIndex"]]<>".wxf"}],entry]]],
  "AssemblyFailed"->Function[failure,If[!DirectoryQ[failures] &&
      !StringQ[Quiet@Check[CreateDirectory[failures],$Failed]],
    Failure["StageItemRecordFailed",<|"Path"->failures|>],
    bareStageItemWrite[FileNameJoin[{failures,"02-assembly-run.wxf"}],failure]]]
|>;

(* Stage files and round item directories in calculation order. The items of
   a round are superseded by its completed stage file. Rank by
   stage, completion position and round; 05-masters follows all master rounds. *)
bareStageRank[name_String] := Replace[name,{
  "01-graphs"->{1,0,0},"02-assembly"->{2,0,0},"03-families"->{3,0,0},"05-masters"->{5,1,0},"06-outer"->{6,0,0},"07-numerical"->{7,0,0},
  s_/;StringMatchQ[s,"04-reduction-"~~DigitCharacter..]:>{4,0,FromDigits[StringDelete[s,"04-reduction-"]]},
  _->None}];
bareStageItemsRank[name_String] := Replace[name,{
  "02-assembly-items"->{2,0,0},
  "03-families-items"->{3,0,0},
  "06-outer-items"->{6,-1,0},
  "07-numerical-items"->{7,1,0},
  s_/;StringMatchQ[s,"04-reduction-"~~DigitCharacter..~~"-items"]:>{4,0,FromDigits[StringDelete[s,{"04-reduction-","-items"}]]},
  s_/;StringMatchQ[s,"05-masters-"~~DigitCharacter..~~"-items"]:>{5,0,FromDigits[StringDelete[s,{"05-masters-","-items"}]]},
  _->None}];

(* The name of the latest stage file of a directory, or None. *)
bareStageLatest[directory_String] := With[{stages=Select[FileBaseName/@FileNames["*.wxf",directory],bareStageRank[#]=!=None&]},
  If[stages==={},None,Last@SortBy[stages,bareStageRank]]];

bareStageRead[path_String] := Switch[FirstArgument[bareStageRank[FileBaseName[path]]],
  1,ReadGraphGenerationResult[path],2,ReadBareIntegralAssemblyResult[path],
  3,ReadBareIntegralFamilyInventoryResult[path],
  4,ReadBareIntegralReductionResult[path],5,ReadBareOuterIntegralResult[path],
  6,ReadBareOrderedExpansionResult[path],7,ReadBareNumericalCheckResult[path]];


bareStageReadItems[directory_String] := Module[{items,results,cuts},
  cuts=stageReadResult[#,"StageItem"]&/@FileNames["cut-*.wxf",directory];
  If[AnyTrue[cuts,FailureQ],Return[SelectFirst[cuts,FailureQ]]];
  items=stageReadResult[#,"StageItem"]&/@FileNames["I*.wxf",directory];
  If[AnyTrue[items,FailureQ],Return[SelectFirst[items,FailureQ]]];
  results=bareStageItemReference/@FileNames["result-*.wxf",directory];
  If[AnyTrue[results,FailureQ],Return[SelectFirst[results,FailureQ]]];
  <|"Cuts"->Association[(#["CutIndex"]->KeyTake[#,{"Tasks","Regions"}])&/@cuts],
    "Items"->items,"ItemResults"->Association[results]|>
];

(* Collection item results are offered to the continuing invocation. *)
bareStageOfferResults[data_Association,read_Association] := With[
  {results=Join[Lookup[data,"ItemResults",<||>],read["ItemResults"]]},
  If[results===<||>,KeyDrop[data,"ItemResults"],Append[data,"ItemResults"->results]]];

(* Completed cuts of an unfinished assembly are consumed without rebuilding
   them; the graph still carries every original cut for the pending items. *)
bareStageFold[data_?(RecordQ["GraphStage"]),read_Association] := Module[{completed},
  completed=Join[Lookup[Lookup[data,"AssemblyProgress",<||>],"Completed",<||>],read["Cuts"]];
  Append[data,"AssemblyProgress"-><|"Completed"->completed|>]
];

(* An assembly stage with the completed sources of its unfinished family
   stage; a later invocation's item supersedes the same sources' earlier one. *)
bareStageFold[data_?(RecordQ["AssemblyStage"]),read_Association] := Module[
  {completed},
  completed=Join[Select[Lookup[Lookup[data,"FamilyProgress",<||>],"Completed",{}],
    With[{ids=integralSourceIDs[#["Replaces"]]},
      NoneTrue[read["Items"],IntersectingQ[integralSourceIDs[#["Replaces"]],ids]&]]&],read["Items"]];
  With[{offered=bareStageOfferResults[data,read]},If[completed==={},KeyDrop[offered,"FamilyProgress"],
    Append[offered,"FamilyProgress"-><|"Completed"->completed|>]]]
];

(* covered[sources, after] says whether one item after position `after`
   replaces all of the given sources; candidates are the items holding the
   first source. *)
bareStageCoverage[items_List] := Module[{ids,owners},
  ids=integralSourceIDs[#["Replaces"]]&/@items;
  owners=GroupBy[Flatten[MapIndexed[Function[{list,position},{#,First[position]}&/@list],ids],1],First->Last];
  Function[{sources,after},If[sources==={},Length[ids]>after,
    AnyTrue[Lookup[owners,Key[First[sources]],{}],#>after && SubsetQ[ids[[#]],sources]&]]]
];

(* Recorded source outcomes complete their owning member positions. Keep the
   remaining collection and its original numbering until every member is done. *)
bareStageCompleteCollection[record_Association,members_List,covered_] := Module[{completed},
  completed=Union[Lookup[record,"Completed",{}],
    Select[Range[Length[members]],covered[integralSourceIDs[ObjectPart[members, #]],0]&]];
  If[Length[completed]===Length[members],Nothing,Append[record,"Completed"->completed]]
];

(* An outcome is replaced by an item that covers its sources; an item's own
   outcome by a later one. *)
bareStageFold[result_?(RecordQ["ReductionStage"]),read_Association] := Module[
  {data=result,outcomes,collections,covered,sources,progress},
  covered=bareStageCoverage[read["Items"]];
  sources=integralSourceIDs[ObjectPart[#, 2, "Sources"]]&;
  outcomes=Join[Select[data["Outcomes"],!covered[sources[#],0]&],
    MapIndexed[If[covered[sources[#1],First[#2]],Nothing,#1]&,#["Value"]&/@read["Items"]]];
  collections=Lookup[data,"Collections",{}];
  If[read["Items"]=!={},collections=bareStageCompleteCollection[#,#["MemberSources"],covered]&/@collections];
  data=bareStageOfferResults[data,read];
  (* Recorded outcomes have finished this round, not the next one. Carry
     their scheduling position until the unfinished round is completed. *)
  progress=Lookup[read,"ReductionProgress",None];
  If[AssociationQ[progress],data=Append[data,"ReductionProgress"->progress]];
  bareReductionResult[KeyDrop[data,{"SourceBindings","Outcomes","Collections"}],
    bareReductionSourceData[data],outcomes,collections]
];

(* In the family inventory, completed sources join its outcomes and a paused
   collection all of whose members completed is complete. *)
bareStageFold[data_?(RecordQ["FamilyStage"]),read_Association] := Module[
  {index,evaluations,collections,covered},
  index=Association@Flatten[KeyValueMap[Function[{i,sources},(#->i)&/@integralSourceIDs[sources]],data["Bindings"]]];
  evaluations=data["Outcomes"];covered=bareStageCoverage[read["Items"]];
  Do[AssociateTo[evaluations,Sort[DeleteDuplicates[Lookup[index,integralSourceIDs[item["Replaces"]]]]]->item["Value"]],
    {item,read["Items"]}];
  collections=If[read["Items"]==={},data["Collections"],Map[Function[record,bareStageCompleteCollection[record,
    Lookup[data["Bindings"],#]&/@record["SourceGroups"],covered]],data["Collections"]]];
  Join[bareStageOfferResults[data,read],<|"Outcomes"->evaluations,"Collections"->collections|>]
];
(* An unfinished stage 06 offers the results of its scalar integral items by
   identity; its groups are assembled again. *)
bareStageFold[data_?(RecordQ["OuterStage"]),read_Association] := bareStageOfferResults[data,read];
bareStageFold[data_?(RecordQ["NumericalCheckStage"]),read_Association] :=
  With[{items=bareStageItemPayload/@read["ItemResults"]},
    If[AnyTrue[items,FailureQ],SelectFirst[items,FailureQ],
      Append[data,"Items"->Join[data["Items"],items]]]];
bareStageFold[result_,_Association] := result;

ReadBareCalculationStages[directory_String] := Module[{latest,result,rank,rounds,read},
  If[!DirectoryQ[directory],Return[Failure["ExistingStageDirectoryRequired",<|"Directory"->directory|>]]];
  latest=bareStageLatest[directory];
  If[latest===None,Return[Failure["StageResultRequired",<|"Directory"->directory|>]]];
  rank=bareStageRank[latest];
  latest=FileNameJoin[{directory,latest<>".wxf"}];
  result=bareStageRead[latest];If[FailureQ[result],Return[result]];
  (* A partial 06 contains the current mathematical remainder and every
     completed group. Continue that remainder, keeping the scalar item
     records available for any interrupted Euler plans or leaf integrals. *)
  If[ExpressionForm[result]==="ExpansionStage" &&
      (result["OrderedExpansion"]===None || FailureQ[result["OrderedExpansion"]]),
    result=KeyDrop[result,"OrderedExpansion"];
    rank=bareStageRank["05-masters"]];
  rounds=SortBy[Select[FileNames["*-items",directory],DirectoryQ[#] &&
      With[{r=bareStageItemsRank[FileNameTake[#]]},r=!=None && Order[rank,r]===1]&],
    bareStageItemsRank[FileNameTake[#]]&];
  Do[read=bareStageReadItems[round];If[FailureQ[read],Return[read,Module]];
    If[ExpressionForm[result]==="ReductionStage",
      With[{roundRank=bareStageItemsRank[FileNameTake[round]],
          previous=Lookup[result,"ReductionProgress",<||>]},
        read=Append[read,"ReductionProgress"-><|
          "Stage"->Switch[FirstArgument[roundRank],4,"Reduction",5,"Masters"],
          "CompletedSources"->Union[If[round===FirstArgument[rounds] &&
              Lookup[previous,"Stage",None]===Switch[FirstArgument[roundRank],4,"Reduction",5,"Masters"],
            Lookup[previous,"CompletedSources",{}],{}],
            integralSourceIDs[Lookup[read["Items"],"Replaces",{}]]]|>]]];
    result=bareStageFold[result,read],{round,rounds}];
  result
];
ReadBareCalculationStages[___] := Failure["ExplicitStageDirectoryRequired",<||>];
