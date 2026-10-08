(* Items of the round in progress. Each completed item writes only its own new
   result as soon as it is accepted: a completed source outcome, or a shared
   collection item's result under that item's identity. Prepared work is not
   written. A stage directory is read only when it is explicitly supplied for
   continuation: its latest stage file and the items of later rounds form the
   current stage result, the collection item results offered by identity. *)
ClearAll[bareStageItemLabel,bareStageItemWrite,bareStageItemRecorder,bareStageAssemblyRecorder,
  bareStageRank,bareStageItemsRank,bareStageRead,bareStageReadItems,bareStageFold,
  bareStageOfferResults,bareStageCompleteCollection,
  ReadBareCalculationStages];

(* Items are named by the integrals I_k of the stage reports. *)
bareStageItemLabel[labels_Association,sources_List] := Module[{numbers},
  numbers=Sort@DeleteDuplicates@Lookup[labels,integralSourceIDs[sources]];
  Which[Length[numbers]<=4,"I"<>StringRiffle[ToString/@numbers,"+I"],
    True,
    "I"<>ToString[First[numbers]]<>"+"<>ToString[Length[numbers]-1]<>"more"]];

bareStageItemWrite[path_String,value_] := Module[{written},
  If[FileExistsQ[path] && !TrueQ[Quiet@Check[DeleteFile[path];True,False]],
    Return[Failure["StageItemRecordFailed",<|"Path"->path|>]]];
  written=stageWriteFile[path,value,"WXF"];
  If[FailureQ[written],Failure["StageItemRecordFailed",<|"Path"->path,"Cause"->written|>],Null]];


(* The recorder of one round. Completed sources are named by their
   integrals, collection item results by their identity. Failures of this
   round are written to the failure directory by their index. *)
bareStageItemRecorder[directory_String,failures_String,labels_Association,round_String] := <|
  "Label"->Function[sources,bareStageItemLabel[labels,sources]],
  "SourceCompleted"->Function[{sources,value},bareStageItemWrite[
    FileNameJoin[{directory,bareStageItemLabel[labels,sources]<>".wxf"}],<|"Replaces"->sources,"Value"->value|>]],
  "CollectionItem"->Function[{key,result},bareStageItemWrite[
    FileNameJoin[{directory,"result-"<>StringTake[key,UpTo[32]]<>".wxf"}],<|"Key"->key,"Result"->result|>]],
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
   a round are superseded by the stage file written from that round. *)
bareStageRank[name_String] := Replace[name,{
  "01-graphs"->{1,0},"02-assembly"->{2,0},"03-families"->{3,0},"05-masters"->{5,0},"06-outer"->{6,0},
  s_/;StringMatchQ[s,"04-reduction-"~~DigitCharacter..]:>{4,FromDigits[StringDrop[s,13]]},
  _->None}];
bareStageItemsRank[name_String] := Replace[name,{
  "02-assembly-items"->{2,0},
  "03-families-items"->{3,0},
  "06-outer-items"->{6,-1},
  s_/;StringMatchQ[s,"04-reduction-"~~DigitCharacter..~~"-items"]:>{4,FromDigits[StringDrop[StringDrop[s,13],-6]]},
  s_/;StringMatchQ[s,"05-masters-"~~DigitCharacter..~~"-items"]:>{5,FromDigits[StringDrop[StringDrop[s,11],-6]]-10^9},
  _->None}];

bareStageRead[path_String] := Switch[First[bareStageRank[FileBaseName[path]]],
  1,ReadGraphGenerationResult[path],2,ReadBareIntegralAssemblyResult[path],
  3,ReadBareIntegralFamilyInventoryResult[path],
  4,ReadBareIntegralReductionResult[path],5,ReadBareOuterIntegralResult[path],
  6,ReadBareOrderedExpansionResult[path]];


bareStageReadItems[directory_String] := Module[{items,results,cuts},
  cuts=stageReadResult[#,"StageItem"]&/@FileNames["cut-*.wxf",directory];
  If[AnyTrue[cuts,FailureQ],Return[SelectFirst[cuts,FailureQ]]];
  items=stageReadResult[#,"StageItem"]&/@FileNames["I*.wxf",directory];
  If[AnyTrue[items,FailureQ],Return[SelectFirst[items,FailureQ]]];
  results=stageReadResult[#,"StageItem"]&/@FileNames["result-*.wxf",directory];
  If[AnyTrue[results,FailureQ],Return[SelectFirst[results,FailureQ]]];
  <|"Cuts"->Association[(#["CutIndex"]->KeyTake[#,{"Tasks","Regions"}])&/@cuts],
    "Items"->items,"ItemResults"->Association[(#["Key"]->#["Result"])&/@results]|>
];

(* Collection item results are offered to the continuing invocation. *)
bareStageOfferResults[data_Association,read_Association] := With[
  {results=Join[Lookup[data,"ItemResults",<||>],read["ItemResults"]]},
  If[results===<||>,KeyDrop[data,"ItemResults"],Append[data,"ItemResults"->results]]];

(* Completed cuts of an unfinished assembly are consumed without rebuilding
   them; the graph still carries every original cut for the pending items. *)
bareStageFold[result_GraphGenerationResult,read_Association] := Module[{data=result[[1]],completed},
  completed=Join[Lookup[Lookup[data,"AssemblyProgress",<||>],"Completed",<||>],read["Cuts"]];
  GraphGenerationResult[Append[data,"AssemblyProgress"-><|"Completed"->completed|>]]
];

(* An assembly stage with the completed sources of its unfinished family
   stage; a later invocation's item supersedes the same sources' earlier one. *)
bareStageFold[result_BareIntegralAssemblyResult,read_Association] := Module[
  {data=result[[1]],completed},
  completed=Join[Select[Lookup[Lookup[data,"FamilyProgress",<||>],"Completed",{}],
    With[{ids=integralSourceIDs[#["Replaces"]]},
      NoneTrue[read["Items"],IntersectingQ[integralSourceIDs[#["Replaces"]],ids]&]]&],read["Items"]];
  data=bareStageOfferResults[data,read];
  BareIntegralAssemblyResult[If[completed==={},KeyDrop[data,"FamilyProgress"],
    Append[data,"FamilyProgress"-><|"Completed"->completed|>]]]
];

(* Recorded source outcomes complete their owning member positions. Keep the
   remaining collection and its original numbering until every member is done. *)
bareStageCompleteCollection[record_Association,members_List,ids_List] := Module[{completed},
  completed=Union[Lookup[record,"Completed",{}],
    Select[Range[Length[members]],SubsetQ[ids,integralSourceIDs[members[[#]]]]&]];
  If[Length[completed]===Length[members],Nothing,Append[record,"Completed"->completed]]
];

bareStageFold[result_BareIntegralReductionResult,read_Association] := Module[
  {data=result[[1]],outcomes,collections,ids,progress},
  outcomes=data["Outcomes"];collections=Lookup[data,"Collections",{}];
  Do[ids=integralSourceIDs[item["Replaces"]];
    outcomes=Append[Select[outcomes,!SubsetQ[ids,Lookup[#[[2,"Sources"]],"ID"]]&],item["Value"]];
    collections=bareStageCompleteCollection[#,#["MemberSources"],ids]&/@collections,{item,read["Items"]}];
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
bareStageFold[result_BareIntegralFamilyInventoryResult,read_Association] := Module[
  {data=result[[1]],index,evaluations,collections,ids},
  index=Association@Flatten[KeyValueMap[Function[{i,sources},(#->i)&/@integralSourceIDs[sources]],data["Bindings"]]];
  evaluations=data["Outcomes"];collections=data["Collections"];
  Do[ids=integralSourceIDs[item["Replaces"]];
    AssociateTo[evaluations,Sort[DeleteDuplicates[Lookup[index,ids]]]->item["Value"]];
    collections=Map[Function[record,bareStageCompleteCollection[record,
      Lookup[data["Bindings"],#]&/@record["SourceGroups"],ids]],collections],{item,read["Items"]}];
  BareIntegralFamilyInventoryResult[Join[bareStageOfferResults[data,read],
    <|"Outcomes"->evaluations,"Collections"->collections|>]]
];
(* The outer integral groups an unfinished stage 06 completed; a later
   invocation's item supersedes the same sources' earlier one. *)
bareStageFold[result_BareOuterIntegralResult,read_Association] := Module[{data=result[[1]],completed},
  completed=Join[Select[Lookup[Lookup[data,"OuterProgress",<||>],"Completed",{}],
    With[{ids=integralSourceIDs[#["Replaces"]]},
      NoneTrue[read["Items"],IntersectingQ[integralSourceIDs[#["Replaces"]],ids]&]]&],read["Items"]];
  BareOuterIntegralResult[If[completed==={},KeyDrop[data,"OuterProgress"],
    Append[data,"OuterProgress"-><|"Completed"->completed|>]]]
];
bareStageFold[result_,_Association] := result;

ReadBareCalculationStages[directory_String] := Module[{stages,latest,result,rank,rounds,read},
  If[!DirectoryQ[directory],Return[Failure["ExistingStageDirectoryRequired",<|"Directory"->directory|>]]];
  stages=Select[FileNames["*.wxf",directory],bareStageRank[FileBaseName[#]]=!=None&];
  If[stages==={},Return[Failure["StageResultRequired",<|"Directory"->directory|>]]];
  latest=Last@SortBy[stages,bareStageRank[FileBaseName[#]]&];
  rank=bareStageRank[FileBaseName[latest]];
  result=bareStageRead[latest];If[FailureQ[result],Return[result]];
  rounds=SortBy[Select[FileNames["*-items",directory],DirectoryQ[#] &&
      With[{r=bareStageItemsRank[FileNameTake[#]]},r=!=None && Order[rank,r]===1]&],
    bareStageItemsRank[FileNameTake[#]]&];
  Do[read=bareStageReadItems[round];If[FailureQ[read],Return[read,Module]];
    If[Head[result]===BareIntegralReductionResult,
      With[{roundRank=bareStageItemsRank[FileNameTake[round]],
          previous=Lookup[result[[1]],"ReductionProgress",<||>]},
        read=Append[read,"ReductionProgress"-><|
          "Stage"->Switch[First[roundRank],4,"Reduction",5,"Masters"],
          "CompletedSources"->Union[If[round===First[rounds] &&
              Lookup[previous,"Stage",None]===Switch[First[roundRank],4,"Reduction",5,"Masters"],
            Lookup[previous,"CompletedSources",{}],{}],
            integralSourceIDs[Lookup[read["Items"],"Replaces",{}]]]|>]]];
    result=bareStageFold[result,read],{round,rounds}];
  result
];
ReadBareCalculationStages[___] := Failure["ExplicitStageDirectoryRequired",<||>];
