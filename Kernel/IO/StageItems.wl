(* Items of the round in progress. Each completed item writes only its own new
   result as soon as it is accepted: a completed integral outcome, or a shared
   collection item's result under that item's identity; a shared collection
   is written once when the round has prepared it. A stage directory is read
   only when it is explicitly supplied for continuation: its latest stage file
   and the items of later rounds form the current stage result, with the
   prepared collections to continue and the collection item results offered
   by identity. *)
ClearAll[bareStageItemLabel,bareStageItemWrite,bareStageItemRecorder,bareStageAssemblyRecorder,
  stageItemReference,bareStageItemReference,bareStageItemPayload,bareStageRecordCollection,
  bareStageRank,bareStageItemsRank,bareStageNumericalQ,bareStageLatest,bareStageRead,bareStageReadItems,bareStageFold,
  bareStageContinuation,
  bareStageOfferResults,bareStageCoverage,bareStageCompleteCollection,
  ReadBareCalculationStages];

(* Items are named by the integrals I_k of the stage reports. *)
bareStageItemLabel[labels_Association,bindings_List] := Module[{numbers},
  numbers=Sort@DeleteDuplicates@Lookup[labels,integralBindingIDs[bindings]];
  Which[Length[numbers]<=4,"I"<>StringRiffle[ToString/@numbers,"+I"],
    True,
    "I"<>ToString[FirstArgument[numbers]]<>"+"<>ToString[Length[numbers]-1]<>"more"]];

bareStageItemWrite[path_String,value_] := Module[{written},
  written=stageWriteFile[path,value,"WXF"];
  If[FailureQ[written],Failure["StageItemRecordFailed",<|"Path"->path,"Cause"->written|>],Null]];

(* A recorded collection item result is named by its identity,
   result-<identity>.wxf, so a continuation indexes it without importing its
   mathematical payload. These references live only in the continuing
   process; a requested item is decoded once, when its input is ready to
   consume it. *)
bareStageItemReference[path_String] :=
  StringDrop[FileBaseName[path],StringLength["result-"]]->stageItemReference[ExpandFileName[path]];

bareStageItemPayload[stageItemReference[path_String]] :=
  With[{record=stageReadResult[path,"StageItem"]},If[FailureQ[record],record,record["Result"]]];
bareStageItemPayload[value_] := value;

integralItemRestoreResult[input_,stageItemReference[path_String],rules_List] :=
  With[{canonical=bareStageItemPayload[stageItemReference[path]]},
    If[FailureQ[canonical],canonical,integralItemRestoreResult[input,canonical,rules]]];

bareStageRecordCollection[path_String,key_String,result_] :=
  bareStageItemWrite[path,<|"Key"->key,"Result"->result|>];
bareStageRecordCollection[path_String,key_String,stageItemReference[recorded_String]] :=
  If[ExpandFileName[path]===recorded,Null,
    With[{record=stageReadResult[recorded,"StageItem"]},
      If[FailureQ[record],record,bareStageItemWrite[path,record]]]];


(* The recorder of one round. Completed outcomes are named by their
   integrals, collection item results by their identity. Failures of this
   round are written to the failure directory by their index. *)
bareStageItemRecorder[directory_String,failures_String,labels_Association,round_String] := <|
  "Label"->Function[bindings,bareStageItemLabel[labels,bindings]],
  "IntegralCompleted"->Function[{bindings,value},bareStageItemWrite[
    FileNameJoin[{directory,bareStageItemLabel[labels,bindings]<>".wxf"}],<|"Replaces"->bindings,"Value"->value|>]],
  "CollectionItem"->Function[{key,result},bareStageRecordCollection[
    FileNameJoin[{directory,"result-"<>key<>".wxf"}],key,result]],
  (* the members of the collections of a round are disjoint integrals *)
  "CollectionPrepared"->Function[record,bareStageItemWrite[FileNameJoin[{directory,
    "collection-"<>bareStageItemLabel[labels,record["MemberIntegralBindings"]]<>".wxf"}],record]],
  "ItemFailed"->Function[{n,entry},If[!DirectoryQ[failures],CreateDirectory[failures]];
    bareStageItemWrite[FileNameJoin[{failures,round<>"-"<>ToString[n]<>".wxf"}],
      Append[entry,"Label"->bareStageItemLabel[labels,entry["IntegralBindings"]]]]]
|>;

bareStageAssemblyRecorder[directory_String,failures_String] := <|
  "CutCompleted"->Function[{index,item},bareStageItemWrite[
    FileNameJoin[{directory,"cut-"<>ToString[index]<>".wxf"}],Prepend[item,"CutIndex"->index]]],
  "CutFailed"->Function[entry,If[!DirectoryQ[failures],CreateDirectory[failures]];
    bareStageItemWrite[FileNameJoin[{failures,"02-assembly-"<>ToString[entry["CutIndex"]]<>".wxf"}],entry]],
  "AssemblyFailed"->Function[failure,If[!DirectoryQ[failures],CreateDirectory[failures]];
    bareStageItemWrite[FileNameJoin[{failures,"02-assembly-run.wxf"}],failure]]
|>;

(* Stage files and round item directories in calculation order. The items of
   a round are superseded by its completed stage file. Rank by
   stage, completion position and round; 05-masters follows all master rounds.
   The analytic stages 01-06 form one chain; the numerical integration 07 is
   a branch of 02, and the comparison 08 closes both. *)
bareStageRank[name_String] := Replace[name,{
  "01-graphs"->{1,0,0},"02-assembly"->{2,0,0},"03-families"->{3,0,0},"05-masters"->{5,1,0},"06-outer"->{6,0,0},
  "07-numerical"->{7,0,0},"08-comparison"->{8,0,0},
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

(* Ranks of the numerical branch 07: its stage file and items depend on 01
   and 02 alone. *)
bareStageNumericalQ[rank_List] := First[rank]===7;

(* The name of the latest analytic stage file of a directory, or None. *)
bareStageLatest[directory_String] := With[{stages=Select[FileBaseName/@FileNames["*.wxf",directory],
    With[{r=bareStageRank[#]},r=!=None && First[r]<=6]&]},
  If[stages==={},None,Last@SortBy[stages,bareStageRank]]];

bareStageRead[path_String] := Switch[FirstArgument[bareStageRank[FileBaseName[path]]],
  1,ReadGraphGenerationResult[path],2,ReadBareIntegralAssemblyResult[path],
  3,ReadBareIntegralFamilyInventoryResult[path],
  4,ReadBareIntegralReductionResult[path],5,ReadBareOuterIntegralResult[path],
  6,ReadBareOrderedExpansionResult[path],7,ReadBareNumericalResult[path]];


bareStageReadItems[directory_String] := Module[{items,results,cuts,collections},
  cuts=stageReadResult[#,"StageItem"]&/@FileNames["cut-*.wxf",directory];
  If[AnyTrue[cuts,FailureQ],Return[SelectFirst[cuts,FailureQ]]];
  items=stageReadResult[#,"StageItem"]&/@FileNames["I*.wxf",directory];
  If[AnyTrue[items,FailureQ],Return[SelectFirst[items,FailureQ]]];
  results=bareStageItemReference/@FileNames["result-*.wxf",directory];
  collections=stageReadResult[#,"StageItem"]&/@FileNames["collection-*.wxf",directory];
  If[AnyTrue[collections,FailureQ],Return[SelectFirst[collections,FailureQ]]];
  <|"Cuts"->Association[(#["CutIndex"]->KeyTake[#,{"Integrals","RegionDecisions"}])&/@cuts],
    "Items"->items,"ItemResults"->Association[results],"Collections"->collections|>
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

(* An assembly stage with the completed integrals of its unfinished family
   stage; a later invocation's item supersedes the same integrals' earlier one. *)
bareStageFold[data_?(RecordQ["AssemblyStage"]),read_Association] := Module[
  {completed},
  completed=Join[Select[Lookup[Lookup[data,"FamilyProgress",<||>],"Completed",{}],
    With[{ids=integralBindingIDs[#["Replaces"]]},
      NoneTrue[read["Items"],IntersectingQ[integralBindingIDs[#["Replaces"]],ids]&]]&],read["Items"]];
  With[{offered=bareStageOfferResults[data,read]},If[completed==={},KeyDrop[offered,"FamilyProgress"],
    Append[offered,"FamilyProgress"-><|"Completed"->completed|>]]]
];

(* covered[ids, after] says whether one item after position `after`
   replaces all of the given integral IDs; candidates are the items holding
   the first ID. *)
bareStageCoverage[items_List] := Module[{ids,owners},
  ids=integralBindingIDs[#["Replaces"]]&/@items;
  owners=GroupBy[Flatten[MapIndexed[Function[{list,position},{#,First[position]}&/@list],ids],1],First->Last];
  Function[{integrals,after},If[integrals==={},Length[ids]>after,
    AnyTrue[Lookup[owners,Key[First[integrals]],{}],#>after && SubsetQ[ids[[#]],integrals]&]]]
];

(* Recorded integral outcomes complete their owning member positions. Keep the
   remaining collection and its original numbering until every member is done. *)
bareStageCompleteCollection[record_Association,members_List,covered_] := Module[{completed},
  completed=Union[Lookup[record,"Completed",{}],
    Select[Range[Length[members]],covered[integralBindingIDs[ObjectPart[members, #]],0]&]];
  If[Length[completed]===Length[members],Nothing,Append[record,"Completed"->completed]]
];

(* An outcome is replaced by an item that covers its integrals; an item's own
   outcome by a later one. *)
bareStageFold[result_?(RecordQ["ReductionStage"]),read_Association] := Module[
  {data=result,outcomes,collections,covered,integrals,progress},
  covered=bareStageCoverage[read["Items"]];
  integrals=integralBindingIDs[ObjectPart[#, 2, "IntegralBindings"]]&;
  outcomes=Join[Select[data["Outcomes"],!covered[integrals[#],0]&],
    MapIndexed[If[covered[integrals[#1],First[#2]],Nothing,#1]&,#["Value"]&/@read["Items"]]];
  collections=Lookup[data,"Collections",{}];
  If[read["Items"]=!={},collections=bareStageCompleteCollection[#,#["MemberIntegralBindings"],covered]&/@collections];
  progress=read["ReductionProgress"];
  (* A collection the unfinished round prepared waits for the stage of that
     round and continues with its completed members marked. *)
  collections=Join[collections,bareStageCompleteCollection[Append[#,"Stage"->progress["Stage"]],
    #["MemberIntegralBindings"],covered]&/@read["Collections"]];
  data=bareStageOfferResults[data,read];
  (* Recorded outcomes have finished this round, not the next one. Carry
     their scheduling position until the unfinished round is completed. *)
  data=Append[data,"ReductionProgress"->progress];
  bareReductionResult[KeyDrop[data,{"IntegralBindings","Outcomes","Collections"}],
    data["IntegralBindings"],outcomes,collections]
];

(* In the family inventory, completed integrals join its outcomes and a paused
   collection all of whose members completed is complete. *)
bareStageFold[data_?(RecordQ["FamilyStage"]),read_Association] := Module[
  {index,evaluations,collections,covered},
  index=Association@Flatten[KeyValueMap[Function[{i,bindings},(#->i)&/@integralBindingIDs[bindings]],data["InputIntegralBindings"]]];
  evaluations=data["Outcomes"];covered=bareStageCoverage[read["Items"]];
  Do[AssociateTo[evaluations,Sort[DeleteDuplicates[Lookup[index,integralBindingIDs[item["Replaces"]]]]]->item["Value"]],
    {item,read["Items"]}];
  collections=If[read["Items"]==={},data["Collections"],Map[Function[record,bareStageCompleteCollection[record,
    Lookup[data["InputIntegralBindings"],#]&/@record["IntegralGroups"],covered]],data["Collections"]]];
  Join[bareStageOfferResults[data,read],<|"Outcomes"->evaluations,"Collections"->collections|>]
];
(* An unfinished stage 06 offers the results of its scalar integral items by
   identity; its groups are assembled again. *)
bareStageFold[data_?(RecordQ["OuterStage"]),read_Association] := bareStageOfferResults[data,read];
bareStageFold[data_?(RecordQ["NumericalStage"]),read_Association] :=
  With[{items=bareStageItemPayload/@read["ItemResults"]},
    If[AnyTrue[items,FailureQ],SelectFirst[items,FailureQ],
      Append[data,"Items"->Join[data["Items"],items]]]];
bareStageFold[result_,_Association] := result;

(* A stage with the item records of its later rounds in the same branch. *)
bareStageContinuation[directory_String,stage_String] := Module[{result,rank=bareStageRank[stage],rounds,read},
  result=bareStageRead[FileNameJoin[{directory,stage<>".wxf"}]];If[FailureQ[result],Return[result]];
  (* A partial 06 contains the current mathematical remainder and every
     completed group. Continue that remainder, keeping the scalar item
     records available for any interrupted Euler plans or leaf integrals. *)
  If[ExpressionForm[result]==="ExpansionStage" &&
      (result["OrderedExpansion"]===None || FailureQ[result["OrderedExpansion"]]),
    result=KeyDrop[result,"OrderedExpansion"];
    rank=bareStageRank["05-masters"]];
  rounds=SortBy[Select[FileNames["*-items",directory],DirectoryQ[#] &&
      With[{r=bareStageItemsRank[FileNameTake[#]]},r=!=None && Order[rank,r]===1 &&
        bareStageNumericalQ[r]===bareStageNumericalQ[rank]]&],
    bareStageItemsRank[FileNameTake[#]]&];
  Do[read=bareStageReadItems[round];If[FailureQ[read],Return[read,Module]];
    If[ExpressionForm[result]==="ReductionStage",
      With[{roundRank=bareStageItemsRank[FileNameTake[round]],
          previous=Lookup[result,"ReductionProgress",<||>]},
        read=Append[read,"ReductionProgress"-><|
          "Stage"->Switch[FirstArgument[roundRank],4,"Reduction",5,"Masters"],
          "CompletedIntegrals"->Union[If[round===FirstArgument[rounds] &&
              Lookup[previous,"Stage",None]===Switch[FirstArgument[roundRank],4,"Reduction",5,"Masters"],
            Lookup[previous,"CompletedIntegrals",{}],{}],
            integralBindingIDs[Lookup[read["Items"],"Replaces",{}]]]|>]]];
    result=bareStageFold[result,read],{round,rounds}];
  result
];
ReadBareCalculationStages[directory_String] := With[{latest=If[DirectoryQ[directory],bareStageLatest[directory],None]},
  Which[!DirectoryQ[directory],Failure["ExistingStageDirectoryRequired",<|"Directory"->directory|>],
    latest===None,Failure["StageResultRequired",<|"Directory"->directory|>],
    True,bareStageContinuation[directory,latest]]];
ReadBareCalculationStages[directory_String,"07-numerical"] :=
  If[FileExistsQ[FileNameJoin[{directory,"07-numerical.wxf"}]],bareStageContinuation[directory,"07-numerical"],
    Failure["StageResultRequired",<|"Directory"->directory,"Stage"->"07-numerical"|>]];
ReadBareCalculationStages[___] := Failure["ExplicitStageDirectoryRequired",<||>];
