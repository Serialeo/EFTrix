(* Collection execution tracks input provenance and completed mathematical
   operations. Workers receive only the current input and its operation
   definition, sharing the prepared request context once. The item, one
   source operation or one item of a shared collection, is the unit of
   scheduling, recording and failure. With isolation, a failed item keeps its
   input, its failure is returned with the result and the other items go on.
   A stage recorder, when present, receives every completed item's own new
   result: a source outcome, or a collection item's result under the item's
   identity. Prepared work is not recorded; it is prepared again, and a
   recorded result of the same item is then used instead of a new run. *)
ClearAll[integralExecutionState,integralExecutionSourcePackets,integralExecutionSealSources,
  integralExecutionRegister,integralExecutionAccept,integralExecutionFinish,integralCollectionWork,
  integralExecuteCollection,integralExecutionAssociate,integralExecutionDrop,
  integralExecutionBinding,integralExecutionPlan,integralExecutionCollect,integralExecutionComplete,
  integralExecutionAcceptCollection,integralExecutionAssemblePackets,integralCollectionContinue,
  integralExecutionAdvanceCollection,
  integralExecutionRun,integralExecutionRuntimeRules,integralResumeCollections,
  integralExecutionSourcesOf,integralExecutionCollectionRecord,
  integralExecutionMissingCapabilities,integralExecutionRestoreCollection,integralExecutionFinishAssembly,
  integralExecutionFailCollection,integralExecutionRecordFailure,integralExecutionItemFailed,
  integralExecutionRecordFailureQ,integralExecutionItemValue,integralExecutionThrown,
  integralExecutionPacketMethod,integralExecutionResultSummary,integralExecutionFailureTags,
  integralExecutionLabel,integralExecutionLogItem,integralRecordItem,integralExecutionRouteQ,
  integralExecutionNoteFailure,integralSourceIDs,integralExecutionAddEntry,integralExecutionPartialQ,
  integralExecutionPendingIndices,integralItemForm,integralItemSymbolsOf,
  integralItemNumbering,integralItemKey,integralItemCanonicalResult,integralItemRestoreResult,integralItemSymbol,
  integralExecutionItemPackets,integralExecutionItemsReturned,integralExecutionReadyMembers,$integralItemRecorder];
SetAttributes[{integralExecutionSourcePackets,integralExecutionSealSources,
  integralExecutionRegister,integralExecutionAccept,integralExecutionPlan,integralExecutionCollect,
  integralExecutionComplete,integralExecutionAcceptCollection,
  integralExecutionAssemblePackets,
  integralExecutionAdvanceCollection,
  integralExecutionAssociate,integralExecutionDrop,integralExecutionRestoreCollection,
  integralExecutionFinishAssembly,integralExecutionFailCollection,integralExecutionRecordFailure,
  integralExecutionItemFailed,integralExecutionNoteFailure,integralExecutionAddEntry,
  integralExecutionItemPackets,integralExecutionItemsReturned},HoldFirst];
$integralItemRecorder=None;

(* Bare forwards a nested Part of its streaming state. Normalize that lvalue
   before calling Wolfram's association mutation primitives: unlike Set, those
   primitives do not reliably handle Part[Part[state,...],...]. No scientific
   value is copied or inspected to locate the mutable slot. *)
integralExecutionAssociate[target_,rules_] := Replace[
  HoldComplete[target] //. HoldPattern[Part[Part[base_,inner___],outer___]] :> Part[base,inner,outer],
  HoldComplete[slot_] :> AssociateTo[slot,rules]
];
integralExecutionDrop[target_,keys_] := Replace[
  HoldComplete[target] //. HoldPattern[Part[Part[base_,inner___],outer___]] :> Part[base,inner,outer],
  HoldComplete[slot_] :> KeyDropFrom[slot,keys]
];

(* The recorder is a controller-side writer of accepted items. Its own file
   failures are real errors: they are never isolated as item failures. *)
integralRecordItem[event_String,arguments___] := If[AssociationQ[$integralItemRecorder] &&
    KeyExistsQ[$integralItemRecorder,event],$integralItemRecorder[event][arguments],Null];
integralExecutionRecordFailureQ[value_] :=
  MatchQ[value,Failure["StageItemRecordFailed"|"ProgressLogOpenFailed"|"ProgressLogWriteFailed",_]];

(* A collection that routes failed items receives an item's failure as its
   result and completes every member that does not depend on it. Otherwise
   a failed item keeps the whole collection, with its completed items. *)
integralExecutionRouteQ[method_String] :=
  Lookup[$integralReductionModules[method]["Collection"],"FailedItems",None]==="Route";

(* A terminal collection that declares ItemMembers, the member
   positions each item is needed by, completes the members that need no
   failed item; only the others wait, in the carried collection. Completed
   lists the member positions already completed. *)
integralExecutionPartialQ[group_Association] := With[{operations=$integralReductionModules[group["Method"]]["Collection"]},
  KeyExistsQ[operations,"ItemMembers"] && !KeyExistsQ[operations,"Advance"]];
integralExecutionPendingIndices[group_Association] := Flatten[group["SourceGroups"][[
  Complement[Range[Length[group["SourceGroups"]]],Lookup[group,"Completed",{}]]]],1];

(* With PauseCollections, each shared collection stops after its Prepare
   (classification) has run; its prepared inputs are returned instead of
   being executed. Every other source finishes in the same run. *)
integralExecutionState[target_Symbol:BareIntegralEvaluationIR,pause_:False,options_Association:<||>] := <|"ResultHead"->target,
  "Bindings"-><||>,"NextSource"->0,"PendingAdmissions"-><||>,"SourceComplete"->False,
  "PendingEvaluations"-><||>,"Collections"-><||>,"ActiveCollections"-><||>,"NextCollection"->0,
  "Evaluations"-><||>,"CompletedIndices"-><||>,"PauseCollections"->TrueQ[pause],"PausedCollections"-><||>,
  "Isolate"->TrueQ[Lookup[options,"Isolate",False]],"ItemTimeSeconds"->Lookup[options,"ItemTimeSeconds",Infinity],
  "Failures"-><||>,"FailedIndices"-><||>,"FailedCollections"-><||>,"RuntimeRules"->{},"SourceInputs"-><||>,
  "ItemResults"->Lookup[options,"ItemResults",<||>],"UsedItemResults"-><||>|>;

integralExecutionBinding[packet_Association] :=
  Join[KeyTake[packet,{"Kind","SourceIndices","CollectionID","ItemIndex"}],
    If[AssociationQ[Lookup[packet,"Input",None]],KeyTake[packet["Input"],{"Phase"}],<||>]];

(* Source IDs of any nesting of source-binding lists; none for an empty one. *)
integralSourceIDs[sources_] := Cases[Flatten[{sources}],binding_Association:>binding["ID"]];

(* Source bindings of execution indices, admitted or still waiting. *)
integralExecutionSourcesOf[state_Association,indices_List] :=
  Lookup[Join[state["PendingAdmissions"],state["Bindings"]],indices,{}];

(* Identity of a collection item across invocations: its method and input,
   with runtime capabilities replaced by references and generated symbols
   (name$n) numbered by first occurrence; association keys are included. A
   result is recorded in the numbering of its input, the result's own
   generated symbols following, and is renamed into the symbols of the
   current input when used. *)
integralItemForm[expr_,rules_List] := (HoldComplete[expr]/.rules)/.Association->Inactive[Association];
integralItemSymbolsOf[held_HoldComplete] := DeleteDuplicates@Cases[held,
  s_Symbol/;StringMatchQ[SymbolName[Unevaluated[s]],__~~"$"~~DigitCharacter..]:>HoldComplete[s],
  {0,Infinity},Heads->True];
integralItemNumbering[symbols_List] := MapIndexed[
  Replace[#1,HoldComplete[s_]:>(HoldPattern[s]->integralItemSymbol[First[#2]])]&,symbols];
integralItemKey[method_String,input_,rules_List] := With[
  {held=analyticFunctionKey[integralItemForm[{method,input},rules]]},
  IntegerString[Hash[held/.integralItemNumbering[integralItemSymbolsOf[held]],"SHA256"],16,64]];
integralItemCanonicalResult[input_,result_,rules_List] := Module[{inSymbols,held},
  inSymbols=integralItemSymbolsOf[integralItemForm[input,rules]];
  held=integralItemForm[result,rules];
  held/.integralItemNumbering[Join[inSymbols,Complement[integralItemSymbolsOf[held],inSymbols]]]];
integralItemRestoreResult[input_,canonical_HoldComplete,rules_List] := Module[{inSymbols,back,extra},
  inSymbols=integralItemSymbolsOf[integralItemForm[input,rules]];
  back=MapIndexed[Replace[#1,HoldComplete[s_]:>(integralItemSymbol[First[#2]]:>s)]&,inSymbols];
  extra=Map[#->Unique["EFTrix`Private`itemSymbol$",{Temporary}]&,
    Complement[DeleteDuplicates@Cases[canonical,_integralItemSymbol,{0,Infinity},Heads->True],
      integralItemSymbol/@Range[Length[inSymbols]]]];
  ReleaseHold[Activate[canonical/.back/.extra,Association]]/.(Reverse/@rules)];

(* A collection in source-binding form: method, member work, prepared context
   and inputs, and optionally its completed item results. Runtime capabilities
   are replaced by references; transient scheduler paths are not kept. *)
integralExecutionCollectionRecord[state_Association,collection_Association,results_:False] := With[
  {group=collection},Join[
  KeyTake[group,{"Method","Works","Context","Inputs","Stage","Completed"}],
  <|"ReductionPaths"->ConstantArray[{},Length[group["Works"]]],"UnresolvedWork"->{},
    "MemberSources"->(integralExecutionSourcesOf[state,#]&/@group["SourceGroups"])|>,
  If[TrueQ[results],<|"Results"->Select[group["Results"],!FailureQ[#]&]|>,<||>]]/.state["RuntimeRules"]];

integralExecutionMissingCapabilities[records_,preparedContext_Association] := With[{missing=Complement[
    Cases[records,IntegralRuntimeCapability[name_]:>name,Infinity],
    Keys[KeyTake[preparedContext,{"IBPBackend","AnalyticBackend"}]]]},
  If[missing==={},None,Failure["RuntimeCapabilityRequired",<|"Capabilities"->DeleteDuplicates[missing]|>]]];

integralExecutionSourcePackets[state_,inputs_List] := Module[{indices,bindings,work},
  work=integralCollectCutSources[inputs];If[!FreeQ[work,_Failure],Return[FirstCase[work,_Failure,None,Infinity]]];
  bindings=Lookup[integralReductionOrigin/@work,"Sources"];
  indices=Range[state["NextSource"]+1,state["NextSource"]+Length[work]];
  state[["NextSource"]]+=Length[work];
  integralExecutionAssociate[state[["PendingAdmissions"]],AssociationThread[indices,bindings]];
  (* With isolation a failed source keeps its own input. *)
  If[TrueQ[state["Isolate"]],integralExecutionAssociate[state[["SourceInputs"]],AssociationThread[indices,work]]];
  MapThread[Function[{i,input},<|"Kind"->"Admission","SourceIndices"->{i},"Input"->input|>],{indices,work}]
];

(* Finish ordinary work before collecting shared operations. A source may
   reach such an operation through an evaluated representation, not just its
   initial admission. Sealing the source stream alone does not close this set. *)
integralExecutionCollect[state_] := Module[{packets,entries,id,indices,group},
  If[!TrueQ[state["SourceComplete"]] || state["PendingAdmissions"]=!=<||> ||
      state["PendingEvaluations"]=!=<||> || state["Collections"]===<||>,Return[{}]];
  packets=KeyValueMap[Function[{name,records},
    entries=SortBy[records,Function[r,r["SourceIndices"]]];
    indices=Flatten[Lookup[entries,"SourceIndices"],1];
    id=++state[["NextCollection"]];
    group=<|"Method"->name,"SourceGroups"->Lookup[entries,"SourceIndices"],"SourceIndices"->indices,
      "Works"->Lookup[entries,"Input"],"ReductionPaths"->Lookup[entries,"ReductionPath"],
      "UnresolvedWork"->DeleteDuplicates[Flatten[Lookup[entries,"UnresolvedWork"],1]],"Failed"-><||>|>;
    integralExecutionAssociate[state[["ActiveCollections"]],id->group];
    integralExecutionAssociate[state[["PendingEvaluations"]],
      AssociationThread[indices,ConstantArray[True,Length[indices]]]];
    <|"Kind"->"CollectionPrepare","SourceIndices"->indices,"CollectionID"->id,
      "Input"->(#[[2]]&/@group["Works"]),"Definition"-><|"Method"->name,"UnresolvedWork"->group["UnresolvedWork"]|>|>
  ],state["Collections"]];
  state[["Collections"]]=<||>;packets
];

integralExecutionSealSources[state_] := (
  state[["SourceComplete"]]=True;integralExecutionCollect[state]
);

integralExecutionPlan[state_,entry_Association,indices_List,path_List:{},unresolved_List:{}] := Module[
  {definition,input,name,records},
  input=entry["Input"];
  If[MatchQ[input,_IntegralReductionWork] &&
      MemberQ[path,IntegralReductionCall[input,state["ResultHead"]]],
    Return[Failure["IntegralReductionCycle",<|"Stage"->"Evaluation","Method"->input[[1]]|>]]];
  If[MatchQ[input,_IntegralReductionWork] &&
      entry["Steps"]==={IntegralPipelineStep[integralExecuteReduction,{state["ResultHead"]}]} &&
      KeyExistsQ[$integralReductionModules[input[[1]]],"Collection"],
    Return[integralExecutionAddEntry[state,indices,input[[1]],
      <|"Input"->input,"ReductionPath"->path,"UnresolvedWork"->unresolved|>]]];
  definition=<|"Steps"->entry["Steps"],"ReductionPath"->path,"UnresolvedWork"->unresolved|>;
  integralExecutionAssociate[state[["PendingEvaluations"]],
    AssociationThread[indices,ConstantArray[True,Length[indices]]]];
  {<|"Kind"->"Evaluate","SourceIndices"->indices,"Input"->input,"Definition"->definition|>}
];

(* A source that reached a shared operation waits for the other members. *)
integralExecutionAddEntry[state_,indices_List,name_String,entry_Association] := (
  integralExecutionAssociate[state[["Collections"]],
    name->Append[Lookup[state["Collections"],name,{}],Append[entry,"SourceIndices"->indices]]];{});

integralExecutionRegister[state_,entry_Association,index_Integer,binding_List] := (
  integralExecutionAssociate[state[["Bindings"]],index->binding];
  integralExecutionPlan[state,entry,{index}]
);

integralExecutionComplete[state_,indices_List,value_] := Module[{ready={},next,index,recorded},
  integralExecutionDrop[state[["PendingEvaluations"]],indices];
  If[AssociationQ[value] && Sort[Keys[value]]==={"Continuation","ReductionPath","UnresolvedWork"},
    next=integralExecutionPlan[state,value["Continuation"],indices,value["ReductionPath"],value["UnresolvedWork"]];
    If[FailureQ[next],Return[next,Module]];ready=Join[ready,next],
    recorded=integralRecordItem["SourceCompleted",integralExecutionSourcesOf[state,indices],value];
    If[FailureQ[recorded],Return[recorded,Module]];
    integralExecutionAssociate[state[["Evaluations"]],Rule[indices,value]];
    Do[integralExecutionAssociate[state[["CompletedIndices"]],index->True],{index,indices}]];
  Join[ready,integralExecutionCollect[state]]
];

(* Assembly consumes the requested member groups and the available results
   under their original item indices. Dispatched groups are never sent twice. *)
integralExecutionAssemblePackets[state_,id_Integer,target_Symbol,members_List] := Module[{group,data,indices},
  If[members==={},Return[{}]];
  group=state[["ActiveCollections",Key[id]]];
  data=$integralReductionModules[group["Method"]]["Collection"]["AssemblyData"][
    group["Context"],group["Results"],members];
  If[FailureQ[data],Return[data]];
  indices=Length[group["AssemblyMembers"]]+Range[Length[data]];
  group=Append[group,"AssemblyMembers"->Join[group["AssemblyMembers"],AssociationThread[indices,Lookup[data,"Members"]]]];
  integralExecutionAssociate[state[["ActiveCollections"]],id->group];
  Table[<|"Kind"->"CollectionAssemble","CollectionID"->id,
    "ItemIndex"->indices[[k]],"SourceIndices"->Flatten[group["SourceGroups"][[data[[k,"Members"]]]],1],
    "Input"-><|"Data"->data[[k,"Data"]],"Works"->group["Works"][[data[[k,"Members"]]]],
      "ReductionPath"->DeleteDuplicates[Flatten[group["ReductionPaths"][[data[[k,"Members"]]]],1]]|>,
    "Definition"-><|"Method"->group["Method"],"Target"->target,
      "UnresolvedWork"->group["UnresolvedWork"]|>|>,{k,Length[data]}]
];

(* A terminal collection with declared dependencies can assemble a member as
   soon as its own items have returned, while unrelated items keep running. *)
integralExecutionReadyMembers[group_Association] := Module[{dependencies,pending},
  dependencies=$integralReductionModules[group["Method"]]["Collection"]["ItemMembers"][group["Context"]];
  pending=Complement[Range[Length[group["Works"]]],Lookup[group,"Completed",{}],
    Flatten[Values[group["AssemblyMembers"]]]];
  Select[pending,Function[member,ContainsAll[Keys[group["Results"]],
    Select[Range[Length[dependencies]],MemberQ[dependencies[[#]],member]&]]]]
];

(* Incremental operations append only newly ready mathematical items. A
   source is assembled as soon as the operation reports its dependencies
   complete. Restored results advance the same graph without re-execution. *)
integralExecutionAdvanceCollection[state_,id_Integer] := integralWithEvaluationScope[Module[
  {group,operations,advanced,inputs,indices,members,packets={},more,finished},
  While[True,
    group=state[["ActiveCollections",Key[id]]];
    operations=$integralReductionModules[group["Method"]]["Collection"];
    Scan[integralRecordUnresolvedWork,group["UnresolvedWork"]];
    advanced=operations["Advance"][group["Context"],group["Results"]];
    If[FailureQ[advanced],Return[advanced,Module]];
    inputs=advanced["Inputs"];indices=group["ItemCount"]+Range[Length[inputs]];
    group=Join[group,<|"Context"->advanced["Context"],"Inputs"->Join[group["Inputs"],inputs],
      "ItemCount"->group["ItemCount"]+Length[inputs],"UnresolvedWork"->DeleteDuplicates@Join[
        group["UnresolvedWork"],Lookup[advanced,"UnresolvedWork",{}]]|>];
    integralExecutionAssociate[state[["ActiveCollections"]],id->group];
    members=Complement[advanced["ReadyMembers"],Lookup[group,"Completed",{}],Flatten[Values[group["AssemblyMembers"]]]];
    more=integralExecutionAssemblePackets[state,id,state["ResultHead"],members];
    If[FailureQ[more],Return[more,Module]];packets=Join[packets,more];
    If[inputs==={},Break[]];
    more=integralExecutionItemPackets[state,id,indices,False];
    If[FailureQ[more],Return[more,Module]];packets=Join[packets,more];
    If[Length[more]===Length[inputs],Break[]]];
  finished=integralExecutionFinishAssembly[state,id];
  If[FailureQ[finished],finished,Join[packets,finished]]
]];

(* Items of a collection: a recorded result of the same item is used;
   every other item is dispatched. Identities are formed only when results
   are recorded or recorded results are offered. *)
integralExecutionItemPackets[state_,id_Integer,items_List,advance_:True] := Module[
  {group=state[["ActiveCollections",Key[id]]],keys=<||>,packets={},key,recorded,ready,operations,dependencies},
  If[AssociationQ[$integralItemRecorder] || state["ItemResults"]=!=<||>,
    Do[key=integralItemKey[group["Method"],group["Inputs"][[i]],state["RuntimeRules"]];
      AssociateTo[keys,i->key];
      If[KeyExistsQ[state["ItemResults"],key],
        AssociateTo[group[["Results"]],i->integralItemRestoreResult[group["Inputs"][[i]],
          state["ItemResults"][key],state["RuntimeRules"]]];
        integralExecutionAssociate[state[["UsedItemResults"]],key->True];
        recorded=integralRecordItem["CollectionItem",group["Method"],key,state["ItemResults"][key]];
        If[FailureQ[recorded],Return[recorded,Module]]],
      {i,items}]];
  group=Append[group,"ItemKeys"->Join[Lookup[group,"ItemKeys",<||>],keys]];
  integralExecutionAssociate[state[["ActiveCollections"]],id->group];
  operations=$integralReductionModules[group["Method"]]["Collection"];
  dependencies=If[KeyExistsQ[operations,"ItemMembers"],operations["ItemMembers"][group["Context"]],None];
  packets=Table[<|"Kind"->"CollectionEvaluate","SourceIndices"->If[dependencies===None,group["SourceIndices"],
        Flatten[group["SourceGroups"][[dependencies[[i]]]],1]],
      "CollectionID"->id,"ItemIndex"->i,"Input"->group["Inputs"][[i]],
      "Definition"-><|"Method"->group["Method"],"UnresolvedWork"->group["UnresolvedWork"]|>|>,
    {i,Select[items,!KeyExistsQ[group["Results"],#]&]}];
  ready=If[TrueQ[advance] && (packets==={} || integralExecutionPartialQ[group] ||
      KeyExistsQ[$integralReductionModules[group["Method"]]["Collection"],"Advance"]),
    integralExecutionItemsReturned[state,id],{}];
  If[FailureQ[ready],ready,Join[ready,packets]]
];

(* Advance only the members whose dependencies returned. *)
integralExecutionItemsReturned[state_,id_Integer] := Module[{group=state[["ActiveCollections",Key[id]]],ready,finished},
  If[KeyExistsQ[$integralReductionModules[group["Method"]]["Collection"],"Advance"],
    ready=integralExecutionAdvanceCollection[state,id];
    Return[If[FailureQ[ready] && TrueQ[state["Isolate"]] && !integralExecutionRecordFailureQ[ready],
      integralExecutionFailCollection[state,id,ready],ready]]];
  If[integralExecutionPartialQ[group],
    ready=integralExecutionAssemblePackets[state,id,state["ResultHead"],integralExecutionReadyMembers[group]];
    If[FailureQ[ready],Return[If[TrueQ[state["Isolate"]] && !integralExecutionRecordFailureQ[ready],
      integralExecutionFailCollection[state,id,ready],ready]]];
    finished=integralExecutionFinishAssembly[state,id];
    Return[If[FailureQ[finished],finished,Join[ready,finished]]]];
  Which[Length[group["Results"]]+Length[group["Failed"]]<group["ItemCount"],{},
    group["Failed"]=!=<||>,integralExecutionFailCollection[state,id,None],
    True,
      ready=integralExecutionAssemblePackets[state,id,state["ResultHead"],
        Complement[Range[Length[group["Works"]]],Lookup[group,"Completed",{}],Flatten[Values[group["AssemblyMembers"]]]]];
      If[FailureQ[ready],Return[If[TrueQ[state["Isolate"]] && !integralExecutionRecordFailureQ[ready],
        integralExecutionFailCollection[state,id,ready],ready]]];
      finished=integralExecutionFinishAssembly[state,id];
      If[FailureQ[finished],finished,Join[ready,finished]]]
];

integralExecutionAcceptCollection[state_,work_Association,value_] := Module[
  {id=work["CollectionID"],group,inputs,count,index,recorded,ready,finished},
  group=state["ActiveCollections"][id];
  Switch[work["Kind"],
    "CollectionPrepare",
      inputs=value["Inputs"];count=Length[inputs];
      group=Join[group,<|"Context"->value["Context"],"ItemCount"->count,"Results"-><||>,
        "Assembled"-><||>,"AssemblyMembers"-><||>|>];
      If[TrueQ[state["PauseCollections"]],
        integralExecutionDrop[state[["ActiveCollections"]],id];
        integralExecutionDrop[state[["PendingEvaluations"]],group["SourceIndices"]];
        integralExecutionAssociate[state[["PausedCollections"]],
          id->Join[KeyDrop[group,{"ItemCount","Results","Assembled","AssemblyMembers","Failed"}],<|"Inputs"->inputs|>]];
        Return[{}]];
      group=Append[group,"Inputs"->inputs];
      integralExecutionAssociate[state[["ActiveCollections"]],id->group];
      integralExecutionItemPackets[state,id,Range[count]],
    "CollectionEvaluate",
      index=work["ItemIndex"];
      AssociateTo[group[["Results"]],index->value];
      integralExecutionAssociate[state[["ActiveCollections"]],id->group];
      If[AssociationQ[$integralItemRecorder],
        recorded=integralRecordItem["CollectionItem",group["Method"],group["ItemKeys"][index],
          integralItemCanonicalResult[group["Inputs"][[index]],value,state["RuntimeRules"]]];
        If[FailureQ[recorded],Return[recorded]]];
      integralExecutionItemsReturned[state,id],
    "CollectionAssemble",
      index=work["ItemIndex"];
      ready=integralExecutionComplete[state,work["SourceIndices"],value];
      If[FailureQ[ready],Return[ready]];
      group=state["ActiveCollections"][id];
      AssociateTo[group[["Assembled"]],index-><|"SourceIndices"->work["SourceIndices"],
        "Members"->group["AssemblyMembers"][index]|>];
      group=Append[group,"Completed"->Union[Lookup[group,"Completed",{}],group["AssemblyMembers"][index]]];
      integralExecutionAssociate[state[["ActiveCollections"]],id->group];
      finished=integralExecutionFinishAssembly[state,id];
      If[FailureQ[finished],finished,Join[ready,finished]]
  ]
];

(* Source outcomes have already been recorded individually. Close the
   collection only after its outstanding work returns, carrying the failed
   members with the successful item results and completed member positions. *)
integralExecutionFinishAssembly[state_,id_Integer] := Module[
  {group=state[["ActiveCollections",Key[id]]],failed,route,partial,affected,recorded},
  If[Length[group["Results"]]+Length[group["Failed"]]<group["ItemCount"] ||
      Length[group["Assembled"]]<Length[group["AssemblyMembers"]],Return[{}]];
  failed=Select[Values[group["Assembled"]],KeyExistsQ[#,"Failure"]&];
  route=integralExecutionRouteQ[group["Method"]];
  partial = !route && integralExecutionPartialQ[group];
  If[failed=!={} && !route && !partial,Return[integralExecutionFailCollection[state,id,
    Failure["IntegralCollectionAssemblyFailed",<|"Failures"->Lookup[failed,"Failure"]|>]]]];
  integralExecutionDrop[state[["ActiveCollections"]],id];
  affected=If[partial,Union[Flatten[
      $integralReductionModules[group["Method"]]["Collection"]["ItemMembers"][group["Context"]][[Keys[group["Failed"]]]]],
      Flatten[Lookup[failed,"Members",{}]]],{}];
  If[affected=!={},
    integralExecutionAssociate[state[["FailedCollections"]],id->integralExecutionCollectionRecord[state,group,True]];
    recorded=integralExecutionRecordFailure[state,Flatten[group["SourceGroups"][[affected]],1],"Collection",group["Method"],
      Failure["IntegralCollectionFailed",<|"Method"->group["Method"],"ItemFailures"->Lookup[group,"Failed",<||>],
        "Failure"->If[failed==={},None,Failure["IntegralCollectionAssemblyFailed",<|"Failures"->Lookup[failed,"Failure"]|>]]|>]];
    Return[If[FailureQ[recorded],recorded,integralExecutionCollect[state]],Module]];
  integralExecutionCollect[state]
];

(* A failed item leaves the execution: its sources are no longer pending,
   keep their inputs, and the failure is kept with them. *)
integralExecutionRecordFailure[state_,indices_List,kind_,method_,failure_] := Module[
  {n=Length[state["Failures"]]+1,entry,recorded},
  entry=<|"Kind"->kind,"Method"->method,"Sources"->integralExecutionSourcesOf[state,indices],"Failure"->failure|>;
  integralExecutionAssociate[state[["Failures"]],n->entry];
  (* A source failed at admission keeps its binding for reports and logs. *)
  integralExecutionAssociate[state[["Bindings"]],KeyTake[state["PendingAdmissions"],indices]];
  integralExecutionDrop[state[["PendingAdmissions"]],indices];
  integralExecutionDrop[state[["PendingEvaluations"]],indices];
  integralExecutionAssociate[state[["FailedIndices"]],AssociationThread[indices,ConstantArray[True,Length[indices]]]];
  recorded=integralRecordItem["ItemFailed",n,entry];
  If[FailureQ[recorded],recorded,Null]
];

(* A routed item failure is reported while its collection goes on. *)
integralExecutionNoteFailure[state_,indices_List,kind_,method_,failure_] := Module[
  {n=Length[state["Failures"]]+1,entry,recorded},
  entry=<|"Kind"->kind,"Method"->method,"Sources"->integralExecutionSourcesOf[state,indices],"Failure"->failure|>;
  integralExecutionAssociate[state[["Failures"]],n->entry];
  recorded=integralRecordItem["ItemFailed",n,entry];
  If[FailureQ[recorded],recorded,Null]
];

(* The members of a failed collection keep their inputs. A collection that
   does not route failures is carried with its prepared state and completed
   items; members without an input outcome are represented by it. *)
integralExecutionFailCollection[state_,id_Integer,extra_] := Module[
  {group=state[["ActiveCollections",Key[id]]],failure,carry,recorded},
  integralExecutionDrop[state[["ActiveCollections"]],id];
  failure=Failure["IntegralCollectionFailed",<|"Method"->group["Method"],
    "ItemFailures"->Lookup[group,"Failed",<||>],"Failure"->extra|>];
  carry=ListQ[Lookup[group,"Inputs",None]] && !integralExecutionRouteQ[group["Method"]];
  If[carry,integralExecutionAssociate[state[["FailedCollections"]],
    id->integralExecutionCollectionRecord[state,group,True]]];
  recorded=integralExecutionRecordFailure[state,integralExecutionPendingIndices[group],"Collection",group["Method"],failure];
  If[FailureQ[recorded],recorded,integralExecutionCollect[state]]
];

(* Without isolation a failure stops the execution, as any error does. *)
integralExecutionItemFailed[state_,binding_Association,failure_] := Module[
  {id=Lookup[binding,"CollectionID",None],group,recorded,indices},
  If[!TrueQ[state["Isolate"]] || integralExecutionRecordFailureQ[failure],Return[failure]];
  If[id=!=None && KeyExistsQ[state["ActiveCollections"],id],
    group=state[["ActiveCollections",Key[id]]];
    Return[Switch[binding["Kind"],
      "CollectionEvaluate",
        If[KeyExistsQ[group["Results"],binding["ItemIndex"]],
          (* the continuation of a complete collection failed *)
          integralExecutionFailCollection[state,id,failure],
          indices=If[KeyExistsQ[$integralReductionModules[group["Method"]]["Collection"],"ItemMembers"],Flatten[group["SourceGroups"][[
            $integralReductionModules[group["Method"]]["Collection"]["ItemMembers"][group["Context"]][[binding["ItemIndex"]]]]],1],
            integralExecutionPendingIndices[group]];
          recorded=integralExecutionNoteFailure[state,indices,"CollectionItem",group["Method"],failure];
          If[FailureQ[recorded],Return[recorded,Module]];
          If[integralExecutionRouteQ[group["Method"]],
            AssociateTo[group[["Results"]],binding["ItemIndex"]->failure],
            group=Append[group,"Failed"->Append[group["Failed"],binding["ItemIndex"]->failure]]];
          integralExecutionAssociate[state[["ActiveCollections"]],id->group];
          integralExecutionItemsReturned[state,id]],
      "CollectionAssemble",
        If[KeyExistsQ[group["AssemblyMembers"],binding["ItemIndex"]] && !KeyExistsQ[group["Assembled"],binding["ItemIndex"]],
          AssociateTo[group[["Assembled"]],binding["ItemIndex"]-><|
            "SourceIndices"->binding["SourceIndices"],"Failure"->failure,
            "Members"->group["AssemblyMembers"][binding["ItemIndex"]]|>];
          integralExecutionAssociate[state[["ActiveCollections"]],id->group];
          recorded=If[integralExecutionRouteQ[group["Method"]],
            integralExecutionRecordFailure[state,binding["SourceIndices"],"CollectionAssemble",group["Method"],failure],
            integralExecutionNoteFailure[state,binding["SourceIndices"],"CollectionAssemble",group["Method"],failure]];
          If[FailureQ[recorded],recorded,integralExecutionFinishAssembly[state,id]],
          integralExecutionFailCollection[state,id,failure]],
      _,integralExecutionFailCollection[state,id,failure]],Module]];
  recorded=integralExecutionRecordFailure[state,Lookup[binding,"SourceIndices",{}],binding["Kind"],
    Lookup[binding,"Method",None],failure];
  If[FailureQ[recorded],recorded,integralExecutionCollect[state]]
];

(* A carried collection continues from its completed items: only missing
   items are dispatched; a complete one proceeds to its continuation. *)
integralExecutionRestoreCollection[state_,record_Association,groups_List] := Module[
  {id=++state[["NextCollection"]],group,inputs=record["Inputs"],results=Lookup[record,"Results",<||>],
   indices=Flatten[groups,1]},
  group=<|"Method"->record["Method"],"SourceGroups"->groups,"SourceIndices"->indices,
    "Works"->record["Works"],"ReductionPaths"->Lookup[record,"ReductionPaths",ConstantArray[{},Length[record["Works"]]]],
    "UnresolvedWork"->Lookup[record,"UnresolvedWork",{}],"Context"->record["Context"],
    "ItemCount"->Length[inputs],"Results"->results,"Assembled"-><||>,"AssemblyMembers"-><||>,"Failed"-><||>,
    "Inputs"->inputs,"Completed"->Lookup[record,"Completed",{}]|>;
  If[KeyExistsQ[record,"Stage"],group=Append[group,"Stage"->record["Stage"]]];
  integralExecutionAssociate[state[["ActiveCollections"]],id->group];
  With[{pending=integralExecutionPendingIndices[group]},integralExecutionAssociate[state[["PendingEvaluations"]],
    AssociationThread[pending,ConstantArray[True,Length[pending]]]]];
  integralExecutionItemPackets[state,id,Complement[Range[Length[inputs]],Keys[results]]]
];

integralExecutionAccept[state_,work_Association,value_] := Module[{indices=work["SourceIndices"],ready},
  If[work["Kind"]==="Admission",
    ready=integralExecutionRegister[state,value,First[indices],state["PendingAdmissions"][First[indices]]];
    If[FailureQ[ready],Return[ready]];
    integralExecutionDrop[state[["PendingAdmissions"]],First[indices]];
    Return[Join[ready,integralExecutionCollect[state]]]];
  If[MemberQ[{"CollectionPrepare","CollectionEvaluate","CollectionAssemble"},work["Kind"]],
    Return[integralExecutionAcceptCollection[state,work,value]]];
  integralExecutionComplete[state,indices,value]
];

integralExecutionFinish[state_Association] := Which[
  TrueQ[state["PauseCollections"]],
    Join[<|"Bindings"->KeySort[state["Bindings"]],"Evaluations"->KeySort[state["Evaluations"]],
      "Collections"->Values[state["PausedCollections"]]|>,
      If[TrueQ[state["Isolate"]],<|"Failures"->Values[state["Failures"]],
        "FailedInputs"->KeySort[KeyTake[state["SourceInputs"],Keys[state["FailedIndices"]]]]|>,<||>]],
  TrueQ[state["Isolate"]],
    <|"Evaluations"->KeySort[state["Evaluations"]],"Failures"->Values[state["Failures"]],
      "FailedIndices"->Sort[Keys[state["FailedIndices"]]],"Collections"->Values[state["FailedCollections"]],
      "UsedItemResults"->Keys[state["UsedItemResults"]]|>,
  True,Values[KeySort[state["Evaluations"]]]
];

(* Only an already completed reduction hands its continuation back. Arbitrary
   calls made inside a mathematical evaluator are never interrupted. The work
   path crosses dispatch boundaries so a cycle cannot evade the existing check. *)
integralCollectionContinue[input_,target_Symbol,context_Association,origin_Association] := Module[{plan},
  plan=integralAdmitSource[IntegralReductionInput[input,origin],context,target];
  If[FailureQ[plan],Return[plan]];
  Throw[<|"Continuation"->plan,"ReductionPath"->$integralReductionWorkPath,
    "UnresolvedWork"->Keys[$integralUnresolvedWork]|>,integralCollectionTag]
];

integralCollectionWork[packet_Association,context_Association,target_Symbol:BareIntegralEvaluationIR] := integralWithEvaluationScope[Module[
  {definition,value,operations,input,results,method,resultTarget,work,origin},
  Scan[integralRecordUnresolvedWork,Lookup[Lookup[packet,"Definition",<||>],"UnresolvedWork",{}]];
  value=Switch[packet["Kind"],
    "Admission",integralAdmitSource[packet["Input"],context,target],
    "Evaluate",
      definition=packet["Definition"];
      Catch[Block[{$integralReductionContinuation=integralCollectionContinue,
          $integralReductionWorkPath=definition["ReductionPath"]},
        integralPipelineRun[packet["Input"],definition["Steps"],context]],integralCollectionTag],
    "CollectionPrepare"|"CollectionEvaluate"|"CollectionAssemble",
      definition=packet["Definition"];method=definition["Method"];
      operations=$integralReductionModules[method]["Collection"];input=packet["Input"];
      Switch[packet["Kind"],
        "CollectionPrepare",operations["Prepare"][input],
        "CollectionEvaluate",operations["Evaluate"][input],
        "CollectionAssemble",
          resultTarget=definition["Target"];
          results=operations["Assemble"][input["Data"],input["Works"][[All,2]]];
          If[FailureQ[results],Return[results]];
          origin=<|"Sources"->Flatten[Lookup[input["Works"][[All,3]],"Sources"],1],
            "RegulatorExpansion"->First[Lookup[input["Works"][[All,3]],"RegulatorExpansion"]],
            "AnalyticContext"->bareMergeAnalyticContexts[Lookup[input["Works"][[All,3]],"AnalyticContext"]]|>;
          If[FailureQ[origin["AnalyticContext"]],Return[origin["AnalyticContext"]]];
          Catch[Block[{$integralReductionContinuation=integralCollectionContinue,
              $integralReductionWorkPath=Join[input["ReductionPath"],IntegralReductionCall[#,resultTarget]&/@input["Works"]]},
            integralReductionFinish[results,resultTarget,context,origin,method]],integralCollectionTag]]];
  If[FailureQ[value] || value===$Failed || value===$Aborted,
    If[FailureQ[value],value,Failure["IntegralCollectionWorkFailed",<|"Cause"->value|>]],
    <|"Kind"->packet["Kind"],"Value"->value|>]
]];

(* A failure of the item's own mathematics, including an exhausted item time,
   is returned as the item's response, not as a failure of the queue. *)
integralExecutionThrown[value_,tag_] := Failure["IntegralItemThrew",<|"Tag"->tag,"ValueHead"->Head[value]|>];
integralExecutionItemValue[kind_,value_] := If[FailureQ[value] || value===$Failed || value===$Aborted,
  <|"Kind"->kind,"Failure"->If[FailureQ[value],value,Failure["IntegralItemFailed",<|"Cause"->value|>]]|>,value];

(* Item events for the progress log: the method acting on an item, the
   sources it belongs to, its size, and its outcome or failure. *)
integralExecutionPacketMethod[packet_Association] := Switch[packet["Kind"],
  "Evaluate",Replace[packet["Input"],{IntegralReductionWork[name_,__]:>name,
    IntegralReductionEmission[_,_,name_]:>name,_->None}],
  "CollectionPrepare"|"CollectionEvaluate"|"CollectionAssemble",Lookup[packet["Definition"],"Method",None],
  _,None];
integralExecutionResultSummary[value_] := Which[
  MatchQ[value,IntegralReductionOutcome[_,_Association]],
    <|"Outcome"->value[[2,"Kind"]],"OutcomeMethod"->If[StringQ[value[[1]]],value[[1]],"None"],
      "Blocked"->(value[[2,"Kind"]]==="Remainder" && value[[1]]===None)|>,
  AssociationQ[value] && KeyExistsQ[value,"Continuation"],<|"Outcome"->"Continuation"|>,
  AssociationQ[value] && KeyExistsQ[value,"Steps"],
    <|"Plan"->Replace[integralExecutionPacketMethod[<|"Kind"->"Evaluate","Input"->value["Input"]|>],
      Except[_String]->"None"]|>,
  AssociationQ[value] && KeyExistsQ[value,"Inputs"],<|"CollectionItems"->Length[value["Inputs"]]|>,
  True,<||>];
integralExecutionFailureTags[failure_Failure] := Module[{next},
  next[f_] := With[{data=f[[2]]},If[!AssociationQ[data],None,
    SelectFirst[{Lookup[data,"Cause",None],Lookup[data,"Failure",None],
      If[AssociationQ[Lookup[data,"ItemFailures",None]] && data["ItemFailures"]=!=<||>,
        First[data["ItemFailures"]],None]},FailureQ,None]]];
  StringRiffle[First/@NestWhileList[next,failure,FailureQ[next[#]]&]," > "]];
integralExecutionFailureTags[value_] := ToString[Short[value]];
integralExecutionLabel[state_Association,indices_List] := With[{sources=integralExecutionSourcesOf[state,indices]},
  If[AssociationQ[$integralItemRecorder] && KeyExistsQ[$integralItemRecorder,"Label"],
    $integralItemRecorder["Label"][sources],ToString[indices]]];
integralExecutionLogItem[event_String,state_Association,work_Association,method_,details_Association] :=
  If[$executionLogDirectory===None,Null,
    executionLogEvent[event,Join[<|"Kind"->work["Kind"],
      "Sources"->integralExecutionLabel[state,Lookup[work,"SourceIndices",{}]]|>,
      If[StringQ[method],<|"Method"->method|>,<||>],
      If[KeyExistsQ[work,"Phase"],KeyTake[work,{"Phase"}],
        If[AssociationQ[Lookup[work,"Input",None]],KeyTake[work["Input"],{"Phase"}],<||>]],
      If[KeyExistsQ[work,"CollectionID"],<|"Collection"->work["CollectionID"]|>,<||>],
      If[KeyExistsQ[work,"ItemIndex"],<|"Item"->work["ItemIndex"]|>,<||>],details]]];

(* One bounded queue drives fresh and resumed executions alike. *)
integralExecutionRun[initial_Association,packets_List,context_Association,workers_Integer,target_Symbol] := Module[
  {state=initial,units=<||>,expected=<||>,nextID=0,nextItems={},
   workBindings=<||>,add,prepare,accept,enqueue,run,worker},
  add[records_List] := Module[{ids=Range[nextID+1,nextID+Length[records]]},
    AssociateTo[units,AssociationThread[ids,records]];
    AssociateTo[workBindings,AssociationThread[ids,integralExecutionBinding/@records]];
    nextID+=Length[records];nextItems=Join[nextItems,ids]];
  add[packets];nextItems={};
  prepare=Function[{index,id},Module[{packet=units[id],method,logged},KeyDropFrom[units,id];
    method=integralExecutionPacketMethod[packet];
    AssociateTo[expected,index-><|"Binding"->Append[integralExecutionBinding[packet],"Method"->method],
      "Started"->AbsoluteTime[]|>];
    logged=integralExecutionLogItem["ItemStarted",state,packet,method,
      If[$executionLogDirectory===None,<||>,<|"Size"->LeafCount[packet["Input"]]|>]];
    If[FailureQ[logged],logged,KeyTake[packet,{"Kind","Input","Definition"}]]]];
  accept=Function[{index,response},Module[{entry=expected[index],binding,ready,failure=None,logged},
    binding=entry["Binding"];
    If[KeyExistsQ[response,"Failure"],
      failure=response["Failure"];ready=integralExecutionItemFailed[state,binding,failure],
      ready=integralExecutionAccept[state,binding,response["Value"]];
      If[FailureQ[ready] && TrueQ[state["Isolate"]] && !integralExecutionRecordFailureQ[ready],
        failure=ready;ready=integralExecutionItemFailed[state,binding,failure]]];
    logged=integralExecutionLogItem[If[failure===None,"ItemFinished","ItemFailed"],state,binding,binding["Method"],
      Join[<|"ElapsedSeconds"->Round[AbsoluteTime[]-entry["Started"],0.01]|>,
        If[failure===None,integralExecutionResultSummary[response["Value"]],
          <|"Failure"->integralExecutionFailureTags[failure]|>]]];
    If[FailureQ[logged],Return[logged,Module]];
    If[FailureQ[ready],Return[ready,Module]];add[ready];KeyDropFrom[expected,index];KeyDropFrom[workBindings,index];Null]];
  enqueue=Function[{index,value},With[{ready=nextItems},nextItems={};ready]];
  (* Classification pauses at shared operations, not at an earlier change of
     representation. Carry that choice into workers; ordinary reduction
     rounds still return the first module's outcome. *)
  worker=With[{sharedContext=context,resultHead=target,
      continueOutcomes=TrueQ[initial["PauseCollections"]],seconds=initial["ItemTimeSeconds"]},
    Function[packet,Block[{$integralReductionContinueOutcomes=continueOutcomes},
      integralExecutionItemValue[packet["Kind"],If[seconds===Infinity,
        Catch[integralCollectionWork[packet,sharedContext,resultHead],_,integralExecutionThrown],
        TimeConstrained[Catch[integralCollectionWork[packet,sharedContext,resultHead],_,integralExecutionThrown],
          seconds,Failure["ItemTimeExhausted",<|"ItemTimeSeconds"->seconds|>]]]]]]];
  run=executionRunBoundedQueue[Range[nextID],worker,workers,prepare,accept,
    <|"UseWorkers"->(workers>1),"Enqueue"->enqueue,"EnqueuePosition"->"Front"|>];
  If[FailureQ[run],Return[Failure["IntegralPlanExecutionIncomplete",<|"Cause"->run,
    "WorkBindings"->workBindings,"PendingAdmissionIndices"->Keys[state["PendingAdmissions"]],
    "CompletedEvaluationSourceIndices"->Keys[state["CompletedIndices"]]|>]]];
  integralExecutionFinish[state]
];

(* Runtime capabilities of this invocation never enter paused mathematical
   data. They are replaced by references and bound again from the context of
   the invocation that resumes the collections. Scheduler paths and unresolved
   work keys are transient and are not carried across the pause. *)
integralExecutionRuntimeRules[context_Association] :=
  KeyValueMap[#2->IntegralRuntimeCapability[#1]&,KeyTake[context,{"IBPBackend","AnalyticBackend"}]];

(* Options: Isolate keeps failed items out of the queue's failure;
   ItemTimeSeconds bounds one item; ItemResults offers recorded collection
   item results by identity. Completed source outcomes of an interrupted
   invocation and Restored carried collections, in source-binding form,
   continue without admission. *)
integralExecuteCollection[inputs_List,context_Association,workers_Integer,
    target_Symbol:BareIntegralEvaluationIR,pause_:False,options_Association:<||>] := Module[
  {state=integralExecutionState[target,pause,options],packets,sealed,preparedContext,result,recorded,
   missing,groups,indices,more,next={},admitted,members={},claim,fresh,resume},
  preparedContext=integralPrepareContext[context];If[FailureQ[preparedContext],Return[preparedContext]];
  state[["RuntimeRules"]]=integralExecutionRuntimeRules[preparedContext];
  resume=KeyTake[options,{"Completed","Restored"}];
  missing=integralExecutionMissingCapabilities[resume,preparedContext];If[FailureQ[missing],Return[missing]];
  resume=resume/.(Reverse/@state["RuntimeRules"]);
  packets=integralExecutionSourcePackets[state,inputs];If[FailureQ[packets],Return[packets]];
  (* A recorded source supplied as an input is not admitted again; a
     member without an input, from a family stage, gets its own index. *)
  admitted=Association[KeyValueMap[Sort[integralSourceIDs[#2]]->#1&,state["PendingAdmissions"]]];
  claim[sources_List] := Module[{key=Sort[integralSourceIDs[sources]],i},
    i=If[KeyExistsQ[admitted,key],admitted[key],++state[["NextSource"]]];
    integralExecutionDrop[state[["PendingAdmissions"]],i];
    integralExecutionAssociate[state[["Bindings"]],i->sources];
    AppendTo[members,i];i];
  Do[indices=claim/@item["Replaces"];
    integralExecutionAssociate[state[["Evaluations"]],indices->item["Value"]];
    integralExecutionAssociate[state[["CompletedIndices"]],AssociationThread[indices,ConstantArray[True,Length[indices]]]];
    recorded=integralRecordItem["SourceCompleted",item["Replaces"],item["Value"]];
    If[FailureQ[recorded],Return[recorded,Module]],{item,Lookup[resume,"Completed",{}]}];
  (* A member a carried collection already completed has its own outcome
     elsewhere: it keeps a position in the collection, not that input. *)
  fresh[sources_List] := With[{i=++state[["NextSource"]]},
    integralExecutionAssociate[state[["Bindings"]],i->sources];i];
  Do[groups=MapIndexed[If[MemberQ[Lookup[record,"Completed",{}],First[#2]],fresh/@#1,claim/@#1]&,
      record["MemberSources"]];
    more=integralExecutionRestoreCollection[state,record,groups];
    If[FailureQ[more],Return[more,Module]];next=Join[next,more],{record,Lookup[resume,"Restored",{}]}];
  packets=Select[packets,!MemberQ[members,First[#["SourceIndices"]]]&];
  sealed=integralExecutionSealSources[state];
  result=integralExecutionRun[state,Join[packets,next,sealed],preparedContext,workers,target];
  If[FailureQ[result] || !TrueQ[pause],Return[result]];
  Join[result,<|"Collections"->Map[Join[#,<|"ReductionPaths"->ConstantArray[{},Length[#["Works"]]],
    "UnresolvedWork"->{}|>]&,result["Collections"]/.state["RuntimeRules"]]|>]
];

(* Resume paused collections: their classification is reused and only the
   collection items not yet recorded, assembly and continuation are executed. *)
integralResumeCollections[paused_Association,context_Association,workers_Integer,target_Symbol,
    options_Association:<||>] := Module[
  {state=integralExecutionState[target,False,options],preparedContext,missing,collections,packets={},more},
  preparedContext=integralPrepareContext[context];If[FailureQ[preparedContext],Return[preparedContext]];
  state[["RuntimeRules"]]=integralExecutionRuntimeRules[preparedContext];
  missing=integralExecutionMissingCapabilities[paused["Collections"],preparedContext];
  If[FailureQ[missing],Return[missing]];
  collections=paused["Collections"]/.(Reverse/@state["RuntimeRules"]);
  state[["Bindings"]]=paused["Bindings"];
  state[["NextSource"]]=Max[0,Keys[paused["Bindings"]]];
  state[["SourceComplete"]]=True;
  state[["Evaluations"]]=paused["Evaluations"];
  state[["CompletedIndices"]]=AssociationThread[Flatten[Keys[paused["Evaluations"]],1],True];
  Do[more=integralExecutionRestoreCollection[state,c,c["SourceGroups"]];
    If[FailureQ[more],Return[more,Module]];packets=Join[packets,more],{c,collections}];
  integralExecutionRun[state,packets,preparedContext,workers,target]
];
