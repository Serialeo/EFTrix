(* Collection execution tracks input provenance and completed mathematical
   operations. Workers receive only the current input and its operation
   definition, sharing the prepared request context once. The item, one
   integral's operation or one item of a shared collection, is the unit of
   scheduling, recording and failure. With isolation, a failed item keeps its
   input, its failure is returned with the result and the other items go on.
   A stage recorder, when present, receives every completed item's own new
   result: an integral's outcome, or a collection item's result under the item's
   identity, and every shared collection a round prepares. A continuation
   restores that collection instead of preparing one again from its remaining
   members, which could choose other items for the same mathematics; a
   recorded result of the same item is then used instead of a new run. *)
ClearAll[integralExecutionState,integralExecutionAdmissionPackets,integralExecutionSealInputs,
  integralExecutionRegister,integralExecutionAccept,integralExecutionFinish,integralCollectionWork,
  integralExecuteCollection,
  integralExecutionBinding,integralExecutionPlan,integralExecutionCollect,integralExecutionComplete,
  integralExecutionAcceptCollection,integralExecutionAssemblePackets,integralCollectionContinue,
  integralExecutionAdvanceCollection,
  integralExecutionRun,integralExecutionRuntimeRules,integralResumeCollections,
  integralExecutionBindingsOf,integralExecutionCollectionRecord,
  integralExecutionMissingCapabilities,integralExecutionRestoreCollection,integralExecutionFinishAssembly,
  integralExecutionFailCollection,integralExecutionRecordFailure,integralExecutionItemFailed,
  integralExecutionRecordFailureQ,integralExecutionItemValue,integralExecutionThrown,
  integralExecutionPacketMethod,integralExecutionResultSummary,integralExecutionFailureTags,
  integralExecutionLabel,integralExecutionLogItem,integralRecordItem,integralExecutionRouteQ,
  integralExecutionNoteFailure,integralBindingIDs,integralExecutionAddEntry,integralExecutionPartialQ,
  integralExecutionPendingIndices,integralItemForm,
  integralItemKey,integralItemCanonicalResult,integralItemRestoreResult,
  integralExecutionItemPackets,integralExecutionItemsReturned,integralExecutionReadyMembers,integralExecutionMemberItems,$integralItemRecorder];
SetAttributes[{integralExecutionAdmissionPackets,integralExecutionSealInputs,
  integralExecutionRegister,integralExecutionAccept,integralExecutionPlan,integralExecutionCollect,
  integralExecutionComplete,integralExecutionAcceptCollection,
  integralExecutionAssemblePackets,
  integralExecutionAdvanceCollection,
  integralExecutionRestoreCollection,
  integralExecutionFinishAssembly,integralExecutionFailCollection,integralExecutionRecordFailure,
  integralExecutionItemFailed,integralExecutionNoteFailure,integralExecutionAddEntry,
  integralExecutionItemPackets,integralExecutionItemsReturned},HoldFirst];
$integralItemRecorder=None;

(* The recorder is a controller-side writer of accepted items. Its own file
   failures are real errors: they are never isolated as item failures. *)
integralRecordItem[event_String,arguments___] := If[AssociationQ[$integralItemRecorder] &&
    KeyExistsQ[$integralItemRecorder,event],$integralItemRecorder[event][arguments],Null];
integralExecutionRecordFailureQ[Failure["ParallelExecutionIncomplete",details_Association]] :=
  integralExecutionRecordFailureQ[Lookup[details,"Cause",None]];
integralExecutionRecordFailureQ[value_] :=
  MatchQ[value,Failure["StageItemRecordFailed"|"StageItemReadFailed"|"ProgressLogOpenFailed"|"ProgressLogWriteFailed",_]];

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
integralExecutionPendingIndices[group_Association] := Flatten[group["IntegralGroups"][[
  Complement[Range[Length[group["IntegralGroups"]]],Lookup[group,"Completed",{}]]]],1];

(* With PauseCollections, each shared collection stops after its Prepare
   (classification) has run; its prepared inputs are returned instead of
   being executed. Every other integral finishes in the same run. *)
integralExecutionState[pause_,options_Association] := <|
  "InputIntegralBindings"-><||>,"NextInput"->0,"PendingAdmissions"-><||>,"InputsSealed"->False,
  "PendingEvaluations"-><||>,"Collections"-><||>,"ActiveCollections"-><||>,"NextCollection"->0,
  "Evaluations"-><||>,"CompletedIndices"-><||>,"PauseCollections"->TrueQ[pause],"PausedCollections"-><||>,
  "Isolate"->TrueQ[Lookup[options,"Isolate",False]],"ItemTimeSeconds"->Lookup[options,"ItemTimeSeconds",Infinity],
  "Failures"-><||>,"FailedIndices"-><||>,"FailedCollections"-><||>,"RuntimeRules"->{},"Inputs"-><||>,
  "ItemResults"->Lookup[options,"ItemResults",<||>],"UsedItemResults"-><||>|>;

integralExecutionBinding[packet_Association] :=
  Join[KeyTake[packet,{"Kind","IntegralIndices","CollectionID","ItemIndex"}],
    If[AssociationQ[Lookup[packet,"Input",None]],KeyTake[packet["Input"],{"Phase"}],<||>]];

(* The integral IDs of any nesting of integral-binding lists; none for an empty one. *)
integralBindingIDs[bindings_] := Cases[Flatten[{bindings}],binding_Association:>binding["ID"]];

(* Integral bindings of execution indices, admitted or still waiting. *)
integralExecutionBindingsOf[state_Association,indices_List] :=
  Lookup[Join[state["PendingAdmissions"],state["InputIntegralBindings"]],indices,{}];

(* Identity of a collection item across invocations: its method and input,
   with runtime capabilities replaced by references and generated symbols
   (name$n) numbered by first occurrence; association keys are included. A
   result is recorded with the generated symbols of its input numbered as in
   its identity and renamed into the symbols of the current input when used.
   Generated symbols the result introduces keep their names, as in stage
   files: a restored result and the outcomes recorded beside it refer to the
   same symbols, so one master function keeps one name across invocations.
   The key is taken on a copy of the item: hashing an expression leaves a
   hash value with each of its subexpressions, and the items of a round share
   their integrals and functions with the data the controller holds, which
   would grow by as much again. *)
integralItemForm[expr_,rules_List] := (HoldComplete[expr]/.rules)/.Association->Inactive[Association];
integralItemKey[method_String,input_,rules_List] := IntegerString[
  executionCanonicalHash[BinaryDeserialize[BinarySerialize[integralItemForm[{method,input},rules]]]],16,64];
integralItemCanonicalResult[input_,result_,rules_List] :=
  executionCanonicalRename[integralItemForm[result,rules],executionGeneratedSymbols[integralItemForm[input,rules]]];
integralItemRestoreResult[input_,canonical_HoldComplete,rules_List] := With[
  {back=MapIndexed[Replace[#1,HoldComplete[s_]:>(Indexed["GeneratedSymbol",#2]:>s)]&,
    executionGeneratedSymbols[integralItemForm[input,rules]]]},
  ReleaseHold[Activate[canonical/.Dispatch[back],Association]]/.(Reverse/@rules)];

(* A collection in integral-binding form: method, member work, prepared context
   and inputs, and its successful item results. Runtime capabilities are
   replaced by references; scheduler paths and unresolved work keys are
   transient and are not kept. *)
integralExecutionCollectionRecord[state_Association,group_Association] := Join[
  KeyTake[group,{"Method","Works","Context","Inputs","Stage","Completed"}],
  <|"MemberIntegralBindings"->(integralExecutionBindingsOf[state,#]&/@group["IntegralGroups"]),
    "Results"->Select[group["Results"],!FailureQ[#]&]|>]/.state["RuntimeRules"];

integralExecutionMissingCapabilities[records_,preparedContext_Association] := With[{missing=Complement[
    Cases[records,reference_?(RecordQ["IntegralRuntimeCapability"]):>reference["RuntimeCapability"],Infinity],
    Keys[KeyTake[preparedContext,{"IBPBackend"}]]]},
  If[missing==={},None,Failure["RuntimeCapabilityRequired",<|"Capabilities"->DeleteDuplicates[missing]|>]]];

integralExecutionAdmissionPackets[state_,work_List] := Module[{indices,bindings},
  bindings=Lookup[integralReductionOrigin/@work,"IntegralBindings"];
  indices=Range[state["NextInput"]+1,state["NextInput"]+Length[work]];
  state[["NextInput"]]+=Length[work];
  AssociateTo[state[["PendingAdmissions"]],AssociationThread[indices,bindings]];
  (* With isolation a failed integral keeps its own input. *)
  If[TrueQ[state["Isolate"]],AssociateTo[state[["Inputs"]],AssociationThread[indices,work]]];
  MapThread[Function[{i,input},<|"Kind"->"Admission","IntegralIndices"->{i},"Input"->input|>],{indices,work}]
];

(* Finish ordinary work before collecting shared operations. An integral may
   reach such an operation through an evaluated representation, not just its
   initial admission. Sealing the inputs alone does not close this set. *)
integralExecutionCollect[state_] := Module[{packets,entries,id,indices,group},
  If[!TrueQ[state["InputsSealed"]] || state["PendingAdmissions"]=!=<||> ||
      state["PendingEvaluations"]=!=<||> || state["Collections"]===<||>,Return[{}]];
  packets=KeyValueMap[Function[{name,records},
    entries=SortBy[records,Function[r,r["IntegralIndices"]]];
    indices=Flatten[Lookup[entries,"IntegralIndices"],1];
    id=++state[["NextCollection"]];
    group=<|"Method"->name,"IntegralGroups"->Lookup[entries,"IntegralIndices"],"IntegralIndices"->indices,
      "Works"->Lookup[entries,"Input"],"ReductionPaths"->Lookup[entries,"ReductionPath"],
      "UnresolvedWork"->DeleteDuplicates[Flatten[Lookup[entries,"UnresolvedWork"],1]],"Failed"-><||>|>;
    AssociateTo[state[["ActiveCollections"]],id->group];
    AssociateTo[state[["PendingEvaluations"]],
      AssociationThread[indices,ConstantArray[True,Length[indices]]]];
    <|"Kind"->"CollectionPrepare","IntegralIndices"->indices,"CollectionID"->id,
      "Input"->Lookup[group["Works"],"Prepared"],"Definition"-><|"Method"->name,"UnresolvedWork"->group["UnresolvedWork"]|>|>
  ],state["Collections"]];
  state[["Collections"]]=<||>;packets
];

integralExecutionSealInputs[state_] := (
  state[["InputsSealed"]]=True;integralExecutionCollect[state]
);

integralExecutionPlan[state_,entry_Association,indices_List,path_List:{},unresolved_List:{}] := Module[
  {definition,input},
  input=entry["Input"];
  If[RecordQ["IntegralReductionWork"][input] && MemberQ[path,input],
    Return[Failure["IntegralReductionCycle",<|"Stage"->"Evaluation","Method"->input["Method"]|>]]];
  If[RecordQ["IntegralReductionWork"][input] &&
      entry["Steps"]==={{integralExecuteReduction,{}}} &&
      KeyExistsQ[$integralReductionModules[input["Method"]],"Collection"],
    Return[integralExecutionAddEntry[state,indices,input["Method"],
      <|"Input"->input,"ReductionPath"->path,"UnresolvedWork"->unresolved|>]]];
  definition=<|"Steps"->entry["Steps"],"ReductionPath"->path,"UnresolvedWork"->unresolved|>;
  AssociateTo[state[["PendingEvaluations"]],
    AssociationThread[indices,ConstantArray[True,Length[indices]]]];
  {<|"Kind"->"Evaluate","IntegralIndices"->indices,"Input"->input,"Definition"->definition|>}
];

(* An integral that reached a shared operation waits for the other members. *)
integralExecutionAddEntry[state_,indices_List,name_String,entry_Association] := (
  AssociateTo[state[["Collections"]],
    name->Append[Lookup[state["Collections"],name,{}],Append[entry,"IntegralIndices"->indices]]];{});

integralExecutionRegister[state_,entry_Association,index_Integer,binding_List] := (
  AssociateTo[state[["InputIntegralBindings"]],index->binding];
  integralExecutionPlan[state,entry,{index}]
);

integralExecutionComplete[state_,indices_List,value_] := Module[{ready={},next,recorded},
  KeyDropFrom[state[["PendingEvaluations"]],indices];
  If[AssociationQ[value] && Sort[Keys[value]]==={"Continuation","ReductionPath","UnresolvedWork"},
    next=integralExecutionPlan[state,value["Continuation"],indices,value["ReductionPath"],value["UnresolvedWork"]];
    If[FailureQ[next],Return[next,Module]];ready=Join[ready,next],
    recorded=integralRecordItem["IntegralCompleted",integralExecutionBindingsOf[state,indices],value];
    If[FailureQ[recorded],Return[recorded,Module]];
    AssociateTo[state[["Evaluations"]],Rule[indices,value]];
    Do[AssociateTo[state[["CompletedIndices"]],index->True],{index,indices}]];
  Join[ready,integralExecutionCollect[state]]
];

(* Assembly consumes the requested member groups and the available results
   under their original item indices. Dispatched groups are never sent twice. *)
integralExecutionAssemblePackets[state_,id_Integer,members_List] := Module[{group,data,indices},
  If[members==={},Return[{}]];
  group=state[["ActiveCollections",Key[id]]];
  data=$integralReductionModules[group["Method"]]["Collection"]["AssemblyData"][
    group["Context"],group["Results"],members];
  If[FailureQ[data],Return[data]];
  indices=Length[group["AssemblyMembers"]]+Range[Length[data]];
  group=Append[group,"AssemblyMembers"->Join[group["AssemblyMembers"],AssociationThread[indices,Lookup[data,"Members"]]]];
  AssociateTo[state[["ActiveCollections"]],id->group];
  Table[<|"Kind"->"CollectionAssemble","CollectionID"->id,
    "ItemIndex"->indices[[k]],"IntegralIndices"->Flatten[group["IntegralGroups"][[data[[k,"Members"]]]],1],
    "Input"-><|"Data"->data[[k,"Data"]],"Works"->group["Works"][[data[[k,"Members"]]]],
      "ReductionPath"->DeleteDuplicates[Flatten[group["ReductionPaths"][[data[[k,"Members"]]]],1]]|>,
    "Definition"-><|"Method"->group["Method"],"UnresolvedWork"->group["UnresolvedWork"]|>|>,{k,Length[data]}]
];

(* A terminal collection with declared dependencies can assemble a member as
   soon as its own items have returned, while unrelated items keep running. *)
integralExecutionReadyMembers[group_Association] := Module[{pending,items},
  pending=Complement[Range[Length[group["Works"]]],Lookup[group,"Completed",{}],
    Flatten[Values[group["AssemblyMembers"]]]];
  items=Lookup[group,"MemberItems",integralExecutionMemberItems[group]];
  Select[pending,Function[member,AllTrue[Lookup[items,member,{}],KeyExistsQ[group["Results"],#]&]]]
];

(* The items each member needs, the inverse of ItemMembers; the context of
   a terminal collection does not change. *)
integralExecutionMemberItems[group_Association] := With[
  {dependencies=$integralReductionModules[group["Method"]]["Collection"]["ItemMembers"][group["Context"]]},
  GroupBy[Flatten[MapIndexed[Function[{members,item},{#,First[item]}&/@members],dependencies],1],First->Last]];

(* Incremental operations append only newly ready mathematical items. A
   member is assembled as soon as the operation reports its dependencies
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
    AssociateTo[state[["ActiveCollections"]],id->group];
    members=Complement[advanced["ReadyMembers"],Lookup[group,"Completed",{}],Flatten[Values[group["AssemblyMembers"]]]];
    more=integralExecutionAssemblePackets[state,id,members];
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
  {group=state[["ActiveCollections",Key[id]]],keys=<||>,packets={},key,recorded,ready,operations,dependencies,restored},
  operations=$integralReductionModules[group["Method"]]["Collection"];
  If[AssociationQ[$integralItemRecorder] || state["ItemResults"]=!=<||>,
    Do[key=integralItemKey[group["Method"],group["Inputs"][[i]],state["RuntimeRules"]];
      AssociateTo[keys,i->key];
      If[KeyExistsQ[state["ItemResults"],key],
        restored=integralItemRestoreResult[group["Inputs"][[i]],state["ItemResults"][key],state["RuntimeRules"]];
        If[FailureQ[restored],Return[restored,Module]];
        AssociateTo[state[["UsedItemResults"]],key->True];
        If[!KeyExistsQ[operations,"ResumeItem"] || TrueQ[operations["ResumeItem"][group["Inputs"][[i]],restored]],
          AssociateTo[group[["Results"]],i->restored];
          recorded=integralRecordItem["CollectionItem",key,state["ItemResults"][key]];
          If[FailureQ[recorded],Return[recorded,Module]]]],
      {i,items}]];
  group=Append[group,"ItemKeys"->Join[Lookup[group,"ItemKeys",<||>],keys]];
  AssociateTo[state[["ActiveCollections"]],id->group];
  dependencies=If[KeyExistsQ[operations,"ItemMembers"],operations["ItemMembers"][group["Context"]],None];
  packets=Table[<|"Kind"->"CollectionEvaluate","IntegralIndices"->If[dependencies===None,group["IntegralIndices"],
        Flatten[group["IntegralGroups"][[dependencies[[i]]]],1]],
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
    If[!KeyExistsQ[group,"MemberItems"],
      group=Append[group,"MemberItems"->integralExecutionMemberItems[group]];
      AssociateTo[state[["ActiveCollections"]],id->group]];
    ready=integralExecutionAssemblePackets[state,id,integralExecutionReadyMembers[group]];
    If[FailureQ[ready],Return[If[TrueQ[state["Isolate"]] && !integralExecutionRecordFailureQ[ready],
      integralExecutionFailCollection[state,id,ready],ready]]];
    finished=integralExecutionFinishAssembly[state,id];
    Return[If[FailureQ[finished],finished,Join[ready,finished]]]];
  Which[Length[group["Results"]]+Length[group["Failed"]]<group["ItemCount"],{},
    group["Failed"]=!=<||>,integralExecutionFailCollection[state,id,None],
    True,
      ready=integralExecutionAssemblePackets[state,id,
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
        KeyDropFrom[state[["ActiveCollections"]],id];
        KeyDropFrom[state[["PendingEvaluations"]],group["IntegralIndices"]];
        AssociateTo[state[["PausedCollections"]],
          id->Join[KeyDrop[group,{"ItemCount","Results","Assembled","AssemblyMembers","Failed",
            "ReductionPaths","UnresolvedWork"}],<|"Inputs"->inputs|>]];
        Return[{}]];
      group=Append[group,"Inputs"->inputs];
      AssociateTo[state[["ActiveCollections"]],id->group];
      recorded=integralRecordItem["CollectionPrepared",integralExecutionCollectionRecord[state,group]];
      If[FailureQ[recorded],Return[recorded]];
      integralExecutionItemPackets[state,id,Range[count]],
    "CollectionEvaluate",
      index=work["ItemIndex"];
      AssociateTo[group[["Results"]],index->value];
      AssociateTo[state[["ActiveCollections"]],id->group];
      If[AssociationQ[$integralItemRecorder],
        recorded=integralRecordItem["CollectionItem",group["ItemKeys"][index],
          integralItemCanonicalResult[group["Inputs"][[index]],value,state["RuntimeRules"]]];
        If[FailureQ[recorded],Return[recorded]]];
      integralExecutionItemsReturned[state,id],
    "CollectionAssemble",
      index=work["ItemIndex"];
      ready=integralExecutionComplete[state,work["IntegralIndices"],value];
      If[FailureQ[ready],Return[ready]];
      group=state["ActiveCollections"][id];
      AssociateTo[group[["Assembled"]],index-><||>];
      group=Append[group,"Completed"->Union[Lookup[group,"Completed",{}],group["AssemblyMembers"][index]]];
      AssociateTo[state[["ActiveCollections"]],id->group];
      finished=integralExecutionFinishAssembly[state,id];
      If[FailureQ[finished],finished,Join[ready,finished]]
  ]
];

(* Integral outcomes have already been recorded individually. Close the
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
  KeyDropFrom[state[["ActiveCollections"]],id];
  affected=If[partial,Union[Flatten[
      $integralReductionModules[group["Method"]]["Collection"]["ItemMembers"][group["Context"]][[Keys[group["Failed"]]]]],
      Flatten[Lookup[failed,"Members",{}]]],{}];
  If[affected=!={},
    AssociateTo[state[["FailedCollections"]],id->integralExecutionCollectionRecord[state,group]];
    recorded=integralExecutionRecordFailure[state,Flatten[group["IntegralGroups"][[affected]],1],"Collection",group["Method"],
      Failure["IntegralCollectionFailed",<|"Method"->group["Method"],"ItemFailures"->Lookup[group,"Failed",<||>],
        "Failure"->If[failed==={},None,Failure["IntegralCollectionAssemblyFailed",<|"Failures"->Lookup[failed,"Failure"]|>]]|>]];
    Return[If[FailureQ[recorded],recorded,integralExecutionCollect[state]],Module]];
  integralExecutionCollect[state]
];

(* A failed item leaves the execution: its integrals are no longer pending,
   keep their inputs, and the failure is kept with them. *)
integralExecutionRecordFailure[state_,indices_List,kind_,method_,failure_] := Module[
  {n=Length[state["Failures"]]+1,entry,recorded},
  entry=<|"Kind"->kind,"Method"->method,"IntegralBindings"->integralExecutionBindingsOf[state,indices],"Failure"->failure|>;
  AssociateTo[state[["Failures"]],n->entry];
  (* An integral failed at admission keeps its binding for reports and logs. *)
  AssociateTo[state[["InputIntegralBindings"]],KeyTake[state["PendingAdmissions"],indices]];
  KeyDropFrom[state[["PendingAdmissions"]],indices];
  KeyDropFrom[state[["PendingEvaluations"]],indices];
  AssociateTo[state[["FailedIndices"]],AssociationThread[indices,ConstantArray[True,Length[indices]]]];
  recorded=integralRecordItem["ItemFailed",n,entry];
  If[FailureQ[recorded],recorded,Null]
];

(* A routed item failure is reported while its collection goes on; a
   collection item is named by its collection and index, as in the log. *)
integralExecutionNoteFailure[state_,indices_List,kind_,method_,failure_,item_Association:<||>] := Module[
  {n=Length[state["Failures"]]+1,entry,recorded},
  entry=Join[<|"Kind"->kind,"Method"->method,"IntegralBindings"->integralExecutionBindingsOf[state,indices],"Failure"->failure|>,item];
  AssociateTo[state[["Failures"]],n->entry];
  recorded=integralRecordItem["ItemFailed",n,entry];
  If[FailureQ[recorded],recorded,Null]
];

(* The members of a failed collection keep their inputs. A collection that
   does not route failures is carried with its prepared state and completed
   items; members without an input outcome are represented by it. *)
integralExecutionFailCollection[state_,id_Integer,extra_] := Module[
  {group=state[["ActiveCollections",Key[id]]],failure,carry,recorded},
  KeyDropFrom[state[["ActiveCollections"]],id];
  failure=Failure["IntegralCollectionFailed",<|"Method"->group["Method"],
    "ItemFailures"->Lookup[group,"Failed",<||>],"Failure"->extra|>];
  carry=ListQ[Lookup[group,"Inputs",None]] && !integralExecutionRouteQ[group["Method"]];
  If[carry,AssociateTo[state[["FailedCollections"]],
    id->integralExecutionCollectionRecord[state,group]]];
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
          indices=If[KeyExistsQ[$integralReductionModules[group["Method"]]["Collection"],"ItemMembers"],Flatten[group["IntegralGroups"][[
            $integralReductionModules[group["Method"]]["Collection"]["ItemMembers"][group["Context"]][[binding["ItemIndex"]]]]],1],
            integralExecutionPendingIndices[group]];
          recorded=integralExecutionNoteFailure[state,indices,"CollectionItem",group["Method"],failure,
            <|"Collection"->id,"Item"->binding["ItemIndex"],
              "Input"->(group["Inputs"][[binding["ItemIndex"]]]/.state["RuntimeRules"])|>];
          If[FailureQ[recorded],Return[recorded,Module]];
          If[integralExecutionRouteQ[group["Method"]],
            AssociateTo[group[["Results"]],binding["ItemIndex"]->failure],
            group=Append[group,"Failed"->Append[group["Failed"],binding["ItemIndex"]->failure]]];
          AssociateTo[state[["ActiveCollections"]],id->group];
          integralExecutionItemsReturned[state,id]],
      "CollectionAssemble",
        If[KeyExistsQ[group["AssemblyMembers"],binding["ItemIndex"]] && !KeyExistsQ[group["Assembled"],binding["ItemIndex"]],
          AssociateTo[group[["Assembled"]],binding["ItemIndex"]-><|
            "Failure"->failure,
            "Members"->group["AssemblyMembers"][binding["ItemIndex"]]|>];
          AssociateTo[state[["ActiveCollections"]],id->group];
          recorded=If[integralExecutionRouteQ[group["Method"]],
            integralExecutionRecordFailure[state,binding["IntegralIndices"],"CollectionAssemble",group["Method"],failure],
            integralExecutionNoteFailure[state,binding["IntegralIndices"],"CollectionAssemble",group["Method"],failure]];
          If[FailureQ[recorded],recorded,integralExecutionFinishAssembly[state,id]],
          integralExecutionFailCollection[state,id,failure]],
      _,integralExecutionFailCollection[state,id,failure]],Module]];
  recorded=integralExecutionRecordFailure[state,Lookup[binding,"IntegralIndices",{}],binding["Kind"],
    Lookup[binding,"Method",None],failure];
  If[FailureQ[recorded],recorded,integralExecutionCollect[state]]
];

(* A carried collection continues from its completed items: only missing
   items are dispatched; a complete one proceeds to its continuation. *)
integralExecutionRestoreCollection[state_,record_Association,groups_List] := Module[
  {id=++state[["NextCollection"]],group,inputs=record["Inputs"],results=Lookup[record,"Results",<||>],
   indices=Flatten[groups,1]},
  group=<|"Method"->record["Method"],"IntegralGroups"->groups,"IntegralIndices"->indices,
    "Works"->record["Works"],"ReductionPaths"->ConstantArray[{},Length[record["Works"]]],
    "UnresolvedWork"->{},"Context"->record["Context"],
    "ItemCount"->Length[inputs],"Results"->results,"Assembled"-><||>,"AssemblyMembers"-><||>,"Failed"-><||>,
    "Inputs"->inputs,"Completed"->Lookup[record,"Completed",{}]|>;
  If[KeyExistsQ[record,"Stage"],group=Append[group,"Stage"->record["Stage"]]];
  AssociateTo[state[["ActiveCollections"]],id->group];
  With[{pending=integralExecutionPendingIndices[group]},AssociateTo[state[["PendingEvaluations"]],
    AssociationThread[pending,ConstantArray[True,Length[pending]]]]];
  integralExecutionItemPackets[state,id,Complement[Range[Length[inputs]],Keys[results]]]
];

integralExecutionAccept[state_,work_Association,value_] := Module[{indices=work["IntegralIndices"],ready},
  If[work["Kind"]==="Admission",
    ready=integralExecutionRegister[state,value,First[indices],state["PendingAdmissions"][First[indices]]];
    If[FailureQ[ready],Return[ready]];
    KeyDropFrom[state[["PendingAdmissions"]],First[indices]];
    Return[Join[ready,integralExecutionCollect[state]]]];
  If[MemberQ[{"CollectionPrepare","CollectionEvaluate","CollectionAssemble"},work["Kind"]],
    Return[integralExecutionAcceptCollection[state,work,value]]];
  integralExecutionComplete[state,indices,value]
];

integralExecutionFinish[state_Association] := Which[
  TrueQ[state["PauseCollections"]],
    Join[<|"InputIntegralBindings"->KeySort[state["InputIntegralBindings"]],"Evaluations"->KeySort[state["Evaluations"]],
      "Collections"->Values[state["PausedCollections"]]|>,
      If[TrueQ[state["Isolate"]],<|"Failures"->Values[state["Failures"]],
        "FailedInputs"->KeySort[KeyTake[state["Inputs"],Keys[state["FailedIndices"]]]]|>,<||>]],
  TrueQ[state["Isolate"]],
    <|"Evaluations"->KeySort[state["Evaluations"]],"Failures"->Values[state["Failures"]],
      "FailedIndices"->Sort[Keys[state["FailedIndices"]]],"Collections"->Values[state["FailedCollections"]],
      "UsedItemResults"->Keys[state["UsedItemResults"]]|>,
  True,Values[KeySort[state["Evaluations"]]]
];

(* Only an already completed reduction hands its continuation back to the
   controller of the enclosing Evaluate or CollectionAssemble item. Arbitrary
   calls made inside a mathematical evaluator are never interrupted. The work
   path crosses dispatch boundaries so a cycle cannot evade the existing check. *)
integralCollectionContinue[input_,context_Association,origin_Association] := Module[{plan},
  plan=integralAdmitInput[<|"Input"->input,"Origin"->origin|>,context];
  If[FailureQ[plan],Return[plan]];
  Throw[<|"Continuation"->plan,"ReductionPath"->$integralReductionWorkPath,
    "UnresolvedWork"->Keys[$integralUnresolvedWork]|>,integralCollectionTag]
];

integralCollectionWork[packet_Association,context_Association] := integralWithEvaluationScope[Module[
  {definition,value,operations,input,results,method,origin},
  Scan[integralRecordUnresolvedWork,Lookup[Lookup[packet,"Definition",<||>],"UnresolvedWork",{}]];
  value=Switch[packet["Kind"],
    "Admission",integralAdmitInput[packet["Input"],context],
    "Evaluate",
      definition=packet["Definition"];
      Catch[Block[{$integralReductionWorkPath=definition["ReductionPath"]},
        integralPipelineRun[packet["Input"],definition["Steps"],context]],integralCollectionTag],
    "CollectionPrepare"|"CollectionEvaluate"|"CollectionAssemble",
      definition=packet["Definition"];method=definition["Method"];
      operations=$integralReductionModules[method]["Collection"];input=packet["Input"];
      Switch[packet["Kind"],
        "CollectionPrepare",operations["Prepare"][input],
        "CollectionEvaluate",operations["Evaluate"][input],
        "CollectionAssemble",
          results=operations["Assemble"][input["Data"],Lookup[input["Works"],"Prepared"]];
          If[FailureQ[results],Return[results]];
          origin=<|"IntegralBindings"->Flatten[Lookup[Lookup[input["Works"],"Origin"],"IntegralBindings"],1],
            "AnalyticContext"->mergeAnalyticContexts[Lookup[Lookup[input["Works"],"Origin"],"AnalyticContext"]]|>;
          Catch[Block[{$integralReductionWorkPath=Join[input["ReductionPath"],input["Works"]]},
            integralReductionFinish[results,context,origin,method]],integralCollectionTag]]];
  If[FailureQ[value] || value===$Failed || value===$Aborted,
    If[FailureQ[value],value,Failure["IntegralCollectionWorkFailed",<|"Cause"->value|>]],
    <|"Value"->value|>]
]];

(* A failure of the item's own mathematics, including an exhausted item time,
   is returned as the item's response, not as a failure of the queue. *)
integralExecutionThrown[value_,tag_] := Failure["IntegralItemThrew",<|"Tag"->tag,"ValueHead"->Head[value]|>];
integralExecutionItemValue[value_] := If[FailureQ[value],<|"Failure"->value|>,value];

(* Item events for the progress log: the method acting on an item, the
   integrals it belongs to, its size, and its outcome or failure. *)
integralExecutionPacketMethod[packet_Association] := Switch[packet["Kind"],
  "Evaluate",If[AssociationQ[packet["Input"]],Lookup[packet["Input"],"Method",None],None],
  "CollectionPrepare"|"CollectionEvaluate"|"CollectionAssemble",Lookup[packet["Definition"],"Method",None],
  _,None];
integralExecutionResultSummary[value_] := Which[
  RecordQ["IntegralReductionOutcome"][value],
    <|"Outcome"->value["Outcome"]["Kind"],"OutcomeMethod"->If[StringQ[value["Method"]],value["Method"],"None"],
      "Blocked"->(value["Outcome"]["Kind"]==="Remainder" && value["Method"]===None)|>,
  AssociationQ[value] && KeyExistsQ[value,"Continuation"],<|"Outcome"->"Continuation"|>,
  AssociationQ[value] && KeyExistsQ[value,"Steps"],
    <|"Plan"->Replace[integralExecutionPacketMethod[<|"Kind"->"Evaluate","Input"->value["Input"]|>],
      Except[_String]->"None"]|>,
  AssociationQ[value] && KeyExistsQ[value,"Inputs"],<|"CollectionItems"->Length[value["Inputs"]]|>,
  AssociationQ[value] && KeyExistsQ[value,"Pending"],<|"Plans"->Length[value["Pending"]],
    "Groups"->Total[Length[#["Plan"]["Chambers"]]&/@value["Pending"]]|>,
  True,<||>];
integralExecutionFailureTags[failure_Failure] := Module[{next},
  next[f_] := With[{data=f[[2]]},If[!AssociationQ[data],None,
    SelectFirst[{Lookup[data,"Cause",None],Lookup[data,"Failure",None],
      If[AssociationQ[Lookup[data,"ItemFailures",None]] && data["ItemFailures"]=!=<||>,
        First[data["ItemFailures"]],None]},FailureQ,None]]];
  StringRiffle[First/@NestWhileList[next,failure,FailureQ[next[#]]&]," > "]];
integralExecutionFailureTags[value_] := ToString[Short[value]];
integralExecutionLabel[state_Association,indices_List] := With[{bindings=integralExecutionBindingsOf[state,indices]},
  If[AssociationQ[$integralItemRecorder] && KeyExistsQ[$integralItemRecorder,"Label"],
    $integralItemRecorder["Label"][bindings],ToString[indices]]];
integralExecutionLogItem[event_String,state_Association,work_Association,method_,details_Association] :=
  If[$executionLogDirectory===None,Null,
    executionLogEvent[event,Join[<|"Kind"->work["Kind"],
      "IntegralLabel"->integralExecutionLabel[state,Lookup[work,"IntegralIndices",{}]]|>,
      If[StringQ[method],<|"Method"->method|>,<||>],
      If[KeyExistsQ[work,"Phase"],KeyTake[work,{"Phase"}],
        If[AssociationQ[Lookup[work,"Input",None]],KeyTake[work["Input"],{"Phase"}],<||>]],
      If[KeyExistsQ[work,"CollectionID"],<|"Collection"->work["CollectionID"]|>,<||>],
      If[KeyExistsQ[work,"ItemIndex"],<|"Item"->work["ItemIndex"]|>,<||>],details]]];

(* One bounded queue drives fresh and resumed executions alike. *)
integralExecutionRun[initial_Association,packets_List,context_Association,workers_Integer] := Module[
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
  worker=With[{sharedContext=context,
      continueOutcomes=TrueQ[initial["PauseCollections"]],seconds=initial["ItemTimeSeconds"]},
    Function[packet,Block[{$integralReductionContinueOutcomes=continueOutcomes},With[{started=SessionTime[]},
      integralExecutionItemValue[CheckAbort[If[seconds===Infinity,
        Catch[integralCollectionWork[packet,sharedContext],_,integralExecutionThrown],
        TimeConstrained[Catch[integralCollectionWork[packet,sharedContext],_,integralExecutionThrown],
          seconds,Failure["ItemTimeExhausted",<|"ItemTimeSeconds"->seconds|>]]],
        (* Backend cleanup can re-raise the deadline abort. Keep the
           executing item's exhausted time distinct from an earlier abort. *)
        If[seconds=!=Infinity && SessionTime[]-started>=seconds,
          Failure["ItemTimeExhausted",<|"ItemTimeSeconds"->seconds|>],
          Failure["IntegralItemAborted",<||>]]]]]]]];
  run=executionRunBoundedQueue[Range[nextID],worker,workers,prepare,accept,
    <|"UseWorkers"->(workers>1),"Enqueue"->enqueue|>];
  If[FailureQ[run],Return[Failure["IntegralPlanExecutionIncomplete",<|"Cause"->run,
    "WorkBindings"->workBindings,"PendingAdmissionIndices"->Keys[state["PendingAdmissions"]],
    "CompletedEvaluationIntegralIndices"->Keys[state["CompletedIndices"]]|>]]];
  integralExecutionFinish[state]
];

(* Runtime capabilities of this invocation never enter paused mathematical
   data. They are replaced by references and bound again from the context of
   the invocation that resumes the collections. Scheduler paths and unresolved
   work keys are transient and are not carried across the pause. *)
integralExecutionRuntimeRules[context_Association] :=
  KeyValueMap[#2-><|"RuntimeCapability"->#1|>&,KeyTake[context,{"IBPBackend"}]];

(* Options: Isolate keeps failed items out of the queue's failure;
   ItemTimeSeconds bounds one item; ItemResults offers recorded collection
   item results by identity. Completed outcomes of an interrupted
   invocation and Restored carried collections, in integral-binding form,
   continue without admission. *)
integralExecuteCollection[inputs_List,context_Association,workers_Integer,
    pause_,options_Association] := Module[
  {state=integralExecutionState[pause,options],packets,sealed,preparedContext,result,recorded,
   missing,groups,indices,more,next={},admitted,members={},claim,fresh,resume},
  preparedContext=integralPrepareContext[context];If[FailureQ[preparedContext],Return[preparedContext]];
  state[["RuntimeRules"]]=integralExecutionRuntimeRules[preparedContext];
  resume=KeyTake[options,{"Completed","Restored"}];
  missing=integralExecutionMissingCapabilities[resume,preparedContext];If[FailureQ[missing],Return[missing]];
  resume=resume/.(Reverse/@state["RuntimeRules"]);
  packets=integralExecutionAdmissionPackets[state,inputs];
  (* A recorded integral supplied as an input is not admitted again; a
     member without an input, from a family stage, gets its own index. *)
  admitted=Association[KeyValueMap[Sort[integralBindingIDs[#2]]->#1&,state["PendingAdmissions"]]];
  claim[bindings_List] := Module[{key=Sort[integralBindingIDs[bindings]],i},
    i=If[KeyExistsQ[admitted,key],admitted[key],++state[["NextInput"]]];
    KeyDropFrom[state[["PendingAdmissions"]],i];
    AssociateTo[state[["InputIntegralBindings"]],i->bindings];
    AppendTo[members,i];i];
  Do[indices=claim/@item["Replaces"];
    AssociateTo[state[["Evaluations"]],indices->item["Value"]];
    AssociateTo[state[["CompletedIndices"]],AssociationThread[indices,ConstantArray[True,Length[indices]]]];
    recorded=integralRecordItem["IntegralCompleted",item["Replaces"],item["Value"]];
    If[FailureQ[recorded],Return[recorded,Module]],{item,Lookup[resume,"Completed",{}]}];
  (* A member a carried collection already completed has its own outcome
     elsewhere: it keeps a position in the collection, not that input. *)
  fresh[bindings_List] := With[{i=++state[["NextInput"]]},
    AssociateTo[state[["InputIntegralBindings"]],i->bindings];i];
  Do[groups=MapIndexed[If[MemberQ[Lookup[record,"Completed",{}],First[#2]],fresh/@#1,claim/@#1]&,
      record["MemberIntegralBindings"]];
    more=integralExecutionRestoreCollection[state,record,groups];
    If[FailureQ[more],Return[more,Module]];next=Join[next,more],{record,Lookup[resume,"Restored",{}]}];
  packets=Select[packets,!MemberQ[members,First[#["IntegralIndices"]]]&];
  sealed=integralExecutionSealInputs[state];
  result=integralExecutionRun[state,Join[packets,next,sealed],preparedContext,workers];
  If[FailureQ[result] || !TrueQ[pause],Return[result]];
  Join[result,<|"Collections"->(result["Collections"]/.state["RuntimeRules"])|>]
];

(* Resume paused collections: their classification is reused and only the
   collection items not yet recorded, assembly and continuation are executed. *)
integralResumeCollections[paused_Association,context_Association,workers_Integer,
    options_Association:<||>] := Module[
  {state=integralExecutionState[False,options],preparedContext,missing,collections,packets={},more},
  preparedContext=integralPrepareContext[context];If[FailureQ[preparedContext],Return[preparedContext]];
  state[["RuntimeRules"]]=integralExecutionRuntimeRules[preparedContext];
  missing=integralExecutionMissingCapabilities[paused["Collections"],preparedContext];
  If[FailureQ[missing],Return[missing]];
  collections=paused["Collections"]/.(Reverse/@state["RuntimeRules"]);
  state[["InputIntegralBindings"]]=paused["InputIntegralBindings"];
  state[["NextInput"]]=Max[0,Keys[paused["InputIntegralBindings"]]];
  state[["InputsSealed"]]=True;
  state[["Evaluations"]]=paused["Evaluations"];
  state[["CompletedIndices"]]=AssociationThread[Flatten[Keys[paused["Evaluations"]],1],True];
  Do[more=integralExecutionRestoreCollection[state,c,c["IntegralGroups"]];
    If[FailureQ[more],Return[more,Module]];packets=Join[packets,more],{c,collections}];
  integralExecutionRun[state,packets,preparedContext,workers]
];
