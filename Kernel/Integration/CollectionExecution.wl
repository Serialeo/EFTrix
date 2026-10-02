(* Collection execution tracks input provenance and completed mathematical
   operations. Workers receive only the current input and its operation
   definition, sharing the prepared request context once. *)
ClearAll[integralExecutionState,integralExecutionSourcePackets,integralExecutionSealSources,
  integralExecutionRegister,integralExecutionAccept,integralExecutionFinish,integralCollectionWork,
  integralExecuteCollection,integralExecutionAssociate,integralExecutionDrop,
  integralExecutionBinding,integralExecutionPlan,integralExecutionCollect,integralExecutionComplete,
  integralExecutionAcceptCollection,integralExecutionAssemblePackets,integralCollectionContinue,
  integralExecutionContinueCollection,
  integralExecutionRun,integralExecutionRuntimeRules,integralResumeCollections];
SetAttributes[{integralExecutionSourcePackets,integralExecutionSealSources,
  integralExecutionRegister,integralExecutionAccept,integralExecutionPlan,integralExecutionCollect,
  integralExecutionComplete,integralExecutionAcceptCollection,
  integralExecutionAssemblePackets,
  integralExecutionContinueCollection,
  integralExecutionAssociate,integralExecutionDrop},HoldFirst];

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

(* With PauseCollections, each shared collection stops after its Prepare
   (classification) has run; its prepared inputs are returned instead of
   being executed. Every other source finishes in the same run. *)
integralExecutionState[target_Symbol:BareIntegralEvaluationIR,pause_:False] := <|"ResultHead"->target,
  "Bindings"-><||>,"NextSource"->0,"PendingAdmissions"-><||>,"SourceComplete"->False,
  "PendingEvaluations"-><||>,"Collections"-><||>,"ActiveCollections"-><||>,"NextCollection"->0,
  "Evaluations"-><||>,"CompletedIndices"-><||>,"PauseCollections"->TrueQ[pause],"PausedCollections"-><||>|>;

integralExecutionBinding[packet_Association] :=
  KeyTake[packet,{"Kind","SourceIndices","CollectionID","ItemIndex"}];

integralExecutionSourcePackets[state_,inputs_List] := Module[{indices,bindings,work},
  work=integralCollectCutSources[inputs];If[!FreeQ[work,_Failure],Return[FirstCase[work,_Failure,None,Infinity]]];
  bindings=Lookup[integralReductionOrigin/@work,"Sources"];
  indices=Range[state["NextSource"]+1,state["NextSource"]+Length[work]];
  state[["NextSource"]]+=Length[work];
  integralExecutionAssociate[state[["PendingAdmissions"]],AssociationThread[indices,bindings]];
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
      "UnresolvedWork"->DeleteDuplicates[Flatten[Lookup[entries,"UnresolvedWork"],1]]|>;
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
    name=input[[1]];records=Lookup[state["Collections"],name,{}];
    integralExecutionAssociate[state[["Collections"]],name->Append[records,
      <|"SourceIndices"->indices,"Input"->input,"ReductionPath"->path,"UnresolvedWork"->unresolved|>]];
    Return[{}]];
  definition=<|"Steps"->entry["Steps"],"ReductionPath"->path,"UnresolvedWork"->unresolved|>;
  integralExecutionAssociate[state[["PendingEvaluations"]],
    AssociationThread[indices,ConstantArray[True,Length[indices]]]];
  {<|"Kind"->"Evaluate","SourceIndices"->indices,"Input"->input,"Definition"->definition|>}
];

integralExecutionRegister[state_,entry_Association,index_Integer,binding_List] := (
  integralExecutionAssociate[state[["Bindings"]],index->binding];
  integralExecutionPlan[state,entry,{index}]
);

integralExecutionComplete[state_,indices_List,value_] := Module[{ready={},next,index},
  integralExecutionDrop[state[["PendingEvaluations"]],indices];
  If[AssociationQ[value] && Sort[Keys[value]]==={"Continuation","ReductionPath","UnresolvedWork"},
    next=integralExecutionPlan[state,value["Continuation"],indices,value["ReductionPath"],value["UnresolvedWork"]];
    If[FailureQ[next],Return[next,Module]];ready=Join[ready,next],
    integralExecutionAssociate[state[["Evaluations"]],Rule[indices,value]];
    Do[integralExecutionAssociate[state[["CompletedIndices"]],index->True],{index,indices}]];
  Join[ready,integralExecutionCollect[state]]
];

(* The collection's assembly data are split into member groups; each group
   is assembled into one value. *)
integralExecutionAssemblePackets[state_,id_Integer,target_Symbol] := Module[{group,data},
  group=state[["ActiveCollections",Key[id]]];
  data=$integralReductionModules[group["Method"]]["Collection"]["AssemblyData"][
    group["Context"],Values[KeySort[group["Results"]]],Length[group["Works"]]];
  If[FailureQ[data],Return[data]];
  group=Append[group,"AssemblyCount"->Length[data]];
  integralExecutionAssociate[state[["ActiveCollections"]],id->group];
  Table[<|"Kind"->"CollectionAssemble","CollectionID"->id,
    "ItemIndex"->k,"SourceIndices"->Flatten[group["SourceGroups"][[data[[k,"Members"]]]],1],
    "Input"-><|"Data"->data[[k,"Data"]],"Works"->group["Works"][[data[[k,"Members"]]]],
      "ReductionPath"->DeleteDuplicates[Flatten[group["ReductionPaths"][[data[[k,"Members"]]]],1]]|>,
    "Definition"-><|"Method"->group["Method"],"Target"->target,
      "UnresolvedWork"->group["UnresolvedWork"]|>|>,{k,Length[data]}]
];

(* A collection may have dependent rounds. The controller accepts a complete
   round before exposing the next batch; workers still run independent items
   through the same bounded queue. Final source assembly remains separate. *)
integralExecutionContinueCollection[state_,group_Association,id_Integer] := integralWithEvaluationScope[Module[
  {current=group,operations,continued,inputs},
  operations=$integralReductionModules[current["Method"]]["Collection"];
  Scan[integralRecordUnresolvedWork,current["UnresolvedWork"]];
  If[KeyExistsQ[operations,"Continue"],
    continued=operations["Continue"][current["Context"],Values[KeySort[current["Results"]]]];
    If[FailureQ[continued],Return[continued]];
    inputs=continued["Inputs"];
    current=Join[current,<|"Context"->continued["Context"],"ItemCount"->Length[inputs],"Results"-><||>,
      "UnresolvedWork"->DeleteDuplicates@Join[current["UnresolvedWork"],Lookup[continued,"UnresolvedWork",{}]]|>];
    integralExecutionAssociate[state[["ActiveCollections"]],id->current];
    If[inputs=!={},Return[Table[<|"Kind"->"CollectionEvaluate","SourceIndices"->current["SourceIndices"],
      "CollectionID"->id,"ItemIndex"->i,"Input"->inputs[[i]],
      "Definition"-><|"Method"->current["Method"],"UnresolvedWork"->current["UnresolvedWork"]|>|>,
      {i,Length[inputs]}]]]];
  integralExecutionAssemblePackets[state,id,state["ResultHead"]]
]];

integralExecutionAcceptCollection[state_,work_Association,value_] := Module[
  {id=work["CollectionID"],group,inputs,count,index},
  group=state["ActiveCollections"][id];
  Switch[work["Kind"],
    "CollectionPrepare",
      inputs=value["Inputs"];count=Length[inputs];
      group=Join[group,<|"Context"->value["Context"],"ItemCount"->count,"Results"-><||>,"Assembled"-><||>|>];
      If[TrueQ[state["PauseCollections"]],
        integralExecutionDrop[state[["ActiveCollections"]],id];
        integralExecutionDrop[state[["PendingEvaluations"]],group["SourceIndices"]];
        integralExecutionAssociate[state[["PausedCollections"]],
          id->Join[KeyDrop[group,{"ItemCount","Results","Assembled"}],<|"Inputs"->inputs|>]];
        Return[{}]];
      integralExecutionAssociate[state[["ActiveCollections"]],id->group];
      If[count===0,Return[integralExecutionContinueCollection[state,group,id]]];
      Table[<|"Kind"->"CollectionEvaluate","SourceIndices"->group["SourceIndices"],
        "CollectionID"->id,"ItemIndex"->i,"Input"->inputs[[i]],
        "Definition"-><|"Method"->group["Method"],"UnresolvedWork"->group["UnresolvedWork"]|>|>,{i,count}],
    "CollectionEvaluate",
      index=work["ItemIndex"];
      AssociateTo[group[["Results"]],index->value];
      integralExecutionAssociate[state[["ActiveCollections"]],id->group];
      If[Length[group["Results"]]===group["ItemCount"],
        integralExecutionContinueCollection[state,group,id],{}],
    "CollectionAssemble",
      index=work["ItemIndex"];
      AssociateTo[group[["Assembled"]],index-><|"SourceIndices"->work["SourceIndices"],"Value"->value|>];
      If[Length[group["Assembled"]]<group["AssemblyCount"],
        integralExecutionAssociate[state[["ActiveCollections"]],id->group];Return[{}]];
      integralExecutionDrop[state[["ActiveCollections"]],id];
      Module[{allReady={},oneReady,item},
        Do[oneReady=integralExecutionComplete[state,item["SourceIndices"],item["Value"]];
          If[FailureQ[oneReady],Return[oneReady,Module]];
          allReady=Join[allReady,oneReady],
          {item,Values[KeySort[group["Assembled"]]]}];
        allReady]
  ]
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

integralExecutionFinish[state_Association] := If[TrueQ[state["PauseCollections"]],
  <|"Bindings"->KeySort[state["Bindings"]],"Evaluations"->KeySort[state["Evaluations"]],
    "Collections"->Values[state["PausedCollections"]]|>,
  Values[KeySort[state["Evaluations"]]]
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

(* One bounded queue drives fresh and resumed executions alike. *)
integralExecutionRun[initial_Association,packets_List,context_Association,workers_Integer,target_Symbol] := Module[
  {state=initial,units=<||>,expected=<||>,nextID=0,nextItems={},
   workBindings=<||>,add,prepare,accept,enqueue,run,worker},
  add[records_List] := Module[{ids=Range[nextID+1,nextID+Length[records]]},
    AssociateTo[units,AssociationThread[ids,records]];
    AssociateTo[workBindings,AssociationThread[ids,integralExecutionBinding/@records]];
    nextID+=Length[records];nextItems=Join[nextItems,ids]];
  add[packets];nextItems={};
  prepare=Function[{index,id},Module[{packet=units[id]},KeyDropFrom[units,id];
    AssociateTo[expected,index->integralExecutionBinding[packet]];
    KeyTake[packet,{"Kind","Input","Definition"}]]];
  accept=Function[{index,response},Module[{binding=expected[index],ready},
    ready=integralExecutionAccept[state,binding,response["Value"]];
    If[FailureQ[ready],Return[ready,Module]];add[ready];KeyDropFrom[expected,index];KeyDropFrom[workBindings,index];Null]];
  enqueue=Function[{index,value},With[{ready=nextItems},nextItems={};ready]];
  (* Classification pauses at shared operations, not at an earlier change of
     representation. Carry that choice into workers; ordinary reduction
     rounds still return the first module's outcome. *)
  worker=With[{sharedContext=context,resultHead=target,
      continueOutcomes=TrueQ[initial["PauseCollections"]]},
    Function[packet,Block[{$integralReductionContinueOutcomes=continueOutcomes},
      integralCollectionWork[packet,sharedContext,resultHead]]]];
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

integralExecuteCollection[inputs_List,context_Association,workers_Integer,
    target_Symbol:BareIntegralEvaluationIR,pause_:False] := Module[
  {state=integralExecutionState[target,pause],packets,sealed,preparedContext,result},
  preparedContext=integralPrepareContext[context];If[FailureQ[preparedContext],Return[preparedContext]];
  packets=integralExecutionSourcePackets[state,inputs];If[FailureQ[packets],Return[packets]];
  sealed=integralExecutionSealSources[state];
  result=integralExecutionRun[state,Join[packets,sealed],preparedContext,workers,target];
  If[FailureQ[result] || !TrueQ[pause],Return[result]];
  Join[result,<|"Collections"->Map[Join[#,<|"ReductionPaths"->ConstantArray[{},Length[#["Works"]]],
    "UnresolvedWork"->{}|>]&,result["Collections"]/.integralExecutionRuntimeRules[preparedContext]]|>]
];

(* Resume paused collections: their classification is reused and only the
   collection items, assembly and continuation are executed. *)
integralResumeCollections[paused_Association,context_Association,workers_Integer,target_Symbol] := Module[
  {state=integralExecutionState[target],preparedContext,rules,missing,collections,packets={},id,group},
  preparedContext=integralPrepareContext[context];If[FailureQ[preparedContext],Return[preparedContext]];
  rules=Reverse/@integralExecutionRuntimeRules[preparedContext];
  missing=Complement[Cases[paused["Collections"],IntegralRuntimeCapability[name_]:>name,Infinity],Keys[KeyTake[preparedContext,{"IBPBackend","AnalyticBackend"}]]];
  If[missing=!={},Return[Failure["RuntimeCapabilityRequired",<|"Capabilities"->DeleteDuplicates[missing]|>]]];
  collections=paused["Collections"]/.rules;
  state[["Bindings"]]=paused["Bindings"];
  state[["NextSource"]]=Max[0,Keys[paused["Bindings"]]];
  state[["SourceComplete"]]=True;
  state[["Evaluations"]]=paused["Evaluations"];
  state[["CompletedIndices"]]=AssociationThread[Flatten[Keys[paused["Evaluations"]],1],True];
  Do[
    id=++state[["NextCollection"]];
    group=Join[KeyDrop[c,"Inputs"],<|"ItemCount"->Length[c["Inputs"]],"Results"-><||>,"Assembled"-><||>|>];
    state[["ActiveCollections",Key[id]]]=group;
    state[["PendingEvaluations"]]=Join[state["PendingEvaluations"],
      Association[Rule[group["SourceIndices"],True]]];
    If[c["Inputs"]==={},
      With[{assembly=integralExecutionContinueCollection[state,group,id]},
        If[FailureQ[assembly],Return[assembly,Module]];packets=Join[packets,assembly]];Continue[]];
    packets=Join[packets,
      Table[<|"Kind"->"CollectionEvaluate","SourceIndices"->group["SourceIndices"],
        "CollectionID"->id,"ItemIndex"->i,"Input"->c["Inputs"][[i]],
        "Definition"-><|"Method"->group["Method"],"UnresolvedWork"->group["UnresolvedWork"]|>|>,
        {i,Length[c["Inputs"]]}]],
    {c,collections}];
  integralExecutionRun[state,packets,preparedContext,workers,target]
];
