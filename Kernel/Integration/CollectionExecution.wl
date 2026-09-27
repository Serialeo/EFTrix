(* Collection execution tracks input provenance and completed mathematical
   operations. Workers receive only the current input and its operation
   definition, sharing the prepared request context once. *)
ClearAll[integralExecutionState,integralExecutionSourcePackets,integralExecutionSealSources,
  integralExecutionRegister,integralExecutionAccept,integralExecutionFinish,integralCollectionWork,
  integralExecuteCollection,integralExecutionAssociate,integralExecutionDrop,
  integralExecutionBinding,integralExecutionPlan,integralExecutionCollect,integralExecutionComplete,
  integralExecutionAcceptCollection,integralExecutionAssemblePacket,integralCollectionContinue];
SetAttributes[{integralExecutionSourcePackets,integralExecutionSealSources,
  integralExecutionRegister,integralExecutionAccept,integralExecutionPlan,integralExecutionCollect,
  integralExecutionComplete,integralExecutionAcceptCollection,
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

integralExecutionState[target_Symbol:BareIntegralEvaluationIR] := <|"ResultHead"->target,
  "Bindings"-><||>,"NextSource"->0,"PendingAdmissions"-><||>,"SourceComplete"->False,
  "PendingEvaluations"-><||>,"Collections"-><||>,"ActiveCollections"-><||>,"NextCollection"->0,
  "Evaluations"-><||>,"CompletedIndices"-><||>|>;

integralExecutionBinding[packet_Association] :=
  KeyTake[packet,{"Kind","SourceIndices","CollectionID","ItemIndex"}];

integralExecutionSourcePackets[state_,inputs_List] := Module[{indices,bindings,work},
  If[TrueQ[state["SourceComplete"]] || inputs==={},
    Return[Failure["OpenNonemptyIntegralSourcesRequired",<||>]]];
  work=integralCollectCutSources[inputs];If[!FreeQ[work,_Failure],Return[FirstCase[work,_Failure,None,Infinity]]];
  bindings=Lookup[integralReductionOrigin/@work,"Sources"];
  If[!AllTrue[bindings,MatchQ[#,{__Association}]&] ||
      !DuplicateFreeQ[Lookup[Flatten[bindings,1],"ID"]],
    Return[Failure["DistinctIntegralSourceBindingsRequired",<||>]]];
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
    entries=SortBy[records,#["SourceIndex"]&];
    indices=Lookup[entries,"SourceIndex"];
    id=++state[["NextCollection"]];
    group=<|"Method"->name,"SourceIndices"->indices,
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

integralExecutionSealSources[state_] := If[TrueQ[state["SourceComplete"]],
  Failure["IntegralSourcesAlreadyClosed",<||>],
  state[["SourceComplete"]]=True;integralExecutionCollect[state]
];

integralExecutionPlan[state_,entry_Association,index_Integer,path_List:{},unresolved_List:{}] := Module[
  {contracts,definition,input,name,records},
  If[!integralMethodPlanQ[entry],Return[Failure["InvalidIntegralMethodPlan",<||>]]];
  contracts=integralPipelineContracts[Head[entry["Input"]],entry["Steps"]];
  If[FailureQ[contracts],Return[contracts]];
  If[contracts==={} || Last[contracts][[2]]=!=state["ResultHead"],
    Return[Failure["IntegralPlanTargetMismatch",<||>]]];
  input=entry["Input"];
  If[MatchQ[input,_IntegralReductionWork] &&
      MemberQ[path,IntegralReductionCall[input,state["ResultHead"]]],
    Return[Failure["IntegralReductionCycle",<|"Stage"->"Evaluation","Method"->input[[1]]|>]]];
  If[MatchQ[input,_IntegralReductionWork] &&
      entry["Steps"]==={IntegralPipelineStep[integralExecuteReduction,{state["ResultHead"]}]} &&
      KeyExistsQ[$integralReductionModules[input[[1]]],"Collection"],
    name=input[[1]];records=Lookup[state["Collections"],name,{}];
    integralExecutionAssociate[state[["Collections"]],name->Append[records,
      <|"SourceIndex"->index,"Input"->input,"ReductionPath"->path,"UnresolvedWork"->unresolved|>]];
    Return[{}]];
  definition=<|"Steps"->entry["Steps"],"Contracts"->contracts,"ReductionPath"->path,"UnresolvedWork"->unresolved|>;
  integralExecutionAssociate[state[["PendingEvaluations"]],index->True];
  {<|"Kind"->"Evaluate","SourceIndices"->{index},"Input"->input,"Definition"->definition|>}
];

integralExecutionRegister[state_,entry_Association,index_Integer,binding_List] := Module[{},
  If[KeyExistsQ[state["Bindings"],index],
    Return[Failure["DuplicateIntegralAdmissionRegistration",<||>]]];
  integralExecutionAssociate[state[["Bindings"]],index->binding];
  integralExecutionPlan[state,entry,index]
];

integralExecutionComplete[state_,indices_List,values_List] := Module[{ready={},next,value,index},
  If[Length[indices]=!=Length[values] || !DuplicateFreeQ[indices] ||
      !AllTrue[indices,KeyExistsQ[state["PendingEvaluations"],#]&],
    Return[Failure["IntegralEvaluationNotPending",<||>]]];
  integralExecutionDrop[state[["PendingEvaluations"]],indices];
  Do[
    index=indices[[i]];value=values[[i]];
    If[AssociationQ[value] && Sort[Keys[value]]==={"Continuation","ReductionPath","UnresolvedWork"},
      next=integralExecutionPlan[state,value["Continuation"],index,value["ReductionPath"],value["UnresolvedWork"]];
      If[FailureQ[next],Return[next,Module]];ready=Join[ready,next],
      If[Head[value]=!=state["ResultHead"] ||
          Lookup[value[[2]],"Sources",None]=!=state["Bindings"][index],
        Return[Failure["IntegralEvaluationSourceMismatch",<||>],Module]];
      If[KeyExistsQ[state["CompletedIndices"],index],
        Return[Failure["DuplicateIntegralEvaluation",<||>],Module]];
      integralExecutionAssociate[state[["Evaluations"]],index->value];
      integralExecutionAssociate[state[["CompletedIndices"]],index->True]],
    {i,Length[indices]}];
  Join[ready,integralExecutionCollect[state]]
];

integralExecutionAssemblePacket[group_Association,id_Integer,target_Symbol] := <|
  "Kind"->"CollectionAssemble","SourceIndices"->group["SourceIndices"],"CollectionID"->id,
  "Input"-><|"Context"->group["Context"],"Results"->Values[KeySort[group["Results"]]],
    "Works"->group["Works"],"ReductionPaths"->group["ReductionPaths"]|>,
  "Definition"-><|"Method"->group["Method"],"Target"->target,
    "UnresolvedWork"->group["UnresolvedWork"]|>|>;

integralExecutionAcceptCollection[state_,work_Association,value_] := Module[
  {id=work["CollectionID"],group,inputs,count,index},
  If[!KeyExistsQ[state["ActiveCollections"],id],
    Return[Failure["IntegralCollectionNotPending",<||>]]];
  group=state["ActiveCollections"][id];
  If[work["SourceIndices"]=!=group["SourceIndices"],
    Return[Failure["IntegralCollectionSourceMismatch",<||>]]];
  Switch[work["Kind"],
    "CollectionPrepare",
      If[!AssociationQ[value] || Sort[Keys[value]]=!={"Context","Inputs"} ||
          !ListQ[value["Inputs"]] || KeyExistsQ[group,"ItemCount"],
        Return[Failure["InvalidIntegralCollectionPreparation",<||>]]];
      inputs=value["Inputs"];count=Length[inputs];
      group=Join[group,<|"Context"->value["Context"],"ItemCount"->count,"Results"-><||>|>];
      integralExecutionAssociate[state[["ActiveCollections"]],id->group];
      If[count===0,Return[{integralExecutionAssemblePacket[group,id,state["ResultHead"]]}]];
      Table[<|"Kind"->"CollectionEvaluate","SourceIndices"->group["SourceIndices"],
        "CollectionID"->id,"ItemIndex"->i,"Input"->inputs[[i]],
        "Definition"-><|"Method"->group["Method"],"UnresolvedWork"->group["UnresolvedWork"]|>|>,{i,count}],
    "CollectionEvaluate",
      index=work["ItemIndex"];
      If[!IntegerQ[index] || !TrueQ[1<=index<=group["ItemCount"]] ||
          KeyExistsQ[group["Results"],index],
        Return[Failure["IntegralCollectionItemNotPending",<||>]]];
      AssociateTo[group[["Results"]],index->value];
      integralExecutionAssociate[state[["ActiveCollections"]],id->group];
      If[Length[group["Results"]]===group["ItemCount"],
        {integralExecutionAssemblePacket[group,id,state["ResultHead"]]},{}],
    "CollectionAssemble",
      If[!ListQ[value] || Length[value]=!=Length[group["SourceIndices"]],
        Return[Failure["IntegralCollectionResultCoverageMismatch",<||>]]];
      integralExecutionDrop[state[["ActiveCollections"]],id];
      integralExecutionComplete[state,group["SourceIndices"],value],
    _,Failure["UnknownIntegralCollectionWork",<||>]
  ]
];

integralExecutionAccept[state_,work_Association,value_] := Module[{indices=work["SourceIndices"],ready},
  If[work["Kind"]==="Admission",
    If[Length[indices]=!=1 || !KeyExistsQ[state["PendingAdmissions"],First[indices]] || !AssociationQ[value],
      Return[Failure["IntegralAdmissionNotPending",<||>]]];
    ready=integralExecutionRegister[state,value,First[indices],state["PendingAdmissions"][First[indices]]];
    If[FailureQ[ready],Return[ready]];
    integralExecutionDrop[state[["PendingAdmissions"]],First[indices]];
    Return[Join[ready,integralExecutionCollect[state]]]];
  If[MemberQ[{"CollectionPrepare","CollectionEvaluate","CollectionAssemble"},work["Kind"]],
    Return[integralExecutionAcceptCollection[state,work,value]]];
  If[work["Kind"]=!="Evaluate" || Length[indices]=!=1,
    Return[Failure["IntegralEvaluationNotPending",<||>]]];
  integralExecutionComplete[state,indices,{value}]
];

integralExecutionFinish[state_Association] := Module[{evaluations,actual,expected},
  If[!TrueQ[state["SourceComplete"]] || state["PendingAdmissions"]=!=<||> ||
      state["PendingEvaluations"]=!=<||> || state["Collections"]=!=<||> || state["ActiveCollections"]=!=<||>,
    Return[Failure["IntegralPlanWorkCoverageIncomplete",<||>]]];
  evaluations=Values[KeySort[state["Evaluations"]]];
  actual=Flatten[Lookup[#[[2]],"Sources"]&/@evaluations,1];expected=Flatten[Values[state["Bindings"]],1];
  If[SortBy[actual,#["ID"]&]=!=SortBy[expected,#["ID"]&],
    Return[Failure["IntegralPlanWorkCoverageIncomplete",<||>]]];evaluations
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
  {definition,value,operations,input,results,works,paths,method,resultTarget,work,item,continued={}},
  Scan[integralRecordUnresolvedWork,Lookup[Lookup[packet,"Definition",<||>],"UnresolvedWork",{}]];
  value=Switch[packet["Kind"],
    "Admission",integralAdmitSource[packet["Input"],context,target],
    "Evaluate",
      definition=packet["Definition"];
      Catch[Block[{$integralReductionContinuation=integralCollectionContinue,
          $integralReductionWorkPath=definition["ReductionPath"]},
        integralPipelineRun[packet["Input"],definition["Steps"],definition["Contracts"],context]],integralCollectionTag],
    "CollectionPrepare"|"CollectionEvaluate"|"CollectionAssemble",
      definition=packet["Definition"];method=definition["Method"];
      operations=$integralReductionModules[method]["Collection"];input=packet["Input"];
      Switch[packet["Kind"],
        "CollectionPrepare",operations["Prepare"][input],
        "CollectionEvaluate",operations["Evaluate"][input],
        "CollectionAssemble",
          works=input["Works"];
          results=operations["Assemble"][input["Context"],input["Results"],#[[2]]& /@ works];
          If[FailureQ[results],Return[results]];
          paths=input["ReductionPaths"];resultTarget=definition["Target"];
          If[!ListQ[results] || Length[results]=!=Length[works],
            Return[Failure["IntegralCollectionResultCoverageMismatch",<||>]]];
          Do[work=works[[i]];
            item=Catch[Block[{$integralReductionContinuation=integralCollectionContinue,
                $integralReductionWorkPath=Append[paths[[i]],IntegralReductionCall[work,resultTarget]]},
              integralReductionFinish[results[[i]],resultTarget,context,work[[3]],method]],integralCollectionTag];
            If[FailureQ[item],Return[item,Module]];
            AppendTo[continued,item],{i,Length[works]}];continued],
    _,Failure["UnknownIntegralCollectionWork",<||>]];
  If[!FreeQ[value,_Failure|$Failed|$Aborted],
    If[FailureQ[value],value,Failure["IntegralCollectionWorkFailed",<|"Cause"->value|>]],
    <|"Kind"->packet["Kind"],"Value"->value|>]
]];

integralExecuteCollection[inputs_List,context_Association,workers_Integer,target_Symbol:BareIntegralEvaluationIR] := Module[
  {state=integralExecutionState[target],units=<||>,expected=<||>,nextID=0,nextItems={},
   workBindings=<||>,packets,add,prepare,accept,enqueue,run,preparedContext,worker},
  preparedContext=integralPrepareContext[context];If[FailureQ[preparedContext],Return[preparedContext]];
  If[inputs==={},
    Return[Failure["NonemptyMatchedIntegralInputsRequired",<||>]]];
  add[records_List] := Module[{ids=Range[nextID+1,nextID+Length[records]]},
    AssociateTo[units,AssociationThread[ids,records]];
    AssociateTo[workBindings,AssociationThread[ids,integralExecutionBinding/@records]];
    nextID+=Length[records];nextItems=Join[nextItems,ids]];
  packets=integralExecutionSourcePackets[state,inputs];If[FailureQ[packets],Return[packets]];add[packets];
  packets=integralExecutionSealSources[state];If[FailureQ[packets],Return[packets]];add[packets];nextItems={};
  prepare=Function[{index,id},Module[{packet=units[id]},KeyDropFrom[units,id];
    AssociateTo[expected,index->integralExecutionBinding[packet]];
    KeyTake[packet,{"Kind","Input","Definition"}]]];
  accept=Function[{index,response},Module[{binding=expected[index],ready},
    If[!AssociationQ[response] || !KeyExistsQ[response,"Value"] ||
        Lookup[response,"Kind",None]=!=binding["Kind"],
      Return[Failure["IntegralResponseBindingMismatch",<||>],Module]];
    ready=integralExecutionAccept[state,binding,response["Value"]];
    If[FailureQ[ready],Return[ready,Module]];add[ready];KeyDropFrom[expected,index];KeyDropFrom[workBindings,index];Null]];
  enqueue=Function[{index,value},With[{ready=nextItems},nextItems={};ready]];
  worker=With[{sharedContext=preparedContext,resultHead=target},
    Function[packet,integralCollectionWork[packet,sharedContext,resultHead]]];
  run=executionRunBoundedQueue[Range[nextID],worker,workers,prepare,accept,
    <|"UseWorkers"->(workers>1),"Enqueue"->enqueue,"EnqueuePosition"->"Front"|>];
  If[FailureQ[run],Return[Failure["IntegralPlanExecutionIncomplete",<|"Cause"->run,
    "WorkBindings"->workBindings,"PendingAdmissionIndices"->Keys[state["PendingAdmissions"]],
    "CompletedEvaluationSourceIndices"->Keys[state["CompletedIndices"]]|>]]];
  If[expected=!=<||> || units=!=<||>,Return[Failure["IntegralPlanWorkCoverageIncomplete",<||>]]];
  integralExecutionFinish[state]
];
