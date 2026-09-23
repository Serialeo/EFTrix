(* Collection execution tracks input provenance and completed mathematical
   operations. Workers receive only the current input and its operation
   definition, sharing the prepared request context once. *)
ClearAll[integralExecutionState,integralExecutionSourcePackets,integralExecutionSealSources,
  integralExecutionRegister,integralExecutionAccept,integralExecutionFinish,integralCollectionWork,
  integralExecuteCollection,integralExecutionAssociate,integralExecutionDrop];
SetAttributes[{integralExecutionSourcePackets,integralExecutionSealSources,
  integralExecutionRegister,integralExecutionAccept,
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
  "Evaluations"-><||>,"CompletedIndices"-><||>|>;

integralExecutionSourcePackets[state_,inputs_List] := Module[{indices,bindings},
  If[TrueQ[state["SourceComplete"]] || inputs==={},
    Return[Failure["OpenNonemptyIntegralSourcesRequired",<||>]]];
  bindings=Lookup[integralReductionOrigin/@inputs,"Sources"];
  If[!AllTrue[bindings,MatchQ[#,{__Association}]&] ||
      !DuplicateFreeQ[Lookup[Flatten[bindings,1],"ID"]],
    Return[Failure["DistinctIntegralSourceBindingsRequired",<||>]]];
  indices=Range[state["NextSource"]+1,state["NextSource"]+Length[inputs]];
  state[["NextSource"]]+=Length[inputs];
  integralExecutionAssociate[state[["PendingAdmissions"]],AssociationThread[indices,bindings]];
  MapThread[Function[{i,input},<|"Kind"->"Admission","SourceIndices"->{i},"Input"->input|>],{indices,inputs}]
];

integralExecutionSealSources[state_] := If[TrueQ[state["SourceComplete"]],
  Failure["IntegralSourcesAlreadyClosed",<||>],
  state[["SourceComplete"]]=True;{}
];

integralExecutionRegister[state_,entry_Association,index_Integer,binding_List] := Module[
  {contracts,definition},
  If[KeyExistsQ[state["Bindings"],index],
    Return[Failure["DuplicateIntegralAdmissionRegistration",<||>]]];
  If[!integralMethodPlanQ[entry],Return[Failure["InvalidIntegralMethodPlan",<||>]]];
  contracts=integralPipelineContracts[Head[entry["Input"]],entry["Steps"]];
  If[FailureQ[contracts],Return[contracts]];
  If[contracts==={} || Last[contracts][[2]]=!=state["ResultHead"],
    Return[Failure["IntegralPlanTargetMismatch",<||>]]];
  definition=<|"Steps"->entry["Steps"],"Contracts"->contracts|>;
  integralExecutionAssociate[state[["Bindings"]],index->binding];
  {<|"Kind"->"Evaluate","SourceIndices"->{index},
    "Input"->entry["Input"],"Definition"->definition|>}
];

integralExecutionAccept[state_,work_Association,value_] := Module[
  {indices=work["SourceIndices"],expected,ready},
  If[work["Kind"]==="Admission",
    If[Length[indices]=!=1 || !KeyExistsQ[state["PendingAdmissions"],First[indices]] || !AssociationQ[value],
      Return[Failure["IntegralAdmissionNotPending",<||>]]];
    ready=integralExecutionRegister[state,value,First[indices],state["PendingAdmissions"][First[indices]]];
    If[FailureQ[ready],Return[ready]];
    integralExecutionDrop[state[["PendingAdmissions"]],First[indices]];
    Return[ready]];
  If[work["Kind"]=!="Evaluate" || Length[indices]=!=1 ||
      !KeyExistsQ[state["Bindings"],First[indices]],
    Return[Failure["IntegralEvaluationNotPending",<||>]]];
  expected=state["Bindings"][First[indices]];
  If[Head[value]=!=state["ResultHead"] || Lookup[value[[2]],"Sources",None]=!=expected,
    Return[Failure["IntegralEvaluationSourceMismatch",<||>]]];
  If[KeyExistsQ[state["CompletedIndices"],First[indices]],
    Return[Failure["DuplicateIntegralEvaluation",<||>]]];
  integralExecutionAssociate[state[["Evaluations"]],First[indices]->value];
  integralExecutionAssociate[state[["CompletedIndices"]],First[indices]->True];
  {}
];

integralExecutionFinish[state_Association] := Module[{evaluations,actual,expected},
  If[!TrueQ[state["SourceComplete"]] || state["PendingAdmissions"]=!=<||>,
    Return[Failure["IntegralPlanWorkCoverageIncomplete",<||>]]];
  evaluations=Values[KeySort[state["Evaluations"]]];
  actual=Flatten[Lookup[#[[2]],"Sources"]&/@evaluations,1];expected=Flatten[Values[state["Bindings"]],1];
  If[SortBy[actual,#["ID"]&]=!=SortBy[expected,#["ID"]&],
    Return[Failure["IntegralPlanWorkCoverageIncomplete",<||>]]];evaluations
];

integralCollectionWork[packet_Association,context_Association,target_Symbol:BareIntegralEvaluationIR] := Module[{definition,value},
  value=If[packet["Kind"]==="Admission",
    integralAdmitSource[packet["Input"],context,target],
    definition=packet["Definition"];
    integralPipelineRun[packet["Input"],definition["Steps"],definition["Contracts"],context]];
  If[FailureQ[value],value,<|"Kind"->packet["Kind"],"Value"->value|>]
];

integralExecuteCollection[inputs_List,context_Association,workers_Integer,target_Symbol:BareIntegralEvaluationIR] := Module[
  {state=integralExecutionState[target],units=<||>,expected=<||>,nextID=0,nextItems={},
   workBindings=<||>,packets,add,prepare,accept,enqueue,run,preparedContext,worker},
  preparedContext=integralPrepareContext[context];If[FailureQ[preparedContext],Return[preparedContext]];
  If[inputs==={},
    Return[Failure["NonemptyMatchedIntegralInputsRequired",<||>]]];
  add[records_List] := Module[{ids=Range[nextID+1,nextID+Length[records]]},
    AssociateTo[units,AssociationThread[ids,records]];
    AssociateTo[workBindings,AssociationThread[ids,KeyTake[#,{"Kind","SourceIndices"}]&/@records]];
    nextID+=Length[records];nextItems=Join[nextItems,ids]];
  packets=integralExecutionSourcePackets[state,inputs];If[FailureQ[packets],Return[packets]];add[packets];
  packets=integralExecutionSealSources[state];If[FailureQ[packets],Return[packets]];add[packets];nextItems={};
  prepare=Function[{index,id},Module[{packet=units[id]},KeyDropFrom[units,id];
    AssociateTo[expected,index->KeyTake[packet,{"Kind","SourceIndices"}]];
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
