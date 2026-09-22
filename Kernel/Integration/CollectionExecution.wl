(* Admission fixes exact mathematical membership. Controller state owns source
   indices, coverage and group counts; workers receive only the current input
   and its operation definition. The worker function captures prepared request
   context once; neither context nor member manifests travel per work item. *)
ClearAll[integralExecutionState,integralExecutionSourcePackets,integralExecutionSealSources,
  integralExecutionReadyGroup,integralExecutionRegister,integralExecutionClose,
  integralExecutionAccept,integralExecutionFinish,integralCollectionWork,
  integralExecuteCollection,integralExecutionAssociate,integralExecutionDrop];
SetAttributes[{integralExecutionSourcePackets,integralExecutionSealSources,integralExecutionReadyGroup,
  integralExecutionRegister,integralExecutionClose,integralExecutionAccept,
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
  "Groups"-><||>,"GroupIndex"-><||>,"Bindings"-><||>,"Closed"->False,
  "NextSource"->0,"PendingAdmissions"-><||>,"SourceComplete"->False,
  "Evaluations"-><||>,"CompletedIndices"-><||>|>;

(* Both source construction and explicit collections enter through this same
   admission protocol. Enumeration may finish before outstanding admissions;
   neither event delays independent member preparation. *)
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
  state[["SourceComplete"]]=True;
  If[state["PendingAdmissions"]===<||>,integralExecutionClose[state],{}]
];

(* A summation contract is owned by its method. Only a proven common
   prepared representation and mathematical key can merge sources; differing
   preparation programs do not split a required cancellation class. *)
integralExecutionRegister[state_,entry_Association,index_Integer,binding_List] := Module[
  {contracts,reductionContracts,key,g,definition,group,summation,preparedHead},
  If[TrueQ[state["Closed"]] || KeyExistsQ[state["Bindings"],index],
    Return[Failure["IntegralAdmissionRegistrationClosedOrDuplicate",<||>]]];
  If[!integralMethodPlanQ[entry],Return[Failure["InvalidIntegralMethodPlan",<||>]]];
  contracts=If[entry["Steps"]==={}, {},integralPipelineContracts[Head[entry["Input"]],entry["Steps"]]];
  If[FailureQ[contracts],Return[contracts]];
  definition=<|"Steps"->entry["Steps"],"Contracts"->contracts|>;
  summation=entry["Summation"];
  If[summation===None,
    If[contracts==={} || Last[contracts][[2]]=!=state["ResultHead"],
      Return[Failure["IntegralPlanTargetMismatch",<||>]]];
    integralExecutionAssociate[state[["Bindings"]],index->binding];
    Return[{<|"Kind"->"Map","Group"->0,"SourceIndices"->{index},
      "Input"->entry["Input"],"Definition"->definition|>}]];
  If[Sort[Keys[summation]]=!=Sort[{"Key","PreparedHead","PreparedKey","Sources","Steps"}] ||
      !MatchQ[Lookup[summation,{"PreparedHead","PreparedKey","Sources"}],{_Symbol,_Symbol,_Symbol}] ||
      !ListQ[summation["Steps"]],
    Return[Failure["InvalidIntegralSummationContract",<||>]]];
  preparedHead=If[contracts==={},Head[entry["Input"]],Last[contracts][[2]]];
  If[preparedHead=!=summation["PreparedHead"],
    Return[Failure["IntegralSummationPreparedHeadMismatch",<||>]]];
  (* Exact expression keys use Association's index, not a linear group scan or
     an unverified hash-only equivalence. Retain the execution contract once. *)
  key=IntegralSummationClass[KeySort[summation]];
  g=Lookup[state["GroupIndex"],key,None];
  If[g===None,
    reductionContracts=integralPipelineContracts[List,summation["Steps"]];
    If[FailureQ[reductionContracts],Return[reductionContracts]];
    If[Last[reductionContracts][[2]]=!=state["ResultHead"],
      Return[Failure["IntegralPlanTargetMismatch",<||>]]]];
  If[contracts==={} && (summation["Sources"][entry["Input"]]=!=binding ||
      summation["PreparedKey"][entry["Input"]]=!=summation["Key"]),
    Return[Failure["IntegralPreparationSourceOrDomainMismatch",<||>]]];
  If[g===None,
    g=Length[state["Groups"]]+1;
    group=<|"Summation"->summation,
      "Reduction"-><|"Steps"->summation["Steps"],"Contracts"->reductionContracts|>,
      "MembershipClosed"->False,"Indices"-><||>,"Prepared"-><||>,"Status"->"Preparing","Remaining"->0|>;
    integralExecutionAssociate[state[["Groups"]],g->group];
    integralExecutionAssociate[state[["GroupIndex"]],key->g]];
  With[{slot=g},integralExecutionAssociate[state[["Groups",slot,"Indices"]],index->True]];
  integralExecutionAssociate[state[["Bindings"]],index->binding];
  If[contracts==={},
    With[{slot=g},integralExecutionAssociate[state[["Groups",slot,"Prepared"]],index->entry["Input"]]];{},
    state[["Groups",g,"Remaining"]]++;
    {<|"Kind"->"Prepare","Group"->g,"SourceIndices"->{index},
      "Input"->entry["Input"],"Definition"->definition|>}]
];

(* A group can be fully prepared while membership is still open. Only this
   gate emits a sum, once, after both independent prerequisites hold. *)
integralExecutionReadyGroup[state_,g_Integer] := Module[{group=state["Groups"][[g]],prepared},
  If[!TrueQ[group["MembershipClosed"]] || group["Status"]=!="Preparing" || group["Remaining"]=!=0,
    Return[{}]];
  prepared=KeySort[group["Prepared"]];
  If[Keys[prepared]=!=Sort[Keys[group["Indices"]]],
    Return[Failure["IntegralGroupPreparationCoverageMismatch",<||>]]];
  state[["Groups",g,"Prepared"]]=<||>;state[["Groups",g,"Status"]]="Summing";
  {<|"Kind"->"Sum","Group"->g,"SourceIndices"->Keys[prepared],
    "Input"->Values[prepared],"Definition"->group["Reduction"]|>}
];

integralExecutionClose[state_] := Module[{packets={},ready},
  If[TrueQ[state["Closed"]],Return[Failure["IntegralAdmissionsAlreadyClosed",<||>]]];
  If[!TrueQ[state["SourceComplete"]] || state["PendingAdmissions"]=!=<||>,
    Return[Failure["CompleteIntegralAdmissionsRequired",<||>]]];
  state[["Closed"]]=True;state[["GroupIndex"]]=<||>;
  packets=Table[
    state[["Groups",g,"MembershipClosed"]]=True;
    ready=integralExecutionReadyGroup[state,g];If[FailureQ[ready],Return[ready,Module]];
    ready,{g,Keys[state["Groups"]]}];
  Flatten[packets,1]
];

integralExecutionAccept[state_,work_Association,value_] := Module[
  {indices=work["SourceIndices"],g,key,prepared,expected,ready,closed},
  If[work["Kind"]==="Admission",
    If[Length[indices]=!=1 || !KeyExistsQ[state["PendingAdmissions"],First[indices]] || !AssociationQ[value],
      Return[Failure["IntegralAdmissionNotPending",<||>]]];
    ready=integralExecutionRegister[state,value,First[indices],state["PendingAdmissions"][First[indices]]];
    If[FailureQ[ready],Return[ready]];
    integralExecutionDrop[state[["PendingAdmissions"]],First[indices]];
    closed=If[TrueQ[state["SourceComplete"]] && state["PendingAdmissions"]===<||>,
      integralExecutionClose[state],{}];
    If[FailureQ[closed],Return[closed]];Return[Join[ready,closed]]];
  g=work["Group"];
  expected=Flatten[Lookup[state["Bindings"],indices],1];
  If[work["Kind"]==="Prepare",
    If[state["Groups"][[g,"Status"]]=!="Preparing" || state["Groups"][[g,"Remaining"]]<1 ||
        Length[indices]=!=1 || !KeyExistsQ[state["Groups"][[g,"Indices"]],First[indices]],
      Return[Failure["IntegralGroupNotAwaitingPreparation",<||>]]];
    If[Head[value]=!=state["Groups"][[g,"Summation","PreparedHead"]] ||
        state["Groups"][[g,"Summation","Sources"]][value]=!=expected,
      Return[Failure["IntegralPreparationSourceMismatch",<||>]]];
    key=state["Groups"][[g,"Summation","PreparedKey"]][value];
    If[FailureQ[key] || key=!=state["Groups"][[g,"Summation","Key"]],
      Return[Failure["IntegralAdmittedSummationKeyChanged",<|"Cause"->key|>]]];
    prepared=state["Groups"][[g,"Prepared"]];
    If[KeyExistsQ[prepared,First[indices]],Return[Failure["DuplicateIntegralPreparation",<||>]]];
    With[{slot=g},integralExecutionAssociate[state[["Groups",slot,"Prepared"]],First[indices]->value]];
    state[["Groups",g,"Remaining"]]--;
    Return[integralExecutionReadyGroup[state,g]],
    If[work["Kind"]==="Sum" && state["Groups"][[g,"Status"]]=!="Summing",
      Return[Failure["IntegralGroupNotReadyForEvaluation",<||>]]];
    If[Head[value]=!=state["ResultHead"] || Lookup[value[[2]],"Sources",None]=!=expected,
      Return[Failure["IntegralEvaluationSourceMismatch",<||>]]];
    If[AnyTrue[indices,KeyExistsQ[state["CompletedIndices"],#]&],
      Return[Failure["DuplicateIntegralEvaluation",<||>]]];
    integralExecutionAssociate[state[["Evaluations"]],Min[indices]->value];
    integralExecutionAssociate[state[["CompletedIndices"]],AssociationThread[indices,ConstantArray[True,Length[indices]]]];
    If[work["Kind"]==="Sum",state[["Groups",g]]=<|"Status"->"Complete","MembershipClosed"->True,"Remaining"->0|>]
  ];{}
];

integralExecutionFinish[state_Association] := Module[{evaluations,actual,expected},
  If[!TrueQ[state["Closed"]] || !AllTrue[state["Groups"],#["Status"]==="Complete"&],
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
  preparedContext=Append[preparedContext,"Endpoint"->Unique["scalarEndpoint$"]];
  If[inputs==={},
    Return[Failure["NonemptyMatchedIntegralInputsRequired",<||>]]];
  add[records_List] := Module[{ids=Range[nextID+1,nextID+Length[records]]},
    AssociateTo[units,AssociationThread[ids,records]];
    AssociateTo[workBindings,AssociationThread[ids,KeyTake[#,{"Kind","Group","SourceIndices"}]&/@records]];
    nextID+=Length[records];nextItems=Join[nextItems,ids]];
  packets=integralExecutionSourcePackets[state,inputs];If[FailureQ[packets],Return[packets]];add[packets];
  packets=integralExecutionSealSources[state];If[FailureQ[packets],Return[packets]];add[packets];nextItems={};
  prepare=Function[{index,id},Module[{packet=units[id]},KeyDropFrom[units,id];
    AssociateTo[expected,index->KeyTake[packet,{"Kind","Group","SourceIndices"}]];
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
    "RemainingPreparationCounts"->(#["Remaining"]&/@Values[state["Groups"]]),
    "CompletedEvaluationSourceIndices"->Keys[state["CompletedIndices"]]|>]]];
  If[expected=!=<||> || units=!=<||>,Return[Failure["IntegralPlanWorkCoverageIncomplete",<||>]]];
  integralExecutionFinish[state]
];
