(* Admission fixes exact mathematical membership. Controller state owns source
   indices, coverage and group counts; workers receive only the current input
   and its operation definition. No member manifest crosses the worker link. *)
ClearAll[integralExecutionState,integralExecutionRegister,integralExecutionClose,
  integralExecutionAccept,integralExecutionFinish,integralCollectionWork,
  integralExecuteCollection];
SetAttributes[{integralExecutionRegister,integralExecutionClose,integralExecutionAccept},HoldFirst];

integralPipelineGroupKey[_,_] := Failure["IntegralSummationContractRequired",<||>];
integralPipelinePreparedBinding[_] := Failure["PreparedIntegralSourceBindingRequired",<||>];

integralExecutionState[] := <|"Groups"->{},"Bindings"-><||>,"Closed"->False,"Evaluations"-><||>,"CompletedIndices"->{}|>;

integralExecutionRegister[state_,entry_Association,index_Integer,binding_Association] := Module[
  {contracts,reductionContracts,key,g,definition,group},
  If[TrueQ[state["Closed"]] || KeyExistsQ[state["Bindings"],index],
    Return[Failure["IntegralAdmissionRegistrationClosedOrDuplicate",<||>]]];
  contracts=If[entry["Steps"]==={}, {},integralPipelineContracts[Head[entry["Input"]],entry["Steps"]]];
  If[FailureQ[contracts],Return[contracts]];
  definition=<|"Steps"->entry["Steps"],"Contracts"->contracts|>;
  If[entry["Reduction"]===None,
    If[contracts==={} || Last[contracts][[2]]=!=BareIntegralEvaluationIR,
      Return[Failure["IntegralPlanMustFinishIntegration",<||>]]];
    state[["Bindings"]]=Append[state["Bindings"],index->binding];
    Return[{<|"Kind"->"Map","Group"->0,"SourceIndices"->{index},
      "Input"->entry["Input"],"Definition"->definition|>}]];
  reductionContracts=integralPipelineContracts[List,{entry["Reduction"]}];
  If[FailureQ[reductionContracts],Return[reductionContracts]];
  If[Last[reductionContracts][[2]]=!=BareIntegralEvaluationIR,
    Return[Failure["IntegralPlanMustFinishIntegration",<||>]]];
  key=integralAdmissionGroupKey[entry];If[FailureQ[key],Return[key]];
  If[entry["Steps"]==={} && integralPipelinePreparedBinding[entry["Input"]]=!=binding,
    Return[Failure["IntegralPreparationSourceMismatch",<||>]]];
  g=SelectFirst[Range[Length[state["Groups"]]],
    state["Groups"][[#,"Key"]]==={definition,entry["Reduction"],key}&,None];
  If[g===None,
    group=<|"Key"->{definition,entry["Reduction"],key},"SummationKey"->key,
      "Definition"->definition,"Reduction"-><|"Steps"->{entry["Reduction"]},"Contracts"->reductionContracts|>,
      "Inputs"-><||>,"Indices"->{},"Prepared"-><||>,"Status"->"Open","Remaining"->0|>;
    state[["Groups"]]=Append[state["Groups"],group];g=Length[state["Groups"]]];
  state[["Groups",g,"Inputs"]]=Append[state["Groups"][[g,"Inputs"]],index->entry["Input"]];
  state[["Bindings"]]=Append[state["Bindings"],index->binding];{}
];

(* The caller seals only after its complete source universe is admitted.
   Each group then advances independently of every other group's preparation. *)
integralExecutionClose[state_] := Module[{packets={},indices,inputs,group},
  If[TrueQ[state["Closed"]],Return[Failure["IntegralAdmissionsAlreadyClosed",<||>]]];
  state[["Closed"]]=True;
  Do[
    group=state["Groups"][[g]];inputs=KeySort[group["Inputs"]];indices=Keys[inputs];
    state[["Groups",g,"Indices"]]=indices;
    state[["Groups",g,"Inputs"]]=<||>;
    If[group["Definition"]["Steps"]==={},
      state[["Groups",g,"Status"]]="Summing";
      AppendTo[packets,<|"Kind"->"Sum","Group"->g,"SourceIndices"->indices,
        "Input"->Values[inputs],"Definition"->group["Reduction"]|>],
      state[["Groups",g,"Status"]]="Preparing";
      state[["Groups",g,"Remaining"]]=Length[indices];
      packets=Join[packets,KeyValueMap[Function[{i,input},
        <|"Kind"->"Prepare","Group"->g,"SourceIndices"->{i},"Input"->input,
          "Definition"->group["Definition"]|>],inputs]]],
    {g,Length[state["Groups"]]}];
  packets
];

integralExecutionAccept[state_,work_Association,value_] := Module[
  {indices=work["SourceIndices"],g=work["Group"],key,prepared,expected},
  expected=Lookup[state["Bindings"],indices];
  If[work["Kind"]==="Prepare",
    If[state["Groups"][[g,"Status"]]=!="Preparing" || state["Groups"][[g,"Remaining"]]<1,
      Return[Failure["IntegralGroupNotAwaitingPreparation",<||>]]];
    If[integralPipelinePreparedBinding[value]=!=First[expected],
      Return[Failure["IntegralPreparationSourceMismatch",<||>]]];
    key=integralPipelineGroupKey[state["Groups"][[g,"Reduction","Steps",1,1]],value];
    If[FailureQ[key] || key=!=state["Groups"][[g,"SummationKey"]],
      Return[Failure["IntegralAdmittedSummationKeyChanged",<|"Cause"->key|>]]];
    prepared=state["Groups"][[g,"Prepared"]];
    If[KeyExistsQ[prepared,First[indices]],Return[Failure["DuplicateIntegralPreparation",<||>]]];
    state[["Groups",g,"Prepared"]]=Append[prepared,First[indices]->value];
    state[["Groups",g,"Remaining"]]--;
    If[state["Groups"][[g,"Remaining"]]===0,
      prepared=KeySort[state["Groups"][[g,"Prepared"]]];
      If[Keys[prepared]=!=state["Groups"][[g,"Indices"]],
        Return[Failure["IntegralGroupPreparationCoverageMismatch",<||>]]];
      state[["Groups",g,"Prepared"]]=<||>;state[["Groups",g,"Status"]]="Summing";
      Return[{<|"Kind"->"Sum","Group"->g,"SourceIndices"->Keys[prepared],
        "Input"->Values[prepared],"Definition"->state["Groups"][[g,"Reduction"]]|>}]],
    If[work["Kind"]==="Sum" && state["Groups"][[g,"Status"]]=!="Summing",
      Return[Failure["IntegralGroupNotReadyForEvaluation",<||>]]];
    If[!MatchQ[value,_BareIntegralEvaluationIR] || Lookup[value[[2]],"Sources",None]=!=expected,
      Return[Failure["IntegralEvaluationSourceMismatch",<||>]]];
    If[Intersection[state["CompletedIndices"],indices]=!={},
      Return[Failure["DuplicateIntegralEvaluation",<||>]]];
    state[["Evaluations"]]=Append[state["Evaluations"],Min[indices]->value];
    state[["CompletedIndices"]]=Join[state["CompletedIndices"],indices];
    If[work["Kind"]==="Sum",state[["Groups",g]]=<|"Status"->"Complete","Remaining"->0|>]
  ];{}
];

integralExecutionFinish[state_Association] := Module[{evaluations,actual,expected},
  If[!TrueQ[state["Closed"]] || !AllTrue[state["Groups"],#["Status"]==="Complete"&],
    Return[Failure["IntegralPlanWorkCoverageIncomplete",<||>]]];
  evaluations=Values[KeySort[state["Evaluations"]]];
  actual=Flatten[Lookup[#[[2]],"Sources"]&/@evaluations,1];expected=Values[state["Bindings"]];
  If[SortBy[actual,#["ID"]&]=!=SortBy[expected,#["ID"]&],
    Return[Failure["IntegralPlanWorkCoverageIncomplete",<||>]]];evaluations
];

integralCollectionWork[packet_Association] := Module[{definition=packet["Definition"],value},
  value=integralPipelineRun[packet["Input"],definition["Steps"],definition["Contracts"]];
  If[FailureQ[value],value,<|"Kind"->packet["Kind"],"Value"->value|>]
];

integralExecuteCollection[admissions_List,bindings_List,workers_Integer] := Module[
  {state=integralExecutionState[],units=<||>,expected=<||>,nextID=0,nextItems={},
   workBindings=<||>,packets,add,prepare,accept,enqueue,run},
  If[Length[admissions]=!=Length[bindings] || admissions==={},
    Return[Failure["NonemptyMatchedIntegralInputsRequired",<||>]]];
  add[records_List] := Module[{ids=Range[nextID+1,nextID+Length[records]]},
    AssociateTo[units,AssociationThread[ids,records]];
    AssociateTo[workBindings,AssociationThread[ids,KeyTake[#,{"Kind","Group","SourceIndices"}]&/@records]];
    nextID+=Length[records];nextItems=Join[nextItems,ids]];
  Do[packets=integralExecutionRegister[state,admissions[[i]],i,bindings[[i]]];
    If[FailureQ[packets],Return[packets,Module]];add[packets],{i,Length[admissions]}];
  packets=integralExecutionClose[state];If[FailureQ[packets],Return[packets]];add[packets];nextItems={};
  prepare=Function[{index,id},Module[{packet=units[id]},KeyDropFrom[units,id];
    AssociateTo[expected,index->KeyTake[packet,{"Kind","Group","SourceIndices"}]];
    KeyTake[packet,{"Kind","Input","Definition"}]]];
  accept=Function[{index,response},Module[{binding=expected[index],ready},
    If[!AssociationQ[response] || !KeyExistsQ[response,"Value"] ||
        Lookup[response,"Kind",None]=!=binding["Kind"],
      Return[Failure["IntegralResponseBindingMismatch",<||>],Module]];
    ready=integralExecutionAccept[state,binding,response["Value"]];
    If[FailureQ[ready],Return[ready,Module]];add[ready];KeyDropFrom[expected,index];Null]];
  enqueue=Function[{index,value},With[{ready=nextItems},nextItems={};ready]];
  run=executionRunBoundedQueue[Range[nextID],Function[packet,integralCollectionWork[packet]],workers,prepare,accept,
    <|"UseWorkers"->(workers>1),"Enqueue"->enqueue,"EnqueuePosition"->"Front"|>];
  If[FailureQ[run],Return[Failure["IntegralPlanExecutionIncomplete",<|"Cause"->run,
    "WorkBindings"->workBindings,"RemainingPreparationCounts"->Lookup[state["Groups"],"Remaining"],
    "CompletedEvaluationSourceIndices"->state["CompletedIndices"]|>]]];
  If[expected=!=<||> || units=!=<||>,Return[Failure["IntegralPlanWorkCoverageIncomplete",<||>]]];
  integralExecutionFinish[state]
];
