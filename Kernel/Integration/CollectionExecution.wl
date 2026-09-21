(* Execute an explicit collection plan. This layer knows operations and source
   indices, not graph/report labels or measurement identities. A group closes
   only after every declared member has produced its current representation;
   the reduction operation owns its mathematical partition key. *)
ClearAll[integralCollectionPlanData,integralCollectionWork,integralExecuteCollection];

integralPipelineGroupKey[_,_] := Failure["IntegralSummationContractRequired",<||>];
integralPipelinePreparedBinding[_] := Failure["PreparedIntegralSourceBindingRequired",<||>];

integralCollectionPlanData[IntegralCollectionPlan[units_List],inputs_List] := Module[
  {indices={},specs={},unit,contracts,reduction,kind,count=Length[inputs],heads,outputHead},
  If[units==={},Return[Failure["NonemptyIntegralCollectionPlanRequired",<||>]]];
  Do[
    unit=units[[i]];kind=Head[unit];
    If[!MatchQ[unit,IntegralPipelineMap[_List,_List]|IntegralPipelineGroup[_List,_List,_IntegralPipelineStep]],
      Return[Failure["InvalidIntegralCollectionPlanUnit",<|"UnitIndex"->i|>],Module]];
    If[unit[[1]]==={} || !AllTrue[unit[[1]],IntegerQ[#] && 1<=#<=count&],
      Return[Failure["IntegralPlanSourceIndicesRequired",<|"UnitIndex"->i|>],Module]];
    heads=DeleteDuplicates[Head/@inputs[[unit[[1]]]]];
    If[Length[heads]=!=1,Return[Failure["IntegralPlanInputHeadsMismatch",<|"UnitIndex"->i|>],Module]];
    contracts=If[unit[[2]]==={} && kind===IntegralPipelineGroup,{},
      integralPipelineContracts[First[heads],unit[[2]]]];
    If[FailureQ[contracts],Return[contracts,Module]];
    outputHead=If[contracts==={},First[heads],Last[contracts][[2]]];
    If[kind===IntegralPipelineMap,
      If[outputHead=!=BareIntegralEvaluationIR,
        Return[Failure["IntegralPlanMustFinishIntegration",<|"UnitIndex"->i|>],Module]];
      reduction=None,
      reduction=integralPipelineContracts[List,{unit[[3]]}];
      If[FailureQ[reduction],Return[reduction,Module]];
      If[Last[reduction][[2]]=!=BareIntegralEvaluationIR,
        Return[Failure["IntegralPlanMustFinishIntegration",<|"UnitIndex"->i|>],Module]]];
    indices=Join[indices,unit[[1]]];
    AppendTo[specs,<|"Kind"->If[kind===IntegralPipelineMap,"Map","Prepare"],
      "Indices"->unit[[1]],"Steps"->unit[[2]],"Contracts"->contracts,
      "Reduction"->If[kind===IntegralPipelineGroup,unit[[3]],None],"ReductionContracts"->reduction|>],
    {i,Length[units]}];
  If[Sort[indices]=!=Range[count],Return[Failure["IntegralPlanSourceCoverageMismatch",<||>]]];
  specs
];
integralCollectionPlanData[_,_] := Failure["ExplicitIntegralCollectionPlanRequired",<||>];

integralCollectionWork[packet_Association,specs_List] := Module[{spec=specs[[packet["Unit"]]],value},
  value=If[packet["Kind"]==="Sum",
    integralPipelineRun[packet["Input"],{spec["Reduction"]},spec["ReductionContracts"]],
    integralPipelineRun[packet["Input"],spec["Steps"],spec["Contracts"]]];
  If[FailureQ[value],value,<|"Kind"->packet["Kind"],"Value"->value|>]
];

integralExecuteCollection[tasks_List,plan_IntegralCollectionPlan,bindings_List,workers_Integer] := Module[
  {specs,units=<||>,expected=<||>,prepared,remaining,evaluations=<||>,nextID=0,nextItems={},
   workBindings=<||>,add,prepare,accept,enqueue,worker,run},
  specs=integralCollectionPlanData[plan,tasks];If[FailureQ[specs],Return[specs]];
  remaining=Length[#["Indices"]]&/@specs;prepared=Table[<||>,Length[specs]];
  add[packet_Association] := (nextID++;
    AssociateTo[units,nextID->packet];
    AssociateTo[workBindings,nextID->KeyTake[packet,{"Kind","Unit","SourceIndices"}]];nextID);
  Do[Do[add[<|"Kind"->specs[[u,"Kind"]],"Unit"->u,"SourceIndices"->{i},
      "Input"->tasks[[i]]|>],{i,specs[[u,"Indices"]]}],{u,Length[specs]}];
  prepare=Function[{index,id},Module[{packet=units[id]},KeyDropFrom[units,id];
    AssociateTo[expected,index->KeyTake[packet,{"Kind","Unit","SourceIndices"}]];packet]];
  accept=Function[{index,response},Module[
    {binding=expected[index],indices,value,u,key,groups,records,ids},
    If[!AssociationQ[response] || !KeyExistsQ[response,"Value"] ||
        Lookup[response,"Kind",None]=!=binding["Kind"],
      Return[Failure["IntegralResponseBindingMismatch",<||>],Module]];
    indices=binding["SourceIndices"];u=binding["Unit"];value=response["Value"];
    If[binding["Kind"]==="Prepare",
      If[integralPipelinePreparedBinding[value]=!=bindings[[First[indices]]],
        Return[Failure["IntegralPreparationSourceMismatch",<||>],Module]];
      key=integralPipelineGroupKey[specs[[u,"Reduction",1]],value];
      If[FailureQ[key],Return[key,Module]];
      prepared[[u]]=Append[prepared[[u]],First[indices]-><|"Key"->key,"Value"->value|>];remaining[[u]]--;
      If[remaining[[u]]===0,
        groups=GatherBy[Normal[KeySort[prepared[[u]]]],Last[#]["Key"]&];
        ids=Map[Function[group,add[<|"Kind"->"Sum","Unit"->u,
          "SourceIndices"->(First/@group),"Input"->(Last[#]["Value"]&/@group)|>]],groups];
        nextItems=Join[nextItems,ids];prepared[[u]]=<||>],
      If[!MatchQ[value,BareIntegralEvaluationIR[_,_Association]] ||
          Lookup[value[[2]],"Sources",None]=!=bindings[[indices]],
        Return[Failure["IntegralEvaluationSourceMismatch",<||>],Module]];
      AssociateTo[evaluations,index->value];
      If[binding["Kind"]==="Map",remaining[[u]]--]
    ];KeyDropFrom[expected,index];Null]];
  enqueue=Function[{index,value},With[{ready=nextItems},nextItems={};ready]];
  worker=With[{operations=specs},Function[packet,integralCollectionWork[packet,operations]]];
  run=executionRunBoundedQueue[Range[nextID],worker,workers,prepare,accept,
    <|"UseWorkers"->(workers>1),"Enqueue"->enqueue,"EnqueuePosition"->"Front"|>];
  If[FailureQ[run],Return[Failure["IntegralPlanExecutionIncomplete",<|"Cause"->run,
    "WorkBindings"->workBindings,"RemainingPreparationCounts"->remaining,
    "CompletedEvaluationWorkIndices"->Keys[evaluations]|>]]];
  If[!AllTrue[remaining,#===0&] || !AllTrue[prepared,#===<||>&] || expected=!=<||> || units=!=<||>,
    Return[Failure["IntegralPlanWorkCoverageIncomplete",<||>]]];
  Values[KeySort[evaluations]]
];
