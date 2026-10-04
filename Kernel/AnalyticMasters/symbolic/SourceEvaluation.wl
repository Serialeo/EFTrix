(* Symbolic evaluation of the already reduced, net source coefficients.
   Source/cut membership is preserved by the collection's existing bindings;
   only equivalent mathematical family data share a job. *)
ClearAll[ibpSourceMasterEvaluationPrepare,ibpSourceMasterEvaluationEvaluate,
  ibpSourceMasterCollectionPrepare,ibpSourceMasterCollectionEvaluate,ibpSourceMasterAssemblyData,
  ibpSourceMasterCollectionAdvance,ibpSourceMasterItemMembers,ibpSourceMasterAssembleSource,
  ibpSourceMasterExhaustedKey,ibpSourceMasterExhaustedWork];


(* One unchanged unresolved source is not re-executed in this request. *)
ibpSourceMasterExhaustedKey[problem_,reduction_,known_,requirements_,execution_] :=
  ibpSourceMasterExhaustedWork[ibpMasterWorkKey["Symbolic",problem,reduction,
    SortBy[known,ibpMasterEvaluationIntegral],requirements,execution]];

ibpSourceMasterEvaluationPrepare[input_IBPMasterCombinationIR,context_Association] := Module[
  {data=input[[2]],execution=KeyTake[context,{"IBPBackend","AnalyticBackend"}],net,requirements,known},
  If[!KeyExistsQ[execution,"AnalyticBackend"],Return[None]];
  If[data["MasterResults"]=!={} && AllTrue[data["MasterResults"],ListQ[#] || integralUnresolvedWorkQ[
      ibpSourceMasterExhaustedKey[#[[2,"Problem"]],#[[2,"Reduction"]],#[[2,"Evaluations"]],
        KeyTake[#[[2]],{"Normalization","KinematicConditions"}],
        execution]]&],Return[None]];
  (* The current source producer already contracted these coefficients.
     Admission only consumes them; a later basis change is contracted at
     its own producing boundary, not again on every continuation. *)
  net={data["Projection"],data["Reductions"]};
  known=Table[With[{old=First@FirstPosition[First/@data["Projection"][[2,"Problems"]],p[[1]]]},
    If[data["MasterResults"]==={}, {},
      If[ListQ[data["MasterResults"][[old]]],data["MasterResults"][[old]],data["MasterResults"][[old,2,"Evaluations"]]]]],
    {p,net[[1,2,"Problems"]]}];
  requirements=Table[With[{old=First@FirstPosition[First/@data["Projection"][[2,"Problems"]],p[[1]]]},
    <|"Normalization"->data["Projection"][[2,"FamilyMeasure"]],"KinematicConditions"->
      If[data["MasterResults"]==={},data["KinematicConditions"][[i]],
        If[ListQ[data["MasterResults"][[old]]],DeleteDuplicates@Flatten[#[[2,"KinematicConditions"]]&/@known[[i]],1],
          data["MasterResults"][[old,2,"KinematicConditions"]]]]|>],
    {i,Length[net[[2]]]},{p,{net[[1,2,"Problems",i]]}}];
  Join[<|"Projection"->net[[1]],"Reductions"->net[[2]],"Known"->known,
    "Requirements"->Flatten[requirements,1],"Execution"->execution|>,KeyTake[data,{"SourceIntegrationData"}]]
];

ibpSourceMasterCollectionPrepare[prepared_List] := Module[
  {invariants,inventory,classes,items={},groups,requirements,member,source,pidx,problem,records,known,
   reduction,indices,ruleData,values,conditions,forward,event,masterCounts,plan,inputItems,memberItems,itemMembers,dependencies},
  invariants=ibpCommonFamilyInvariants[#["Projection"]&/@prepared];
  inventory=BuildIBPFamilyInventory[invariants["Projections"]];
  classes=inventory[[2,"Classes"]];
  Do[
    requirements=Table[source=member["InputIndex"];pidx=member["ProjectionProblemIndex"];
      conditions=prepared[[source,"Requirements",pidx,"KinematicConditions"]]/.invariants["ForwardRules"][[source]];
      conditions=ibpFamilyForwardMap[conditions,member,classes[[c]]];
      <|"Normalization"->prepared[[source,"Requirements",pidx,"Normalization"]],
        "KinematicConditions"->Sort[analyticConditionList[conditions]]|>,
      {member,classes[[c,"Members"]]}];
    groups=GatherBy[Range[Length[requirements]],requirements[[#]]&];indices=ConstantArray[0,Length[requirements]];
    Do[
      (* The job is named by its mathematics (representative family and
         requirements), not by its position, so an unchanged job keeps its
         name when other jobs complete. *)
      problem=IBPReductionProblemIR[{classes[[c,"MergedProblem",1]],"MasterConditions",
          Hash[requirements[[First[group]]],"SHA256"]},
        Append[classes[[c,"MergedProblem",2]],"Targets"->DeleteDuplicates@Flatten[
          classes[[c,"Members",#,"MappingToRepresentative","MappedTargets"]]&/@group,1]]];
      records={};known={};
      Do[member=classes[[c,"Members",j]];source=member["InputIndex"];pidx=member["ProjectionProblemIndex"];
        forward=Function[e,ibpFamilyForwardMap[e/.invariants["ForwardRules"][[source]],member,classes[[c]]]];
        ruleData=prepared[[source,"Reductions",pidx,2]];
        AppendTo[records,<|"Results"->forward[ruleData["Results"]],"Masters"->forward[ruleData["Masters"]],"Backend"->ruleData["Backend"]|>];
        values=Map[Function[v,FamilyIntegralEvaluationIR[v[[1]],Map[forward,v[[2]]]]],prepared[[source,"Known",pidx]]];
        known=Join[known,values],{j,group}];
      reduction=ibpMergeFamilyReductions[problem,records];If[FailureQ[reduction],Return[reduction,Module]];
      known=ibpMapKnownEvaluations[problem,reduction,known,requirements[[First[group]]]];
      If[FailureQ[known],Return[known,Module]];
      AppendTo[items,<|"Problem"->problem,"Reduction"->reduction,"Known"->known,
        "Requirements"->requirements[[First[group]]],"Execution"->prepared[[classes[[c,"Members",First[group],"InputIndex"]],"Execution"]]|>];
      indices[[group]]=Length[items],{group,groups}];
    classes[[c]]=Append[classes[[c]],"EvaluationIndices"->indices],{c,Length[classes]}];
  If[items=!={},
    masterCounts=Length[ibpRequiredMasters[#["Problem"],#["Reduction"]]]&/@items;
    event=ibpMasterPlanLog[items,
      executionLogEvent["MasterCollectionPrepared",<|"FamilyJobs"->Length[items],
        "MasterCount"->Total[masterCounts],"MasterCounts"->masterCounts,
        "ProblemIDs"->(ToString[#["Problem"][[1]],InputForm]&/@items)|>]];
    If[FailureQ[event],Return[event]]];
  (* The controller retains only dependencies and labels. Preparation,
     canonical values and each family's scale restoration are separate items. *)
  plan=ibpMasterEvaluationBase[items];If[FailureQ[plan],Return[plan]];
  inputItems=ibpMasterEvaluationInputItems[plan];
  memberItems=ConstantArray[{},Length[prepared]];
  Do[member=classes[[c,"Members",j]];
    AppendTo[memberItems[[member["InputIndex"]]],classes[[c,"EvaluationIndices",j]]],
    {c,Length[classes]},{j,Length[classes[[c,"Members"]]]}];
  memberItems=DeleteDuplicates/@memberItems;
  itemMembers=Table[Select[Range[Length[prepared]],MemberQ[memberItems[[#]],i]&],{i,Length[items]}];
  dependencies[i_] := Union@Flatten[itemMembers[[DeleteDuplicates@Flatten[
    (First/@plan["Classes"][plan["Forms"][{i,#}]["Key"]])&/@plan["Masters"][[i]]]]],1];
  <|"Inputs"->(ibpMasterEvaluationInput/@inputItems),
    "Context"-><|"Classes"->classes,"InverseRules"->invariants["InverseRules"],
      "InputItems"->inputItems,"Plan"->plan,"MemberItems"->memberItems,"ItemMembers"->itemMembers,
      "PreparationTasks"->AssociationThread[(#["Item"]&/@inputItems),Range[Length[inputItems]]],
      "Tasks"->(<|"Phase"->"Inputs","Item"->#["Item"],"Members"->dependencies[#["Item"]]|>&/@inputItems),
      "Selections"-><||>,"Restorations"-><||>|>|>
];

ibpSourceMasterCollectionEvaluate[input_Association] := Switch[input["Phase"],
  "Inputs",ibpMasterEvaluationItemInputs[input],
  "Integrals",ibpMasterEvaluationSolve[input],
  "Restore",ibpMasterEvaluationRestore[input]];

ibpSourceMasterItemMembers[context_Association] := #["Members"]&/@context["Tasks"];

(* Select the first admitted representation in family order, as before.
   Only an earlier candidate for that same canonical integral can delay it.
   New work is appended, so item indices remain stable throughout the graph. *)
ibpSourceMasterCollectionAdvance[initial_Association,results_Association] := integralWithEvaluationScope[Module[
  {context=initial,plan=initial["Plan"],inputs={},add,key,members,member,i,k,id,prepared,job,waiting,
   required,keys,values,value,symbols,task,ready},
  add[input_,metadata_] := (AppendTo[inputs,input];
    context["Tasks"]=Append[context["Tasks"],metadata];Length[context["Tasks"]]);
  Do[If[KeyExistsQ[plan["ClassValues"],key] || KeyExistsQ[context["Selections"],key],Continue[]];
    members=plan["Classes"][key];job=None;waiting=False;
    Do[i=First[member];id=context["PreparationTasks"][i];
      If[!KeyExistsQ[results,id],waiting=True;Break[]];
      prepared=results[id];If[FailureQ[prepared],Continue[]];
      k=First@FirstPosition[context["InputItems"][[id,"Integrals"]],Last[member]];
      If[!AssociationQ[prepared[[k]]],Continue[]];
      job=<|"Class"->key,"Item"->i,"Integral"->Last[member],
        "Input"->prepared[[k,"Input"]],"Backend"->prepared[[k,"Backend"]],
        "Prepared"->KeyDrop[prepared[[k]],{"Input","Backend"}],"Requirements"->plan["Items"][[i,"Requirements"]]|>;
      Break[],{member,members}];
    If[waiting,Continue[]];
    id=If[job===None,None,add[ibpMasterEvaluationSolveInput[plan,job],
      <|"Phase"->"Integrals","Item"->job["Item"],"Integral"->job["Integral"],
        "Members"->Union@Flatten[context["ItemMembers"][[DeleteDuplicates[First/@members]]],1]|>]];
    AssociateTo[context[["Selections"]],key->id],{key,Keys[plan["Classes"]]}];
  Do[If[KeyExistsQ[context["Restorations"],i],Continue[]];
    required=Select[plan["Masters"][[i]],
      !MemberQ[ibpMasterEvaluationIntegral/@plan["OriginalItems"][[i,"Known"]],#]&];
    keys=plan["Forms"][{i,#}]["Key"]&/@required;
    If[!AllTrue[keys,KeyExistsQ[plan["ClassValues"],#] ||
        (KeyExistsQ[context["Selections"],#] && (context["Selections"][#]===None ||
          KeyExistsQ[results,context["Selections"][#]]))&],Continue[]];
    values={};Do[key=plan["Forms"][{i,integral}]["Key"];
      If[KeyExistsQ[plan["ClassValues"],key],
        value=plan["ClassValues"][key]["Value"];symbols=plan["ClassValues"][key]["Symbols"],
        id=context["Selections"][key];If[id===None || FailureQ[results[id]],Continue[]];
        value=results[id];task=context["Tasks"][[id]];
        symbols=plan["Forms"][{task["Item"],task["Integral"]}]["Symbols"]];
      AppendTo[values,<|"Integral"->integral,"Value"->value,"Symbols"->symbols,
        "TargetSymbols"->plan["Forms"][{i,integral}]["Symbols"]|>],{integral,required}];
    id=If[values==={},None,add[ibpMasterEvaluationRestoreInput[plan,i,values],
      <|"Phase"->"Restore","Item"->i,"Members"->context["ItemMembers"][[i]]|>]];
    AssociateTo[context[["Restorations"]],i->id],{i,Length[plan["OriginalItems"]]}];
  ready=Select[Range[Length[context["MemberItems"]]],Function[n,
    AllTrue[context["MemberItems"][[n]],KeyExistsQ[context["Restorations"],#] &&
      (context["Restorations"][#]===None || KeyExistsQ[results,context["Restorations"][#]])&]]];
  <|"Inputs"->inputs,"Context"->context,"ReadyMembers"->ready,
    "UnresolvedWork"->Keys[$integralUnresolvedWork]|>
]];

(* Each source needs only the shared evaluations of its own member problems. *)
ibpSourceMasterAssemblyData[context_Association,results_Association,members_List] := Module[
  {entries=AssociationThread[members,ConstantArray[{},Length[members]]],classes=context["Classes"],
   member,index,itemResults=<||>,items=context["Plan"]["OriginalItems"],needed,id,value},
  needed=Union@Flatten[context["MemberItems"][[members]],1];
  Do[id=context["Restorations"][i];value=If[id===None,{},results[id]];
    AssociateTo[itemResults,i->If[FailureQ[value],value,
      ibpMasterEvaluationItemResult[items[[i]],context["Plan"]["Masters"][[i]],value]]],{i,needed}];
  Do[member=classes[[c,"Members",j]];index=member["InputIndex"];
    If[KeyExistsQ[entries,index],AssociateTo[entries,index->Append[entries[index],<|"Member"->member,
      "RepresentativeCore"->classes[[c,"RepresentativeCore"]],
      "Result"-><|"Reduction"->items[[classes[[c,"EvaluationIndices",j]],"Reduction"]],
        "Result"->itemResults[classes[[c,"EvaluationIndices",j]]]|>|>]]],
    {c,Length[classes]},{j,Length[classes[[c,"Members"]]]}];
  Table[<|"Members"->{k},"Data"-><|"Entries"->entries[k],
    "InverseRules"->context["InverseRules"][[k]]|>|>,{k,members}]
];

ibpSourceMasterAssembleSource[data_Association,{prepared_Association}] := Module[
  {reductions,values,requirements=prepared["Requirements"],member,pidx,problem,red,result,mapped,
   projection,known,masterResults,remaining,ev,newData,back},
  reductions=ConstantArray[None,Length[prepared["Reductions"]]];values=reductions;
  back=Function[{e,entry},ibpFamilySourceBackMap[e,entry["Member"],entry]/.data["InverseRules"]];
  Do[member=entry["Member"];pidx=member["ProjectionProblemIndex"];
    problem=prepared["Projection"][[2,"Problems",pidx]];
    result=entry["Result"];If[FailureQ[result["Result"]],Return[result["Result"],Module]];
    red=result["Reduction"];
    mapped=Map[back[#,entry]&,KeyTake[red[[2]],{"Results","Masters","Backend"}]];
    reductions[[pidx]]=IBPReductionResultIR[red[[1]],Join[mapped,<|
      "ProblemID"->problem[[1]]|>]];
    known=If[ListQ[result["Result"]],result["Result"],result["Result"][[2,"Evaluations"]]];
    values[[pidx]]=Map[Function[v,FamilyIntegralEvaluationIR[v[[1]],Map[back[#,entry]&,v[[2]]]]],known],
    {entry,data["Entries"]}];
  {projection,newData}=ibpSourceNetProjection[prepared["Projection"],reductions];
  masterResults=Table[pidx=First@FirstPosition[First/@prepared["Projection"][[2,"Problems"]],problem[[1]]];
    known=ibpMapKnownEvaluations[problem,newData[[j]],values[[pidx]],requirements[[pidx]]];
    If[FailureQ[known],Return[known,Module]];
    remaining=Complement[ibpRequiredMasters[problem,newData[[j]]],ibpMasterEvaluationIntegral/@known];
    If[remaining==={},known,
      ev=IBPMasterEvaluationRemainderIR[{problem[[1]],"IBPMasterEvaluationRemainder"},<|
        "Problem"->problem,"Reduction"->newData[[j]],"Evaluations"->known,"RemainingMasters"->remaining,
        Sequence@@Normal@KeyTake[requirements[[pidx]],
          {"Normalization","KinematicConditions"}]|>];
      integralRecordUnresolvedWork[ibpSourceMasterExhaustedKey[problem,newData[[j]],known,
        requirements[[pidx]],prepared["Execution"]]];ev],
    {j,Length[newData]},{problem,{projection[[2,"Problems",j]]}}];masterResults=Flatten[masterResults,1];
  If[FreeQ[masterResults,_IBPMasterEvaluationRemainderIR,{1}],
    ibpFinishSourceEvaluation[projection,masterResults,prepared["SourceIntegrationData"]],
    IntegralReductionRemainder[IBPMasterCombinationIR[{projection[[1,1]],"IBPMasterCombination"},<|
      "Projection"->projection,"Reductions"->newData,"MasterResults"->masterResults,
      "SourceIntegrationData"->prepared["SourceIntegrationData"]|>]]]
];

ibpSourceMasterEvaluationEvaluate[prepared_Association] := integralWithEvaluationScope[Module[
  {collection,results=<||>,inputs,advanced,pending,value},
  collection=ibpSourceMasterCollectionPrepare[{prepared}];If[FailureQ[collection],Return[collection]];
  inputs=collection["Inputs"];
  While[True,
    advanced=ibpSourceMasterCollectionAdvance[collection["Context"],results];If[FailureQ[advanced],Return[advanced]];
    collection=advanced;inputs=Join[inputs,advanced["Inputs"]];
    pending=Complement[Range[Length[inputs]],Keys[results]];If[pending==={},Break[]];
    Do[value=ibpSourceMasterCollectionEvaluate[inputs[[i]]];If[FailureQ[value],Return[value,Module]];
      AssociateTo[results,i->value],{i,pending}]];
  With[{data=ibpSourceMasterAssemblyData[collection["Context"],results,{1}]},
    If[FailureQ[data],data,ibpSourceMasterAssembleSource[First[data]["Data"],{prepared}]]]
]];
