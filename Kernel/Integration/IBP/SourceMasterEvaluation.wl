(* Master values of the already reduced, net source coefficients.
   Source/cut membership is preserved by the collection's existing bindings;
   only equivalent mathematical family data share a job. *)
ClearAll[ibpSourceMasterEvaluationPrepare,ibpSourceMapEvaluation,
  ibpSourceMasterCollectionPrepare,ibpSourceMasterCollectionEvaluate,ibpSourceMasterAssemblyData,
  ibpSourceMasterCollectionAdvance,ibpSourceMasterItemMembers,ibpSourceMasterAssembleSource,
  ibpSourceMasterExhaustedKey];

(* A map between family and source symbols acts on the fields of a master
   value; its master functions and their identities have no free symbols and
   stay as they are. *)
ibpSourceMapEvaluation[map_,data_Association] :=
  Join[Map[map,KeyDrop[data,{"Definitions","Identities"}]],KeyTake[data,{"Definitions","Identities"}]];

(* One unchanged unresolved source is not re-executed in this request. *)
ibpSourceMasterExhaustedKey[problem_,reduction_,known_,requirements_,execution_] :=
  ibpMasterWorkKey["DifferentialMasters",problem,reduction,
    SortBy[known,ibpMasterEvaluationIntegral],requirements,execution];

ibpSourceMasterEvaluationPrepare[input_?(RecordQ["MasterIntegralCombination"]),context_Association] := Module[
  {data=input[[2]],execution=KeyTake[context,{"IBPBackend"}],net,requirements,known},
  If[!KeyExistsQ[execution,"IBPBackend"],Return[None]];
  If[data["MasterResults"]=!={} && AllTrue[data["MasterResults"],ListQ[#] || integralUnresolvedWorkQ[
      ibpSourceMasterExhaustedKey[#[[2,"Problem"]],#[[2,"Reduction"]],#[[2,"Evaluations"]],
        KeyTake[#[[2]],{"KinematicConditions"}],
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
    <|"KinematicConditions"->
      If[data["MasterResults"]==={},data["KinematicConditions"][[i]],
        If[ListQ[data["MasterResults"][[old]]],DeleteDuplicates@Flatten[#[[2,"KinematicConditions"]]&/@known[[i]],1],
          data["MasterResults"][[old,2,"KinematicConditions"]]]]|>],
    {i,Length[net[[2]]]},{p,{net[[1,2,"Problems",i]]}}];
  Join[<|"Projection"->net[[1]],"Reductions"->net[[2]],"Known"->known,
    "Requirements"->Flatten[requirements,1],"Execution"->execution|>,KeyTake[data,{"SourceIntegrationData"}]]
];

ibpSourceMasterCollectionPrepare[prepared_List] := Module[
  {invariants,inventory,classes,items={},groups,requirements,member,source,pidx,problem,records,known,
   reduction,indices,ruleData,values,conditions,forward,event,masterCounts,plan,inputItems,memberItems,itemMembers,dependencies,
   memberPositions},
  invariants=ibpCommonFamilyInvariants[#["Projection"]&/@prepared];
  inventory=BuildIBPFamilyInventory[invariants["Projections"]];
  classes=inventory[[2,"Classes"]];
  Do[
    requirements=Table[source=member["InputIndex"];pidx=member["ProjectionProblemIndex"];
      conditions=prepared[[source,"Requirements",pidx,"KinematicConditions"]]/.invariants["ForwardRules"][[source]];
      conditions=ibpFamilyForwardMap[conditions,member,classes[[c]]];
      <|"KinematicConditions"->Sort[analyticConditionList[conditions]]|>,
      {member,classes[[c,"Members"]]}];
    groups=GatherBy[Range[Length[requirements]],requirements[[#]]&];indices=ConstantArray[0,Length[requirements]];
    Do[
      (* The job is named by its mathematics (representative family and
         requirements, up to renaming of generated symbols), not by its
         position, so an unchanged job keeps its name when other jobs complete. *)
      problem=<|"ProblemID"->{classes[[c,"MergedProblem",1]],"MasterConditions",
          Hash[With[{r=requirements[[First[group]]]},executionCanonicalForm[HoldComplete[r]]],"SHA256"]},"Specification"->Append[classes[[c,"MergedProblem",2]],"Targets"->DeleteDuplicates@Flatten[
          classes[[c,"Members",#,"MappingToRepresentative","MappedTargets"]]&/@group,1]]|>;
      records={};known={};
      Do[member=classes[[c,"Members",j]];source=member["InputIndex"];pidx=member["ProjectionProblemIndex"];
        forward=Function[e,ibpFamilyForwardMap[e/.invariants["ForwardRules"][[source]],member,classes[[c]]]];
        ruleData=prepared[[source,"Reductions",pidx,2]];
        AppendTo[records,<|"Results"->forward[ruleData["Results"]],"Masters"->forward[ruleData["Masters"]]|>];
        values=Map[Function[v,<|"EvaluationID"->v[[1]],"Evaluation"->ibpSourceMapEvaluation[forward,v[[2]]]|>],prepared[[source,"Known",pidx]]];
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
    event=executionLogEvent["MasterCollectionPrepared",<|"FamilyJobs"->Length[items],
      "MasterCount"->Total[masterCounts],"MasterCounts"->masterCounts,
      "ProblemIDs"->(ToString[#["Problem"][[1]],InputForm]&/@items)|>];
    If[FailureQ[event],Return[event]]];
  (* The controller retains only dependencies and labels. Each family's
     master values and its scale restoration are separate items. *)
  plan=ibpMasterEvaluationBase[items];If[FailureQ[plan],Return[plan]];
  inputItems=ibpMasterEvaluationInputItems[plan];
  (* The class member positions {c, j} of each source, in class order. *)
  memberPositions=GroupBy[Flatten[Table[{classes[[c,"Members",j,"InputIndex"]],{c,j}},
    {c,Length[classes]},{j,Length[classes[[c,"Members"]]]}],1],First->Last];
  memberItems=Table[DeleteDuplicates[classes[[#[[1]],"EvaluationIndices",#[[2]]]]&/@Lookup[memberPositions,k,{}]],
    {k,Length[prepared]}];
  itemMembers=Lookup[GroupBy[Flatten[MapIndexed[Function[{list,k},{#,First[k]}&/@list],memberItems],1],First->Last],
    Range[Length[items]],{}];
  dependencies[i_] := Union@Flatten[itemMembers[[DeleteDuplicates@Flatten[
    (First/@plan["Classes"][plan["Forms"][{i,#}]["Key"]])&/@plan["Masters"][[i]]]]],1];
  <|"Inputs"->(ibpMasterEvaluationInput/@inputItems),
    "Context"-><|"Classes"->classes,"InverseRules"->invariants["InverseRules"],
      "InputItems"->inputItems,"Plan"->plan,"MemberItems"->memberItems,"ItemMembers"->itemMembers,
      "MemberPositions"->memberPositions,
      "PreparationTasks"->AssociationThread[(#["Item"]&/@inputItems),Range[Length[inputItems]]],
      "Tasks"->(<|"Phase"->"Inputs","Item"->#["Item"],"Members"->dependencies[#["Item"]]|>&/@inputItems),
      "Selections"-><||>,"Restorations"-><||>,
      "ClassOrder"->AssociationThread[Keys[plan["Classes"]],Range[Length[plan["Classes"]]]],
      "KeyItems"->GroupBy[Flatten[Table[{plan["Forms"][{i,#}]["Key"],i}&/@
          Select[plan["Masters"][[i]],!MemberQ[ibpMasterEvaluationIntegral/@plan["OriginalItems"][[i,"Known"]],#]&],
        {i,Length[plan["OriginalItems"]]}],1],First->Last,DeleteDuplicates],
      "Fresh"->True,"Seen"-><||>,"Blocked"-><||>,"Delivered"-><||>|>|>
];

ibpSourceMasterCollectionEvaluate[input_Association] := Switch[input["Phase"],
  "Inputs",ibpMasterEvaluationItemInputs[input],
  "Restore",ibpMasterEvaluationRestore[input]];

ibpSourceMasterItemMembers[context_Association] := #["Members"]&/@context["Tasks"];

(* Each class takes the value of the first item, in family order, that
   solved it; only an earlier item still being solved can delay it. New
   work is appended, so item indices remain stable throughout the graph.
   Advancing is incremental: a class is reconsidered when the task it waits
   for returns, an item when one of its classes is decided, a member when
   one of its items is restored; a member is reported ready once. *)
ibpSourceMasterCollectionAdvance[initial_Association,results_Association] := integralWithEvaluationScope[Module[
  {context=initial,plan=initial["Plan"],inputs={},add,fresh,new,blocked,classes,decided={},items,touched,
   members,ready,key,classMembers,i,k,id,prepared,selection,waiting,required,keys,values,value,symbols,restoredQ,form},
  add[input_,metadata_] := (AppendTo[inputs,input];
    context["Tasks"]=Append[context["Tasks"],metadata];Length[context["Tasks"]]);
  fresh=TrueQ[context["Fresh"]];context["Fresh"]=False;
  new=Select[Keys[results],!KeyExistsQ[context["Seen"],#]&];
  context["Seen"]=Join[context["Seen"],AssociationThread[new,True]];
  blocked=context["Blocked"];
  classes=If[fresh,Keys[plan["Classes"]],
    SortBy[DeleteDuplicates@Flatten[Lookup[blocked,new,{}],1],context["ClassOrder"]]];
  blocked=KeyDrop[blocked,new];
  Do[If[KeyExistsQ[plan["ClassValues"],key] || KeyExistsQ[context["Selections"],key],Continue[]];
    classMembers=plan["Classes"][key];selection=None;waiting=False;
    Do[i=First[member];id=Lookup[context["PreparationTasks"],i,None];
      (* A member already valued in its own item is not solved there. *)
      If[id===None || !MemberQ[context["InputItems"][[id,"Integrals"]],Last[member]],Continue[]];
      If[!KeyExistsQ[results,id],waiting=True;
        blocked[id]=Append[Lookup[blocked,id,{}],key];Break[]];
      prepared=results[id];If[FailureQ[prepared],Continue[]];
      k=First@FirstPosition[context["InputItems"][[id,"Integrals"]],Last[member]];
      If[!AssociationQ[prepared[[k]]],Continue[]];
      form=ibpCanonicalEvaluationForm[plan["Items"][[i,"Problem"]],prepared[[k,"Value"]]];
      If[form["Key"]=!=key,Continue[]];
      selection=<|"Item"->i,"Integral"->Last[member],"Task"->id,"Position"->k,"Symbols"->form["Symbols"]|>;
      Break[],{member,classMembers}];
    If[waiting,Continue[]];
    AssociateTo[context[["Selections"]],key->selection];AppendTo[decided,key],{key,classes}];
  context["Blocked"]=blocked;
  items=If[fresh,Range[Length[plan["OriginalItems"]]],
    Union@Flatten[Lookup[context["KeyItems"],Key/@decided,{}],1]];
  touched={};
  Do[If[KeyExistsQ[context["Restorations"],i],Continue[]];
    required=Select[plan["Masters"][[i]],
      !MemberQ[ibpMasterEvaluationIntegral/@plan["OriginalItems"][[i,"Known"]],#]&];
    keys=plan["Forms"][{i,#}]["Key"]&/@required;
    If[!AllTrue[keys,KeyExistsQ[plan["ClassValues"],#] || KeyExistsQ[context["Selections"],#]&],Continue[]];
    values={};Do[key=plan["Forms"][{i,integral}]["Key"];
      If[KeyExistsQ[plan["ClassValues"],key],
        value=plan["ClassValues"][key]["Value"];symbols=plan["ClassValues"][key]["Symbols"],
        selection=context["Selections"][key];If[selection===None,Continue[]];
        value=results[selection["Task"]][[selection["Position"],"Value"]];
        symbols=selection["Symbols"]];
      AppendTo[values,<|"Integral"->integral,"Value"->value,"Symbols"->symbols,
        "TargetSymbols"->plan["Forms"][{i,integral}]["Symbols"]|>],{integral,required}];
    id=If[values==={},None,add[ibpMasterEvaluationRestoreInput[plan,i,values],
      <|"Phase"->"Restore","Item"->i,"Members"->context["ItemMembers"][[i]]|>]];
    AssociateTo[context[["Restorations"]],i->id];AppendTo[touched,i],{i,items}];
  (* items whose restoration returned in this advance *)
  touched=Union[touched,Cases[context["Tasks"][[new]],
    task_Association/;task["Phase"]==="Restore":>task["Item"]]];
  restoredQ[item_] := KeyExistsQ[context["Restorations"],item] &&
    (context["Restorations"][item]===None || KeyExistsQ[results,context["Restorations"][item]]);
  members=If[fresh,Range[Length[context["MemberItems"]]],
    Union@Flatten[context["ItemMembers"][[touched]],1]];
  ready=Select[members,!KeyExistsQ[context["Delivered"],#] && AllTrue[context["MemberItems"][[#]],restoredQ]&];
  context["Delivered"]=Join[context["Delivered"],AssociationThread[ready,True]];
  <|"Inputs"->inputs,"Context"->context,"ReadyMembers"->ready,
    "UnresolvedWork"->Keys[$integralUnresolvedWork]|>
]];

(* Each source needs only the shared evaluations of its own member problems,
   found through its member positions. *)
ibpSourceMasterAssemblyData[context_Association,results_Association,members_List] := Module[
  {entries=AssociationThread[members,ConstantArray[{},Length[members]]],classes=context["Classes"],
   member,itemResults=<||>,items=context["Plan"]["OriginalItems"],needed,id,value,c,j},
  needed=Union@Flatten[context["MemberItems"][[members]],1];
  Do[id=context["Restorations"][i];value=If[id===None,{},results[id]];
    AssociateTo[itemResults,i->If[FailureQ[value],value,
      ibpMasterEvaluationItemResult[items[[i]],context["Plan"]["Masters"][[i]],value]]],{i,needed}];
  Do[{c,j}=position;member=classes[[c,"Members",j]];
    AssociateTo[entries,index->Append[entries[index],<|"Member"->member,
      "RepresentativeCore"->classes[[c,"RepresentativeCore"]],
      "Result"-><|"Reduction"->items[[classes[[c,"EvaluationIndices",j]],"Reduction"]],
        "Result"->itemResults[classes[[c,"EvaluationIndices",j]]]|>|>]],
    {index,members},{position,Lookup[context["MemberPositions"],index,{}]}];
  Table[<|"Members"->{k},"Data"-><|"Entries"->entries[k],
    "InverseRules"->context["InverseRules"][[k]]|>|>,{k,members}]
];

ibpSourceMasterAssembleSource[data_Association,{prepared_Association}] := Module[
  {reductions,values,requirements=prepared["Requirements"],member,pidx,red,result,mapped,
   projection,known,masterResults,remaining,ev,newData,back},
  reductions=ConstantArray[None,Length[prepared["Reductions"]]];values=reductions;
  back=Function[{e,entry},ibpFamilySourceBackMap[e,entry["Member"],entry]/.data["InverseRules"]];
  Do[member=entry["Member"];pidx=member["ProjectionProblemIndex"];
    result=entry["Result"];If[FailureQ[result["Result"]],Return[result["Result"],Module]];
    red=result["Reduction"];
    mapped=Map[back[#,entry]&,KeyTake[red[[2]],{"Results","Masters"}]];
    reductions[[pidx]]=<|"ReductionID"->red[[1]],"Reduction"->mapped|>;
    known=If[ListQ[result["Result"]],result["Result"],result["Result"][[2,"Evaluations"]]];
    values[[pidx]]=Map[Function[v,<|"EvaluationID"->v[[1]],"Evaluation"->ibpSourceMapEvaluation[back[#,entry]&,v[[2]]]|>],known],
    {entry,data["Entries"]}];
  {projection,newData}=ibpSourceNetProjection[prepared["Projection"],reductions];
  masterResults=Table[pidx=First@FirstPosition[First/@prepared["Projection"][[2,"Problems"]],problem[[1]]];
    known=ibpMapKnownEvaluations[problem,newData[[j]],values[[pidx]],requirements[[pidx]]];
    If[FailureQ[known],Return[known,Module]];
    remaining=Complement[ibpRequiredMasters[problem,newData[[j]]],ibpMasterEvaluationIntegral/@known];
    If[remaining==={},known,
      ev=<|"RemainderID"->{problem[[1]],"IBPMasterEvaluationRemainder"},"Remainder"-><|
        "Problem"->problem,"Reduction"->newData[[j]],"Evaluations"->known,"RemainingMasters"->remaining,
        Sequence@@Normal@KeyTake[requirements[[pidx]],
          {"KinematicConditions"}]|>|>;
      integralRecordUnresolvedWork[ibpSourceMasterExhaustedKey[problem,newData[[j]],known,
        requirements[[pidx]],prepared["Execution"]]];ev],
    {j,Length[newData]},{problem,{projection[[2,"Problems",j]]}}];masterResults=Flatten[masterResults,1];
  If[FreeQ[masterResults,_?(RecordQ["MasterEvaluationRemainder"]),{1}],
    ibpFinishSourceEvaluation[projection,masterResults,prepared["SourceIntegrationData"]],
    IntegralReductionRemainder[<|"CombinationID"->{projection[[1,1]],"IBPMasterCombination"},"Combination"-><|
      "Projection"->projection,"Reductions"->newData,"MasterResults"->masterResults,
      "SourceIntegrationData"->prepared["SourceIntegrationData"]|>|>]]
];
