(* Shared analytic evaluation of the already reduced, net source coefficients.
   Source/cut membership is preserved by the collection's existing bindings;
   only equivalent mathematical family data share a job. *)
ClearAll[ibpSourceMasterEvaluationPrepare,ibpSourceMasterEvaluationEvaluate,
  ibpSourceMasterCollectionPrepare,ibpSourceMasterCollectionEvaluate,ibpSourceMasterAssemblyData,
  ibpSourceMasterCollectionContinue,ibpSourceMasterAssembleSource,
  ibpSourceMasterExhaustedKey,ibpSourceMasterExhaustedWork];
DefineIntegralReduction["IBPSourceMasterEvaluation",<|
  "Input"->IBPMasterCombinationIR,"Priority"->50,
  "Prepare"->ibpSourceMasterEvaluationPrepare,"Evaluate"->ibpSourceMasterEvaluationEvaluate,
  "Collection"-><|"Prepare"->ibpSourceMasterCollectionPrepare,
    "Evaluate"->ibpSourceMasterCollectionEvaluate,"Continue"->ibpSourceMasterCollectionContinue,
    "AssemblyData"->ibpSourceMasterAssemblyData,
    "Assemble"->ibpSourceMasterAssembleSource|>|>];

(* The outer source router may decline its own unchanged, fully exhausted
   operation. This is recorded only AFTER all master candidates have run;
   it is never consulted by the master scheduler or by individual methods. *)
ibpSourceMasterExhaustedKey[problem_,reduction_,known_,requirements_,execution_] :=
  ibpSourceMasterExhaustedWork[ibpMasterWorkKey[problem,reduction,
    SortBy[known,ibpMasterEvaluationIntegral],requirements,execution,ibpMasterEvaluatorDefinitions[]]];

ibpSourceMasterEvaluationPrepare[input_IBPMasterCombinationIR,context_Association] := Module[
  {data=input[[2]],execution=KeyTake[context,{"IBPBackend","AnalyticBackend"}],net,requirements,known,entries},
  If[!KeyExistsQ[execution,"AnalyticBackend"],Return[None]];
  If[data["MasterResults"]=!={} && AllTrue[data["MasterResults"],ListQ[#] || (AssociationQ[#[[2,"ExpansionOrders"]]] && integralUnresolvedWorkQ[
      ibpSourceMasterExhaustedKey[#[[2,"Problem"]],#[[2,"Reduction"]],#[[2,"Evaluations"]],
        KeyTake[#[[2]],{"Normalization","KinematicConditions","RegulatorExpansion","ExpansionOrders"}],
        execution]])&],Return[None]];
  (* The current source producer already contracted these coefficients.
     Admission only consumes them; a later basis change is contracted at
     its own producing boundary, not again on every continuation. *)
  net={data["Projection"],data["Reductions"]};
  known=Table[With[{old=First@FirstPosition[First/@data["Projection"][[2,"Problems"]],p[[1]]]},
    If[data["MasterResults"]==={}, {},
      If[ListQ[data["MasterResults"][[old]]],data["MasterResults"][[old]],data["MasterResults"][[old,2,"Evaluations"]]]]],
    {p,net[[1,2,"Problems"]]}];
  entries=data["SourceIntegrationData"]["Regulators"]["Expansion"];
  requirements=Table[With[{old=First@FirstPosition[First/@data["Projection"][[2,"Problems"]],p[[1]]]},
    <|"Normalization"->data["Projection"][[2,"FamilyMeasure"]],"KinematicConditions"->
      If[data["MasterResults"]==={},data["KinematicConditions"][[i]],
        If[ListQ[data["MasterResults"][[old]]],DeleteDuplicates@Flatten[#[[2,"KinematicConditions"]]&/@known[[i]],1],
          data["MasterResults"][[old,2,"KinematicConditions"]]]],
      "RegulatorExpansion"->entries,
      (* A deeper request already recorded by source completion is kept. *)
      "ExpansionOrders"->Merge[{ibpMasterExpansionOrders[net[[1,2,"Components"]],
          ibpRequiredMasters[p,net[[2,i]]],entries],
        If[data["MasterResults"]==={} || ListQ[data["MasterResults"][[old]]] ||
            !AssociationQ[data["MasterResults"][[old,2,"ExpansionOrders"]]],<||>,
          data["MasterResults"][[old,2,"ExpansionOrders"]]]},Merge[#,Max]&]|>],
    {i,Length[net[[2]]]},{p,{net[[1,2,"Problems",i]]}}];
  Join[<|"Projection"->net[[1]],"Reductions"->net[[2]],"Known"->known,
    "Requirements"->Flatten[requirements,1],"Execution"->execution|>,KeyTake[data,{"SourceIntegrationData"}]]
];

ibpSourceMasterCollectionPrepare[prepared_List] := Module[
  {invariants,inventory,classes,items={},groups,requirements,orders,member,source,pidx,problem,records,known,
   reduction,indices,ruleData,values,conditions,forward,event,masterCounts,plan},
  invariants=ibpCommonFamilyInvariants[Lookup[prepared,"Projection"]];
  inventory=BuildIBPFamilyInventory[invariants["Projections"]];
  classes=inventory[[2,"Classes"]];
  Do[
    requirements=Table[source=member["InputIndex"];pidx=member["ProjectionProblemIndex"];
      conditions=prepared[[source,"Requirements",pidx,"KinematicConditions"]]/.invariants["ForwardRules"][[source]];
      conditions=ibpFamilyForwardMap[conditions,member,classes[[c]]];
      <|"Normalization"->prepared[[source,"Requirements",pidx,"Normalization"]],
        "KinematicConditions"->Sort[analyticConditionList[conditions]],
        "RegulatorExpansion"->prepared[[source,"Requirements",pidx,"RegulatorExpansion"]]|>,
      {member,classes[[c,"Members"]]}];
    (* Expansion depth is not a job identity: members sharing a family job
       request the deepest order any of them needs. *)
    orders=Table[source=member["InputIndex"];pidx=member["ProjectionProblemIndex"];
      forward=Function[e,ibpFamilyForwardMap[e/.invariants["ForwardRules"][[source]],member,classes[[c]]]];
      KeyMap[forward,prepared[[source,"Requirements",pidx,"ExpansionOrders"]]],{member,classes[[c,"Members"]]}];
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
        "Requirements"->Append[requirements[[First[group]]],"ExpansionOrders"->
          Merge[orders[[group]],Merge[#,Max]&]],"Execution"->prepared[[classes[[c,"Members",First[group],"InputIndex"]],"Execution"]]|>];
      indices[[group]]=Length[items],{group,groups}];
    classes[[c]]=Append[classes[[c]],"EvaluationIndices"->indices],{c,Length[classes]}];
  If[items=!={},
    masterCounts=Length[ibpRequiredMasters[#["Problem"],#["Reduction"]]]&/@items;
    event=ibpMasterPlanLog[items,
      executionLogEvent["MasterCollectionPrepared",<|"FamilyJobs"->Length[items],
        "MasterCount"->Total[masterCounts],"MasterCounts"->masterCounts,
        "ProblemIDs"->(ToString[#["Problem"][[1]],InputForm]&/@items)|>]];
    If[FailureQ[event],Return[event]]];
  (* The planned backend work, not one job per family, is the unit of
     execution. Equal integrals of different families share one job. *)
  plan=ibpMasterEvaluationPlan[items];If[FailureQ[plan],Return[plan]];
  <|"Inputs"->plan["Jobs"],
    "Context"-><|"Classes"->classes,"InverseRules"->invariants["InverseRules"],"Plan"->plan|>|>
];

ibpSourceMasterCollectionEvaluate[input_Association] := ibpMasterEvaluationJob[input];

ibpSourceMasterCollectionContinue[context_Association,results_List] := integralWithEvaluationScope[Module[{plan},
  plan=ibpMasterEvaluationAccept[context["Plan"],results];If[FailureQ[plan],Return[plan]];
  <|"Inputs"->plan["Jobs"],"Context"->Append[context,"Plan"->plan],
    "UnresolvedWork"->Keys[$integralUnresolvedWork]|>
]];

(* Each source needs only the shared evaluations of its own member problems. *)
ibpSourceMasterAssemblyData[context_Association,results_List,count_Integer] := Module[
  {entries=ConstantArray[{},count],classes=context["Classes"],member,itemResults,items=context["Plan"]["OriginalItems"]},
  itemResults=ibpMasterEvaluationAssemble[context["Plan"]];
  If[FailureQ[itemResults],Return[itemResults]];
  Do[member=classes[[c,"Members",j]];
    AppendTo[entries[[member["InputIndex"]]],<|"Member"->member,
      "RepresentativeCore"->classes[[c,"RepresentativeCore"]],
      "Result"-><|"Reduction"->items[[classes[[c,"EvaluationIndices",j]],"Reduction"]],
        "Result"->itemResults[[classes[[c,"EvaluationIndices",j]]]]|>|>],
    {c,Length[classes]},{j,Length[classes[[c,"Members"]]]}];
  Table[<|"Entries"->entries[[k]],"InverseRules"->context["InverseRules"][[k]]|>,{k,count}]
];

ibpSourceMasterAssembleSource[data_Association,prepared_Association] := Module[
  {reductions,values,requirements=prepared["Requirements"],member,pidx,problem,red,result,mapped,
   projection,known,masterResults,remaining,ev,newData,back},
  reductions=ConstantArray[None,Length[prepared["Reductions"]]];values=reductions;
  back=Function[{e,entry},ibpFamilySourceBackMap[e,entry["Member"],entry]/.data["InverseRules"]];
  Do[member=entry["Member"];pidx=member["ProjectionProblemIndex"];
    problem=prepared["Projection"][[2,"Problems",pidx]];
    result=entry["Result"];red=result["Reduction"];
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
          {"Normalization","KinematicConditions","RegulatorExpansion","ExpansionOrders"}]|>];
      integralRecordUnresolvedWork[ibpSourceMasterExhaustedKey[problem,newData[[j]],known,
        requirements[[pidx]],prepared["Execution"]]];ev],
    {j,Length[newData]},{problem,{projection[[2,"Problems",j]]}}];masterResults=Flatten[masterResults,1];
  If[FreeQ[masterResults,_IBPMasterEvaluationRemainderIR,{1}],
    ibpFinishSourceEvaluation[projection,newData,masterResults,prepared["SourceIntegrationData"]],
    IntegralReductionRemainder[IBPMasterCombinationIR[{projection[[1,1]],"IBPMasterCombination"},<|
      "Projection"->projection,"Reductions"->newData,"MasterResults"->masterResults,
      "SourceIntegrationData"->prepared["SourceIntegrationData"]|>]]]
];

ibpSourceMasterEvaluationEvaluate[prepared_Association] := integralWithEvaluationScope[Module[{collection,results},
  collection=ibpSourceMasterCollectionPrepare[{prepared}];If[FailureQ[collection],Return[collection]];
  While[collection["Inputs"]=!={},
    results=Table[With[{value=ibpSourceMasterCollectionEvaluate[item]},If[FailureQ[value],Return[value,Module]];value],{item,collection["Inputs"]}];
    collection=ibpSourceMasterCollectionContinue[collection["Context"],results];If[FailureQ[collection],Return[collection]]];
  With[{data=ibpSourceMasterAssemblyData[collection["Context"],{},1]},
    If[FailureQ[data],data,ibpSourceMasterAssembleSource[First[data],prepared]]]
]];
