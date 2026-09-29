(* Structure-driven analytic evaluation of the masters declared by exact IBP
   reductions. A set of reductions is first planned in memory, without any
   backend call: whole-basis methods declare whether their mathematical form
   applies, and every master is identified with its canonical
   integral so that equal integrals of different families are evaluated once.
   The planned backend work then runs in bounded batches, and each value is
   mapped back to every member through the canonical symbol bijection.
   None means a form does not match, Failure means a matched calculation
   failed, and a FamilyIntegralEvaluationIR is a complete analytic value. *)

ClearAll[
  ibpDefineMasterEvaluator,
  ibpDefineMasterIntegralEvaluator,
  ibpMasterEvaluatorDefinitions,
  ibpMasterEvaluationRequirements,
  ibpMasterEvaluationConditions,
  ibpMasterExecutionContext,
  ibpMasterWorkKey, ibpMasterJobWorkKey, ibpMasterEvaluationWork, ibpMasterWorkSymbol,
  ibpMasterEvaluationPlan, ibpMasterEvaluationJob, ibpMasterEvaluationAssemble, ibpMasterExpandValues,
  ibpMasterEvaluationNext, ibpMasterEvaluationAccept, ibpMasterEvaluationValues,
  ibpMasterEvaluationRefresh,
  ibpMasterEvaluate, ibpMasterPlanLog, ibpMapCanonicalEvaluation,
  ibpOrderMasterEvaluations,
  EvaluateIBPMasters
];

ibpMasterJobWorkKey[job_Association] := If[job["Kind"]==="Basis",
  With[{item=job["ItemData"]},ibpMasterWorkKey["Basis",job["Method"],item["Problem"][[2]],item["Reduction"][[2]],
    SortBy[item["Known"],ibpMasterEvaluationIntegral],item["Requirements"],item["Execution"],
    $ibpMasterEvaluators[job["Method"]],job["Plan"]]],
  ibpMasterWorkKey["Integrals",job["Method"],job["Class"],$ibpMasterIntegralEvaluators[job["Method"]],job["Input"],
    job["Prepared"],job["Requirements"],job["Backend"]]
];

$ibpMasterEvaluators = <||>;
$ibpMasterIntegralEvaluators = <||>;
$ibpMasterIntegralBatchSize = 4;

ibpMasterExecutionContext[execution_Association] := Module[
  {allowed = {"IBPBackend", "AnalyticBackend"}, validation},
  If[Complement[Keys[execution], allowed] =!= {},
    Return[Failure["InvalidIBPMasterExecution", <||>], Module]
  ];
  Do[
    validation = Switch[key,
      "IBPBackend", ibpBackendContext[execution[key]],
      "AnalyticBackend", wolframAnalyticBackendValidation[execution[key]]
    ];
    If[FailureQ[validation], Return[validation, Module]],
    {key, Keys[execution]}
  ];
  execution
];

(* A whole-basis method declares Plan[problem,reduction,known,requirements,
   execution] (pure; None when its form does not apply) and
   Execute[..., plan] (runs the backends; a list of completed values). *)
ibpDefineMasterEvaluator[name_String, declaration_Association] :=
  (AssociateTo[$ibpMasterEvaluators, name -> declaration]; name);

(* A direct integral method declares Inputs[problem,integrals,requirements,
   execution] giving, per integral, None or the backend input with the data
   needed to assemble its value, and Value[problem,integral,requirements,
   prepared,raw]. *)
ibpDefineMasterIntegralEvaluator[name_String, declaration_Association] :=
  (AssociateTo[$ibpMasterIntegralEvaluators, name -> declaration]; name);

ibpMasterEvaluatorDefinitions[] := SortBy[
  Join[KeyValueMap[Join[#2,<|"Name"->#1,"Kind"->"Basis"|>]&, $ibpMasterEvaluators],
    KeyValueMap[Join[#2,<|"Name"->#1,"Kind"->"Integrals"|>]&, $ibpMasterIntegralEvaluators]],
  {Lookup[#, "Priority"] &, Lookup[#, "Name"] &, Lookup[#, "Kind"] &}
];

(* The problem's branch conditions join the requested kinematic conditions. *)
ibpMasterEvaluationConditions[problem_IBPReductionProblemIR, requirements_Association] :=
  Join[requirements, <|"KinematicConditions" -> DeleteDuplicates@Join[
    Lookup[problem[[2]], "BranchConditions", {}],
    requirements["KinematicConditions"]
  ]|>];

(* Requirements supplied to the public entry are user input. *)
ibpMasterEvaluationRequirements[
  problem_IBPReductionProblemIR,
  requirements_Association
] := Module[{required, conditions, permittedSymbols, conditionSymbols},
  required = {"Normalization", "KinematicConditions", "RegulatorExpansion", "ExpansionOrders"};
  If[Sort[Keys[requirements]] =!= Sort[required] ||
      ! ListQ[requirements["RegulatorExpansion"]] ||
      ! AssociationQ[requirements["ExpansionOrders"]] ||
      ! MemberQ[
        {"MinkowskiDMeasure", "MinkowskiIPiNormalized"},
        requirements["Normalization"]
      ],
    Return[Failure["InvalidIBPMasterEvaluationRequirements", <||>], Module]
  ];
  conditions = DeleteDuplicates@Join[
    Lookup[problem[[2]], "BranchConditions", {}],
    requirements["KinematicConditions"]
  ];
  If[! ListQ[conditions] || ! analyticConditionStructureQ[conditions] ||
      MemberQ[conditions, False],
    Return[Failure["InvalidIBPMasterEvaluationConditions", <||>], Module]
  ];
  permittedSymbols = Union[
    problem[[2, "Parameters"]],
    analyticExpressionScalarSymbols[problem[[2, "Dimension"]]]
  ];
  conditionSymbols = analyticExpressionScalarSymbols[conditions];
  If[! ContainsAll[permittedSymbols, conditionSymbols],
    Return[Failure[
      "IBPMasterEvaluationConditionsUseUndeclaredParameters",
      <|"Undeclared" -> Complement[conditionSymbols, permittedSymbols]|>
    ], Module]
  ];
  Join[requirements, <|"KinematicConditions" -> conditions|>]
];

(* An attempt belongs to its mathematics, method, actual representation and
   conditions. Alpha-renaming locally generated coordinates does not create
   new work. Values newly known to a basis method DO change its input. *)
ibpMasterWorkKey[arguments___] := Module[{data,symbols,temporary,rules},
  data=HoldComplete[arguments]/.WolframAnalyticBackend[version_,configuration_Association]:>
    WolframAnalyticBackend[version,KeyDrop[configuration,"LogDirectory"]];
  (* Expose association keys syntactically, including inside held functions,
     without evaluating a method's body to obtain Keys. *)
  data=data/.Association->Inactive[Association];
  symbols=DeleteDuplicates@Cases[data,s_Symbol:>HoldComplete[s],{0,Infinity},Heads->True];
  temporary=Select[symbols,Replace[#,HoldComplete[s_Symbol]:>MemberQ[Attributes[s],Temporary]]&];
  rules=MapIndexed[Function[{symbol,index},Replace[symbol,
    HoldComplete[s_Symbol]:>Rule[s,ibpMasterWorkSymbol[First[index]]]]],temporary];
  (* Explicit contexts give the same textual key on controller and workers.
     A held method's unchosen Failure branch stays outside result traversal. *)
  ibpMasterEvaluationWork[Block[{$Context="System`",$ContextPath={"System`"}},
    ToString[data/.rules,InputForm,PageWidth->Infinity]]]
];

ibpOrderMasterEvaluations[masters_List,evaluations_List] :=
  Lookup[AssociationThread[ibpMasterEvaluationIntegral/@evaluations,evaluations],masters,Missing["NotFound"]];

ibpMasterPlanLog[items_List,body_] := Block[{$executionLogDirectory=If[items==={},None,
    wolframAnalyticLogDirectory[Lookup[First[items]["Execution"],"AnalyticBackend",None]]]},body];
SetAttributes[ibpMasterPlanLog,HoldRest];

(* A value of the representative integral is a value of every member under
   the bijection of their canonical symbol lists. Conditions are expressed in
   the member's symbols and joined with the member's own requirements. *)
ibpMapCanonicalEvaluation[value_FamilyIntegralEvaluationIR,from_List,to_List,
    problem_IBPReductionProblemIR,integral_IBPIntegralIR,requirements_Association] := Module[
  {rules=Thread[from->to],data},
  data=value[[2]];
  FamilyIntegralEvaluationIR[{problem[[1]],integral},<|
    "ProblemID"->problem[[1]],"Integral"->integral,
    "Expression"->(data["Expression"]/.rules),"Normalization"->requirements["Normalization"],
    "KinematicConditions"->DeleteDuplicates@Join[requirements["KinematicConditions"],
      data["KinematicConditions"]/.rules],
    "ConvergenceDomain"->(data["ConvergenceDomain"]/.rules),
    "AnalyticContinuation"->data["AnalyticContinuation"]|>]
];

(* items: <|"Problem","Reduction","Known","Requirements","Execution"|>.
   Build every candidate before any execution. A matching representation
   reserves nothing; canonical classes are shared by basis and direct work. *)
(* Every completed master leaves the scheduler as the ordered regulator
   expansion its sources need, expanded for all items in one backend batch.
   A value that is not a finite Laurent series in a declared variable is not a
   completed value: its master stays in the remainder. *)
ibpMasterExpandValues[items_List,values_List] := Module[
  {flat,groups,expanded=<||>,requirements,results},
  flat=Flatten[MapIndexed[Function[{list,index},{First[index],#}&/@list],values],1];
  groups=GatherBy[flat,items[[First[#],"Requirements","RegulatorExpansion"]]&];
  Do[requirements=items[[group[[1,1]],"Requirements"]];
    results=If[requirements["RegulatorExpansion"]==={},
      ConstantArray[<|"Expansion"-><||>|>,Length[group]],
      integralExpandValues[Map[{#[[2,2,"Expression"]],
          items[[#[[1]],"Requirements","ExpansionOrders"]][ibpMasterEvaluationIntegral[#[[2]]]]}&,group],
        requirements["RegulatorExpansion"],items[[group[[1,1]],"Execution","AnalyticBackend"]]]];
    If[FailureQ[results],Return[results,Module]];
    MapThread[Function[{entry,result},AssociateTo[expanded,entry->If[result===None,None,
      FamilyIntegralEvaluationIR[entry[[2,1]],Join[entry[[2,2]],result]]]]],{group,results}],
    {group,groups}];
  MapIndexed[Function[{list,index},DeleteCases[expanded[{First[index],#}]&/@list,None]],values]
];

ibpMasterEvaluationPlan[originalItems_List] := ibpMasterPlanLog[originalItems,Module[
  {items,scaled,scalings,masters,remaining,forms=<||>,classes=<||>,classValues=<||>,key,form,representatives,
   candidates={},jobs,prepared,results,pending,integrals,member,event,plan,known},
  scaled=ibpMasterScaleInput/@originalItems;
  If[AnyTrue[scaled,FailureQ],Return[SelectFirst[scaled,FailureQ]]];
  items=Lookup[scaled,"Item"];scalings=Lookup[scaled,"Scaling"];
  masters=ibpRequiredMasters[#["Problem"],#["Reduction"]]&/@items;
  remaining=MapThread[Complement[#1,ibpMasterEvaluationIntegral/@#2["Known"]]&,{masters,items}];
  Do[Do[
    form=ibpIntegralCanonicalForm[items[[i,"Problem"]],master,items[[i,"Requirements","KinematicConditions"]]];
    key=items[[i,"Requirements","Normalization"]]<>":"<>form["Key"];
    AssociateTo[forms,{i,master}-><|"Key"->key,"Symbols"->form["Symbols"]|>];
    If[!KeyExistsQ[classes,key],AssociateTo[classes,key->{}]];
    classes[key]=Append[classes[key],{i,master}],{master,masters[[i]]}];
    Do[member=Lookup[forms,Key[{i,ibpMasterEvaluationIntegral[value]}],None];
      If[member=!=None && !KeyExistsQ[classValues,member["Key"]],
        AssociateTo[classValues,member["Key"]-><|"Value"->value,"Symbols"->member["Symbols"]|>]],
      {value,items[[i,"Known"]]}],{i,Length[items]}];
  plan=ibpMasterEvaluationValues[<|"Items"->items,"OriginalItems"->originalItems,"Scalings"->scalings,
    "Masters"->masters,"Forms"->forms,"Classes"->classes,
    "ClassValues"->classValues,"Evaluations"->Lookup[items,"Known"]|>];
  remaining=MapThread[Complement[#1,ibpMasterEvaluationIntegral/@#2]&,{masters,plan["Evaluations"]}];
  pending=Select[Keys[classes],!KeyExistsQ[classValues,#]&];
  representatives=GroupBy[pending,classes[#][[1,1]]&];
  Do[jobs={};
    Switch[evaluator["Kind"],
      "Basis",Do[If[remaining[[i]]==={},Continue[]];
        known=plan["Evaluations"][[i]];
        prepared=Block[{$executionLogContext=Join[$executionLogContext,<|
            "ProblemID"->ToString[items[[i,"Problem"]][[1]],InputForm],"Method"->evaluator["Name"]|>]},
          executionLogSpan["MasterPlan",<||>,evaluator["Plan"][items[[i,"Problem"]],items[[i,"Reduction"]],
            known,items[[i,"Requirements"]],items[[i,"Execution"]]]]];
        If[FailureQ[prepared],Return[prepared,Module]];
        AppendTo[jobs,<|"Kind"->"Basis","Item"->i,"Method"->evaluator["Name"],
          "Plan"->prepared,"PreparedKnown"->known|>],{i,Length[items]}],
      "Integrals",Do[With[{i=First[entry],keys=Last[entry]},
        integrals=classes[#][[1,2]]&/@keys;
        results=evaluator["Inputs"][items[[i,"Problem"]],integrals,items[[i,"Requirements"]],items[[i,"Execution"]]];
        If[FailureQ[results],Return[results,Module]];
        Do[If[AssociationQ[results[[k]]],AppendTo[jobs,<|"Kind"->"Integrals",
          "Class"->keys[[k]],"Item"->i,"Integral"->integrals[[k]],"Method"->evaluator["Name"],
          "Input"->results[[k,"Input"]],"Backend"->results[[k,"Backend"]],
          "Prepared"->KeyDrop[results[[k]],{"Input","Backend"}]|>]],{k,Length[keys]}]],
        {entry,List@@@Normal[representatives]}]];
    AppendTo[candidates,<|"Method"->evaluator["Name"],"Kind"->evaluator["Kind"],"Jobs"->jobs|>],
    {evaluator,ibpMasterEvaluatorDefinitions[]}];
  plan=ibpMasterEvaluationNext[Append[plan,"Candidates"->candidates]];
  event=executionLogEvent["MasterEvaluationPlan",<|"Items"->Length[items],
    "MasterEntries"->Total[Length/@masters],"RemainingEntries"->Total[Length/@remaining],
    "CanonicalIntegrals"->Length[classes],"SeededIntegrals"->Length[classValues],
    "Candidates"->Map[<|"Method"->#["Method"],"Kind"->#["Kind"],"Count"->Length[#["Jobs"]]|>&,candidates],
    "ReadyJobs"->Length[plan["Jobs"]]|>];
  If[FailureQ[event],event,plan]
]];

(* Feed every completed canonical value into all equivalent family members.
   This runs between methods, before deciding which mathematics remains. *)
ibpMasterEvaluationValues[initial_Association] := Module[
  {plan=initial,items=initial["Items"],evaluations=initial["Evaluations"],member,key,value},
  Do[Do[If[MemberQ[ibpMasterEvaluationIntegral/@evaluations[[i]],master],Continue[]];
      member=plan["Forms"][{i,master}];key=member["Key"];
      If[!KeyExistsQ[plan["ClassValues"],key],Continue[]];
      value=plan["ClassValues"][key];
      AppendTo[evaluations[[i]],ibpMapCanonicalEvaluation[value["Value"],value["Symbols"],
        member["Symbols"],items[[i,"Problem"]],master,items[[i,"Requirements"]]]],
    {master,plan["Masters"][[i]]}],{i,Length[items]}];
  Append[plan,"Evaluations"->evaluations]
];

(* New completed values change a basis method's mathematical input. Refresh
   every affected basis representation before scheduling another round,
   including methods whose earlier Plan returned None. Direct inputs do not
   depend on Known and keep their already constructed representations. *)
ibpMasterEvaluationRefresh[initial_Association] := ibpMasterPlanLog[initial["Items"],Module[
  {plan=initial,candidates=initial["Candidates"],job,item,known,prepared},
  Do[If[candidates[[m,"Kind"]]=!="Basis",Continue[]];
    Do[job=candidates[[m,"Jobs",j]];item=plan["Items"][[job["Item"]]];
      known=plan["Evaluations"][[job["Item"]]];
      If[known===job["PreparedKnown"],Continue[]];
      prepared=If[Complement[plan["Masters"][[job["Item"]]],ibpMasterEvaluationIntegral/@known]==={},None,
        Block[{$executionLogContext=Join[$executionLogContext,<|
            "ProblemID"->ToString[item["Problem"][[1]],InputForm],"Method"->job["Method"]|>]},
          executionLogSpan["MasterPlan",<|"KnownCount"->Length[known]|>,
            $ibpMasterEvaluators[job["Method"]]["Plan"][item["Problem"],item["Reduction"],known,
              item["Requirements"],item["Execution"]]]]];
      If[FailureQ[prepared],Return[prepared,Module]];
      candidates[[m,"Jobs",j]]=Join[job,<|"Plan"->prepared,"PreparedKnown"->known|>],
      {j,Length[candidates[[m,"Jobs"]]]}],{m,Length[candidates]}];
  Append[plan,"Candidates"->candidates]
]];

(* Choose the first method with untried work on the current remainder.
   A newly known value changes a basis operation, so an earlier method may
   become useful again without repeating an identical unsuccessful call. *)
ibpMasterEvaluationNext[initial_Association] := Module[
  {plan=initial,jobs={},item,key,job,known,remaining,selected},
  Do[selected={};
    Do[job=candidate;
      item=plan["Items"][[job["Item"]]];known=plan["Evaluations"][[job["Item"]]];
      Switch[job["Kind"],
        "Basis",
          If[job["Plan"]===None,Continue[]];
          remaining=Complement[plan["Masters"][[job["Item"]]],ibpMasterEvaluationIntegral/@known];
          If[remaining==={},Continue[]];
          item=Append[item,"Known"->known];
          job=Append[job,"ItemData"->item],
        "Integrals",
          If[KeyExistsQ[plan["ClassValues"],job["Class"]],Continue[]];
          job=Append[job,"Requirements"->item["Requirements"]]];
      key=ibpMasterJobWorkKey[job];
      If[integralUnresolvedWorkQ[key],Continue[]];
      AppendTo[selected,job],{candidate,method["Jobs"]}];
    If[selected==={},Continue[]];
    jobs=If[method["Kind"]==="Basis",selected,
      Flatten[Map[Function[group,Map[Function[batch,<|"Kind"->"Integrals","Members"->batch,
          "Inputs"->Lookup[batch,"Input"],"Backend"->First[batch]["Backend"]|>],
        Partition[group,UpTo[$ibpMasterIntegralBatchSize]]]],GatherBy[selected,#["Backend"]&]],1]];
    Break[],{method,plan["Candidates"]}];
  Append[plan,"Jobs"->jobs]
];

(* One planned unit of backend work; normal incomplete values are returned
   to the controller. A real process or mathematical Failure stops routing. *)
ibpMasterEvaluationJob[job_Association] := Switch[job["Kind"],
  "Basis",Module[{item=job["ItemData"],evaluator=$ibpMasterEvaluators[job["Method"]],result},
    result=Block[{$executionLogDirectory=wolframAnalyticLogDirectory[Lookup[item["Execution"],"AnalyticBackend",None]],
        $executionLogContext=Join[$executionLogContext,<|"ProblemID"->ToString[item["Problem"][[1]],InputForm],
          "Method"->job["Method"]|>]},
      executionLogSpan["MasterMethod",<||>,evaluator["Execute"][item["Problem"],item["Reduction"],
        item["Known"],item["Requirements"],item["Execution"],job["Plan"]]]];
    If[FailureQ[result],Return[result,Module]];
    If[result===None,result={}];
    With[{check=integralReductionCheckFailure[job["Method"],result,"MasterBasis"]},
      If[FailureQ[check],Return[check,Module]]];
    <|"Values"->result,"WorkKeys"->{ibpMasterJobWorkKey[job]}|>],
  "Integrals",Module[{result},
    result=Block[{$executionLogDirectory=wolframAnalyticLogDirectory[job["Backend"]]},
      executionLogSpan["MasterIntegrals",<|"Count"->Length[job["Inputs"]],
          "Members"->Map[<|"Method"->#["Method"],"Integral"->ToString[#["Integral"],InputForm]|>&,job["Members"]]|>,
        wolframAnalyticBatch[job["Inputs"],job["Backend"]]]];
    If[FailureQ[result],Failure["IBPMasterEvaluationFailed",<|"Cause"->result|>],
      <|"Values"->result,"WorkKeys"->(ibpMasterJobWorkKey/@job["Members"])|>]]
];

(* Accept only completed mathematics and remember each operation actually
   executed. Neither a matching Plan nor a prepared Input is a completion. *)
ibpMasterEvaluationAccept[initial_Association,results_List] := Module[
  {plan=initial,job,admitted,item,value,member,key,values,event},
  Do[If[FailureQ[results[[j]]],Return[results[[j]],Module]];
    job=plan["Jobs"][[j]];
    Switch[job["Kind"],
      "Basis",
        key=results[[j,"WorkKeys",1]];integralRecordUnresolvedWork[key];
        values=results[[j,"Values"]];
        plan[["Evaluations",job["Item"]]]=DeleteDuplicatesBy[
          Join[plan["Evaluations"][[job["Item"]]],values],ibpMasterEvaluationIntegral];
        Do[member=Lookup[plan["Forms"],Key[{job["Item"],ibpMasterEvaluationIntegral[value]}],None];
          If[member=!=None && !KeyExistsQ[plan["ClassValues"],member["Key"]],
            AssociateTo[plan[["ClassValues"]],member["Key"]-><|"Value"->value,"Symbols"->member["Symbols"]|>]],
          {value,values}],
      "Integrals",Do[
        admitted=job["Members"][[k]];item=plan["Items"][[admitted["Item"]]];
        value=$ibpMasterIntegralEvaluators[admitted["Method"]]["Value"][item["Problem"],admitted["Integral"],item["Requirements"],
          admitted["Prepared"],results[[j,"Values",k]]];
        If[FailureQ[value],Return[value,Module]];
        key=results[[j,"WorkKeys",k]];integralRecordUnresolvedWork[key];
        If[MatchQ[value,_FamilyIntegralEvaluationIR],AssociateTo[plan[["ClassValues"]],
          admitted["Class"]-><|"Value"->value,
            "Symbols"->plan["Forms"][{admitted["Item"],admitted["Integral"]}]["Symbols"]|>]],
        {k,Length[job["Members"]]}]],{j,Length[plan["Jobs"]]}];
  plan=ibpMasterEvaluationRefresh[ibpMasterEvaluationValues[plan]];
  If[FailureQ[plan],Return[plan]];
  plan=ibpMasterEvaluationNext[plan];
  event=ibpMasterPlanLog[plan["Items"],executionLogEvent["MasterEvaluationRound",<|
    "CompletedEntries"->Total[Length/@plan["Evaluations"]],"ReadyJobs"->Length[plan["Jobs"]]|>]];
  If[FailureQ[event],event,plan]
];

(* Final assembly runs only when every candidate on the remaining mathematics
   has been exhausted. It never declares an entire problem unworkable. *)
ibpMasterEvaluationAssemble[plan_Association] := Module[
  {items=plan["OriginalItems"],evaluations,remaining,output,event,known,new},
  (* Previously completed values are not rewritten or recomputed. Restore
     only this invocation's new values before source coefficients act. *)
  new=Table[ibpMasterScaleValue[#,items[[i]],plan["Scalings"][[i]]]&/@
    Select[plan["Evaluations"][[i]],!MemberQ[ibpMasterEvaluationIntegral/@items[[i,"Known"]],
      ibpMasterEvaluationIntegral[#]]&],{i,Length[items]}];
  new=ibpMasterExpandValues[items,new];If[FailureQ[new],Return[new]];
  output=Table[
    known=items[[i,"Known"]];
    evaluations=DeleteCases[ibpOrderMasterEvaluations[plan["Masters"][[i]],Join[known,new[[i]]]],_Missing];
    remaining=Complement[plan["Masters"][[i]],ibpMasterEvaluationIntegral/@evaluations];
    If[remaining==={},evaluations,
      IBPMasterEvaluationRemainderIR[{items[[i,"Problem"]][[1]],"IBPMasterEvaluationRemainder"},<|
        "Problem"->items[[i,"Problem"]],"Reduction"->items[[i,"Reduction"]],"Evaluations"->evaluations,
        "RemainingMasters"->remaining,
        Sequence@@Normal@KeyTake[items[[i,"Requirements"]],
          {"Normalization","KinematicConditions","RegulatorExpansion","ExpansionOrders"}]|>]],{i,Length[items]}];
  event=ibpMasterPlanLog[items,executionLogEvent["MasterEvaluationAssembled",<|
    "CompletedIntegrals"->Length[plan["ClassValues"]],"CompletedEntries"->Total[Length/@plan["Evaluations"]],
    "MasterEntries"->Total[Length/@plan["Masters"]]|>]];
  If[FailureQ[event],event,output]
];

ibpMasterEvaluate[items_List] := integralWithEvaluationScope[Module[{plan,results},
  plan=ibpMasterEvaluationPlan[items];If[FailureQ[plan],Return[plan]];
  While[plan["Jobs"]=!={},
    results=Table[With[{value=ibpMasterEvaluationJob[job]},
      If[FailureQ[value],Return[value,Module]];value],{job,plan["Jobs"]}];
    plan=ibpMasterEvaluationAccept[plan,results];If[FailureQ[plan],Return[plan]]];
  ibpMasterEvaluationAssemble[plan]
]];

EvaluateIBPMasters[problem_IBPReductionProblemIR,reduction_IBPReductionResultIR,
    requirements_Association,execution_Association] := integralWithEvaluationScope[Module[
  {checkedRequirements,checkedExecution,result},
  checkedExecution=ibpMasterExecutionContext[execution];If[FailureQ[checkedExecution],Return[checkedExecution]];
  checkedRequirements=ibpMasterEvaluationRequirements[problem,requirements];
  If[FailureQ[checkedRequirements],Return[checkedRequirements]];
  result=ibpMasterEvaluate[{<|"Problem"->problem,"Reduction"->reduction,"Known"->{},
    "Requirements"->checkedRequirements,"Execution"->checkedExecution|>}];
  If[FailureQ[result],result,First[result]]
]];

EvaluateIBPMasters[input_IBPMasterEvaluationRemainderIR,execution_Association] :=
 integralWithEvaluationScope[Module[{data,requirements,checkedExecution,result},
  checkedExecution=ibpMasterExecutionContext[execution];If[FailureQ[checkedExecution],Return[checkedExecution]];
  data=input[[2]];
  requirements=ibpMasterEvaluationConditions[data["Problem"],KeyTake[data,
    {"Normalization","KinematicConditions","RegulatorExpansion","ExpansionOrders"}]];
  result=ibpMasterEvaluate[{<|"Problem"->data["Problem"],"Reduction"->data["Reduction"],
    "Known"->data["Evaluations"],"Requirements"->requirements,"Execution"->checkedExecution|>}];
  If[FailureQ[result],result,First[result]]
]];

EvaluateIBPMasters[arguments___] := Failure[
  "InvalidIBPMasterEvaluationInput",
  <|"Arguments" -> HoldForm[{arguments}]|>
];
