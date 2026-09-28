(* Structure-driven analytic evaluation of the masters declared by exact IBP
   reductions. A set of reductions is first planned in memory, without any
   backend call: whole-basis methods declare whether their mathematical form
   applies, and every remaining master is identified with its canonical
   integral so that equal integrals of different families are evaluated once.
   The planned backend work then runs in bounded batches, and each value is
   mapped back to every member through the canonical symbol bijection.
   None means a form does not match, Failure means a matched calculation
   failed, and a FamilyIntegralEvaluationIR is a complete analytic value. *)

ClearAll[
  ibpDefineMasterEvaluator,
  ibpDefineMasterIntegralEvaluator,
  ibpMasterEvaluatorDefinitions,
  ibpMasterIntegralEvaluatorDefinitions,
  ibpMasterEvaluationRequirements,
  ibpMasterEvaluationConditions,
  ibpMasterExecutionContext,
  ibpMasterWorkKey, ibpRememberMasterRemainder,
  ibpMasterEvaluationWork,
  ibpMasterEvaluationPlan, ibpMasterEvaluationJob, ibpMasterEvaluationAssemble,
  ibpMasterEvaluate, ibpMasterPlanLog, ibpMapCanonicalEvaluation,
  ibpOrderMasterEvaluations,
  EvaluateIBPMasters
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
  KeyValueMap[Append[#2, "Name" -> #1] &, $ibpMasterEvaluators],
  {Lookup[#, "Priority"] &, Lookup[#, "Name"] &}
];
ibpMasterIntegralEvaluatorDefinitions[] := SortBy[
  KeyValueMap[Append[#2, "Name" -> #1] &, $ibpMasterIntegralEvaluators],
  {Lookup[#, "Priority"] &, Lookup[#, "Name"] &}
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
  required = {"Normalization", "KinematicConditions"};
  If[Sort[Keys[requirements]] =!= Sort[required] ||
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

(* Include the actual remaining mathematics, completed values and configured
   capabilities. Different conditions, a new basis or new capabilities cannot
   collide merely because a source ID or family name happens to agree. *)
ibpMasterWorkKey[problem_,reduction_,known_List,requirements_,execution_] := With[
  {capabilities=Map[Function[backend,Replace[backend,
    WolframAnalyticBackend[version_,data_Association]:>
      With[{configuration=KeyDrop[data,"LogDirectory"]},WolframAnalyticBackend[version,configuration]]]],execution]},
  ibpMasterEvaluationWork[problem,reduction,
    SortBy[known,ibpMasterEvaluationIntegral],requirements,capabilities,
    {ibpMasterEvaluatorDefinitions[],ibpMasterIntegralEvaluatorDefinitions[]}]];

ibpRememberMasterRemainder[input_IBPMasterEvaluationRemainderIR,execution_Association] :=
 Module[{data=input[[2]],requirements},
  requirements=ibpMasterEvaluationConditions[data["Problem"],
    KeyTake[data,{"Normalization","KinematicConditions"}]];
  integralRecordUnresolvedWork[ibpMasterWorkKey[data["Problem"],data["Reduction"],
    data["Evaluations"],requirements,execution]]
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

(* items: <|"Problem","Reduction","Known","Requirements","Execution"|>. *)
ibpMasterEvaluationPlan[items_List] := ibpMasterPlanLog[items,Module[
  {masters,remaining,jobs={},covered,plan,basisJobs={},forms=<||>,classes=<||>,key,form,
   seeds,representatives,inputs,admitted={},byBackend,unadmitted,event,settled,evaluators,
   pending,results,counts=<||>},
  masters=ibpRequiredMasters[#["Problem"],#["Reduction"]]&/@items;
  remaining=MapThread[Complement[#1,ibpMasterEvaluationIntegral/@#2["Known"]]&,{masters,items}];
  settled=Table[remaining[[i]]==={} || integralUnresolvedWorkQ[ibpMasterWorkKey[items[[i,"Problem"]],
    items[[i,"Reduction"]],items[[i,"Known"]],items[[i,"Requirements"]],items[[i,"Execution"]]]],
    {i,Length[items]}];
  covered=settled;
  (* Whole-basis methods: static admission only. *)
  Do[If[covered[[i]],Continue[]];
    Do[plan=Block[{$executionLogContext=Join[$executionLogContext,<|
          "ProblemID"->ToString[items[[i,"Problem"]][[1]],InputForm],"Method"->evaluator["Name"]|>]},
        executionLogSpan["MasterPlan",<||>,evaluator["Plan"][items[[i,"Problem"]],items[[i,"Reduction"]],
          items[[i,"Known"]],items[[i,"Requirements"]],items[[i,"Execution"]]]]];
      If[FailureQ[plan],Return[plan,Module]];
      If[plan=!=None,AppendTo[basisJobs,<|"Kind"->"Basis","Item"->i,"Method"->evaluator["Name"],
        "Plan"->plan,"ItemData"->items[[i]]|>];covered[[i]]=True;Break[]],
      {evaluator,ibpMasterEvaluatorDefinitions[]}],
    {i,Length[items]}];
  (* Canonical integrals of all uncovered masters, seeded by known values. *)
  seeds=<||>;
  Do[Do[If[MemberQ[masters[[i]],ibpMasterEvaluationIntegral[value]],
      form=ibpIntegralCanonicalForm[items[[i,"Problem"]],ibpMasterEvaluationIntegral[value],
        items[[i,"Requirements","KinematicConditions"]]];
      key=items[[i,"Requirements","Normalization"]]<>":"<>form["Key"];
      If[!KeyExistsQ[seeds,key],AssociateTo[seeds,key-><|"Value"->value,"Symbols"->form["Symbols"]|>]]],
    {value,items[[i,"Known"]]}],{i,Length[items]}];
  Do[If[covered[[i]],Continue[]];
    Do[form=ibpIntegralCanonicalForm[items[[i,"Problem"]],master,items[[i,"Requirements","KinematicConditions"]]];
      key=items[[i,"Requirements","Normalization"]]<>":"<>form["Key"];
      AssociateTo[forms,{i,master}-><|"Key"->key,"Symbols"->form["Symbols"]|>];
      If[!KeyExistsQ[classes,key],AssociateTo[classes,key-><|"Members"->{},"Seed"->Lookup[seeds,Key[key],None]|>]];
      classes[key,"Members"]=Append[classes[key,"Members"],{i,master}],
      {master,remaining[[i]]}],
    {i,Length[items]}];
  (* Direct integral inputs for the representative of every unseeded class. *)
  pending=Select[Keys[classes],classes[#,"Seed"]===None&];
  representatives=GroupBy[pending,classes[#,"Members"][[1,1]]&];
  evaluators=ibpMasterIntegralEvaluatorDefinitions[];
  Do[Module[{i=First[entry],open=Last[entry],integrals},
    Do[If[open==={},Break[]];
      integrals=classes[#,"Members"][[1,2]]&/@open;
      results=evaluator["Inputs"][items[[i,"Problem"]],integrals,items[[i,"Requirements"]],items[[i,"Execution"]]];
      If[FailureQ[results],Break[]];
      Do[If[AssociationQ[results[[k]]],
          AppendTo[admitted,<|"Class"->open[[k]],"Item"->i,"Integral"->integrals[[k]],
            "Method"->evaluator["Name"],"Input"->results[[k,"Input"]],"Backend"->results[[k,"Backend"]],
            "Prepared"->KeyDrop[results[[k]],{"Input","Backend"}]|>]],{k,Length[open]}];
      open=Pick[open,AssociationQ/@results,False],
      {evaluator,evaluators}]];
    If[FailureQ[results],Return[results,Module]],
    {entry,List@@@Normal[representatives]}];
  byBackend=GatherBy[admitted,#["Backend"]&];
  jobs=Join[basisJobs,Flatten[Map[Function[group,Map[Function[batch,
      <|"Kind"->"Integrals","Classes"->Lookup[batch,"Class"],"Inputs"->Lookup[batch,"Input"],
        "Backend"->First[batch]["Backend"]|>],
      Partition[group,UpTo[$ibpMasterIntegralBatchSize]]]],byBackend],1]];
  unadmitted=Complement[pending,Lookup[admitted,"Class",{}]];
  Scan[(counts[#["Method"]]=Lookup[counts,#["Method"],0]+1)&,admitted];
  event=executionLogEvent["MasterEvaluationPlan",<|"Items"->Length[items],
    "MasterEntries"->Total[Length/@masters],"RemainingEntries"->Total[Length/@remaining],
    "SettledItems"->Count[settled,True],"BasisJobs"->Counts[Lookup[basisJobs,"Method",{}]],
    "CanonicalIntegrals"->Length[classes],"SeededIntegrals"->Count[Values[classes],c_/;c["Seed"]=!=None],
    "AdmittedIntegrals"->counts,"UnadmittedIntegrals"->Length[unadmitted],
    "UnadmittedMasters"->(ToString[classes[#,"Members"][[1,2]],InputForm]&/@unadmitted),
    "IntegralJobs"->Count[jobs,j_/;j["Kind"]==="Integrals"]|>];
  If[FailureQ[event],Return[event]];
  <|"Jobs"->jobs,"Items"->items,"Masters"->masters,"Covered"->covered,"Forms"->forms,
    "Classes"->classes,"Admitted"->Association[#["Class"]->#&/@admitted]|>
]];

(* One planned unit of backend work; it carries exactly its own input. *)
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
    <|"Values"->result|>],
  "Integrals",Module[{result},
    result=Block[{$executionLogDirectory=wolframAnalyticLogDirectory[job["Backend"]]},
      executionLogSpan["MasterIntegrals",<|"Count"->Length[job["Inputs"]]|>,
        wolframAnalyticBatch[job["Inputs"],job["Backend"]]]];
    If[FailureQ[result],Failure["IBPMasterEvaluationFailed",<|"Cause"->result|>],<|"Values"->result|>]]
];

(* Map every planned value to its items and state each item's result: the
   ordered completed values, or the actual master remainder. *)
ibpMasterEvaluationAssemble[plan_Association,results_List] := Module[
  {items=plan["Items"],classValues=<||>,job,value,admitted,rep,basisValues=<||>,output,known,evaluations,
   member,remaining,result,classKey,completed=0,event},
  Do[job=plan["Jobs"][[j]];
    Switch[job["Kind"],
      "Basis",AssociateTo[basisValues,job["Item"]->results[[j,"Values"]]],
      "Integrals",Do[
        admitted=plan["Admitted"][job["Classes"][[k]]];
        rep=items[[admitted["Item"]]];
        value=$ibpMasterIntegralEvaluators[admitted["Method"]]["Value"][rep["Problem"],admitted["Integral"],
          rep["Requirements"],admitted["Prepared"],results[[j,"Values",k]]];
        If[FailureQ[value],Return[value,Module]];
        If[MatchQ[value,_FamilyIntegralEvaluationIR],
          AssociateTo[classValues,job["Classes"][[k]]-><|"Value"->value,
            "Symbols"->plan["Forms"][{admitted["Item"],admitted["Integral"]}]["Symbols"]|>]],
        {k,Length[job["Classes"]]}]],
    {j,Length[plan["Jobs"]]}];
  KeyValueMap[Function[{key,class},If[class["Seed"]=!=None && !KeyExistsQ[classValues,key],
    AssociateTo[classValues,key->class["Seed"]]]],plan["Classes"]];
  output=Table[
    known=items[[i,"Known"]];
    evaluations=Join[known,Lookup[basisValues,i,{}]];
    Do[If[MemberQ[ibpMasterEvaluationIntegral/@evaluations,master],Continue[]];
      member=Lookup[plan["Forms"],Key[{i,master}],None];
      If[member===None,Continue[]];
      classKey=member["Key"];
      If[!KeyExistsQ[classValues,classKey],Continue[]];
      AppendTo[evaluations,ibpMapCanonicalEvaluation[classValues[classKey,"Value"],
        classValues[classKey,"Symbols"],member["Symbols"],items[[i,"Problem"]],master,items[[i,"Requirements"]]]],
      {master,plan["Masters"][[i]]}];
    evaluations=DeleteDuplicatesBy[evaluations,ibpMasterEvaluationIntegral];
    remaining=Select[plan["Masters"][[i]],!MemberQ[ibpMasterEvaluationIntegral/@evaluations,#]&];
    completed+=Length[plan["Masters"][[i]]]-Length[remaining];
    evaluations=DeleteCases[ibpOrderMasterEvaluations[plan["Masters"][[i]],evaluations],_Missing];
    If[remaining==={},evaluations,
      result=IBPMasterEvaluationRemainderIR[{items[[i,"Problem"]][[1]],"IBPMasterEvaluationRemainder"},<|
        "Problem"->items[[i,"Problem"]],"Reduction"->items[[i,"Reduction"]],"Evaluations"->evaluations,
        "RemainingMasters"->remaining,"Normalization"->items[[i,"Requirements","Normalization"]],
        "KinematicConditions"->items[[i,"Requirements","KinematicConditions"]]|>];
      (* This exact partition introduces no new reduction rules. *)
      ibpRememberMasterRemainder[result,items[[i,"Execution"]]];result],
    {i,Length[items]}];
  event=ibpMasterPlanLog[items,executionLogEvent["MasterEvaluationAssembled",<|
    "CompletedIntegrals"->Length[classValues],"CompletedEntries"->completed,
    "MasterEntries"->Total[Length/@plan["Masters"]]|>]];
  If[FailureQ[event],event,output]
];

ibpMasterEvaluate[items_List] := Module[{plan,results},
  plan=ibpMasterEvaluationPlan[items];If[FailureQ[plan],Return[plan]];
  results=Table[With[{value=ibpMasterEvaluationJob[job]},
    If[FailureQ[value],Return[value,Module]];value],{job,plan["Jobs"]}];
  ibpMasterEvaluationAssemble[plan,results]
];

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
  requirements=ibpMasterEvaluationConditions[data["Problem"],KeyTake[data,{"Normalization","KinematicConditions"}]];
  If[integralUnresolvedWorkQ[ibpMasterWorkKey[data["Problem"],data["Reduction"],data["Evaluations"],
      requirements,checkedExecution]],Return[input]];
  result=ibpMasterEvaluate[{<|"Problem"->data["Problem"],"Reduction"->data["Reduction"],
    "Known"->data["Evaluations"],"Requirements"->requirements,"Execution"->checkedExecution|>}];
  If[FailureQ[result],result,First[result]]
]];

EvaluateIBPMasters[arguments___] := Failure[
  "InvalidIBPMasterEvaluationInput",
  <|"Arguments" -> HoldForm[{arguments}]|>
];
