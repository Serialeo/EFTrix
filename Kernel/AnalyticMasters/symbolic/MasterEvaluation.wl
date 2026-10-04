(* Symbolic master admission, exact evaluation and restoration. *)

(* Positive dilation is a shared coordinate change, not an alternative
   integral evaluator. Every method receives the same unit-scale problem,
   reduction and known functions. The original objects remain at the source
   boundary; only newly computed values are transported back. *)
ClearAll[ibpMasterScaleInput,ibpMasterScaleValue];
ibpMasterScaleInput[item_Association] := Module[
  {problem=item["Problem"],masters,scaling,rules,conditions,restored,unit,data,
   requirements,known,reduction,fields,shapeParameters,knownConditions},
  masters=ibpRequiredMasters[problem,item["Reduction"]];
  If[Complement[masters,ibpMasterEvaluationIntegral/@item["Known"]]==={},
    Return[<|"Item"->item,"Scaling"->None|>]];
  conditions=And@@item["Requirements"]["KinematicConditions"];
  scaling=ibpFamilyScaling[problem,masters,conditions];
  If[FailureQ[scaling],Return[scaling]];
  If[scaling===None,Return[<|"Item"->item,"Scaling"->None|>]];
  rules=scaling["BoundaryRules"];
  (* A previously completed function may have a smaller domain than the
     requested family. Its unit-scale value must exist in this chart too;
     a restricted function is never sampled outside its actual domain. *)
  knownConditions=And@@Flatten[Map[Function[value,Join[
    value[[2,"KinematicConditions"]],
    analyticConditionList[Last[analyticConditionalData[value[[2,"Expression"]]]]]]],item["Known"]],1];
  conditions=Block[{$Assumptions=True},Simplify[(conditions&&knownConditions)/.rules]];
  (* A source may restrict an absolute scale, not just dimensionless ratios.
     Use this chart only where its unit-scale assumptions follow on the
     original domain. Otherwise all methods retain the original problem. *)
  restored=conditions/.scaling["RestoreRules"];
  If[conditions===False || !TrueQ[Block[{$Assumptions=True},Simplify[restored,
      Assumptions->And@@item["Requirements"]["KinematicConditions"]]]],
    Return[<|"Item"->item,"Scaling"->None|>]];
  unit=ibpFamilyBoundaryProblem[problem,rules];data=unit[[2]];
  shapeParameters=DeleteDuplicates@Join[First/@scaling["RestoreRules"],
    Select[Keys[scaling["Variables"]["MassDimensions"]],
      scaling["Variables"]["MassDimensions"][#]===0&]];
  unit=IBPReductionProblemIR[unit[[1]],Join[data,<|
    "BranchConditions"->analyticConditionList[conditions],
    "KinematicInvariantDimensions"->AssociationThread[
      shapeParameters,ConstantArray[0,Length[shapeParameters]]]|>]];
  requirements=Append[item["Requirements"],"KinematicConditions"->analyticConditionList[conditions]];
  fields={"Expression","KinematicConditions","ConvergenceDomain","AnalyticContinuation"};
  known=Map[Function[value,FamilyIntegralEvaluationIR[value[[1]],
    Join[value[[2]],Map[integralRenameBound[#,rules]&,KeyTake[value[[2]],fields]]]]],item["Known"]];
  reduction=item["Reduction"];
  reduction=IBPReductionResultIR[reduction[[1]],Append[reduction[[2]],
    "Results"->(reduction[[2,"Results"]]/.rules)]];
  <|"Item"->Join[item,<|"Problem"->unit,"Reduction"->reduction,
      "Known"->known,"Requirements"->requirements|>],
    "Scaling"->Append[scaling,"MasterWeights"->AssociationThread[masters,scaling["Homogeneity"]]]|>
];

ibpMasterScaleValue[value_FamilyIntegralEvaluationIR,item_Association,None] := value;
ibpMasterScaleValue[value_FamilyIntegralEvaluationIR,item_Association,scaling_Association] := Module[
  {data=value[[2]],integral=ibpMasterEvaluationIntegral[value],rules,factor,expression,conditions,
   assumptions,external,positiveFactors},
  rules=Join[scaling["RestoreRules"],scaling["ExternalRestoreRules"]];
  assumptions=And@@item["Requirements"]["KinematicConditions"];
  external=item["Problem"][[2,"ExternalMomenta"]];
  (* Theta distributions are invariant under strictly positive scaling.
     Remove only coefficient factors whose positivity follows from the
     ORIGINAL domain, never from the support being simplified. This restores
     the same momentum/squared-momentum form consumed by outer constraints. *)
  positiveFactors[body_,vectors_List] := Module[{factors=Factor[body]},
    factors=If[Head[factors]===Times,List@@factors,{factors}];
    Times@@Select[factors,!(FreeQ[#,Alternatives@@vectors] &&
      TrueQ[Block[{$Assumptions=True},Simplify[#>0,Assumptions->assumptions]]])&]];
  factor=(scaling["ScaleSign"] scaling["Scale"])^
    (scaling["MasterWeights"][integral]/scaling["ScaleDimension"]);
  expression=data["Expression"]/.rules;
  expression=expression/.{
    IRPositiveEnergyTheta[momentum_]:>IRPositiveEnergyTheta[positiveFactors[momentum,external]],
    IRTheta[IRScalar[supportScalar_]]:>IRTheta[IRScalar[positiveFactors[supportScalar,{}]]]};
  expression=IRProduct[{IRScalar[factor],expression}];
  conditions=DeleteDuplicates@Join[item["Requirements"]["KinematicConditions"],
    data["KinematicConditions"]/.rules];
  FamilyIntegralEvaluationIR[{item["Problem"][[1]],integral},Join[data,<|
    "ProblemID"->item["Problem"][[1]],"Expression"->expression,
    "KinematicConditions"->conditions,"ConvergenceDomain"->(data["ConvergenceDomain"]/.rules),
    "AnalyticContinuation"->integralRenameBound[data["AnalyticContinuation"],rules]|>]]
];

(* One analytic line: the original master is represented as a parameter/Euler
   integral and evaluated through Mellin-Barnes. Equal mathematical integrals
   share one independent batch. Master values stay exact through scale and
   basis restoration and leave this line as complete analytic expressions. *)
ClearAll[ibpMasterEvaluationRequirements,ibpMasterEvaluationConditions,
  ibpMasterExecutionContext,ibpMasterWorkKey,
  ibpMasterEvaluationWork,ibpMasterWorkSymbol,ibpMasterEvaluationPlan,ibpMasterEvaluationBase,
  ibpMasterEvaluationInputItems,ibpMasterEvaluationInput,ibpMasterLocalIntegrals,ibpMasterLocalProblem,ibpMasterLocalValue,
  ibpMasterEvaluationItemInputs,ibpMasterEvaluationJobs,
  ibpMasterEvaluationJob,ibpMasterEvaluationAccept,ibpMasterEvaluationAssemble,
  ibpMasterEvaluationSolveInput,ibpMasterEvaluationSolve,ibpMasterEvaluationRestoreInput,
  ibpMasterEvaluationRestore,ibpMasterEvaluationItemResult,
  ibpMasterEvaluationValues,ibpMasterEvaluate,ibpMasterPlanLog,
  ibpMapCanonicalEvaluation,ibpOrderMasterEvaluations,EvaluateIBPMasters];
$ibpMasterIntegralBatchSize=4;

ibpMasterExecutionContext[execution_Association] := Module[
  {allowed = {"IBPBackend", "AnalyticBackend"}, validation, key},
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
    "AnalyticContinuation"->integralRenameBound[data["AnalyticContinuation"],rules]|>]
];

(* Representations are prepared before execution, in three steps: the shared
   base (scale charts, canonical classes and known values), one preparation
   per item of its masters without a value, and one job per batch of
   admitted canonical integrals, each class taken from the first item, in
   item order, that admits it. There is no candidate priority, cross-line
   Known state or return to an earlier solver. *)
ibpMasterEvaluationBase[originalItems_List] := ibpMasterPlanLog[originalItems,Module[
  {items,scaled,scalings,masters,forms=<||>,classes=<||>,classValues=<||>,key,form,
   member,i,master,value},
  scaled=ibpMasterScaleInput/@originalItems;
  If[AnyTrue[scaled,FailureQ],Return[SelectFirst[scaled,FailureQ]]];
  items=#["Item"]&/@scaled;scalings=#["Scaling"]&/@scaled;
  (* Zero rows and unused basis members create no analytic master work. *)
  masters=ibpRequiredMasters[#["Problem"],#["Reduction"]]&/@items;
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
  ibpMasterEvaluationValues[<|"Items"->items,"OriginalItems"->originalItems,
    "Scalings"->scalings,"Masters"->masters,"Forms"->forms,"Classes"->classes,
    "ClassValues"->classValues,"Evaluations"->(#["Known"]&/@items)|>]
]];

(* Each item's masters without a value are prepared together and admitted
   independently; a missing form does not block other masters. *)
ibpMasterEvaluationInputItems[plan_Association] := Module[{integrals},
  Table[integrals=Select[plan["Masters"][[i]],
      !MemberQ[ibpMasterEvaluationIntegral/@plan["Evaluations"][[i]],#]&];
    If[integrals==={},Nothing,<|"Phase"->"Inputs","Item"->i,"Problem"->plan["Items"][[i,"Problem"]],
      "Integrals"->integrals,"Requirements"->plan["Items"][[i,"Requirements"]],
      "Execution"->plan["Items"][[i,"Execution"]]|>],
    {i,Length[plan["Items"]]}]];

(* Family names and problem IDs are local labels, not mathematical input.
   The controller retains the original integrals for selection and assembly;
   workers construct representations of one consistently named family. *)
ibpMasterLocalIntegrals[expr_] := Activate[(expr/.Association->Inactive[Association])/.
  IBPIntegralIR[_,powers_]:>IBPIntegralIR["master",powers],Association];
ibpMasterLocalProblem[problem_IBPReductionProblemIR,integrals_List] :=
  IBPReductionProblemIR["MasterInput",Join[ibpMasterLocalIntegrals[problem[[2]]],<|
    "Family"->"master","Targets"->ibpMasterLocalIntegrals[integrals],"PreferredIntegrals"->{}|>]];
ibpMasterLocalValue[value_FamilyIntegralEvaluationIR] := With[{integral=ibpMasterLocalIntegrals[value[[2,"Integral"]]]},
  FamilyIntegralEvaluationIR[{"MasterInput",integral},Join[value[[2]],<|"ProblemID"->"MasterInput","Integral"->integral|>]]];
ibpMasterEvaluationInput[item_Association] := Join[KeyDrop[item,"Item"],<|
  "Problem"->ibpMasterLocalProblem[item["Problem"],item["Integrals"]],
  "Integrals"->ibpMasterLocalIntegrals[item["Integrals"]]|>];

ibpMasterEvaluationItemInputs[item_Association] :=
  ibpMellinBarnesMasterInputs[item["Problem"],item["Integrals"],item["Requirements"],item["Execution"]];

(* A preparation that failed admits none of its item's masters. *)
ibpMasterEvaluationJobs[plan_Association,items_List,prepared_List] := ibpMasterPlanLog[plan["Items"],Module[
  {selected=<||>,key,job,jobs,event,i,integrals,inputs},
  Do[If[!ListQ[prepared[[n]]],Continue[]];
    i=items[[n,"Item"]];integrals=items[[n,"Integrals"]];inputs=prepared[[n]];
    Do[If[!AssociationQ[inputs[[k]]],Continue[]];
      key=plan["Forms"][{i,integrals[[k]]}]["Key"];
      If[KeyExistsQ[selected,key],Continue[]];
      job=<|"Class"->key,"Item"->i,"Integral"->integrals[[k]],
        "Input"->inputs[[k,"Input"]],"Backend"->inputs[[k,"Backend"]],
        "Prepared"->KeyDrop[inputs[[k]],{"Input","Backend"}],
        "Requirements"->plan["Items"][[i,"Requirements"]]|>;
      AssociateTo[selected,key->job],{k,Length[integrals]}],{n,Length[items]}];
  jobs=Flatten[Map[Function[group,Map[Function[batch,
      <|"Members"->batch,"Inputs"->Lookup[batch,"Input"],
        "Integrals"->Lookup[batch,"Integral"],"Backend"->First[batch]["Backend"]|>],
      Partition[group,UpTo[$ibpMasterIntegralBatchSize]]]],GatherBy[Values[selected],#["Backend"]&]],1];
  event=executionLogEvent["MasterEvaluationPlan",<|"Line"->"Symbolic",
    "Items"->Length[plan["Items"]],"MasterEntries"->Total[Length/@plan["Masters"]],
    "ReadyIntegrals"->Length[selected],
    "CanonicalIntegrals"->Length[plan["Classes"]],"SeededIntegrals"->Length[plan["ClassValues"]],
    "ReadyJobs"->Length[jobs]|>];
  If[FailureQ[event],event,Append[plan,"Jobs"->jobs]]
]];

ibpMasterEvaluationPlan[originalItems_List] := Module[{plan,items,prepared},
  plan=ibpMasterEvaluationBase[originalItems];If[FailureQ[plan],Return[plan]];
  items=ibpMasterEvaluationInputItems[plan];
  prepared=ibpMasterEvaluationItemInputs[ibpMasterEvaluationInput[#]]&/@items;
  If[AnyTrue[prepared,FailureQ],Return[SelectFirst[prepared,FailureQ]]];
  ibpMasterEvaluationJobs[plan,items,prepared]
];

ibpMasterEvaluationValues[initial_Association] := Module[
  {plan=initial,items=initial["Items"],evaluations=initial["Evaluations"],member,key,value,i,master},
  Do[Do[If[MemberQ[ibpMasterEvaluationIntegral/@evaluations[[i]],master],Continue[]];
      member=plan["Forms"][{i,master}];key=member["Key"];
      If[!KeyExistsQ[plan["ClassValues"],key],Continue[]];
      value=plan["ClassValues"][key];
      AppendTo[evaluations[[i]],ibpMapCanonicalEvaluation[value["Value"],value["Symbols"],
        member["Symbols"],items[[i,"Problem"]],master,items[[i,"Requirements"]]]],
    {master,plan["Masters"][[i]]}],{i,Length[items]}];
  Append[plan,"Evaluations"->evaluations]
];

(* Only admitted forms enter this batch. Execution failures propagate;
   a broken completion contract cannot trigger another route. *)
ibpMasterEvaluationJob[job_Association] := Module[{result},
  result=Block[{$executionLogDirectory=wolframAnalyticLogDirectory[job["Backend"]]},
    executionLogSpan["MasterIntegrals",<|"Line"->"Symbolic",
      "Count"->Length[job["Inputs"]],"Integrals"->
        (ToString[#,InputForm]&/@job["Integrals"])|>,
      wolframAnalyticBatch[job["Inputs"],job["Backend"]]]];
  If[FailureQ[result],Failure["IBPMasterEvaluationFailed",<|"Cause"->result|>],
    <|"Values"->result|>]
];

(* One canonical integral produces its exact value in the worker. Domain
   interpretation belongs to this item too, not to the controller callback. *)
ibpMasterEvaluationSolveInput[plan_Association,job_Association] := <|"Phase"->"Integrals",
  "Inputs"->{job["Input"]},"Integrals"->ibpMasterLocalIntegrals[{job["Integral"]}],"Backend"->job["Backend"],
  "Evaluation"-><|"Problem"->ibpMasterLocalProblem[plan["Items"][[job["Item"],"Problem"]],{job["Integral"]}],
    "Integral"->ibpMasterLocalIntegrals[job["Integral"]],"Requirements"->job["Requirements"],"Prepared"->job["Prepared"]|>|>;
ibpMasterEvaluationSolve[input_Association] := Module[{result,entry=input["Evaluation"],value},
  result=ibpMasterEvaluationJob[input];If[FailureQ[result],Return[result]];
  value=ibpFamilyIntegralValue[entry["Problem"],entry["Integral"],entry["Requirements"],entry["Prepared"],First[result["Values"]]];
  If[FailureQ[value],value,If[MatchQ[value,_FamilyIntegralEvaluationIR],value,
    Failure["SymbolicMasterEvaluationIncomplete",<|"Integral"->entry["Integral"],"PreparedInput"->First[input["Inputs"]]|>]]]
];

(* Restore a family's new values once, independently of every other family.
   Existing values stay with the controller and never enter this result. *)
ibpMasterEvaluationRestoreInput[plan_Association,i_Integer,values_List] := Module[
  {integrals=Lookup[values,"Integral"],scaling=plan["Scalings"][[i]]},
  If[AssociationQ[scaling],scaling=Join[KeyTake[scaling,
    {"RestoreRules","ExternalRestoreRules","ScaleSign","Scale","ScaleDimension"}],
    <|"MasterWeights"->KeyTake[scaling["MasterWeights"],integrals]|>]];
  <|"Phase"->"Restore",
  "Original"-><|"Problem"->ibpMasterLocalProblem[plan["OriginalItems"][[i,"Problem"]],integrals],
    "Requirements"->plan["OriginalItems"][[i,"Requirements"]]|>,
  "ScaledProblem"->ibpMasterLocalProblem[plan["Items"][[i,"Problem"]],integrals],
  "Requirements"->plan["Items"][[i,"Requirements"]],"Scaling"->ibpMasterLocalIntegrals[scaling],
  "Values"->Map[Join[#,<|"Integral"->ibpMasterLocalIntegrals[#["Integral"]],"Value"->ibpMasterLocalValue[#["Value"]]|>]&,values]|>];
ibpMasterEvaluationRestore[input_Association] := Module[{mapped,value},
  Table[mapped=ibpMapCanonicalEvaluation[entry["Value"],entry["Symbols"],entry["TargetSymbols"],
      input["ScaledProblem"],entry["Integral"],input["Requirements"]];
    value=ibpMasterScaleValue[mapped,input["Original"],input["Scaling"]];
    If[FailureQ[value],Return[value,Module]];value,{entry,input["Values"]}]
];

(* Reattach local item labels without traversing the analytic expressions. *)
ibpMasterEvaluationItemResult[item_Association,masters_List,restored_List] := Module[
  {problem=item["Problem"],new,evaluations,remaining},
  new=Map[Function[value,With[{integral=IBPIntegralIR[problem[[2,"Family"]],value[[2,"Integral",2]]]},
    FamilyIntegralEvaluationIR[{problem[[1]],integral},Join[value[[2]],<|"ProblemID"->problem[[1]],"Integral"->integral|>]]]],restored];
  evaluations=DeleteCases[ibpOrderMasterEvaluations[masters,Join[item["Known"],new]],_Missing];
  remaining=Complement[masters,ibpMasterEvaluationIntegral/@evaluations];
  If[remaining==={},evaluations,IBPMasterEvaluationRemainderIR[{problem[[1]],"IBPMasterEvaluationRemainder"},<|
    "Problem"->problem,"Reduction"->item["Reduction"],"Evaluations"->evaluations,"RemainingMasters"->remaining,
    Sequence@@Normal@KeyTake[item["Requirements"],{"Normalization","KinematicConditions"}]|>]]
];

(* A failed job of a shared collection leaves its masters unevaluated; the
   collection reports that failure. *)
ibpMasterEvaluationAccept[initial_Association,results_List] := Module[
  {plan=initial,job,admitted,item,value,event,j,k},
  Do[If[FailureQ[results[[j]]],Continue[]];
    job=plan["Jobs"][[j]];
    Do[admitted=job["Members"][[k]];item=plan["Items"][[admitted["Item"]]];
      value=ibpFamilyIntegralValue[item["Problem"],admitted["Integral"],
        item["Requirements"],admitted["Prepared"],results[[j,"Values",k]]];
      If[FailureQ[value],Return[value,Module]];
      If[MatchQ[value,_FamilyIntegralEvaluationIR],
        AssociateTo[plan[["ClassValues"]],admitted["Class"]-><|"Value"->value,
          "Symbols"->plan["Forms"][{admitted["Item"],admitted["Integral"]}]["Symbols"]|>],
        Return[Failure["SymbolicMasterEvaluationIncomplete",<|
          "Integral"->admitted["Integral"],"PreparedInput"->admitted["Input"]|>],Module]],
      {k,Length[job["Members"]]}],{j,Length[plan["Jobs"]]}];
  plan=Append[ibpMasterEvaluationValues[plan],"Jobs"->{}];
  event=ibpMasterPlanLog[plan["Items"],executionLogEvent["MasterEvaluationCompleted",<|
    "Line"->"Symbolic","CompletedEntries"->Total[Length/@plan["Evaluations"]]|>]];
  If[FailureQ[event],event,plan]
];

ibpMasterEvaluationAssemble[plan_Association] := Module[
  {items=plan["OriginalItems"],evaluations,remaining,output,event,known,new,i},
  (* Previously completed values are not rewritten or recomputed. Restore
     only this invocation's new values before source coefficients act. *)
  new=Table[ibpMasterScaleValue[#,items[[i]],plan["Scalings"][[i]]]&/@
    Select[plan["Evaluations"][[i]],!MemberQ[ibpMasterEvaluationIntegral/@items[[i,"Known"]],
      ibpMasterEvaluationIntegral[#]]&],{i,Length[items]}];
  output=Table[
    known=items[[i,"Known"]];
    evaluations=DeleteCases[ibpOrderMasterEvaluations[plan["Masters"][[i]],Join[known,new[[i]]]],_Missing];
    remaining=Complement[plan["Masters"][[i]],ibpMasterEvaluationIntegral/@evaluations];
    If[remaining==={},evaluations,
      IBPMasterEvaluationRemainderIR[{items[[i,"Problem"]][[1]],"IBPMasterEvaluationRemainder"},<|
        "Problem"->items[[i,"Problem"]],"Reduction"->items[[i,"Reduction"]],"Evaluations"->evaluations,
        "RemainingMasters"->remaining,
        Sequence@@Normal@KeyTake[items[[i,"Requirements"]],
          {"Normalization","KinematicConditions"}]|>]],{i,Length[items]}];
  event=ibpMasterPlanLog[items,executionLogEvent["MasterEvaluationAssembled",<|
    "CompletedIntegrals"->Length[plan["ClassValues"]],"CompletedEntries"->Total[Length/@plan["Evaluations"]],
    "MasterEntries"->Total[Length/@plan["Masters"]]|>]];
  If[FailureQ[event],event,output]
];

ibpMasterEvaluate[items_List] := integralWithEvaluationScope[Module[{plan,results},
  plan=ibpMasterEvaluationPlan[items];If[FailureQ[plan],Return[plan]];
  results=Table[With[{value=ibpMasterEvaluationJob[job]},
    If[FailureQ[value],Return[value,Module]];value],{job,plan["Jobs"]}];
  plan=ibpMasterEvaluationAccept[plan,results];If[FailureQ[plan],Return[plan]];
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
  requirements=ibpMasterEvaluationConditions[data["Problem"],
    KeyTake[data,{"Normalization","KinematicConditions"}]];
  result=ibpMasterEvaluate[{<|"Problem"->data["Problem"],"Reduction"->data["Reduction"],
    "Known"->data["Evaluations"],"Requirements"->requirements,"Execution"->checkedExecution|>}];
  If[FailureQ[result],result,First[result]]
]];

EvaluateIBPMasters[arguments___] := Failure[
  "InvalidIBPMasterEvaluationInput",
  <|"Arguments" -> HoldForm[{arguments}]|>
];
