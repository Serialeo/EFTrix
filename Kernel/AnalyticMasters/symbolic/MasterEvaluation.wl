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
  unit=<|"ProblemID"->unit[[1]],"Specification"->Join[data,<|
    "BranchConditions"->analyticConditionList[conditions],
    "KinematicInvariantDimensions"->AssociationThread[
      shapeParameters,ConstantArray[0,Length[shapeParameters]]]|>]|>;
  requirements=Append[item["Requirements"],"KinematicConditions"->analyticConditionList[conditions]];
  fields={"Expression","KinematicConditions","ConvergenceDomain","AnalyticContinuation"};
  known=Map[Function[value,<|"EvaluationID"->value[[1]],"Evaluation"->Join[value[[2]],Map[integralRenameBound[#,rules]&,KeyTake[value[[2]],fields]]]|>],item["Known"]];
  reduction=item["Reduction"];
  reduction=<|"ReductionID"->reduction[[1]],"Reduction"->Append[reduction[[2]],
    "Results"->(reduction[[2,"Results"]]/.rules)]|>;
  <|"Item"->Join[item,<|"Problem"->unit,"Reduction"->reduction,
      "Known"->known,"Requirements"->requirements|>],
    "Scaling"->Append[scaling,"MasterWeights"->AssociationThread[masters,scaling["Homogeneity"]]]|>
];

ibpMasterScaleValue[value_?(RecordQ["FamilyIntegralEvaluation"]),item_Association,None] := value;
ibpMasterScaleValue[value_?(RecordQ["FamilyIntegralEvaluation"]),item_Association,scaling_Association] := Module[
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
    HeavisideTheta[Indexed[momentum_,1]]:>HeavisideTheta[Indexed[positiveFactors[momentum,external],1]],
    HeavisideTheta[supportScalar_]:>HeavisideTheta[positiveFactors[supportScalar,{}]]};
  expression=Apply[Times,{factor,expression}];
  conditions=DeleteDuplicates@Join[item["Requirements"]["KinematicConditions"],
    data["KinematicConditions"]/.rules];
  <|"EvaluationID"->{item["Problem"][[1]],integral},"Evaluation"->Join[data,<|
    "ProblemID"->item["Problem"][[1]],"Expression"->expression,
    "KinematicConditions"->conditions,"ConvergenceDomain"->(data["ConvergenceDomain"]/.rules),
    "AnalyticContinuation"->integralRenameBound[data["AnalyticContinuation"],rules]|>]|>
];

(* One analytic line: the original master is represented as a parameter/Euler
   integral and evaluated through Mellin-Barnes. Equal mathematical integrals
   share one independent batch. Master values stay exact through scale and
   basis restoration and leave this line as complete analytic expressions. *)
ClearAll[
  ibpMasterWorkKey,
  ibpMasterEvaluationWork,ibpMasterWorkSymbol,ibpMasterEvaluationBase,
  ibpMasterEvaluationInputItems,ibpMasterEvaluationInput,ibpMasterLocalIntegrals,ibpMasterLocalProblem,ibpMasterLocalValue,
  ibpMasterEvaluationItemInputs,
  ibpMasterEvaluationJob,
  ibpMasterEvaluationSolveInput,ibpMasterEvaluationSolve,ibpMasterEvaluationRestoreInput,
  ibpMasterEvaluationRestore,ibpMasterEvaluationItemResult,
  ibpMasterEvaluationValues,ibpMasterPlanLog,
  ibpMapCanonicalEvaluation,ibpOrderMasterEvaluations];
ibpMasterWorkKey[arguments___] := Module[{data,symbols,temporary,rules},
  data=HoldComplete[arguments]/.{
    WolframAnalyticBackend[version_,configuration_Association]:>
      WolframAnalyticBackend[version,KeyDrop[configuration,"LogDirectory"]],
    (KeyValuePattern[{"Reduction"->reduction_Association}]?(RecordQ["IBPReductionResult"])):>KeyTake[reduction,{"Results","Masters"}]};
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
ibpMapCanonicalEvaluation[value_?(RecordQ["FamilyIntegralEvaluation"]),from_List,to_List,
    problem_?(RecordQ["IBPProblem"]),integral:Inactive[Integrate][_?(RecordQ["FamilyIntegral"])],requirements_Association] := Module[
  {rules=Thread[from->to],data},
  data=value[[2]];
  <|"EvaluationID"->{problem[[1]],integral},"Evaluation"-><|
    "ProblemID"->problem[[1]],"Integral"->integral,
    "Expression"->(data["Expression"]/.rules),
    "KinematicConditions"->DeleteDuplicates@Join[requirements["KinematicConditions"],
      data["KinematicConditions"]/.rules],
    "ConvergenceDomain"->(data["ConvergenceDomain"]/.rules),
    "AnalyticContinuation"->integralRenameBound[data["AnalyticContinuation"],rules]|>|>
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
    key=form["Key"];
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
ibpMasterLocalIntegrals[expr_] := expr/.{
  Inactive[Integrate][integral_?(RecordQ["FamilyIntegral"])]:>
    Inactive[Integrate][<|"Family"->"master","Powers"->integral["Powers"]|>],
  data_Association:>With[{local=Association[KeyValueMap[
    ibpMasterLocalIntegrals[#1]->ibpMasterLocalIntegrals[#2]&,data]]},local/;True]};
ibpMasterLocalProblem[problem_?(RecordQ["IBPProblem"]),integrals_List] :=
  <|"ProblemID"->"MasterInput","Specification"->Join[ibpMasterLocalIntegrals[problem[[2]]],<|
    "Family"->"master","Targets"->ibpMasterLocalIntegrals[integrals],"PreferredIntegrals"->{}|>]|>;
ibpMasterLocalValue[value_?(RecordQ["FamilyIntegralEvaluation"])] := With[{integral=ibpMasterLocalIntegrals[value[[2,"Integral"]]]},
  <|"EvaluationID"->{"MasterInput",integral},"Evaluation"->Join[value[[2]],<|"ProblemID"->"MasterInput","Integral"->integral|>]|>];
ibpMasterEvaluationInput[item_Association] := Join[KeyDrop[item,"Item"],<|
  "Problem"->ibpMasterLocalProblem[item["Problem"],item["Integrals"]],
  "Integrals"->ibpMasterLocalIntegrals[item["Integrals"]]|>];

(* The differential-equation line is tried first for the whole family; its
   values are carried as completed values, and only the remaining masters
   receive a Mellin-Barnes representation. *)
ibpMasterEvaluationItemInputs[item_Association] := Module[{solved,remaining,inputs},
  solved=ibpDifferentialMasterEvaluations[item["Problem"],item["Integrals"],item["Requirements"],item["Execution"]];
  If[FailureQ[solved],Return[solved]];
  remaining=Select[item["Integrals"],!KeyExistsQ[solved,#]&];
  inputs=If[remaining==={},{},
    ibpMellinBarnesMasterInputs[item["Problem"],remaining,item["Requirements"],item["Execution"]]];
  If[FailureQ[inputs],Return[inputs]];
  inputs=AssociationThread[remaining,inputs];
  Map[If[KeyExistsQ[solved,#],<|"Value"->solved[#]|>,inputs[#]]&,item["Integrals"]]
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
ibpMasterEvaluationSolveInput[plan_Association,job_Association] /; KeyExistsQ[job,"Value"] :=
  <|"Phase"->"Integrals","Value"->job["Value"]|>;
ibpMasterEvaluationSolveInput[plan_Association,job_Association] := <|"Phase"->"Integrals",
  "Inputs"->{job["Input"]},"Integrals"->ibpMasterLocalIntegrals[{job["Integral"]}],"Backend"->job["Backend"],
  "Evaluation"-><|"Problem"->ibpMasterLocalProblem[plan["Items"][[job["Item"],"Problem"]],{job["Integral"]}],
    "Integral"->ibpMasterLocalIntegrals[job["Integral"]],"Requirements"->job["Requirements"],"Prepared"->job["Prepared"]|>|>;
ibpMasterEvaluationSolve[input_Association] /; KeyExistsQ[input,"Value"] := input["Value"];
ibpMasterEvaluationSolve[input_Association] := Module[{result,entry=input["Evaluation"],value},
  result=ibpMasterEvaluationJob[input];If[FailureQ[result],Return[result]];
  value=ibpFamilyIntegralValue[entry["Problem"],entry["Integral"],entry["Requirements"],entry["Prepared"],First[result["Values"]]];
  If[FailureQ[value],value,If[MatchQ[value,_?(RecordQ["FamilyIntegralEvaluation"])],value,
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
  new=Map[Function[value,With[{integral=Inactive[Integrate][<|"Family"->problem[[2,"Family"]],"Powers"->value[[2,"Integral",1,"Powers"]]|>]},
    <|"EvaluationID"->{problem[[1]],integral},"Evaluation"->Join[value[[2]],<|"ProblemID"->problem[[1]],"Integral"->integral|>]|>]],restored];
  evaluations=DeleteCases[ibpOrderMasterEvaluations[masters,Join[item["Known"],new]],_Missing];
  remaining=Complement[masters,ibpMasterEvaluationIntegral/@evaluations];
  If[remaining==={},evaluations,<|"RemainderID"->{problem[[1]],"IBPMasterEvaluationRemainder"},"Remainder"-><|
    "Problem"->problem,"Reduction"->item["Reduction"],"Evaluations"->evaluations,"RemainingMasters"->remaining,
    Sequence@@Normal@KeyTake[item["Requirements"],{"KinematicConditions"}]|>|>]
];
