(* Indexed mathematical admission. The index contains method definitions only,
   never scientific inputs/results. Representation owners provide cheap exact
   structural keys; each candidate still proves its full mathematical scope.
   Only NotApplicable permits another candidate. Execution never backtracks. *)
ClearAll[integralIndexReduction,integralMethodKeys,integralSelectMethod,
  integralEvaluateMethod,integralAdmissionNotApplicable,integralAdmissionNotApplicableQ,
  integralAdmissionNotApplicableData,integralAdmissionTerminalQ,integralMethodPlanQ,
  integralAdmitSource,integralMethodIndexKey,IntegralAdmissionNotApplicable,integralScopeDisposition,
  integralMethodCandidates,integralRegisterContextField,integralContextFieldFailure,
  integralPrepareContext,integralContinueMethod];
$integralMethodIndex=<||>;
$integralMethodCandidates=<||>;
$integralContextFields=<||>;
$integralSelectionPath={};

(* Only immutable method metadata is retained between requests. Mathematical
   context is constructed at the request boundary and passed by value. Field
   owners declare their own constructor; orchestration has no field whitelist. *)
integralRegisterContextField[name_String,prepare_Symbol] :=
  If[KeyExistsQ[$integralContextFields,name],
    Failure["DuplicateIntegralContextField",<|"Field"->name|>],
    AssociateTo[$integralContextFields,name->prepare];Null];
integralContextFieldFailure[field_String,value_,stage_String] := Module[{position,failure},
  position=FirstPosition[value,_Failure|$Failed|$Aborted,None,{0,Infinity},Heads->True];
  If[position=!=None,Return[Failure["IntegrationContextFieldFailed",<|
    "Field"->field,"Stage"->stage,"Path"->position,
    "Cause"->Extract[HoldComplete[value],Prepend[position,1]]|>]]];
  (* Wolfram traversal visits association values but omits their keys. Inspect
     those separately; Keys in a diagnostic path denotes this extra descent. *)
  Do[
    failure=integralContextFieldFailure[field,Keys[Extract[HoldComplete[value],Prepend[part,1]]],stage];
    If[FailureQ[failure],Return[Failure[failure[[1]],Append[failure[[2]],
      "Path"->Join[part,{Keys},failure[[2,"Path"]]]]],Module]],
    {part,Position[value,_Association,{0,Infinity},Heads->True]}];
  None
];
integralPrepareContext[context_Association] := Module[{unknown,result=<||>,value,failure,ready=integralReductionReady[]},
  If[FailureQ[ready],Return[ready]];
  unknown=Complement[Keys[context],Keys[$integralContextFields]];
  If[unknown=!={},Return[Failure["UnsupportedIntegrationContext",<|"Fields"->unknown|>]]];
  (* Check all raw fields before a constructor can hide an upstream failure.
     Prepared fields are checked immediately, once at this request boundary. *)
  Do[
    failure=integralContextFieldFailure[field,context[field],"Input"];
    If[FailureQ[failure],Return[failure,Module]],{field,Keys[context]}];
  Do[
    value=$integralContextFields[field][context[field]];
    failure=integralContextFieldFailure[field,value,"Prepared"];
    If[FailureQ[failure],Return[failure,Module]];
    AssociateTo[result,field->value],{field,Keys[context]}];
  result
];

integralAdmissionNotApplicable[method_String,reason_String,details_Association:<||>] :=
  IntegralAdmissionNotApplicable[method,reason,details];
integralAdmissionNotApplicableQ[IntegralAdmissionNotApplicable[_String,_String,_Association]] := True;
integralAdmissionNotApplicableQ[_] := False;
integralAdmissionNotApplicableData[IntegralAdmissionNotApplicable[method_,reason_,details_]] :=
  <|"Method"->method,"Reason"->reason,"Details"->details|>;
integralAdmissionTerminalQ[value_] := FailureQ[value] || integralAdmissionNotApplicableQ[value];

(* A method-local adapter may classify a mathematical capability rejection.
   There is no global failure-tag list; an unknown failure is always retained. *)
integralScopeDisposition[method_String,failure:Failure[tag_,data_Association],scope_List] :=
  If[MemberQ[scope,tag],integralAdmissionNotApplicable[method,tag,data],failure];
integralScopeDisposition[method_String,value_,scope_List] := value;

(* Only validated module declarations reach this index. Priority orders
   overlapping methods; each admission must still prove its actual scope. *)
integralIndexReduction[name_String,head_Symbol,target_Symbol,key_,priority_Integer] := Module[
  {bucket=integralMethodIndexKey[head,target,key],entries},
  entries=Lookup[$integralMethodIndex,bucket,<||>];
  AssociateTo[entries,name-><|"Name"->name,"Order"->{priority,name},
    "Admission"->integralModuleAdmission[name]|>];
  AssociateTo[$integralMethodIndex,bucket->entries];
  $integralMethodCandidates=<||>;
  Null
];

integralMethodCandidates[head_Symbol,target_Symbol,keys_List] := Module[{key,buckets,entries},
  buckets=Select[integralMethodIndexKey[head,target,#]&/@keys,KeyExistsQ[$integralMethodIndex,#]&];
  If[buckets==={},Return[{}]];
  (* Cache only combinations of declared buckets, never unmatched input keys. *)
  key=integralMethodCandidateClass[Sort[buckets]];
  If[KeyExistsQ[$integralMethodCandidates,key],Return[$integralMethodCandidates[key]]];
  entries=Flatten[Values[$integralMethodIndex[#]]&/@buckets,1];
  entries=DeleteDuplicatesBy[SortBy[entries,#["Order"]&],#["Name"]&];
  AssociateTo[$integralMethodCandidates,key->entries];entries
];
integralMethodPlanQ[plan_Association] :=
  Sort[Keys[plan]]===Sort[{"Input","Steps","Summation"}] && ListQ[plan["Steps"]] &&
  (plan["Summation"]===None || AssociationQ[plan["Summation"]]);
integralMethodPlanQ[_] := False;

integralSelectMethod[input_,target_Symbol,context_Association] :=
  integralSelectMethod[input,target,context,integralReductionOrigin[input]];
integralSelectMethod[input_,target_Symbol,context_Association,origin_Association] := Module[
  {keys,candidates,result,causes,selected,tag,failure,methodTarget,state,ready=integralReductionReady[]},
  If[FailureQ[ready],Return[ready]];
  state=IntegralReductionState[input,target,origin];
  If[AnyTrue[$integralSelectionPath,SameQ[#,state]&],
    Return[Failure["IntegralReductionCycle",<|"Stage"->"Preparation","InputHead"->Head[input]|>]]];
  Block[{$integralSelectionPath=Append[$integralSelectionPath,state]},
  (* Inspect the complete current representation before any candidate may
     project its fields. This runs once for selection, not once per candidate. *)
  failure=integralReductionCheckFailure["IntegralInput",input,"Input"];
  If[FailureQ[failure],Return[failure]];
  keys=integralMethodKeys[input];
  If[FailureQ[keys],Return[keys]];
  If[!ListQ[keys] || !DuplicateFreeQ[keys],
    Return[Failure["InvalidIntegralMethodKeys",<|"InputHead"->Head[input]|>]]];
  methodTarget=If[target===IntegralReductionOutcome,BareIntegralEvaluationIR,target];
  candidates=integralMethodCandidates[Head[input],methodTarget,keys];
  causes=Reap[
    selected=None;
    Do[
      result=method["Admission"][input,context,origin,target];
      If[TrueQ[$integralAdmissionTrace],Sow[<|"Name"->method["Name"],
        "Input"->Head[input],"Target"->target,
        "Result"->Which[integralAdmissionNotApplicableQ[result],integralAdmissionNotApplicableData[result],
          FailureQ[result],result,integralMethodPlanQ[result],"Admitted",True,"InvalidAdmission"]|>,
        integralAdmissionTrace]];
      Which[
        integralAdmissionNotApplicableQ[result],Sow[integralAdmissionNotApplicableData[result],tag],
        FailureQ[result],selected=result;Break[],
        integralMethodPlanQ[result],selected=result;Break[],
        True,selected=Failure["InvalidIntegralMethodAdmission",<|
          "Method"->method["Admission"],"Result"->result|>];Break[]],
      {method,candidates}],tag
  ][[2]];
  If[selected=!=None,Return[selected]];
  integralAdmissionNotApplicable["MathematicalMethods","NoApplicableIntegralMethod",<|
    "InputHead"->Head[input],"TargetHead"->target,"Keys"->keys,
    "Admissions"->If[causes==={}, {},First[causes]]|>]
  ]
];

(* This same boundary is used on actual intermediate representations. A method
   returns a finite explicit chain; its output contract must reach the requested
   head. There is no speculative execution, repeated integration or path search. *)
integralEvaluateMethod[input_,target_Symbol,context_Association] :=
  integralEvaluateMethod[input,target,context,integralReductionOrigin[input]];
integralEvaluateMethod[input_,target_Symbol,context_Association,origin_Association] := Module[
  {plan,contracts},
  plan=integralSelectMethod[input,target,context,origin];
  If[FailureQ[plan],Return[plan]];
  If[integralAdmissionNotApplicableQ[plan],Return[If[target===IntegralReductionOutcome,
    integralReductionOutcome[IntegralReductionRemainder[input],origin,None],
    Failure["IntegrationMethodUnavailable",integralAdmissionNotApplicableData[plan]]]]];
  If[plan["Summation"]=!=None,
    Return[Failure["CompleteIntegralCollectionRequired",<|"InputHead"->Head[input]|>]]];
  If[plan["Steps"]==={},Return[If[Head[plan["Input"]]===target,plan["Input"],
    Failure["IntegralMethodTargetMismatch",<|"TargetHead"->target|>]]]];
  contracts=integralPipelineContracts[Head[plan["Input"]],plan["Steps"]];
  If[FailureQ[contracts],Return[contracts]];
  If[Last[contracts][[2]]=!=target,
    Return[Failure["IntegralMethodTargetMismatch",<|"TargetHead"->target|>]]];
  integralPipelineRun[plan["Input"],plan["Steps"],contracts,context]
];

(* Continuations consume the same prepared execution context as admission.
   Steps contain only their mathematical target, never a copied context. *)
integralPipelineApply[integralContinueMethod,input_,{target_Symbol},context_Association] :=
  integralEvaluateMethod[input,target,context];
integralPipelineContract[integralContinueMethod,inputHead_Symbol,{target_Symbol}] := {{inputHead},target,1};

integralAdmitSource[input_,context_Association,target_Symbol:BareIntegralEvaluationIR] := Module[
  {plan,integral,origin},
  {integral,origin}=If[MatchQ[input,_IntegralReductionInput],List@@input,
    {input,integralReductionOrigin[input]}];
  plan=integralSelectMethod[integral,target,context,origin];
  If[integralAdmissionNotApplicableQ[plan],
    If[target===IntegralReductionOutcome,
      integralReductionOutcomePlan[IntegralReductionRemainder[integral],origin,None],
      Failure["IntegrationMethodUnavailable",integralAdmissionNotApplicableData[plan]]],plan]
];
