(* Routing by mathematical structure. The index contains method definitions
   only, never scientific inputs/results. Representation owners provide exact
   structural keys; the candidates in priority order take the first integral
   of their form. An integral no method computes means the pipeline lacks a
   method, which is an error. Execution never backtracks. *)
ClearAll[integralIndexReduction,integralMethodKeys,integralSelectMethod,
  integralEvaluateMethod,
  integralAdmitSource,integralMethodIndexKey,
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
  (AssociateTo[$integralContextFields,name->prepare];Null);
integralContextFieldFailure[field_String,value_,stage_String] := Module[{position,failure},
  position=SelectFirst[SortBy[Position[value,_Failure|$Failed|$Aborted,
    {0,Infinity},Heads->True],Length],ListQ,None];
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
  (* The context is user input: its fields are checked before construction. *)
  Do[
    failure=integralContextFieldFailure[field,context[field],"Input"];
    If[FailureQ[failure],Return[failure,Module]],{field,Keys[context]}];
  Do[
    value=$integralContextFields[field][context[field]];
    If[FailureQ[value],Return[value,Module]];
    AssociateTo[result,field->value],{field,Keys[context]}];
  result
];

(* Priority orders overlapping methods; each admission decides whether the
   integral is of its form. *)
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
integralSelectMethod[input_,target_Symbol,context_Association] :=
  integralSelectMethod[input,target,context,integralReductionOrigin[input]];
integralSelectMethod[input_,target_Symbol,context_Association,origin_Association] := Module[
  {keys,candidates,result,methodTarget,state},
  state=IntegralReductionState[input,target,origin];
  If[AnyTrue[$integralSelectionPath,SameQ[#,state]&],
    Return[Failure["IntegralReductionCycle",<|"Stage"->"Preparation","InputHead"->Head[input]|>]]];
  Block[{$integralSelectionPath=Append[$integralSelectionPath,state]},
  keys=integralMethodKeys[input];
  If[FailureQ[keys],Return[keys]];
  methodTarget=If[target===IntegralReductionOutcome,BareIntegralEvaluationIR,target];
  candidates=integralMethodCandidates[Head[input],methodTarget,keys];
  Do[
    result=method["Admission"][input,context,origin,target];
    If[result=!=None,Return[result,Module]],
    {method,candidates}];
  None
  ]
];

(* This same boundary is used on actual intermediate representations. A method
   returns a finite explicit chain. There is no speculative execution, repeated
   integration or path search. *)
integralEvaluateMethod[input_,target_Symbol,context_Association] :=
  integralEvaluateMethod[input,target,context,integralReductionOrigin[input]];
integralEvaluateMethod[input_,target_Symbol,context_Association,origin_Association] := integralWithEvaluationScope[Module[
  {plan},
  plan=integralSelectMethod[input,target,context,origin];
  If[FailureQ[plan],Return[plan]];
  If[plan===None,Return[If[target===IntegralReductionOutcome,
    integralReductionOutcome[IntegralReductionRemainder[input],origin,None],
    Failure["NoIntegralMethod",<|"Integral"->input|>]]]];
  If[plan["Steps"]==={},Return[plan["Input"]]];
  integralPipelineRun[plan["Input"],plan["Steps"],context]
]];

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
  If[plan===None,
    If[target===IntegralReductionOutcome,
      integralReductionOutcomePlan[IntegralReductionRemainder[integral],origin,None],
      Failure["NoIntegralMethod",<|"Integral"->integral|>]],plan]
];
