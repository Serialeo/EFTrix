(* Routing by mathematical structure. The index contains method definitions
   only, never scientific inputs/results. Representation owners provide exact
   structural keys; the candidates in priority order take the first integral
   of their form. An integral no method accepts is the actual remainder of its
   source. Execution never backtracks. *)
ClearAll[integralIndexReduction,integralMethodKeys,integralSelectMethod,
  integralAdmitSource,integralMethodCandidates,integralContextFieldFailure,integralPrepareContext];
$integralMethodIndex=<||>;
$integralMethodCandidates=<||>;
$integralContextFields=<||>;
$integralSelectionPath={};

(* Only immutable method metadata is retained between requests. Mathematical
   context is constructed at the request boundary and passed by value. Field
   owners declare their own constructor; orchestration has no field whitelist. *)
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
integralIndexReduction[name_String,head_Symbol,key_,priority_Integer] := Module[
  {bucket={head,key},entries},
  entries=Lookup[$integralMethodIndex,Key[bucket],<||>];
  AssociateTo[entries,name-><|"Name"->name,"Order"->{priority,name},
    "Admission"->integralModuleAdmission[name]|>];
  AssociateTo[$integralMethodIndex,bucket->entries];
  $integralMethodCandidates=<||>;
  Null
];

integralMethodCandidates[head_Symbol,keys_List] := Module[{key,buckets,entries},
  buckets=Select[{head,#}&/@keys,KeyExistsQ[$integralMethodIndex,#]&];
  If[buckets==={},Return[{}]];
  (* Cache only combinations of declared buckets, never unmatched input keys. *)
  key=Sort[buckets];
  If[KeyExistsQ[$integralMethodCandidates,key],Return[$integralMethodCandidates[key]]];
  entries=Flatten[Values[$integralMethodIndex[#]]&/@buckets,1];
  entries=DeleteDuplicatesBy[SortBy[entries,#["Order"]&],#["Name"]&];
  AssociateTo[$integralMethodCandidates,key->entries];entries
];
integralSelectMethod[input_,target_Symbol,context_Association,origin_Association] := Module[
  {keys,candidates,result,state},
  state=IntegralReductionState[input,target,origin];
  If[AnyTrue[$integralSelectionPath,SameQ[#,state]&],
    Return[Failure["IntegralReductionCycle",<|"Stage"->"Preparation","InputHead"->Head[input]|>]]];
  Block[{$integralSelectionPath=Append[$integralSelectionPath,state]},
  keys=integralMethodKeys[input];
  If[FailureQ[keys],Return[keys]];
  candidates=integralMethodCandidates[Head[input],keys];
  Do[
    result=method["Admission"][input,context,origin,target];
    If[result=!=None,Return[result,Module]],
    {method,candidates}];
  None
  ]
];

integralAdmitSource[input_,context_Association,target_Symbol] := Module[
  {plan,integral,origin},
  {integral,origin}=If[MatchQ[input,_IntegralReductionInput],List@@input,
    {input,integralReductionOrigin[input]}];
  plan=integralSelectMethod[integral,target,context,origin];
  If[plan===None,integralReductionOutcomePlan[IntegralReductionRemainder[integral],origin,None],plan]
];
