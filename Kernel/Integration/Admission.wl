(* Routing by mathematical structure. The index contains method definitions
   only, never scientific inputs/results. Representation owners provide exact
   structural keys; the candidates in priority order take the first integral
   of their form. An integral no method accepts is a remainder of the integrals
   it comes from. Execution never backtracks. *)
ClearAll[integralIndexReduction,integralSelectMethod,
  integralAdmitInput,integralMethodCandidates,integralPrepareContext];
$integralMethodIndex=<||>;
$integralMethodCandidates=<||>;
$integralContextFields=<||>;
$integralSelectionPath={};

(* Only immutable method metadata is retained between requests. Mathematical
   context is constructed at the request boundary and passed by value. Field
   owners declare their own constructor, which validates the user's value;
   orchestration has no field whitelist. *)
integralPrepareContext[context_Association] := Module[{unknown,result=<||>,value,ready=integralReductionReady[]},
  If[FailureQ[ready],Return[ready]];
  unknown=Complement[Keys[context],Keys[$integralContextFields]];
  If[unknown=!={},Return[Failure["UnsupportedIntegrationContext",<|"Fields"->unknown|>]]];
  Do[
    value=$integralContextFields[field][context[field]];
    If[FailureQ[value],Return[value,Module]];
    AssociateTo[result,field->value],{field,Keys[context]}];
  result
];

(* Priority orders overlapping methods; each admission decides whether the
   integral is of its form. *)
integralIndexReduction[name_String,form_,key_,priority_Integer] := Module[
  {bucket={form,key},entries},
  entries=Lookup[$integralMethodIndex,Key[bucket],<||>];
  AssociateTo[entries,name-><|"Name"->name,"Order"->{priority,name},
    "Admission"->integralModuleAdmission[name]|>];
  AssociateTo[$integralMethodIndex,bucket->entries];
  $integralMethodCandidates=<||>;
  Null
];

integralMethodCandidates[form_,keys_List] := Module[{key,buckets,entries},
  buckets=Select[{form,#}&/@keys,KeyExistsQ[$integralMethodIndex,#]&];
  If[buckets==={},Return[{}]];
  (* Cache only combinations of declared buckets, never unmatched input keys. *)
  key=Sort[buckets];
  If[KeyExistsQ[$integralMethodCandidates,key],Return[$integralMethodCandidates[key]]];
  entries=Flatten[Values[$integralMethodIndex[#]]&/@buckets,1];
  entries=DeleteDuplicatesBy[SortBy[entries,#["Order"]&],#["Name"]&];
  AssociateTo[$integralMethodCandidates,key->entries];entries
];
integralSelectMethod[input_,context_Association,origin_Association] := Module[
  {keys,candidates,result,state},
  state={input,origin};
  If[AnyTrue[$integralSelectionPath,SameQ[#,state]&],
    Return[Failure["IntegralReductionCycle",<|"Stage"->"Preparation","InputForm"->integralInputForm[input]|>]]];
  Block[{$integralSelectionPath=Append[$integralSelectionPath,state]},
  keys=integralMethodKeys[input];
  If[FailureQ[keys],Return[keys]];
  candidates=integralMethodCandidates[integralInputForm[input],keys];
  Do[
    result=method["Admission"][input,context,origin];
    If[result=!=None,Return[result,Module]],
    {method,candidates}];
  None
  ]
];

integralAdmitInput[input_,context_Association] := Module[
  {plan,integral,origin},
  {integral,origin}=If[RecordQ["IntegralReductionInput"][input],{input["Input"],input["Origin"]},
    {input,integralReductionOrigin[input]}];
  plan=integralSelectMethod[integral,context,origin];
  If[plan===None,integralReductionOutcomePlan[IntegralReductionRemainder[integral],origin,None],plan]
];
