(* A mathematical module returns a value or the actual remaining integral.
   Source coverage, result construction and scheduling stay at this boundary.
   Work records contain compact provenance, never a request context copy. *)
ClearAll[IntegralReductionValue,IntegralReductionRemainder,integralReductionCheckFailure,
  integralReductionOrigin,integralReductionAddContext,
  integralReductionAssemble,integralReductionAssembleRepresentation,integralReductionFinish,integralReductionSelectRemainder,
  integralReductionRemainderOrigin,integralExecuteReduction];

IntegralReductionValue[expression_] := IntegralReductionValue[expression,<||>];
IntegralReductionRemainder[integral_] := IntegralReductionRemainder[integral,<||>];
$integralReductionWorkPath={};
$integralReductionContinuation=None;

(* Only exact keys of unresolved operations live in this dynamic request
   scope. No computed values, scientific cache, or persistent stage fields.
   The collection executor transports the frontier with its continuation,
   not with the mathematical remainder. A fresh public call gets a new scope. *)
ClearAll[integralWithEvaluationScope,integralUnresolvedWorkQ,
  integralRecordUnresolvedWork,$integralUnresolvedWork];
$integralUnresolvedWork=None;
SetAttributes[integralWithEvaluationScope,HoldAll];
integralWithEvaluationScope[body_] := If[AssociationQ[$integralUnresolvedWork],body,
  Block[{$integralUnresolvedWork=<||>},body]];
integralUnresolvedWorkQ[key_] := AssociationQ[$integralUnresolvedWork] &&
  KeyExistsQ[$integralUnresolvedWork,key];
integralRecordUnresolvedWork[key_] := If[AssociationQ[$integralUnresolvedWork],
  AssociateTo[$integralUnresolvedWork,key->True];Null,Null];


integralReductionCheckFailure[name_String,value_,stage_String] := Module[{failure},
  failure=integralContextFieldFailure[name,value,stage];
  If[FailureQ[failure],Failure["IntegralReductionFailed",
    Join[<|"Method"->name|>,KeyDrop[failure[[2]],{"Field"}]]],None]
];

(* Existing representations own any nonstandard layout. A new module's local
   representation inherits provenance from its caller and needs no accessor. *)
integralReductionOrigin[data_Association] := Join[
  KeyTake[data,{"Sources","CalculationTarget","AnalyticContext"}],
  If[!KeyExistsQ[data,"Sources"] && KeyExistsQ[data,"SourceBinding"],
    <|"Sources"->{data["SourceBinding"]}|>,<||>]];
integralReductionOrigin[_[_,data_Association]] := integralReductionOrigin[data];
integralReductionOrigin[IntegralReductionInput[_,origin_Association]] := origin;
integralReductionOrigin[_] := <||>;

integralReductionAddContext[origin_Association,additions_Association] := Module[{context},
  If[additions===<||>,Return[origin]];
  If[Complement[Keys[additions],{"Parameters","Definitions","Conditions","BranchConventions"}]=!={} ||
      !AllTrue[Values[additions],ListQ] || !KeyExistsQ[origin,"AnalyticContext"],
    Return[Failure["IntegralReductionAnalyticContextRequired",<||>]]];
  context=Join[bareAnalyticContext[{},{},{},{},{}],additions];
  If[!bareAnalyticContextQ[context],Return[Failure["InvalidIntegralReductionAnalyticContext",<||>]]];
  context=bareMergeAnalyticContexts[{origin["AnalyticContext"],context}];
  If[FailureQ[context],context,Append[origin,"AnalyticContext"->context]]
];

integralReductionAssemble[IntegralReductionValue[expression_,additions_Association],origin_Association,name_String] :=
 Module[{updated,result},
  updated=integralReductionAddContext[origin,additions];If[FailureQ[updated],Return[updated]];
  If[!ContainsAll[Keys[updated],{"Sources","CalculationTarget","AnalyticContext"}],
    Return[Failure["IntegralReductionSourceContextRequired",<|"Method"->name|>]]];
  result=BareIntegralEvaluationIR[{Lookup[updated["Sources"],"ID"],name},Join[updated,<|
    "EvaluationKind"->name,"Expression"->expression,"BareRegulatorStatus"->"Retained"|>]];
  ValidateBareIntegralEvaluationIR[result]
];

(* A representation-valued module supplies only its mathematical fields.
   Standard single-source IR construction retains provenance at this boundary. *)
integralReductionAssembleRepresentation[target_Symbol,
    IntegralReductionValue[data_Association,additions_Association],origin_Association] := Module[{updated,binding},
  If[Intersection[Keys[data],{"Sources","SourceBinding","CalculationTarget","AnalyticContext"}]=!={},
    Return[Failure["IntegralReductionMathematicalFieldsRequired",<||>]]];
  updated=integralReductionAddContext[origin,additions];If[FailureQ[updated],Return[updated]];
  If[!ContainsAll[Keys[updated],{"Sources","CalculationTarget","AnalyticContext"}] ||
      !MatchQ[updated["Sources"],{_Association}],
    Return[Failure["SingleIntegralReductionSourceRequired",<||>]]];
  binding=First[updated["Sources"]];
  target[binding["ID"],Join[data,KeyDrop[updated,{"Sources"}],<|"SourceBinding"->binding|>]]
];
integralReductionAssembleRepresentation[_,_,_] := Failure["IntegralReductionRepresentationFieldsRequired",<||>];

integralReductionRemainderOrigin[IntegralReductionRemainder[input_,additions_Association],origin_Association] :=
 Module[{local=integralReductionOrigin[input],updated},
  If[AnyTrue[Intersection[Keys[local],{"Sources","CalculationTarget"}],
      KeyExistsQ[origin,#] && local[#]=!=origin[#]&],
    Return[Failure["IntegralReductionChangedSourceIdentity",<||>]]];
  updated=If[KeyExistsQ[local,"AnalyticContext"],
    integralReductionAddContext[origin,local["AnalyticContext"]],origin];
  If[FailureQ[updated],updated,integralReductionAddContext[updated,additions]]
];
integralReductionSelectRemainder[remainder:IntegralReductionRemainder[input_,_Association],target_Symbol,
    context_Association,origin_Association] := Module[{updated},
  updated=integralReductionRemainderOrigin[remainder,origin];
  If[FailureQ[updated],updated,integralSelectMethod[input,target,context,updated]]
];

integralReductionFinish[result_,target_Symbol,context_Association,origin_Association,name_String] :=
 Module[{failure,updated},
  failure=integralReductionCheckFailure[name,result,"Evaluation"];If[FailureQ[failure],Return[failure]];
  If[target===IntegralReductionOutcome,Return[integralReductionOutcome[result,origin,name]]];
  If[MatchQ[result,IntegralReductionRemainder[_,_Association]],
    updated=integralReductionRemainderOrigin[result,origin];
    If[FailureQ[updated],Return[updated]];
    (* A collection returns the next prepared operation to its controller.
       All sources can then reach a shared operation before it is executed. *)
    Return[If[$integralReductionContinuation===None,
      integralEvaluateMethod[result[[1]],target,context,updated],
      $integralReductionContinuation[result[[1]],target,context,updated]]]];
  If[target===BareIntegralEvaluationIR,
    If[!MatchQ[result,IntegralReductionValue[_,_Association]],
      Return[Failure["IntegralReductionValueOrRemainderRequired",<|"Method"->name,"Actual"->Head[result]|>]]];
    Return[integralReductionAssemble[result,origin,name]]];
  integralReductionAssembleRepresentation[target,result,origin]
];

integralPipelineContract[integralExecuteReduction,IntegralReductionWork,{target_Symbol}] :=
  {{IntegralReductionWork},target,1};
integralPipelineApply[integralExecuteReduction,work:IntegralReductionWork[name_String,prepared_,origin_Association],
    {target_Symbol},context_Association] := Module[{definition=$integralReductionModules[name],result,
      state=IntegralReductionCall[work,target]},
  If[AnyTrue[$integralReductionWorkPath,SameQ[#,state]&],
    Return[Failure["IntegralReductionCycle",<|"Stage"->"Evaluation","Method"->name|>]]];
  Block[{$integralReductionWorkPath=Append[$integralReductionWorkPath,state]},
  result=If[KeyExistsQ[definition,"Rule"],integralEvaluateReductionRule[prepared],definition["Evaluate"][prepared]];
  integralReductionFinish[result,target,context,origin,name]
  ]
];
