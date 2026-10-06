(* A mathematical module returns a value or the actual remaining integral.
   Result construction and scheduling stay at this boundary. Work records
   contain compact provenance, never a request context copy. *)
ClearAll[IntegralReductionValue,IntegralReductionRemainder,IntegralReductionMasterCombination,
  integralReductionOrigin,integralReductionAddContext,
  integralReductionAssemble,integralReductionFinish,integralReductionSelectRemainder,
  integralReductionRemainderOrigin,integralExecuteReduction];

IntegralReductionValue[expression_] := IntegralReductionValue[expression,<||>];
IntegralReductionRemainder[integral_] := IntegralReductionRemainder[integral,<||>];
IntegralReductionMasterCombination[combination_MasterIntegralCombination] :=
  IntegralReductionMasterCombination[combination,<||>];
$integralReductionWorkPath={};
$integralReductionContinueOutcomes=False;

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

(* Existing representations own any nonstandard layout. A new module's local
   representation inherits provenance from its caller and needs no accessor. *)
integralReductionOrigin[data_Association] := Join[
  KeyTake[data,{"Sources","AnalyticContext"}],
  If[!KeyExistsQ[data,"Sources"] && KeyExistsQ[data,"SourceBinding"],
    <|"Sources"->{data["SourceBinding"]}|>,<||>]];
integralReductionOrigin[_[_,data_Association]] := integralReductionOrigin[data];
integralReductionOrigin[IntegralReductionInput[_,origin_Association]] := origin;
integralReductionOrigin[_] := <||>;

integralReductionAddContext[origin_Association,additions_Association] := Module[{context},
  If[additions===<||>,Return[origin]];
  context=Join[scalarAnalyticContext[],additions];
  context=mergeAnalyticContexts[{origin["AnalyticContext"],context}];
  If[FailureQ[context],context,Append[origin,"AnalyticContext"->context]]
];

integralReductionAssemble[IntegralReductionValue[expression_,additions_Association],origin_Association,name_String] :=
 Module[{updated},
  updated=integralReductionAddContext[origin,additions];
  If[FailureQ[updated],Return[updated]];
  BareIntegralEvaluation[{Lookup[updated["Sources"],"ID"],name},Join[updated,<|
    "EvaluationKind"->name,"Expression"->expression|>]]
];

integralReductionRemainderOrigin[IntegralReductionRemainder[input_,additions_Association],origin_Association] :=
 Module[{local=integralReductionOrigin[input],updated},
  updated=If[KeyExistsQ[local,"AnalyticContext"],
    integralReductionAddContext[origin,local["AnalyticContext"]],origin];
  If[FailureQ[updated],updated,integralReductionAddContext[updated,additions]]
];
(* With continued outcomes (the family stage), a proved transformation
   returned by preparation is admitted again as the source's next integral. *)
integralReductionSelectRemainder[remainder:IntegralReductionRemainder[input_,_Association],target_Symbol,
    context_Association,origin_Association] := Module[{updated},
  updated=integralReductionRemainderOrigin[remainder,origin];
  If[FailureQ[updated],updated,integralAdmitSource[IntegralReductionInput[input,updated],context,target]]
];

(* A module's value, master combination or remainder is the outcome of its
   source. With continued outcomes a remainder is handed back to the
   collection controller as the source's next prepared operation, so all
   sources can reach a shared operation before it is executed. *)
integralReductionFinish[result_,target_Symbol,context_Association,origin_Association,name_String] :=
 Module[{updated},
  If[FailureQ[result],Return[result]];
  If[result===$Failed || result===$Aborted,
    Return[Failure["IntegralReductionEvaluationFailed",<|"Method"->name,"Cause"->result|>]]];
  If[TrueQ[$integralReductionContinueOutcomes] && MatchQ[result,IntegralReductionRemainder[_,_Association]],
    updated=integralReductionRemainderOrigin[result,origin];
    If[FailureQ[updated],Return[updated]];
    Return[integralCollectionContinue[result[[1]],target,context,updated]]];
  integralReductionOutcome[result,origin,name]
];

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
