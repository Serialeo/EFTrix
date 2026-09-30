(* A mathematical module returns a value or the actual remaining integral.
   Result construction and scheduling stay at this boundary. Work records
   contain compact provenance, never a request context copy. *)
ClearAll[IntegralReductionValue,IntegralReductionRemainder,IntegralReductionMasterCombination,
  integralReductionOrigin,integralReductionAddContext,
  integralReductionAssemble,integralReductionAssembleRepresentation,integralReductionFinish,integralReductionSelectRemainder,
  integralReductionRemainderOrigin,integralExecuteReduction];

IntegralReductionValue[expression_] := IntegralReductionValue[expression,<||>];
IntegralReductionRemainder[integral_] := IntegralReductionRemainder[integral,<||>];
IntegralReductionMasterCombination[combination_IBPMasterCombinationIR] :=
  IntegralReductionMasterCombination[combination,<||>];
$integralReductionWorkPath={};
$integralReductionContinuation=None;
$integralReductionContinueOutcomes=False;

(* Only exact keys of unresolved operations live in this dynamic request
   scope. No computed values, scientific cache, or persistent stage fields.
   The collection executor transports the frontier with its continuation,
   not with the mathematical remainder. A fresh public call gets a new scope. *)
ClearAll[integralWithEvaluationScope,integralUnresolvedWorkQ,integralReductionExpandValue,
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
  KeyTake[data,{"Sources","RegulatorExpansion","AnalyticContext"}],
  If[!KeyExistsQ[data,"Sources"] && KeyExistsQ[data,"SourceBinding"],
    <|"Sources"->{data["SourceBinding"]}|>,<||>]];
integralReductionOrigin[_[_,data_Association]] := integralReductionOrigin[data];
integralReductionOrigin[IntegralReductionInput[_,origin_Association]] := origin;
integralReductionOrigin[_] := <||>;

integralReductionAddContext[origin_Association,additions_Association] := Module[{context},
  If[additions===<||>,Return[origin]];
  context=Join[bareAnalyticContext[{},{},{},{},{}],additions];
  context=bareMergeAnalyticContexts[{origin["AnalyticContext"],context}];
  If[FailureQ[context],context,Append[origin,"AnalyticContext"->context]]
];

(* The truncation order of a regulator-expanded value belongs to the value,
   not to its analytic context. *)
integralReductionAssemble[IntegralReductionValue[expression_,additions_Association],origin_Association,name_String] :=
 Module[{updated},
  updated=integralReductionAddContext[origin,KeyDrop[additions,"Expansion"]];
  If[FailureQ[updated],Return[updated]];
  BareIntegralEvaluationIR[{Lookup[updated["Sources"],"ID"],name},Join[updated,<|
    "EvaluationKind"->name,"Expression"->expression|>,
    KeyTake[additions,{"Expansion"}]]]
];

(* A representation-valued module supplies only its mathematical fields.
   Standard single-source IR construction retains provenance at this boundary. *)
integralReductionAssembleRepresentation[target_Symbol,
    IntegralReductionValue[data_Association,additions_Association],origin_Association] := Module[{updated,binding},
  updated=integralReductionAddContext[origin,additions];If[FailureQ[updated],Return[updated]];
  binding=First[updated["Sources"]];
  target[binding["ID"],Join[data,KeyDrop[updated,{"Sources"}],<|"SourceBinding"->binding|>]]
];

integralReductionRemainderOrigin[IntegralReductionRemainder[input_,additions_Association],origin_Association] :=
 Module[{local=integralReductionOrigin[input],updated},
  updated=If[KeyExistsQ[local,"AnalyticContext"],
    integralReductionAddContext[origin,local["AnalyticContext"]],origin];
  If[FailureQ[updated],updated,integralReductionAddContext[updated,additions]]
];
integralReductionSelectRemainder[remainder:IntegralReductionRemainder[input_,_Association],target_Symbol,
    context_Association,origin_Association] := Module[{updated},
  updated=integralReductionRemainderOrigin[remainder,origin];
  If[FailureQ[updated],Return[updated]];
  If[target===IntegralReductionOutcome && TrueQ[$integralReductionContinueOutcomes],
    integralAdmitSource[IntegralReductionInput[input,updated],context,target],
    integralSelectMethod[input,target,context,updated]]
];

(* A completed exact value is expanded at the boundary that produces it, to
   the declared orders of its calculation target. A value already carrying
   its expansion is kept; one the backend cannot expand stays exact and is
   reported by Bare assembly. *)
integralReductionExpandValue[result:IntegralReductionValue[expression_,additions_Association],
    context_Association,origin_Association] := Module[{entries,expanded},
  entries=Lookup[origin,"RegulatorExpansion",{}];
  If[entries==={} || KeyExistsQ[additions,"Expansion"] || AssociationQ[expression] ||
      !KeyExistsQ[context,"AnalyticBackend"],Return[result]];
  expanded=integralExpandValues[{{expression,Association[#["Variable"]->#["Order"]&/@entries]}},
    entries,context["AnalyticBackend"]];
  Which[FailureQ[expanded],expanded,First[expanded]===None,result,
    True,IntegralReductionValue[First[expanded]["Expression"],
      Append[additions,"Expansion"->First[expanded]["Expansion"]]]]
];
integralReductionExpandValue[result_,_Association,_Association] := result;

integralReductionFinish[result_,target_Symbol,context_Association,origin_Association,name_String] :=
 Module[{updated,value},
  If[FailureQ[result],Return[result]];
  If[result===$Failed || result===$Aborted,
    Return[Failure["IntegralReductionEvaluationFailed",<|"Method"->name,"Cause"->result|>]]];
  value=integralReductionExpandValue[result,context,origin];If[FailureQ[value],Return[value]];
  If[target===IntegralReductionOutcome &&
      !(TrueQ[$integralReductionContinueOutcomes] && MatchQ[result,_IntegralReductionRemainder]),
    Return[integralReductionOutcome[value,origin,name]]];
  If[MatchQ[result,IntegralReductionRemainder[_,_Association]],
    updated=integralReductionRemainderOrigin[result,origin];
    If[FailureQ[updated],Return[updated]];
    (* A collection returns the next prepared operation to its controller.
       All sources can then reach a shared operation before it is executed. *)
    Return[If[$integralReductionContinuation===None,
      integralEvaluateMethod[result[[1]],target,context,updated],
      $integralReductionContinuation[result[[1]],target,context,updated]]]];
  If[target===BareIntegralEvaluationIR,
    If[MatchQ[value,_IntegralReductionMasterCombination],
      Return[If[$integralReductionContinuation===None,
        integralEvaluateMethod[value[[1]],target,context,origin],
        $integralReductionContinuation[value[[1]],target,context,origin]]]];
    Return[integralReductionAssemble[value,origin,name]]];
  integralReductionAssembleRepresentation[target,value,origin]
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
