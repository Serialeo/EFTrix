(* A mathematical module returns a value or the actual remaining integral.
   Source coverage, result construction and scheduling stay at this boundary.
   Work records contain compact provenance, never a request context copy. *)
ClearAll[IntegralReductionValue,IntegralReductionRemainder,integralReductionCheckFailure,
  integralReductionOrigin,integralReductionMergeOrigins,integralReductionAddContext,
  integralReductionAdapterInput,
  integralReductionAssemble,integralReductionAssembleRepresentation,integralReductionFinish,integralReductionSelectRemainder,
  integralReductionRemainderOrigin,integralReductionWorkKey,integralReductionWorkSources,
  integralExecuteReduction,integralExecuteReductionGroup];

IntegralReductionValue[expression_] := IntegralReductionValue[expression,<||>];
IntegralReductionRemainder[integral_] := IntegralReductionRemainder[integral,<||>];
$integralReductionWorkPath={};

integralReductionCheckFailure[name_String,value_,stage_String] := Module[{failure},
  failure=integralContextFieldFailure[name,value,stage];
  If[FailureQ[failure],Failure["IntegralReductionFailed",
    Join[<|"Method"->name|>,KeyDrop[failure[[2]],{"Field"}]]],None]
];

(* Existing representations own any nonstandard layout. A new module's local
   representation inherits provenance from its caller and needs no accessor. *)
integralReductionOrigin[data_Association] := Join[
  KeyTake[data,{"Sources","CalculationTarget","AnalyticContext"}],
  If[KeyExistsQ[data,"SourceBinding"],<|"Sources"->{data["SourceBinding"]}|>,<||>]];
integralReductionOrigin[_[_,data_Association]] := integralReductionOrigin[data];
integralReductionOrigin[IntegralReductionInput[_,origin_Association]] := origin;
integralReductionOrigin[_] := <||>;

(* Framework representation constructors consume provenance in their input
   records. A remainder may omit it or add analytic semantics via its wrapper;
   use the current inherited origin before entering such a constructor. *)
integralReductionAdapterInput[input_,origin_Association] := Module[{data,bound},
  If[!ContainsAll[Keys[origin],{"Sources","CalculationTarget","AnalyticContext"}] ||
      !MatchQ[origin["Sources"],{_Association}],
    Return[Failure["SingleIntegralReductionSourceRequired",<||>]]];
  data=Which[AssociationQ[input],input,
    MatchQ[input,_[_,_Association]],input[[2]],
    True,Return[Failure["IntegralRepresentationInputDataRequired",<||>]]];
  bound=Join[KeyDrop[data,"Sources"],KeyDrop[origin,"Sources"],
    <|"SourceBinding"->First[origin["Sources"]]|>];
  If[AssociationQ[input],bound,ReplacePart[input,2->bound]]
];

integralReductionMergeOrigins[origins:{__Association}] := Module[{targets,sources,context},
  If[!AllTrue[origins,ContainsAll[Keys[#],{"Sources","CalculationTarget","AnalyticContext"}]&],
    Return[Failure["IntegralReductionSourceContextRequired",<||>]]];
  targets=DeleteDuplicates[Lookup[origins,"CalculationTarget"]];
  sources=Flatten[Lookup[origins,"Sources"],1];
  If[Length[targets]=!=1 || !MatchQ[sources,{__Association}] ||
      !DuplicateFreeQ[Lookup[sources,"ID"]],
    Return[Failure["IntegralReductionSourceCollectionMismatch",<||>]]];
  context=bareMergeAnalyticContexts[Lookup[origins,"AnalyticContext"]];
  If[FailureQ[context],context,<|"Sources"->sources,"CalculationTarget"->First[targets],"AnalyticContext"->context|>]
];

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
    Return[If[FailureQ[updated],updated,integralEvaluateMethod[result[[1]],target,context,updated]]]];
  If[target===BareIntegralEvaluationIR,
    If[!MatchQ[result,IntegralReductionValue[_,_Association]],
      Return[Failure["IntegralReductionValueOrRemainderRequired",<|"Method"->name,"Actual"->Head[result]|>]]];
    Return[integralReductionAssemble[result,origin,name]]];
  integralReductionAssembleRepresentation[target,result,origin]
];

integralReductionWorkKey[IntegralReductionWork[_,_,_,key_]] := key;
integralReductionWorkSources[IntegralReductionWork[_,_,origin_Association,_]] := origin["Sources"];

integralPipelineContract[integralExecuteReduction,IntegralReductionWork,{target_Symbol}] :=
  {{IntegralReductionWork},target,1};
integralPipelineApply[integralExecuteReduction,work:IntegralReductionWork[name_String,prepared_,origin_Association,None],
    {target_Symbol},context_Association] := Module[{definition=$integralReductionModules[name],result,
      state=IntegralReductionCall[work,target]},
  If[AnyTrue[$integralReductionWorkPath,SameQ[#,state]&],
    Return[Failure["IntegralReductionCycle",<|"Stage"->"Evaluation","Method"->name|>]]];
  Block[{$integralReductionWorkPath=Append[$integralReductionWorkPath,state]},
  result=If[KeyExistsQ[definition,"Rule"],integralEvaluateReductionRule[prepared],definition["Evaluate"][prepared]];
  integralReductionFinish[result,target,context,origin,name]
  ]
];

integralPipelineContract[integralExecuteReductionGroup,List,{_Symbol,target_Symbol}] := {{List},target,2};
integralPipelineApply[integralExecuteReductionGroup,work:{__IntegralReductionWork},
    {evaluate_Symbol,target_Symbol},context_Association] := Module[{origin,result,
      state=IntegralReductionCall[work,target]},
  If[AnyTrue[$integralReductionWorkPath,SameQ[#,state]&],
    Return[Failure["IntegralReductionCycle",<|"Stage"->"Evaluation"|>]]];
  Block[{$integralReductionWorkPath=Append[$integralReductionWorkPath,state]},
  If[!SameQ@@(integralReductionWorkKey/@work) ||
      !AllTrue[work,$integralReductionModules[#[[1]]]["Evaluate"]===evaluate&],
    Return[Failure["IntegralReductionSummationContractMismatch",<||>]]];
  origin=integralReductionMergeOrigins[work[[All,3]]];If[FailureQ[origin],Return[origin]];
  result=evaluate[work[[All,2]]];
  integralReductionFinish[result,target,context,origin,StringRiffle[DeleteDuplicates[work[[All,1]]],"+"]]
  ]
];
