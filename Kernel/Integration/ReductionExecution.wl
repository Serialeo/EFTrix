(* Mathematical reduction execution: pipeline, scoped work, outcomes and task admission data. *)

(* Explicit operation pipelines *)
(* Explicit mathematical chains. Contracts are defined by the operation's
   implementation module; this executor knows no individual algorithm or representation. *)
ClearAll[integralPipelineRun,
  integralPipelineApply];
integralPipelineApply[operation_,input_,arguments_List,_Association] := Apply[operation,Prepend[arguments,input]];
integralPipelineRun[input_,steps_List,context_Association] := integralWithEvaluationScope[Module[
  {current=input,result,operation},
  Do[
    operation=steps[[i,1]];
    result=integralPipelineApply[operation,current,steps[[i,2]],context];
    If[FailureQ[result] || result===$Failed || result===$Aborted,
      Return[Failure["IntegralPipelineStageFailed",<|"StepIndex"->i,"Operation"->operation,
        "Cause"->result,"LastValidResult"->current,
        "ExecutedOperations"->Take[steps[[All,1]],i-1]|>],Module]];
    current=result,{i,Length[steps]}];
  current
]];

(* Scoped work and reduction execution *)
(* A mathematical module returns a value or the actual remaining integral.
   Result construction and scheduling stay at this boundary. Work records
   contain compact provenance, never a request context copy. *)
ClearAll[IntegralReductionValue,IntegralReductionRemainder,IntegralReductionMasterCombination,
  integralReductionOrigin,integralReductionAddContext,
  integralReductionFinish,integralReductionSelectRemainder,
  integralReductionRemainderOrigin,integralExecuteReduction];

IntegralReductionValue[expression_] := IntegralReductionValue[expression,<||>];
IntegralReductionRemainder[integral_] := IntegralReductionRemainder[integral,<||>];
IntegralReductionMasterCombination[combination_?(RecordQ["MasterIntegralCombination"])] :=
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

(* An integral carries its provenance in its own fields, an identified
   record in its data field. A new module's local representation inherits
   provenance from its caller and needs no accessor. *)
integralReductionOrigin[value_Association] := Which[
  RecordQ["IntegralReductionInput"][value],value["Origin"],
  Length[Replace[recordFieldsOf[value],None->{}]]===2 && AssociationQ[ObjectPart[value,2]],
    integralReductionOrigin[ObjectPart[value,2]],
  True,Join[KeyTake[value,{"Sources","AnalyticContext"}],
    If[!KeyExistsQ[value,"Sources"] && KeyExistsQ[value,"SourceBinding"],
      <|"Sources"->{value["SourceBinding"]}|>,<||>]]];
integralReductionOrigin[_] := <||>;

(* Plain data, as opposed to an identified record, is an integral. *)
ClearAll[integralPlainQ];
integralPlainQ[value_] := AssociationQ[value] && recordForm[value]===Association;

integralReductionAddContext[origin_Association,additions_Association] := Module[{context},
  If[additions===<||>,Return[origin]];
  context=Join[scalarAnalyticContext[],additions];
  context=mergeAnalyticContexts[{origin["AnalyticContext"],context}];
  Append[origin,"AnalyticContext"->context]
];

integralReductionRemainderOrigin[IntegralReductionRemainder[input_,additions_Association],origin_Association] :=
 Module[{local=integralReductionOrigin[input],updated},
  updated=If[KeyExistsQ[local,"AnalyticContext"],
    integralReductionAddContext[origin,local["AnalyticContext"]],origin];
  integralReductionAddContext[updated,additions]
];
(* With continued outcomes (the family stage), a proved transformation
   returned by preparation is admitted again as the source's next integral. *)
integralReductionSelectRemainder[remainder:IntegralReductionRemainder[input_,_Association],
    context_Association,origin_Association] := Module[{updated},
  updated=integralReductionRemainderOrigin[remainder,origin];
  integralAdmitSource[<|"Input"->input,"Origin"->updated|>,context]
];

(* A module's value, master combination or remainder is the outcome of its
   source. With continued outcomes a remainder is handed back to the
   collection controller as the source's next prepared operation, so all
   sources can reach a shared operation before it is executed. *)
integralReductionFinish[result_,context_Association,origin_Association,name_String] :=
 Module[{updated},
  If[FailureQ[result],Return[result]];
  If[result===$Failed || result===$Aborted,
    Return[Failure["IntegralReductionEvaluationFailed",<|"Method"->name,"Cause"->result|>]]];
  If[TrueQ[$integralReductionContinueOutcomes] && MatchQ[result,IntegralReductionRemainder[_,_Association]],
    updated=integralReductionRemainderOrigin[result,origin];
    Return[integralCollectionContinue[result[[1]],context,updated]]];
  integralReductionOutcome[result,origin,name]
];

integralPipelineApply[integralExecuteReduction,work_?(RecordQ["IntegralReductionWork"]),{},context_Association] :=
 Module[{name=work["Method"],definition,result,state=IntegralReductionCall[work]},
  definition=$integralReductionModules[name];
  If[AnyTrue[$integralReductionWorkPath,SameQ[#,state]&],
    Return[Failure["IntegralReductionCycle",<|"Stage"->"Evaluation","Method"->name|>]]];
  Block[{$integralReductionWorkPath=Append[$integralReductionWorkPath,state]},
  result=If[KeyExistsQ[definition,"PreparedRule"],integralEvaluateReductionRule[work["Prepared"]],
    definition["Evaluate"][work["Prepared"]]];
  integralReductionFinish[result,context,work["Origin"],name]
  ]
];

(* Returned mathematical outcomes *)
(* An explicit reduction request stops at a mathematical module's returned
   value, completed master combination or remaining integral. Runtime preparation and scheduler records do
   not cross this boundary. Continuing is a separate calculation request. *)
ClearAll[integralReductionOutcome,integralReductionOutcomePlan,
  integralEmitReductionOutcome];

integralReductionOutcome[IntegralReductionValue[expression_,additions_Association],origin_Association,name_String] :=
  <|"Method"->name,"Outcome"->Join[KeyTake[integralReductionAddContext[origin,additions],
    {"Sources","AnalyticContext"}],<|"Kind"->"Value","Expression"->expression|>]|>;
integralReductionOutcome[result_IntegralReductionRemainder,origin_Association,name_] := Module[{updated},
  updated=integralReductionRemainderOrigin[result,origin];
  <|"Method"->name,"Outcome"->Join[updated,<|"Kind"->"Remainder","Integral"->result[[1]]|>]|>
];

integralReductionOutcome[IntegralReductionMasterCombination[combination_?(RecordQ["MasterIntegralCombination"]),
    additions_Association],origin_Association,name_] := Module[{updated},
  updated=integralReductionAddContext[origin,additions];
  <|"Method"->name,"Outcome"->Join[updated,<|"Kind"->"MasterCombination","Combination"->combination|>]|>
];

(* Preparation may itself return a proved transformation. Emitting that
   already obtained integral is a pure operation, not a second evaluation. *)
integralReductionOutcomePlan[result_IntegralReductionRemainder,origin_Association,name_] :=
  <|"Input"->IntegralReductionEmission[result,origin,name],
    "Steps"->{IntegralPipelineStep[integralEmitReductionOutcome,{}]}|>;
integralPipelineApply[integralEmitReductionOutcome,
    IntegralReductionEmission[result_,origin_Association,name_],{},_Association] :=
  integralReductionOutcome[result,origin,name];

(* Mathematical task input and structural routing facts *)
(* 02 has already delivered complete mathematical integrals. Scheduling adds
   source identity alongside the mathematical data; it does not reinterpret it. *)
ClearAll[integralTaskInput];
integralTaskInput[task_?(RecordQ["MathematicalIntegral"]),binding_Association] :=
  Join[KeyDrop[task["Integral"],"Origin"],<|"SourceBinding"->binding|>];
integralReductionStructure[input_Association] /; recordForm[input]===Association := <|
  "CoordinateRoles"->If[input["Integration"]["Variables"]==={},{},{"VectorIntegration"}]|>;
