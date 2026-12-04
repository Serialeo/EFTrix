(* Mathematical reduction execution: pipeline, scoped work, outcomes and task admission data. *)

(* Explicit operation pipelines *)
(* Explicit mathematical chains. Contracts are defined by the operation's
   implementation module; each step is {operation, arguments}, with the
   preceding result prepended to arguments. This executor knows no individual
   algorithm or representation. *)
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

IntegralReductionValue[expression_,additions_Association:<||>,functions_Association:<||>] :=
  <|"Value"->expression,"Functions"->functions,"AnalyticContextAdditions"->additions|>;
IntegralReductionRemainder[integral_,additions_Association:<||>] :=
  <|"RemainingIntegral"->integral,"AnalyticContextAdditions"->additions|>;
IntegralReductionMasterCombination[combination_?(RecordQ["MasterIntegralCombination"]),additions_Association:<||>] :=
  <|"MasterCombination"->combination,"AnalyticContextAdditions"->additions|>;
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
  True,Join[KeyTake[value,{"IntegralBindings","AnalyticContext"}],
    If[!KeyExistsQ[value,"IntegralBindings"] && KeyExistsQ[value,"IntegralBinding"],
      <|"IntegralBindings"->{value["IntegralBinding"]}|>,<||>]]];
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

integralReductionRemainderOrigin[remainder_?(RecordQ["IntegralReductionRemainder"]),origin_Association] :=
 Module[{local=integralReductionOrigin[remainder["RemainingIntegral"]],updated},
  updated=If[KeyExistsQ[local,"AnalyticContext"],
    integralReductionAddContext[origin,local["AnalyticContext"]],origin];
  integralReductionAddContext[updated,remainder["AnalyticContextAdditions"]]
];
(* With continued outcomes (the family stage), a proved transformation
   returned by preparation is admitted again as the integral's next form. *)
integralReductionSelectRemainder[remainder_?(RecordQ["IntegralReductionRemainder"]),
    context_Association,origin_Association] := Module[{updated},
  updated=integralReductionRemainderOrigin[remainder,origin];
  integralAdmitInput[<|"Input"->remainder["RemainingIntegral"],"Origin"->updated|>,context]
];

(* A module's value, master combination or remainder is the outcome of its
   integral. With continued outcomes a remainder is handed back to the
   collection controller as the integral's next prepared operation, so all
   integrals can reach a shared operation before it is executed. *)
integralReductionFinish[result_,context_Association,origin_Association,name_String] :=
 Module[{updated},
  If[FailureQ[result],Return[result]];
  If[result===$Failed || result===$Aborted,
    Return[Failure["IntegralReductionEvaluationFailed",<|"Method"->name,"Cause"->result|>]]];
  If[TrueQ[$integralReductionContinueOutcomes] && RecordQ["IntegralReductionRemainder"][result],
    updated=integralReductionRemainderOrigin[result,origin];
    Return[integralCollectionContinue[result["RemainingIntegral"],context,updated]]];
  integralReductionOutcome[result,origin,name]
];

integralPipelineApply[integralExecuteReduction,work_?(RecordQ["IntegralReductionWork"]),{},context_Association] :=
 Module[{name=work["Method"],definition,result},
  definition=$integralReductionModules[name];
  If[AnyTrue[$integralReductionWorkPath,SameQ[#,work]&],
    Return[Failure["IntegralReductionCycle",<|"Stage"->"Evaluation","Method"->name|>]]];
  Block[{$integralReductionWorkPath=Append[$integralReductionWorkPath,work]},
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

integralReductionOutcome[result_?(RecordQ["IntegralReductionValue"]),origin_Association,name_String] :=
  <|"Method"->name,"Outcome"->Join[KeyTake[integralReductionAddContext[origin,result["AnalyticContextAdditions"]],
    {"IntegralBindings","AnalyticContext"}],<|"Kind"->"Value","Expression"->result["Value"],"Functions"->result["Functions"]|>]|>;
integralReductionOutcome[result_?(RecordQ["IntegralReductionRemainder"]),origin_Association,name_] := Module[{updated},
  updated=integralReductionRemainderOrigin[result,origin];
  <|"Method"->name,"Outcome"->Join[updated,<|"Kind"->"Remainder","Integral"->result["RemainingIntegral"]|>]|>
];

integralReductionOutcome[result_?(RecordQ["IntegralReductionMasterCombination"]),origin_Association,name_] := Module[{updated},
  updated=integralReductionAddContext[origin,result["AnalyticContextAdditions"]];
  <|"Method"->name,"Outcome"->Join[updated,<|"Kind"->"MasterCombination","Combination"->result["MasterCombination"]|>]|>
];

(* Preparation may itself return a proved transformation. Emitting that
   already obtained integral is a pure operation, not a second evaluation. *)
integralReductionOutcomePlan[result_?(RecordQ["IntegralReductionRemainder"]),origin_Association,name_] :=
  <|"Input"-><|"Result"->result,"Origin"->origin,"Method"->name|>,
    "Steps"->{{integralEmitReductionOutcome,{}}}|>;
integralPipelineApply[integralEmitReductionOutcome,
    KeyValuePattern[{"Result"->result_,"Origin"->origin_Association,"Method"->name_}],{},_Association] :=
  integralReductionOutcome[result,origin,name];

(* Execution input and structural routing facts *)
(* 02 has already delivered complete mathematical integrals. An execution
   input is the data of one integral with its integral binding beside it; the
   mathematical data is not reinterpreted. *)
ClearAll[integralInput];
integralInput[integral_?(RecordQ["MathematicalIntegral"]),binding_Association] :=
  Join[KeyDrop[integral["Integral"],"Origin"],<|"IntegralBinding"->binding|>];
integralReductionStructure[input_Association] /; recordForm[input]===Association := <|
  "CoordinateRoles"->If[input["Integration"]["Variables"]==={},{},{"VectorIntegration"}]|>;
