(* An explicit reduction request stops at a mathematical module's returned
   value, completed master combination or remaining integral. Runtime preparation and scheduler records do
   not cross this boundary. Continuing is a separate calculation request. *)
ClearAll[integralReductionOutcome,integralReductionOutcomePlan,
  integralEmitReductionOutcome,integralReductionOutcomeEvaluation];

integralReductionOutcome[result_IntegralReductionValue,origin_Association,name_String] := Module[{value},
  value=integralReductionAssemble[result,origin,name];If[FailureQ[value],Return[value]];
  IntegralReductionOutcome[name,Join[KeyTake[value[[2]],
    {"Sources","RegulatorExpansion","AnalyticContext","Expression","Expansion"}],<|"Kind"->"Value"|>]]
];
integralReductionOutcome[result_IntegralReductionRemainder,origin_Association,name_] := Module[{updated},
  updated=integralReductionRemainderOrigin[result,origin];If[FailureQ[updated],Return[updated]];
  IntegralReductionOutcome[name,Join[updated,<|"Kind"->"Remainder","Integral"->result[[1]]|>]]
];

integralReductionOutcome[IntegralReductionMasterCombination[combination_IBPMasterCombinationIR,
    additions_Association],origin_Association,name_] := Module[{updated},
  updated=integralReductionAddContext[origin,additions];If[FailureQ[updated],Return[updated]];
  IntegralReductionOutcome[name,Join[updated,<|"Kind"->"MasterCombination","Combination"->combination|>]]
];

(* Preparation may itself return a proved transformation. Emitting that
   already obtained integral is a pure operation, not a second evaluation. *)
integralReductionOutcomePlan[result_IntegralReductionRemainder,origin_Association,name_] :=
  <|"Input"->IntegralReductionEmission[result,origin,name],
    "Steps"->{IntegralPipelineStep[integralEmitReductionOutcome,{}]}|>;
integralPipelineContract[integralEmitReductionOutcome] = {{IntegralReductionEmission},IntegralReductionOutcome,0};
integralPipelineApply[integralEmitReductionOutcome,
    IntegralReductionEmission[result_,origin_Association,name_],{},_Association] :=
  integralReductionOutcome[result,origin,name];

integralReductionOutcomeEvaluation[IntegralReductionOutcome[name_String,data_Association]] /;
    Lookup[data,"Kind",None]==="Value" :=
  BareIntegralEvaluationIR[name,Join[KeyDrop[data,"Kind"],
    <|"EvaluationKind"->name|>]];
