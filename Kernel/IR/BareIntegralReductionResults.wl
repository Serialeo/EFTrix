(* Accessors of the reduction stage. The stage is consumed as produced. *)
ClearAll[bareReductionSourceData,BareIntegralReductionOutcomes];

bareReductionSourceData[data_Association] := <|
  "InputIDs"->Lookup[data["SourceBindings"],"ID"],"SourceBindings"->data["SourceBindings"],
  "SourceTargets"->ConstantArray[data["CalculationTarget"],Length[data["SourceBindings"]]],
  "CalculationTarget"->data["CalculationTarget"]|>;
BareIntegralReductionOutcomes[BareIntegralReductionResult[data_Association]] :=
  Lookup[data,"Outcomes",Failure["IntegralReductionOutcomesRequired",<||>]];
BareIntegralReductionOutcomes[___] := Failure["BareIntegralReductionResultRequired",<||>];
