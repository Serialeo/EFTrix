(* Accessors of the reduction stage. The stage is consumed as produced. *)
ClearAll[bareReductionSourceData,BareIntegralReductionOutcomes,BareIntegralMasterCatalog];

bareReductionSourceData[data_Association] := <|
  "SourceBindings"->data["SourceBindings"],
  "RegulatorExpansion"->data["RegulatorExpansion"]|>;
BareIntegralReductionOutcomes[BareIntegralReductionResult[data_Association]] :=
  Lookup[data,"Outcomes",Failure["IntegralReductionOutcomesRequired",<||>]];
BareIntegralReductionOutcomes[___] := Failure["BareIntegralReductionResultRequired",<||>];

BareIntegralMasterCatalog[BareIntegralReductionResult[data_Association]] :=
  Lookup[data,"MasterCatalog",Failure["CompletedMasterReductionRequired",<||>]];
BareIntegralMasterCatalog[___] := Failure["BareIntegralReductionResultRequired",<||>];
