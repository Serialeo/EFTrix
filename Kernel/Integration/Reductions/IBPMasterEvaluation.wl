(* Master values of the IBP master combinations of integrals: a collection
   method (Integration/IBP/IntegralMasterEvaluation.wl); the values of the
   masters of one family are in Integration/IBP/MasterEvaluation.wl. *)
DefineIntegralReduction["IBPMasterEvaluation",<|
  "Input"->"MasterIntegralCombination","Priority"->50,
  "Context"-><|"IBPBackend"->kiraBackendValidation|>,
  "Prepare"->ibpIntegralMasterPrepare,
  "Collection"-><|"Prepare"->ibpIntegralMasterCollectionPrepare,
    "Evaluate"->ibpIntegralMasterCollectionEvaluate,"Advance"->ibpIntegralMasterCollectionAdvance,
    "ItemMembers"->ibpIntegralMasterItemMembers,
    "AssemblyData"->ibpIntegralMasterAssemblyData,
    "Assemble"->ibpIntegralMasterAssemble,"FailedItems"->"Route"|>|>];
