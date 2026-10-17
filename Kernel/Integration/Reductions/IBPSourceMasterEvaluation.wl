(* Source-router declaration; master values are in Integration/IBP/MasterEvaluation.wl. *)
DefineIntegralReduction["IBPSourceMasterEvaluation",<|
  "Input"->"MasterIntegralCombination","Priority"->50,
  "Context"-><|"IBPBackend"->kiraBackendValidation|>,
  "Prepare"->ibpSourceMasterEvaluationPrepare,
  "Collection"-><|"Prepare"->ibpSourceMasterCollectionPrepare,
    "Evaluate"->ibpSourceMasterCollectionEvaluate,"Advance"->ibpSourceMasterCollectionAdvance,
    "ItemMembers"->ibpSourceMasterItemMembers,
    "AssemblyData"->ibpSourceMasterAssemblyData,
    "Assemble"->ibpSourceMasterAssembleSource,"FailedItems"->"Route"|>|>];
