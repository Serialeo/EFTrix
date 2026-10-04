(* Source-router declaration; analytic work is in AnalyticMasters/common/Assembly.wl. *)
DefineIntegralReduction["IBPSourceMasterEvaluation",<|
  "Input"->IBPMasterCombinationIR,"Priority"->50,
  "Context"-><|"AnalyticBackend"->wolframAnalyticBackendValidation|>,
  "Prepare"->ibpSourceMasterEvaluationPrepare,"Evaluate"->ibpSourceMasterEvaluationEvaluate,
  "Collection"-><|"Prepare"->ibpSourceMasterCollectionPrepare,
    "Evaluate"->ibpSourceMasterCollectionEvaluate,"Advance"->ibpSourceMasterCollectionAdvance,
    "ItemMembers"->ibpSourceMasterItemMembers,
    "AssemblyData"->ibpSourceMasterAssemblyData,
    "Assemble"->ibpSourceMasterAssembleSource,"FailedItems"->"Route"|>|>];
