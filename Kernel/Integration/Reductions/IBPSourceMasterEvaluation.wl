(* Source-router declaration; analytic work is in AnalyticMasters/common/Assembly.wl. *)
DefineIntegralReduction["IBPSourceMasterEvaluation",<|
  "Input"->IBPMasterCombinationIR,"Priority"->50,
  "Prepare"->ibpSourceMasterEvaluationPrepare,"Evaluate"->ibpSourceMasterEvaluationEvaluate,
  "Collection"-><|"Prepare"->ibpSourceMasterCollectionPrepare,
    "Evaluate"->ibpSourceMasterCollectionEvaluate,"Continue"->ibpSourceMasterCollectionContinue,
    "AssemblyData"->ibpSourceMasterAssemblyData,
    "Assemble"->ibpSourceMasterAssembleSource|>|>];
