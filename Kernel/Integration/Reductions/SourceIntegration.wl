(* Source-router declaration; implementation is in SourceIntegrals. *)
DefineIntegralReduction["SourceIntegration", <|
  "Context" -> <|"AnalyticBackend" -> wolframAnalyticBackendValidation|>,
  "Priority" -> 15,
  "Prepare" -> sourceIntegrationPrepare,
  "Evaluate" -> sourceIntegrationEvaluate,
  "Collection" -> <|"Prepare"->sourceIntegrationCollectionPrepare,
    "Evaluate"->sourceIntegrationCollectionEvaluate,"AssemblyData"->sourceIntegrationAssemblyData,
    "Assemble"->sourceIntegrationAssemble|>
|>];
