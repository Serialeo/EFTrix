(* Physical source production of stage 02: one cut is one item. Its
   realizations are assembled in order, scaleless terms and zero-bin
   subtractions are decided on each complete materialized integrand, and the
   phase-space integrands sharing one exact fixed context are summed. Each sum
   then crosses the single physical-to-mathematical boundary and becomes a
   MathematicalIntegral. Request scheduling belongs to Requests.wl. *)
ClearAll[bareSourcePrepareCut,bareSourceCutWork,barePrepareSourceRequest];

bareSourcePrepareCut[cut_CutGraphIR,shared_Association] := Module[
  {routing,measurement,kinematics,context,regions},
  routing=RouteCutGraphMomenta[cut,shared["SourceContract"]];If[FailureQ[routing],Return[routing]];
  measurement=CompileMeasurement[shared["Measurement"],cut,routing];
  If[FailureQ[measurement],Return[measurement]];
  kinematics=CompileCutStateKinematics[shared["CutStateKinematics"],cut,routing];
  If[FailureQ[kinematics],Return[kinematics]];
  context=PrepareBareIntegrandAssembly[shared["Problem"],cut,routing,measurement,kinematics,
    "CliffordBackend"->shared["CliffordBackend"]];
  If[FailureQ[context],Return[context]];
  regions=CutRegionContext[shared["Problem"],cut,routing];
  If[FailureQ[regions],regions,Append[context,"RegionContext"->regions]]
];

(* The item is the cut's integral tasks and its counted region decisions. A
   phase-space integrand is accumulated into the class of its exact fixed
   context under its realization number; classes keep the order of their
   first realization. An identically zero sum is not an integral. *)
bareSourceCutWork[cut_CutGraphIR,shared_Association] := Module[
  {context,groups=<||>,regions={},bare,materialized,region,separated,fixed,tasks},
  context=bareSourcePrepareCut[cut,shared];
  If[FailureQ[context],Return[Failure["BareAssemblyPrepareFailed",<|"Cause"->context|>]]];
  Do[
    bare=assemblyBareIntegrandAt[context["CutGraph"][[1]],context,i];
    materialized=If[FailureQ[bare],bare,rapidityMaterializeCutPhaseSpaceIntegrand[bare,shared["RapidityContext"]]];
    region=If[FailureQ[materialized],materialized,CutIntegrandRegionTerms[materialized,context["RegionContext"]]];
    separated=If[FailureQ[region],region,calculationSeparateCutPhaseSpace/@region["Integrands"]];
    If[!FreeQ[separated,_Failure|$Failed|$Aborted],Return[
      Failure["BareAssemblyRealizationFailed",<|"RealizationIndex"->i,"Cause"->separated|>],Module]];
    regions=Join[regions,region["Records"]];
    Do[fixed=calculationPhaseSpaceAggregationContext[source[[2]]]["Fixed"];
      groups[fixed]=calculationPhaseSpaceAccumulateMember[
        Lookup[groups,Key[fixed],<|"Fixed"->fixed,"Members"-><||>|>],i,
        calculationPhaseSpaceAggregationMember[source]],
      {source,Flatten[separated,1]}],
    {i,context["Shared"]["RealizationCount"]}];
  tasks=calculationPhaseSpaceCloseAggregate/@SortBy[Values[groups],Min[Keys[#["Members"]]]&];
  If[AnyTrue[tasks,FailureQ],Return[SelectFirst[tasks,FailureQ]]];
  tasks=integralTaskFromContract[#,shared["ProblemID"],shared["RequestContract"]]&/@tasks;
  If[AnyTrue[tasks,FailureQ],Return[SelectFirst[tasks,FailureQ]]];
  <|"Tasks"->Select[tasks,#[[2,"Expression"]]=!=0&],
    "Regions"->KeyValueMap[Append[#1,"Count"->#2]&,Counts[regions]]|>
];

barePrepareSourceRequest[result_GraphGenerationResult,cliffordBackend_] := Module[
  {data,problem,contract,cuts,rapidity},
  data=result[[1]];problem=data["Problem"];
  contract=KeyTake[problem[[2,"CalculationSpecification",2]],resolveCalculationRequiredRequestKeys[]];
  cuts=graphGenerationResolveCuts[result];
  rapidity=rapidityContext[problem[[2]]];
  <|"Cuts"->cuts,"SourceContext"-><|
    "RequestContract"->contract,"RapidityContext"->rapidity,"Problem"->problem,
    "SourceContract"->problem[[2,"SourceContract"]],"Measurement"->data["Measurement"],
    "CutStateKinematics"->data["CutStateKinematics"],"CliffordBackend"->cliffordBackend|>|>
];
