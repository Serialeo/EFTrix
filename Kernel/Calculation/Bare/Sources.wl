(* Physical source production: consume completed graph generation, construct
   prepared cuts, then materialize and aggregate their mathematical tasks.
   Request scheduling and final return policy belong to Requests.wl. *)
ClearAll[bareSourcePrepareCut,bareSourceInstallCut,bareSourceWork,bareSourceCutWork,barePrepareSourceRequest,
  bareReleaseCutContexts,bareReleaseSourceContexts,bareSourcePackRealization,
  $bareSourceContexts,$bareSourceAggregationContexts,$bareSourceShared];
$bareSourceContexts=<||>;
$bareSourceAggregationContexts=<||>;
$bareSourceShared=<||>;

bareSourcePrepareCut[cut_CutGraphIR,shared_Association] := Module[
  {routing,measurement,kinematics,context,regions},
  routing=RouteCutGraphMomenta[cut,shared["SourceContract"]];If[FailureQ[routing],Return[routing]];
  measurement=CompileMeasurement[shared["Measurement"],cut,routing,shared["Problem"]];
  If[FailureQ[measurement],Return[measurement]];
  kinematics=CompileCutStateKinematics[shared["CutStateKinematics"],cut,routing];
  If[FailureQ[kinematics],Return[kinematics]];
  context=PrepareBareIntegrandAssembly[shared["Problem"],cut,routing,measurement,kinematics,
    "CliffordBackend"->shared["CliffordBackend"]];
  If[FailureQ[context],Return[context]];
  regions=CutRegionContext[shared["Problem"],cut,routing];
  If[FailureQ[regions],regions,Append[KeyDrop[context,"Problem"],"RegionContext"->regions]]
];

(* A worker sends each exact fixed context once per cut. Local context numbers
   are scoped to that worker and cut; they are never mathematical equality
   checks. The controller interns exact expression keys in an Association. *)
bareSourcePackRealization[cutIndex_,source_OnShellPhaseSpaceIR] := Module[
  {fixed,member,contexts,index,key,packet,context},
  member=calculationPhaseSpaceAggregationMember[source];
  context=calculationPhaseSpaceAggregationContext[source[[2]]];
  fixed=context["Fixed"];
  contexts=Lookup[$bareSourceAggregationContexts,cutIndex,<||>];
  key=bareAggregationDomain[fixed];
  index=Lookup[contexts,key,None];
  packet=<|"Member"->member|>;
  If[index===None,
    index=Length[contexts]+1;
    AssociateTo[contexts,key->index];
    AssociateTo[$bareSourceAggregationContexts,cutIndex->contexts];
    packet=Join[packet,context]];
  Join[packet,<|"ContextIndex"->index|>]
];

(* A worker prepares a cut context from the cut itself; preparation is cheap
   compared with shipping the prepared context across the link. *)
bareSourceInstallCut[cutIndex_,cut_CutGraphIR] := Module[{context},
  context=bareSourcePrepareCut[cut,$bareSourceShared];
  If[!FailureQ[context],AssociateTo[$bareSourceContexts,cutIndex->context]];
  context
];

(* The registry belongs only to this invocation's owned kernels (or a local
   Block). The request-wide shared data is installed once per worker; a cut
   context is prepared on the worker once per source-residency segment, not
   once per choice. Mathematical work releases cut contexts only; the controller
   invalidates local references and resends the cut on demand. *)
bareSourceWork[packet_Association] := Module[
  {stage=packet["Stage"],cutIndex=packet["CutIndex"],value,bare,materialized,regions,context,aggregated},
  If[KeyExistsQ[packet,"Shared"],$bareSourceShared=packet["Shared"]];
  KeyDropFrom[$bareSourceContexts,Lookup[packet,"ReleaseContexts",{}]];
  KeyDropFrom[$bareSourceAggregationContexts,Lookup[packet,"ReleaseContexts",{}]];
  If[KeyExistsQ[packet,"Cut"] && !KeyExistsQ[$bareSourceContexts,cutIndex],
    context=bareSourceInstallCut[cutIndex,packet["Cut"]];
    If[FailureQ[context],Return[context]]];
  value=Switch[stage,
    "Prepare",
      <|"RealizationCount"->$bareSourceContexts[cutIndex]["Shared"]["RealizationCount"]|>,
    "Realization",
      context=Join[$bareSourceContexts[cutIndex],<|"Problem"->$bareSourceShared["Problem"]|>];
      bare=assemblyBareIntegrandAt[context["CutGraph"][[1]],context,packet["RealizationIndex"]];
      If[FailureQ[bare],Return[bare]];
      materialized=rapidityMaterializeCutPhaseSpaceIntegrand[
        bare,
        $bareSourceShared["RapidityContext"]
      ];
      bare=.;
      If[FailureQ[materialized],Return[materialized]];
      (* Scaleless integrands and the zero-bin subtractions are decided on the
         complete materialized integrand, before any phase-space step. *)
      regions=CutIntegrandRegionTerms[materialized,context["RegionContext"]];
      materialized=.;
      If[FailureQ[regions],Return[regions]];
      value=calculationSeparateCutPhaseSpace/@regions["Integrands"];
      If[AnyTrue[value,FailureQ],Return[SelectFirst[value,FailureQ]]];
      <|"Members"->(bareSourcePackRealization[cutIndex,#]&/@Flatten[value,1]),"Regions"->regions["Records"]|>,
    "Aggregate",
      aggregated=calculationPhaseSpaceCloseAggregate/@packet["Groups"];
      If[AnyTrue[aggregated,FailureQ],Return[SelectFirst[aggregated,FailureQ]]];
      value=integralTaskFromContract[#,$bareSourceShared["ProblemID"],$bareSourceShared["RequestContract"]]&/@aggregated;
      aggregated=.;
      (* An identically zero integrand is not an integral: no task is emitted. *)
      Select[value,FailureQ[#] || #[[2,"Expression"]]=!=IRScalar[0]&]
  ];
  value
];

bareReleaseCutContexts[] := (
  $bareSourceContexts=<||>;$bareSourceAggregationContexts=<||>;Null
);
bareReleaseSourceContexts[] := (bareReleaseCutContexts[];$bareSourceShared=<||>;Null);

(* A cut is one independent source-assembly item. Its realizations share
   their fixed contexts in this worker and accumulate in the original order.
   The item is its integral tasks and the counted region decisions. *)
bareSourceCutWork[cut_CutGraphIR,shared_Association] := Block[
  {$bareSourceContexts=<||>,$bareSourceAggregationContexts=<||>,$bareSourceShared=shared},
  Module[{prepared,value,groups=<||>,index,packet,i,regions={},tasks},
    prepared=bareSourceWork[<|"Stage"->"Prepare","CutIndex"->1,"Cut"->cut|>];
    If[!FreeQ[prepared,_Failure|$Failed|$Aborted],Return[
      Failure["BareAssemblyPrepareFailed",<|"Cause"->prepared|>]]];
    Do[value=bareSourceWork[<|"Stage"->"Realization","CutIndex"->1,"RealizationIndex"->i|>];
      If[!FreeQ[value,_Failure|$Failed|$Aborted],Return[
        Failure["BareAssemblyRealizationFailed",<|"RealizationIndex"->i,"Cause"->value|>],Module]];
      regions=Join[regions,value["Regions"]];
      Do[index=packet["ContextIndex"];
        If[KeyExistsQ[packet,"Fixed"],AssociateTo[groups,index-><|"Fixed"->packet["Fixed"],"Members"-><||>|>]];
        groups[index]=calculationPhaseSpaceAccumulateMember[groups[index],i,packet["Member"]],
        {packet,value["Members"]}],{i,prepared["RealizationCount"]}];
    tasks=bareSourceWork[<|"Stage"->"Aggregate","CutIndex"->1,
      "Groups"->SortBy[Values[groups],Min[Keys[#["Members"]]]&]|>];
    If[FailureQ[tasks],tasks,
      <|"Tasks"->tasks,"Regions"->KeyValueMap[Append[#1,"Count"->#2]&,Counts[regions]]|>]
  ]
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
