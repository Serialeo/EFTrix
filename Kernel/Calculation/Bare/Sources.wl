(* Physical source production: consume completed graph generation, construct
   prepared cuts, then materialize and aggregate their mathematical tasks.
   Request scheduling and final return policy belong to Requests.wl. *)
ClearAll[bareSourcePrepareCut,bareSourceInstallCut,bareSourceWork,barePrepareSourceRequest,
  bareReleaseCutContexts,bareReleaseSourceContexts,bareSourcePackRealization,
  $bareSourceContexts,$bareSourceAggregationContexts,$bareSourceShared];
$bareSourceContexts=<||>;
$bareSourceAggregationContexts=<||>;
$bareSourceShared=<||>;

bareSourcePrepareCut[cut_CutGraphIR,shared_Association] := Module[
  {routing,measurement,kinematics,context},
  routing=RouteCutGraphMomenta[cut,shared["SourceContract"]];If[FailureQ[routing],Return[routing]];
  measurement=CompileMeasurement[shared["Measurement"],cut,routing];If[FailureQ[measurement],Return[measurement]];
  kinematics=CompileCutStateKinematics[shared["CutStateKinematics"],cut,routing];
  If[FailureQ[kinematics],Return[kinematics]];
  context=PrepareBareIntegrandAssembly[shared["Problem"],cut,routing,measurement,kinematics,
    "CliffordBackend"->shared["CliffordBackend"]];
  If[FailureQ[context],context,KeyDrop[context[[1]],"Problem"]]
];

(* A worker sends each exact fixed context once per cut. Local context numbers
   are scoped to that worker and cut; they are never mathematical equality
   checks. The controller interns exact expression keys in an Association. *)
bareSourcePackRealization[cutIndex_,source_OnShellPhaseSpaceIR] := Module[
  {fixed,member,contexts,index,key,packet,context},
  member=calculationPhaseSpaceAggregationMember[source];
  If[FailureQ[member],Return[member]];
  context=calculationPhaseSpaceAggregationContext[source[[2]]];
  If[FailureQ[context],Return[context]];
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
  {stage=packet["Stage"],cutIndex=packet["CutIndex"],value,bare,materialized,context,aggregated},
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
      If[!KeyExistsQ[$bareSourceContexts,cutIndex],Return[Failure["BareSourceContextNotInstalled",<||>]]];
      context=Join[$bareSourceContexts[cutIndex],<|"Problem"->$bareSourceShared["Problem"]|>];
      bare=assemblyBareIntegrandAt[context["CutGraph"][[1]],context,packet["RealizationIndex"]];
      If[FailureQ[bare],Return[bare]];
      materialized=rapidityMaterializeCutPhaseSpaceIntegrand[
        bare,
        $bareSourceShared["RapidityContext"]
      ];
      bare=.;
      If[FailureQ[materialized],Return[materialized]];
      value=calculationSeparateCutPhaseSpace[materialized];
      materialized=.;
      If[FailureQ[value],Return[value]];
      value=bareSourcePackRealization[cutIndex,#]&/@value;
      If[AnyTrue[value,FailureQ],SelectFirst[value,FailureQ],value],
    "Aggregate",
      aggregated=calculationPhaseSpaceCloseAggregate/@packet["Groups"];
      If[AnyTrue[aggregated,FailureQ],Return[Failure["BareSourceAggregationFailed",<|"Cause"->aggregated|>]]];
      value=integralTaskFromContract[#,$bareSourceShared["ProblemID"],$bareSourceShared["RequestContract"]]&/@aggregated;
      aggregated=.;value,
    _,Failure["UnknownBareSourceWorkStage",<|"Stage"->stage|>]
  ];
  value
];

bareReleaseCutContexts[] := (
  $bareSourceContexts=<||>;$bareSourceAggregationContexts=<||>;Null
);
bareReleaseSourceContexts[] := (bareReleaseCutContexts[];$bareSourceShared=<||>;Null);

barePrepareSourceRequest[result_GraphGenerationResult,cliffordBackend_] := Module[
  {data,problem,contract,cuts,rapidity},
  data=result[[1]];problem=data["Problem"];
  contract=KeyTake[problem[[2,"CalculationSpecification",2]],resolveCalculationRequiredRequestKeys[]];
  If[contract["TargetStage"]=!="Bare" || contract["Renormalization"]=!=None,
    Return[Failure["BareRequestWithoutCountertermsRequired",<||>]]];
  cuts=graphGenerationResolveCuts[result];
  rapidity=rapidityContext[problem[[2]]];If[FailureQ[rapidity],Return[rapidity]];
  <|"Cuts"->cuts,"SourceContext"-><|
    "RequestContract"->contract,"RapidityContext"->rapidity,"Problem"->problem,
    "SourceContract"->problem[[2,"SourceContract"]],"Measurement"->data["Measurement"],
    "CutStateKinematics"->data["CutStateKinematics"],"CliffordBackend"->cliffordBackend|>|>
];
