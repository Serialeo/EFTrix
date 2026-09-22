(* Physical source production: consume completed graph generation, construct
   prepared cuts, then materialize and aggregate their mathematical tasks.
   Request scheduling and final return policy belong to Requests.wl. *)
ClearAll[bareSourcePrepareCut,bareSourceWork,barePrepareSourceRequest,
  bareReleaseSourceContexts,bareSourcePackRealization,$bareSourceContexts,$bareSourceAggregationContexts,$bareSourceShared];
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
   proofs. The controller interns exact expression keys in an Association. *)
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

(* The registry belongs only to this invocation's owned kernels (or a local
   Block). A cut context is installed once per worker source-residency segment,
   not once per choice. Mathematical work releases all physical context; the
   controller invalidates local references and reinstalls source data on demand. *)
bareSourceWork[packet_Association] := Module[
  {stage=packet["Stage"],cutIndex=packet["CutIndex"],value,bare,materialized,context,aggregated},
  If[KeyExistsQ[packet,"Shared"],$bareSourceShared=packet["Shared"]];
  KeyDropFrom[$bareSourceContexts,Lookup[packet,"ReleaseContexts",{}]];
  KeyDropFrom[$bareSourceAggregationContexts,Lookup[packet,"ReleaseContexts",{}]];
  If[KeyExistsQ[packet,"Context"],AssociateTo[$bareSourceContexts,cutIndex->packet["Context"]]];
  value=Switch[stage,
    "Prepare",
      context=bareSourcePrepareCut[packet["Cut"],$bareSourceShared];
      If[!FailureQ[context],AssociateTo[$bareSourceContexts,cutIndex->context]];context,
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
      value=calculationReduceCutPhaseSpace[materialized];
      materialized=.;
      If[FailureQ[value],Return[value]];
      bareSourcePackRealization[cutIndex,value],
    "Aggregate",
      aggregated=calculationPhaseSpaceCloseAggregate/@packet["Groups"];
      If[AnyTrue[aggregated,FailureQ],Return[Failure["BareSourceAggregationFailed",<|"Cause"->aggregated|>]]];
      value=integralTaskFromContract[#,$bareSourceShared["ProblemID"],$bareSourceShared["RequestContract"]]&/@aggregated;
      aggregated=.;value,
    _,Failure["UnknownBareSourceWorkStage",<|"Stage"->stage|>]
  ];
  value
];

bareReleaseSourceContexts[] := (
  $bareSourceContexts=<||>;$bareSourceAggregationContexts=<||>;$bareSourceShared=<||>;Null
);

barePrepareSourceRequest[result_GraphGenerationResult,cliffordBackend_] := Module[
  {validated,data,problem,contract,cuts,rapidity},
  validated=ValidateGraphGenerationResult[result];If[FailureQ[validated],Return[validated]];
  data=result[[1]];problem=data["Problem"];
  contract=KeyTake[problem[[2,"CalculationSpecification",2]],resolveCalculationRequiredRequestKeys[]];
  If[contract["TargetStage"]=!="Bare" || contract["Renormalization"]=!=None,
    Return[Failure["BareRequestWithoutCountertermsRequired",<||>]]];
  cuts=data["CutGraphs"];
  rapidity=rapidityContext[problem[[2]]];If[FailureQ[rapidity],Return[rapidity]];
  <|"Cuts"->cuts,"SourceContext"-><|
    "RequestContract"->contract,"RapidityContext"->rapidity,"Problem"->problem,
    "SourceContract"->problem[[2,"SourceContract"]],"Measurement"->data["Measurement"],
    "CutStateKinematics"->data["CutStateKinematics"],"CliffordBackend"->cliffordBackend|>|>
];
