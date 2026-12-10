(* Stage-02 integral assembly: cut preparation, the integrals I_k and the closed assembly result. *)

(* Integral bindings *)
(* The bindings of the assembled integrals, which name the integrals I_k in
   every later stage. *)
ClearAll[bareIntegralBindings];

bareIntegralBindings[integrals_List] := <|"ID"->ObjectPart[#, 1]|>&/@integrals;

(* Cut preparation and integral production *)
(* Integral production of stage 02: one cut is one item. Its
   realizations are assembled in order, scaleless terms and zero-bin
   subtractions are decided on each complete materialized integrand, and the
   phase-space integrands sharing one exact fixed context are summed. Each sum
   then crosses the single physical-to-mathematical boundary and becomes a
   MathematicalIntegral. Request scheduling belongs to Requests.wl. *)
ClearAll[bareAssemblyPrepareCut,bareAssemblyPureColorTermsQ,bareAssemblyVanishingMatrixQ,bareAssembleCut,bareAssemblyInput];

bareAssemblyPureColorTermsQ[colorTerms_List] := AllTrue[colorTerms, Function[term,
  AllTrue[Lookup[term, "Lines", {}], Function[line,
    With[{indices = Lookup[line, "LineIndices", {}]},
      ListQ[indices] && Length[indices] === 2 &&
        AllTrue[indices, RecordQ["Index"][#] && algebraSpaceKind[ObjectPart[#, 2]] === "LieColor" &]]]]]];
bareAssemblyPureColorTermsQ[_] := False;

(* A scalar measurement leaves the fixed polarization sums of the cut intact.
   Pure Lie-color insertions only replace color identities and preserve all
   Lorentz polarization projectors. A source contraction can still fail to
   bind an open index. Resolve each distinct source assignment before closing
   a vanishing cut; on failure the ordinary realization path reports the
   offending combination. *)
bareAssemblyVanishingMatrixQ[context_Association, rapidityContext_Association : <|"Binding" -> None|>] := Module[
  {matrix=context["Shared"],groups,sources,assignments,contractions},
  If[!TrueQ[matrix["MatrixElementReusableQ"]] ||
      (matrix["ColorTerms"] =!= None &&
        !(bareAssemblyPureColorTermsQ[matrix["ColorTerms"]] &&
          FreeQ[Lookup[matrix, "ColorTermKernels", None], _Failure])) ||
      (CutMeasurePhaseSpaceFactors[matrix["CutMeasureData"]] =!= {} &&
        Lookup[rapidityContext, "Binding", None] === None), Return[False]];
  groups=matrix["RealizationGroups"];
  sources=Select[groups,#["Kind"]==="SourceVertex"&];
  assignments=DeleteDuplicates[KeyTake[#,{"Kind","Branch","SourceVertexID"}] & /@ #["Choices"]] & /@ sources;
  contractions=assemblySourceContraction[context["Problem"]["Declarations"],<|"SelectedSlotData"->#|>] & /@
    Tuples[assignments];
  FreeQ[contractions,_Failure] &&
    If[CutMeasurePhaseSpaceFactors[matrix["CutMeasureData"]] === {} || matrix["ColorTerms"] =!= None,
      lorentzReferenceAnnihilatesFamilyQ,
      lorentzNullReferencePairAnnihilatesFamilyQ][matrix["CutKernels"],
        Lookup[#["Choices"],"Expression"] & /@ groups,contractions]
];

bareAssemblyPrepareCut[cut_?(RecordQ["CutGraph"]),shared_Association] := Module[
  {routing,measurement,kinematics,context,regions},
  routing=RouteCutGraphMomenta[cut,shared["SourceContract"]];If[FailureQ[routing],Return[routing]];
  measurement=measurementCompileForCut[shared["Measurement"],cut,routing,regionDirectionWeights[shared["Problem"]]];
  If[FailureQ[measurement],Return[measurement]];
  If[measurement["CompiledMeasurement"]["Expression"] === 0, Return[None]];
  kinematics=CompileCutStateKinematics[shared["CutStateKinematics"],cut,routing];
  If[FailureQ[kinematics],Return[kinematics]];
  context=PrepareBareIntegrandAssembly[shared["Problem"],cut,routing,measurement,kinematics,
    "CliffordBackend"->shared["CliffordBackend"]];
  If[FailureQ[context],Return[context]];
  regions=regionCutContext[shared["Problem"],cut,routing];
  If[FailureQ[regions],Return[regions]];
  If[bareAssemblyVanishingMatrixQ[context, Lookup[shared, "RapidityContext", <|"Binding" -> None|>]],Return[None]];
  Append[context,"RegionContext"->regions]
];

(* The item is the cut's integral tasks and its counted region decisions. A
   phase-space integrand is accumulated into the class of its exact fixed
   context under its realization number; classes keep the order of their
   first realization. An identically zero sum is not an integral. *)
bareAssembleCut[cut_?(RecordQ["CutGraph"]),shared_Association] := Module[
  {context,groups=<||>,regions={},bare,materialized,region,separated,fixed,tasks},
  context=bareAssemblyPrepareCut[cut,shared];
  If[FailureQ[context],Return[Failure["BareAssemblyPrepareFailed",<|"Cause"->context|>]]];
  If[context === None, Return[<|"Integrals" -> {}, "RegionDecisions" -> {}|>]];
  Block[{$algebraComponentReductionCache = <||>},
    Do[
      bare=assemblyBareIntegrandAt[ObjectPart[context["CutGraph"], 1],context,i];
      materialized=If[FailureQ[bare],bare,rapidityMaterializeCutPhaseSpaceIntegrand[bare,shared["RapidityContext"]]];
      region=If[FailureQ[materialized],materialized,regionIntegrandTerms[materialized,context["RegionContext"]]];
      separated=If[FailureQ[region],region,calculationSeparateCutPhaseSpace/@region["Integrands"]];
      If[FailureQ[separated] || AnyTrue[separated,FailureQ],Return[
        Failure["BareAssemblyRealizationFailed",<|"RealizationIndex"->i,"Cause"->separated|>],Module]];
      regions=Join[regions,region["Records"]];
      Do[fixed=calculationPhaseSpaceAggregationContext[ObjectPart[phaseSpace, 2]]["Fixed"];
        groups[fixed]=calculationPhaseSpaceAccumulateMember[
          Lookup[groups,Key[fixed],<|"Fixed"->fixed,"Members"-><||>|>],i,
          calculationPhaseSpaceAggregationMember[phaseSpace]],
        {phaseSpace,Flatten[separated,1]}],
      {i,context["Shared"]["RealizationCount"]}]
  ];
  tasks=calculationPhaseSpaceCloseAggregate/@SortBy[Values[groups],Min[Keys[#["Members"]]]&];
  If[AnyTrue[tasks,FailureQ],Return[SelectFirst[tasks,FailureQ]]];
  tasks=physicalCompileIntegral[ObjectPart[#, 2],shared["ValidatedRequest"]]&/@tasks;
  If[AnyTrue[tasks,FailureQ],Return[SelectFirst[tasks,FailureQ]]];
  (* The nonzero integrals of a cut are numbered after its forward graph and
     cut, as in the reports. *)
  <|"Integrals"->MapIndexed[<|"IntegralID"->Join[{"MathematicalIntegral"},
      Lookup[shared["CutLabels"],Key[ObjectPart[cut, 1]]],#2],"Integral"->#1|>&,
      Select[tasks,#["Expression"]=!=0&]],
    "RegionDecisions"->KeyValueMap[Append[#1,"Count"->#2]&,Counts[regions]]|>
];

(* Each cut graph is labelled {forward graph number, cut number}: forward
   graphs in their stage-01 order, cuts in order within their forward graph,
   as in the reports. *)
ClearAll[bareCutLabels];
bareCutLabels[graphs_?(RecordQ["GraphStage"])] := Module[{numbers,counts=<||>},
  numbers=AssociationThread[ObjectPart[#, 1]&/@graphs["ForwardGraphs"],Range[Length[graphs["ForwardGraphs"]]]];
  Association[Map[Function[cut,With[{n=numbers[ObjectPart[cut, 1, 1]]},
    AssociateTo[counts,n->Lookup[counts,n,0]+1];ObjectPart[cut, 1]->{n,counts[n]}]],graphs["CutGraphs"]]]];

bareAssemblyInput[result_?(RecordQ["GraphStage"]),cliffordBackend_] := Module[
  {data,problem,validatedRequest,cuts,rapidity},
  data=result;problem=graphGenerationProblem[result];
  validatedRequest=KeyTake[ObjectPart[problem, 2, "CalculationSpecification", 2],resolveCalculationRequiredRequestKeys[]];
  cuts=graphGenerationResolveCuts[result];
  rapidity=rapidityContext[ObjectPart[problem, 2]];
  <|"Cuts"->cuts,"AssemblyContext"-><|
    "ValidatedRequest"->validatedRequest,"CutLabels"->bareCutLabels[result],"RapidityContext"->rapidity,"Problem"->problem,
    "SourceContract"->ObjectPart[problem, 2, "SourceContract"],"Measurement"->data["Measurement"],
    "CutStateKinematics"->data["CutStateKinematics"],"CliffordBackend"->cliffordBackend|>|>
];

(* Completed assembly-stage result *)
(* Construct the stage only after the assembly queue has closed every cut.
   Keep each topology once; formulas remain owned by the integral tasks.
   Each cut carries the counted region decisions of its integrands. *)
(* A resolved ordered-limit step in ordinary mathematics. *)
ClearAll[bareOrderedLimitLower];
bareOrderedLimitLower[step_Association] := Join[KeyTake[step,{"Operation"}],
  Map[physicalScalarLower,KeyTake[step,{"Parameter","Point","Relation"}]],
  If[KeyExistsQ[step,"Coordinate"],<|"Coordinate"->physicalScalarLower[ScalarParameterExpression[step["Coordinate"]]]|>,<||>],
  KeyTake[step,{"Order"}]];

ClearAll[bareIntegralAssemblyResult];
bareIntegralAssemblyResult[graphs_?(RecordQ["GraphStage"]),cuts_List,completed_Association,
    context_Association] := Module[
  {problem,spec,positions,labels,contributions,forwardGraphs,indices,cutEdges,
    presentation,classification,integrals,c=0},
  problem=graphGenerationProblem[graphs];spec=ObjectPart[problem, 2, "CalculationSpecification", 2];
  integrals=Flatten[Lookup[Values[KeySort[completed]],"Integrals"],1];
  presentation=physicalMathematicalPresentation[reportDeclarations[problem,graphs["Measurement"]]];
  positions=GroupBy[Range[Length[integrals]],ObjectPart[integrals, #, 2, "Origin", "CutID"]&];
  labels=bareCutLabels[graphs];
  forwardGraphs=MapIndexed[Function[{graph,i},Module[{geometry=forwardGraphTopology[graph]},
    <|"ForwardGraphNumber"->First[i],"Topology"-><|
      "Vertices"->(KeyTake[#,{"VertexNumber","Fields"}]&/@geometry["Vertices"]),
      "Edges"->(KeyTake[#,{"EdgeNumber","TailVertex","TailLeg",
        "HeadVertex","HeadLeg","Field"}]&/@geometry["Edges"])|>|>
  ]],ObjectPart[graphs, "ForwardGraphs"]];
  contributions=Map[Function[cut,
    c++;
    indices=Lookup[positions,Key[ObjectPart[cut, 1]],{}];
    cutEdges=Cases[calculationCutRawEdgeMarks[cut],
      (KeyValuePattern[{"Edge" -> edge_, "CutRuleID" -> _}]?(RecordQ["CutEdgeMark"])):>edge];
    <|"ForwardGraphNumber"->labels[ObjectPart[cut, 1]][[1]],"CutNumber"->labels[ObjectPart[cut, 1]][[2]],
      "CutID"->ObjectPart[cut, 1],"IntegralNumbers"->indices,
      "CutEdges"->cutEdges,"FinalState"->(KeyTake[#,{"Field"}]&/@
        cutGraphParticleContent[cut]),
      "WeightFactors"->ObjectPart[cut, 2, "WeightFactors"],
      "BranchLoopNumbers"->ObjectPart[cut, 2, "CutStructure"]["BranchLoopNumbers"],
      "RegionDecisions"->completed[c]["RegionDecisions"]|>],cuts];
  (* A cut whose integrands vanish identically has no task and no region
     decision, and is not a contribution. *)
  contributions=Select[contributions,#["IntegralNumbers"]=!={} || #["RegionDecisions"]=!={}&];
  classification=ObjectPart[graphs, "Classification"];
  If[AssociationQ[classification],classification=<|
    "Born"->KeyTake[classification["Born"],{"ForwardGraphCount","ParticleContent"}],
    "Contributions"->(KeyTake[#,{"CutID","WholeContributionClass"}]&/@classification["Contributions"])|>];
  <|"Request"->Join[KeyTake[spec,{"LoopOrder","Goal"}],
      <|"Regulators"->(physicalScalarLower[ScalarParameterExpression[#]]&/@spec["Regulators"])|>,
      If[KeyExistsQ[spec,"OrderedLimits"],<|"OrderedLimits"->(bareOrderedLimitLower/@spec["OrderedLimits"])|>,<||>]],
    "Integrals"->integrals,"IntegrationContext"->bareMathematicalContext[context],
    "Declarations"-><|"Parameters"->integralMergeData[ObjectPart[#, 2, "Parameters"]&/@integrals],
      "Geometry"->integralMergeData[Prepend[ObjectPart[#, 2, "Geometry"]&/@integrals,
        <|"Vectors"-><||>,"Metrics"-><||>|>]]|>,"ForwardGraphs"->forwardGraphs,
    "CutContributions"->contributions,"Presentation"->presentation,
    "Classification"->classification|>
];
