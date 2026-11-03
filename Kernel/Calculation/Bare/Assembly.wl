(* Stage-02 source assembly: cut preparation, integral tasks and the closed assembly result. *)

(* Source identities *)
(* The source bindings of the assembled integral tasks, which name the source
   integrals of every later stage. *)
ClearAll[bareSourceCollectionData];

bareSourceCollectionData[tasks_List] := <|"SourceBindings"->(<|"ID"->ObjectPart[#, 1]|>&/@tasks)|>;

(* Cut preparation and mathematical source production *)
(* Physical source production of stage 02: one cut is one item. Its
   realizations are assembled in order, scaleless terms and zero-bin
   subtractions are decided on each complete materialized integrand, and the
   phase-space integrands sharing one exact fixed context are summed. Each sum
   then crosses the single physical-to-mathematical boundary and becomes a
   MathematicalIntegral. Request scheduling belongs to Requests.wl. *)
ClearAll[bareSourcePrepareCut,bareSourceCutWork,barePrepareSourceRequest];

bareSourcePrepareCut[cut_?(RecordQ["CutGraph"]),shared_Association] := Module[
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
  If[FailureQ[regions],regions,Append[context,"RegionContext"->regions]]
];

(* The item is the cut's integral tasks and its counted region decisions. A
   phase-space integrand is accumulated into the class of its exact fixed
   context under its realization number; classes keep the order of their
   first realization. An identically zero sum is not an integral. *)
bareSourceCutWork[cut_?(RecordQ["CutGraph"]),shared_Association] := Module[
  {context,groups=<||>,regions={},bare,materialized,region,separated,fixed,tasks},
  context=bareSourcePrepareCut[cut,shared];
  If[FailureQ[context],Return[Failure["BareAssemblyPrepareFailed",<|"Cause"->context|>]]];
  If[context === None, Return[<|"Tasks" -> {}, "Regions" -> {}|>]];
  Do[
    bare=assemblyBareIntegrandAt[ObjectPart[context["CutGraph"], 1],context,i];
    materialized=If[FailureQ[bare],bare,rapidityMaterializeCutPhaseSpaceIntegrand[bare,shared["RapidityContext"]]];
    region=If[FailureQ[materialized],materialized,regionIntegrandTerms[materialized,context["RegionContext"]]];
    separated=If[FailureQ[region],region,calculationSeparateCutPhaseSpace/@region["Integrands"]];
    If[!FreeQ[separated,_Failure|$Failed|$Aborted],Return[
      Failure["BareAssemblyRealizationFailed",<|"RealizationIndex"->i,"Cause"->separated|>],Module]];
    regions=Join[regions,region["Records"]];
    Do[fixed=calculationPhaseSpaceAggregationContext[ObjectPart[source, 2]]["Fixed"];
      groups[fixed]=calculationPhaseSpaceAccumulateMember[
        Lookup[groups,Key[fixed],<|"Fixed"->fixed,"Members"-><||>|>],i,
        calculationPhaseSpaceAggregationMember[source]],
      {source,Flatten[separated,1]}],
    {i,context["Shared"]["RealizationCount"]}];
  tasks=calculationPhaseSpaceCloseAggregate/@SortBy[Values[groups],Min[Keys[#["Members"]]]&];
  If[AnyTrue[tasks,FailureQ],Return[SelectFirst[tasks,FailureQ]]];
  tasks=integralTaskFromContract[#,shared["ProblemID"],shared["RequestContract"]]&/@tasks;
  If[AnyTrue[tasks,FailureQ],Return[SelectFirst[tasks,FailureQ]]];
  <|"Tasks"->Select[tasks,ObjectPart[#, 2, "Expression"]=!=0&],
    "Regions"->KeyValueMap[Append[#1,"Count"->#2]&,Counts[regions]]|>
];

barePrepareSourceRequest[result_?(RecordQ["GraphStage"]),cliffordBackend_] := Module[
  {data,problem,contract,cuts,rapidity},
  data=result;problem=graphGenerationCompiledInput[result];
  contract=KeyTake[ObjectPart[problem, 2, "CalculationSpecification", 2],resolveCalculationRequiredRequestKeys[]];
  cuts=graphGenerationResolveCuts[result];
  rapidity=rapidityContext[ObjectPart[problem, 2]];
  <|"Cuts"->cuts,"SourceContext"-><|
    "RequestContract"->contract,"RapidityContext"->rapidity,"Problem"->problem,
    "SourceContract"->ObjectPart[problem, 2, "SourceContract"],"Measurement"->data["Measurement"],
    "CutStateKinematics"->data["CutStateKinematics"],"CliffordBackend"->cliffordBackend|>|>
];

(* Completed assembly-stage result *)
(* Construct the stage only after the source queue has closed every cut.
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
  {problem,spec,positions,cutCounts=<||>,contributions,diagrams,number,indices,topology,
    presentation,classification,tasks,c=0},
  problem=graphGenerationCompiledInput[graphs];spec=ObjectPart[problem, 2, "CalculationSpecification", 2];
  tasks=Flatten[Lookup[Values[KeySort[completed]],"Tasks"],1];
  presentation=physicalMathematicalPresentation[reportDeclarations[problem,graphs["Measurement"]]];
  positions=GroupBy[Range[Length[tasks]],ObjectPart[tasks, #, 2, "Origin", "CutGraphSignature"]&];
  diagrams=Map[Function[graph,Module[{geometry=forwardGraphGeometry[graph]},
    <|"DiagramNumber"->ObjectPart[graph, 1, 2],"Topology"-><|
      "Vertices"->(KeyTake[#,{"VertexNumber"}]&/@geometry["Vertices"]),
      "Edges"->(KeyTake[#,{"EdgeNumber","SourceVertex","SourceLeg",
        "TargetVertex","TargetLeg","Field"}]&/@geometry["Edges"])|>|>
  ]],ObjectPart[graphs, "ForwardGraphs"]];
  contributions=Map[Function[cut,
    c++;number=ObjectPart[cut, 1, 1, 2];
    AssociateTo[cutCounts,number->(Lookup[cutCounts,number,0]+1)];
    indices=Lookup[positions,Hash[ObjectPart[cut, 1],"SHA256"],{}];
    topology=<|"CutEdges"->Cases[cutGraphRawCutEdgeMarks[cut],
      (KeyValuePattern[{"Edge" -> edge_, "Direction" -> _}]?(RecordQ["CutEdgeMark"])):><|"EdgeNumber"->edge|>]|>;
    <|"DiagramNumber"->number,"CutNumber"->cutCounts[number],
      "CutGraphSignature"->Hash[ObjectPart[cut, 1],"SHA256"],"TaskNumbers"->indices,
      "Topology"->topology,"Particles"->(KeyTake[#,{"Field"}]&/@
        cutParticleDescriptors[cut]),
      "WeightFactors"->ObjectPart[cut, 2, "WeightFactors"],
      "BranchLoopOrders"->ObjectPart[cut, 2, "ContributionMetadata"]["BranchLoopOrders"],
      "Regions"->completed[c]["Regions"]|>],cuts];
  (* A cut whose integrands vanish identically has no task and no region
     decision, and is not a contribution. *)
  contributions=Select[contributions,#["TaskNumbers"]=!={} || #["Regions"]=!={}&];
  classification=ObjectPart[graphs, "Classification"];
  If[AssociationQ[classification],classification=<|
    "Born"->KeyTake[classification["Born"],{"DiagramCount","CutParticleMultiplicity"}],
    "Contributions"->(KeyTake[#,{"CutGraphSignature","WholeContributionClass"}]&/@
      classification["Contributions"])|>];
  <|"Request"->Join[KeyTake[spec,{"LoopOrder","Goal"}],
      <|"Regulators"->(physicalScalarLower[ScalarParameterExpression[#]]&/@spec["Regulators"])|>,
      If[KeyExistsQ[spec,"OrderedLimits"],<|"OrderedLimits"->(bareOrderedLimitLower/@spec["OrderedLimits"])|>,<||>]],
    "IntegralTasks"->tasks,"IntegrationContext"->bareMathematicalContext[context],
    "Declarations"-><|"Parameters"->integralMergeData[ObjectPart[#, 2, "Parameters"]&/@tasks],
      "Geometry"->integralMergeData[Prepend[ObjectPart[#, 2, "Geometry"]&/@tasks,
        <|"Vectors"-><||>,"Metrics"-><||>|>]]|>,"Diagrams"->diagrams,
    "Contributions"->contributions,"Presentation"->presentation,
    "Classification"->classification|>
];
