(* Construct the stage only after the source queue has closed every cut.
   Keep each topology once; formulas remain owned by the integral tasks. *)
ClearAll[bareIntegralAssemblyResult];
bareIntegralAssemblyResult[graphs_GraphGenerationResult,cuts_List,tasks_List,
    context_Association,retainCuts_] := Module[
  {problem,spec,power,positions,cutCounts=<||>,contributions,diagrams,result,number,indices,topology,presentation},
  problem=graphs[[1,"Problem"]];spec=problem[[2,"CalculationSpecification",2]];
  power=Lookup[spec,"PowerCounting",None];
  presentation=reportDeclarations[problem];If[FailureQ[presentation],Return[presentation]];
  positions=GroupBy[Range[Length[tasks]],tasks[[#,2,"ContributionIdentity","CutGraphSignature"]]&];
  diagrams=Map[<|"DiagramNumber"->#[[2,"Provenance","QGRAFDiagramNumber"]],
    "Topology"->bareContributionGraphTopology[#]|>&,graphs[[1,"ForwardGraphs"]]];
  contributions=Map[Function[cut,
    number=cut[[2,"ForwardGraph",2,"Provenance","QGRAFDiagramNumber"]];
    AssociateTo[cutCounts,number->(Lookup[cutCounts,number,0]+1)];
    indices=Lookup[positions,Hash[cut[[1]],"SHA256"],{}];
    topology=bareContributionCutTopology[cut];
    If[FailureQ[topology],Return[topology,Module]];
    AssociateTo[topology,"CutEdges"->(KeyTake[#,{"EdgeNumber"}]&/@topology["CutEdges"])];
    <|"DiagramNumber"->number,"CutNumber"->cutCounts[number],
      "CutGraphSignature"->Hash[cut[[1]],"SHA256"],"TaskNumbers"->indices,
      "Topology"->topology,"Particles"->bareContributionSortedParticleDescriptors[cut],
      "WeightFactors"->cut[[2,"WeightFactors"]]|>],cuts];
  result=BareIntegralAssemblyResult[Join[<|
    "SourceSignature"->stageResultSourceSignature[],"ProblemSignature"->Hash[problem[[1]],"SHA256"],
    "Request"-><|"Model"->Lookup[spec,"ModelID",None],"Name"->Lookup[spec,"RequestID",None],
      "LoopOrder"->spec["LoopOrder"],"EFTPower"->If[MatchQ[power,ResolvedPowerCounting[_,_Association]],
        Lookup[power[[2]],"LeadingPower",None],None]|>,
    "IntegralTasks"->tasks,"IntegrationContext"->context,"Diagrams"->diagrams,
    "Contributions"->contributions,"Presentation"->presentation,
    "Classification"->graphs[[1,"Classification"]]|>,If[TrueQ[retainCuts],<|"CutGraphs"->cuts|>,<||>]]];
  bareAssemblyResultCheck[result,False]
];
