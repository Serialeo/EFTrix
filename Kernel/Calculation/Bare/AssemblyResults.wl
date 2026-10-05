(* Construct the stage only after the source queue has closed every cut.
   Keep each topology once; formulas remain owned by the integral tasks.
   Each cut carries the counted region decisions of its integrands. *)
ClearAll[bareIntegralAssemblyResult];
bareIntegralAssemblyResult[graphs_GraphGenerationResult,cuts_List,completed_Association,
    context_Association] := Module[
  {problem,spec,positions,cutCounts=<||>,contributions,diagrams,number,indices,topology,
    presentation,classification,tasks,c=0},
  problem=graphs[[1,"Problem"]];spec=problem[[2,"CalculationSpecification",2]];
  tasks=Flatten[Lookup[Values[KeySort[completed]],"Tasks"],1];
  presentation=reportDeclarations[problem];
  positions=GroupBy[Range[Length[tasks]],tasks[[#,2,"ContributionIdentity","CutGraphSignature"]]&];
  diagrams=Map[Function[graph,Module[{geometry=bareContributionGraphGeometry[graph]},
    <|"DiagramNumber"->graph[[1,2]],"Topology"-><|
      "Vertices"->(KeyTake[#,{"VertexNumber"}]&/@geometry["Vertices"]),
      "Edges"->(KeyTake[#,{"EdgeNumber","SourceVertex","SourceLeg",
        "TargetVertex","TargetLeg","Field"}]&/@geometry["Edges"])|>|>
  ]],graphs[[1,"ForwardGraphs"]]];
  contributions=Map[Function[cut,
    c++;number=cut[[1,1,2]];
    AssociateTo[cutCounts,number->(Lookup[cutCounts,number,0]+1)];
    indices=Lookup[positions,Hash[cut[[1]],"SHA256"],{}];
    topology=<|"CutEdges"->Cases[cutGraphRawCutEdgeMarks[cut],
      CutEdgeMark[edge_,_]:><|"EdgeNumber"->edge|>]|>;
    <|"DiagramNumber"->number,"CutNumber"->cutCounts[number],
      "CutGraphSignature"->Hash[cut[[1]],"SHA256"],"TaskNumbers"->indices,
      "Topology"->topology,"Particles"->(KeyTake[#,{"Field"}]&/@
        bareContributionSortedParticleDescriptors[cut]),
      "WeightFactors"->cut[[2,"WeightFactors"]],
      "BranchLoopOrders"->cut[[2,"ContributionMetadata"]]["BranchLoopOrders"],
      "Regions"->completed[c]["Regions"]|>],cuts];
  (* A cut whose integrands vanish identically has no task and no region
     decision, and is not a contribution. *)
  contributions=Select[contributions,#["TaskNumbers"]=!={} || #["Regions"]=!={}&];
  classification=graphs[[1,"Classification"]];
  If[AssociationQ[classification],classification=<|
    "Born"->KeyTake[classification["Born"],{"DiagramCount","CutParticleMultiplicity"}],
    "Contributions"->(KeyTake[#,{"CutGraphSignature","WholeContributionClass"}]&/@
      classification["Contributions"])|>];
  BareIntegralAssemblyResult[<|
    "Request"->KeyTake[spec,{"LoopOrder","Goal"}],
    "IntegralTasks"->tasks,"IntegrationContext"->bareMathematicalContext[context],"Diagrams"->diagrams,
    "Contributions"->contributions,"Presentation"->presentation,
    "Classification"->classification|>]
];
