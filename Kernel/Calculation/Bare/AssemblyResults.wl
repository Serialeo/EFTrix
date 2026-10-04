(* Construct the stage only after the source queue has closed every cut.
   Keep each topology once; formulas remain owned by the integral tasks. *)
ClearAll[bareIntegralAssemblyResult];
bareIntegralAssemblyResult[graphs_GraphGenerationResult,cuts_List,tasks_List,
    context_Association] := Module[
  {problem,spec,positions,cutCounts=<||>,contributions,diagrams,number,indices,topology,
    presentation,classification},
  problem=graphs[[1,"Problem"]];spec=problem[[2,"CalculationSpecification",2]];
  presentation=reportDeclarations[problem];
  positions=GroupBy[Range[Length[tasks]],tasks[[#,2,"ContributionIdentity","CutGraphSignature"]]&];
  diagrams=Map[Function[graph,Module[{geometry=bareContributionGraphGeometry[graph]},
    <|"DiagramNumber"->graph[[1,2]],"Topology"-><|
      "Vertices"->(KeyTake[#,{"VertexNumber"}]&/@geometry["Vertices"]),
      "Edges"->(KeyTake[#,{"EdgeNumber","SourceVertex","SourceLeg",
        "TargetVertex","TargetLeg","Field"}]&/@geometry["Edges"])|>|>
  ]],graphs[[1,"ForwardGraphs"]]];
  contributions=Map[Function[cut,
    number=cut[[1,1,2]];
    AssociateTo[cutCounts,number->(Lookup[cutCounts,number,0]+1)];
    indices=Lookup[positions,Hash[cut[[1]],"SHA256"],{}];
    topology=<|"CutEdges"->Cases[cutGraphRawCutEdgeMarks[cut],
      CutEdgeMark[edge_,_]:><|"EdgeNumber"->edge|>]|>;
    <|"DiagramNumber"->number,"CutNumber"->cutCounts[number],
      "CutGraphSignature"->Hash[cut[[1]],"SHA256"],"TaskNumbers"->indices,
      "Topology"->topology,"Particles"->(KeyTake[#,{"Field"}]&/@
        bareContributionSortedParticleDescriptors[cut]),
      "WeightFactors"->cut[[2,"WeightFactors"]]|>],cuts];
  (* A cut whose integrands all vanish has no task and is not a contribution. *)
  contributions=Select[contributions,#["TaskNumbers"]=!={}&];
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
