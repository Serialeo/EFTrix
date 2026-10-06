(* Vertex and edge geometry of a forward graph and the particle content of a
   cut, as recorded by the graph and assembly stages. Each edge endpoint is
   assigned the leg of its vertex that carries the endpoint's field. *)
ClearAll[cutParticleDescriptors,forwardGraphGeometry,forwardGraphTopology];

cutParticleDescriptors[cut_CutGraphIR] := contributionParticleContent[cut[[2,"CutParticles"]]];

forwardGraphGeometry[forward_ForwardGraphIR] := Module[
  {data=forward[[2]],vertices,endpoints,legPositions=<||>,edges},
  vertices=Map[Function[vertex,
    vertex /. GraphVertexIR[id_,vertexData_Association]:><|
      "VertexNumber"->id,
      "Kind"->vertexData["Kind"],
      "ContourBranch"->vertexData["ContourBranch"],
      "Fields"->(First/@vertexData["Fields"]),
      "PerturbativeOrder"->vertexData["PerturbativeOrder"]|>],data["Vertices"]];
  endpoints=Flatten[Map[Function[edge,
    edge /. GraphEdgeIR[id_,edgeData_Association]:>{
      <|"Key"->{id,"Source"},"Vertex"->edgeData["Source"],"Field"->edgeData["Orientation"]["SourceField"]|>,
      <|"Key"->{id,"Target"},"Vertex"->edgeData["Target"],"Field"->edgeData["Orientation"]["TargetField"]|>}],
    data["Edges"]],1];
  Scan[Function[vertex,Module[
    {fields=vertex["Fields"],remaining,position},
    remaining=Range[Length[fields]];
    Do[
      position=SelectFirst[remaining,SameQ[fields[[#1]],endpoint["Field"]]&,Missing[]];
      AssociateTo[legPositions,endpoint["Key"]->position];
      remaining=DeleteCases[remaining,position,{1},1],
      {endpoint,Select[endpoints,SameQ[#1["Vertex"],vertex["VertexNumber"]]&]}]]],vertices];
  edges=Map[Function[edge,
    edge /. GraphEdgeIR[id_,edgeData_Association]:><|
      "EdgeNumber"->id,"SourceVertex"->edgeData["Source"],"SourceLeg"->legPositions[{id,"Source"}],
      "TargetVertex"->edgeData["Target"],"TargetLeg"->legPositions[{id,"Target"}],
      "Field"->edgeData["Field"],"Sector"->edgeData["Sector"]|>],data["Edges"]];
  <|"Vertices"->vertices,"Edges"->edges|>
];

forwardGraphTopology[forward_ForwardGraphIR] := Join[
  KeyTake[forward[[2]],{"LoopOrder","PerturbativeOrder","CombinatorialFactor",
    "QGRAFRawSign","ConnectedComponentCount"}],
  forwardGraphGeometry[forward]];
