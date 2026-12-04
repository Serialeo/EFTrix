ClearAll[
  forwardGraphFieldData,
  forwardGraphVertexKind,
  forwardGraphBranch,
  forwardGraphVertexCanonicalColor,
  forwardGraphEdgeCanonicalColor,
  forwardGraphBuildVertex,
  forwardGraphBuildEdge,
  forwardGraphPerturbativeOrder,
  forwardGraphFlavorFactor
];

forwardGraphFieldData[
  fields_List,
  fieldID_
] := FirstArgument@Cases[
  fields,
  (KeyValuePattern[{"FieldID" -> fieldID, "Definition" -> fieldData_Association}]?(RecordQ["Field"])) :> fieldData
];

forwardGraphVertexKind["Bulk"] := "Bulk";
forwardGraphVertexKind[{"Source", _}] := "Source";

forwardGraphBranch["Bulk"] := None;
forwardGraphBranch[{"Source", branch_}] := branch;

forwardGraphVertexCanonicalColor[data_Association] := {
  "Vertex",
  data["Kind"],
  data["Branch"],
  data["CompiledVertexID"],
  data["TopologyKey"],
  data["PerturbativeOrder"],
  data["EFTPower"],
  SortBy[data["MemberRuleIDs"], graphIRStableKey],
  SortBy[data["SourceVertexIDs"], graphIRStableKey]
};

forwardGraphEdgeCanonicalColor[data_Association] := {
  "Edge",
  data["Field"],
  data["DualField"],
  data["Sector"],
  data["DualSector"],
  data["EndpointFields"],
  data["Statistics"],
  data["Spin"],
  data["SpinRepresentation"],
  data["CompiledPropagatorID"],
  SortBy[data["MemberRuleIDs"], graphIRStableKey]
};

forwardGraphBuildVertex[
  (KeyValuePattern[{"VertexNumber" -> vertexNumber_, "VertexData" -> parsedData_Association}]?(RecordQ["QGRAFVertex"]))
] := Module[
  {compiledVertex, compiledData, vertexData},
  compiledVertex = parsedData["CompiledVertex"];
  compiledData = compiledVertex["Data"];
  vertexData = <|
    "Kind" -> forwardGraphVertexKind[compiledData["Role"]],
    "Branch" -> forwardGraphBranch[compiledData["Role"]],
    "CompiledVertexID" -> compiledVertex["ID"],
    "TopologyKey" -> compiledData["TopologyKey"],
    "Fields" -> compiledData["Fields"],
    "PerturbativeOrder" -> KeySort[compiledData["PerturbativeOrder"]],
    "EFTPower" -> compiledData["EFTPower"],
    "MemberRuleIDs" -> compiledData["MemberRuleIDs"],
    "SourceVertexIDs" -> compiledData["SourceVertexIDs"]
  |>;
  <|"VertexID" -> vertexNumber, "Properties" -> Join[
      vertexData,
      <|"CanonicalColor" -> forwardGraphVertexCanonicalColor[vertexData]|>
    ]|>
];

forwardGraphBuildEdge[
  fields_List,
  (KeyValuePattern[{"PropagatorNumber" -> propagatorNumber_, "PropagatorData" -> parsedData_Association}]?(RecordQ["QGRAFPropagator"]))
] := Module[
  {fieldData, dualFieldData, compiledPropagator, edgeData},
  fieldData = forwardGraphFieldData[fields, parsedData["Field"]];
  dualFieldData = forwardGraphFieldData[
    fields,
    parsedData["DualField"]
  ];
  compiledPropagator = parsedData["CompiledPropagator"];
  edgeData = <|
    "Tail" -> parsedData["SourceVertexNumber"],
    "Head" -> parsedData["TargetVertexNumber"],
    "Field" -> parsedData["Field"],
    "DualField" -> parsedData["DualField"],
    "Sector" -> fieldData["Sector"],
    "DualSector" -> dualFieldData["Sector"],
    "EndpointFields" -> <|
      "Tail" -> parsedData["DualField"],
      "Head" -> parsedData["Field"]
    |>,
    "Statistics" -> fieldData["Statistics"],
    "Spin" -> fieldData["Spin"],
    "SpinRepresentation" -> fieldData["SpinRepresentation"],
    "CompiledPropagatorID" -> compiledPropagator["ID"],
    "MemberRuleIDs" -> compiledPropagator["Data"]["MemberRuleIDs"],
    "FlavorMultiplicity" -> Lookup[fieldData, "FlavorMultiplicity", None]
  |>;
  <|"EdgeID" -> propagatorNumber, "Properties" -> Join[
      edgeData,
      <|"CanonicalColor" -> forwardGraphEdgeCanonicalColor[edgeData]|>
    ]|>
];

(* The flavor sum of a forward graph. The propagators of a field with a
   FlavorMultiplicity form fermion lines, and every vertex carries at most two
   of their ends. A closed line, a connected component of these propagators
   whose vertices all have degree two, whatever their kind, is summed over the
   flavors and gives the FlavorMultiplicity of its field; an open line keeps
   the flavor fixed at its ends and gives 1. *)
forwardGraphFlavorFactor[edges_List] := Module[{flavored, ends, degree, components},
  flavored = Select[edges, ObjectPart[#, 2]["FlavorMultiplicity"] =!= None &];
  If[flavored === {}, Return[1]];
  ends = Lookup[ObjectPart[#, 2], {"Tail", "Head"}] & /@ flavored;
  degree = Counts[Flatten[ends]];
  components = ConnectedComponents[Graph[Union[Flatten[ends]], UndirectedEdge @@@ ends]];
  Times @@ Map[Function[component, ObjectPart[First[Select[flavored,
      MemberQ[component, ObjectPart[#, 2]["Tail"]] &]], 2]["FlavorMultiplicity"]],
    Select[components, AllTrue[#, degree[#] === 2 &] &]]
];

forwardGraphPerturbativeOrder[vertices_List] := KeySort@Merge[
  (ObjectPart[#, 2]["PerturbativeOrder"] &) /@ vertices,
  Total
];

BuildForwardGraphIRFromQGRAF[
  forwardGraphID_,
  (KeyValuePattern[{"CalculationID" -> _, "Declarations" -> problemData_Association}]?(RecordQ["Calculation"])),
  (KeyValuePattern[{"QGRAFDiagramID" -> _, "DiagramData" -> diagramData_Association}]?(RecordQ["QGRAFDiagram"]))
] := Module[
  {fields, vertices, edges, topology, graphData, graphIR},
  fields = ObjectPart[problemData["RuleDatabase"], 2, "Fields"];
  vertices = forwardGraphBuildVertex /@ diagramData["Vertices"];
  edges = forwardGraphBuildEdge[fields, #] & /@
    diagramData["Propagators"];
  topology = graphTopologyFromIncidence[FirstArgument /@ vertices,
    (Lookup[ObjectPart[#, 2], {"Tail", "Head"}] &) /@ edges];
  graphData = <|
      "Vertices" -> vertices,
      "Edges" -> edges,
      "LoopNumber" -> topology["LoopNumber"],
      "ConnectedComponentCount" -> topology["ConnectedComponentCount"],
      "PerturbativeOrder" -> forwardGraphPerturbativeOrder[vertices],
      (* the unsigned QGRAF symmetry factor 1/m times the flavor sums; the
         Grassmann sign is the Wick pairing parity of each assembled cut *)
      "CombinatorialFactor" -> diagramData["SymmetryFactor"] forwardGraphFlavorFactor[edges]
    |>;
  graphIR = <|"ForwardGraphID" -> forwardGraphID, "Graph" -> graphData|>;
  <|"ForwardGraphID" -> forwardGraphID, "Graph" -> Join[
      graphData,
      <|"CanonicalContent" -> graphIRCanonicalIncidenceContent[graphIR]|>
    ]|>
];
