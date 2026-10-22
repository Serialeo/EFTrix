ClearAll[
  forwardGraphFieldData,
  forwardGraphVertexKind,
  forwardGraphContourBranch,
  forwardGraphVertexCanonicalColor,
  forwardGraphEdgeCanonicalColor,
  forwardGraphBuildVertex,
  forwardGraphBuildEdge,
  forwardGraphPerturbativeOrder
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

forwardGraphContourBranch["Bulk"] := None;
forwardGraphContourBranch[{"Source", branch_}] := branch;

forwardGraphVertexCanonicalColor[data_Association] := {
  "Vertex",
  data["Kind"],
  data["ContourBranch"],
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
  data["Orientation"],
  data["Statistics"],
  data["Spin"],
  data["SpinRepresentation"],
  data["PropagatorTopologyID"],
  SortBy[data["MemberRuleIDs"], graphIRStableKey]
};

forwardGraphBuildVertex[
  (KeyValuePattern[{"VertexNumber" -> vertexNumber_, "VertexData" -> parsedData_Association}]?(RecordQ["QGRAFVertex"]))
] := Module[
  {projectionVertex, compiledData, vertexData},
  projectionVertex = parsedData["ProjectionVertex"];
  compiledData = projectionVertex["Data"];
  vertexData = <|
    "Kind" -> forwardGraphVertexKind[compiledData["Role"]],
    "ContourBranch" -> forwardGraphContourBranch[compiledData["Role"]],
    "CompiledVertexID" -> projectionVertex["ID"],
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
  {fieldData, dualFieldData, projectionPropagator, edgeData},
  fieldData = forwardGraphFieldData[fields, parsedData["Field"]];
  dualFieldData = forwardGraphFieldData[
    fields,
    parsedData["DualField"]
  ];
  projectionPropagator = parsedData["ProjectionPropagator"];
  edgeData = <|
    "Source" -> parsedData["SourceVertexNumber"],
    "Target" -> parsedData["TargetVertexNumber"],
    "Field" -> parsedData["Field"],
    "DualField" -> parsedData["DualField"],
    "Sector" -> fieldData["Sector"],
    "DualSector" -> dualFieldData["Sector"],
    "Orientation" -> <|
      "SourceField" -> parsedData["DualField"],
      "TargetField" -> parsedData["Field"]
    |>,
    "Statistics" -> fieldData["Statistics"],
    "Spin" -> fieldData["Spin"],
    "SpinRepresentation" -> fieldData["SpinRepresentation"],
    "PropagatorTopologyID" -> projectionPropagator["ID"],
    "MemberRuleIDs" -> projectionPropagator["Data"]["MemberRuleIDs"]
  |>;
  <|"EdgeID" -> propagatorNumber, "Properties" -> Join[
      edgeData,
      <|"CanonicalColor" -> forwardGraphEdgeCanonicalColor[edgeData]|>
    ]|>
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
    (Lookup[ObjectPart[#, 2], {"Source", "Target"}] &) /@ edges];
  graphData = <|
      "Vertices" -> vertices,
      "Edges" -> edges,
      "LoopOrder" -> topology["LoopOrder"],
      "ConnectedComponentCount" -> topology["ConnectedComponentCount"],
      "PerturbativeOrder" -> forwardGraphPerturbativeOrder[vertices],
      "CombinatorialFactor" -> diagramData["CombinatorialFactor"]
    |>;
  graphIR = <|"DiagramID" -> forwardGraphID, "Topology" -> graphData|>;
  <|"DiagramID" -> forwardGraphID, "Topology" -> Join[
      graphData,
      <|"CanonicalContent" -> graphIRCanonicalIncidenceContent[graphIR]|>
    ]|>
];
