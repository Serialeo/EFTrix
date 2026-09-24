ClearAll[
  forwardGraphDatabaseData,
  forwardGraphFieldData,
  forwardGraphVertexKind,
  forwardGraphContourBranch,
  forwardGraphVertexCanonicalColor,
  forwardGraphEdgeCanonicalColor,
  forwardGraphBuildVertex,
  forwardGraphBuildEdge,
  forwardGraphPerturbativeOrder
];

forwardGraphDatabaseData[
  RuleDatabase[_, data_Association]
] := data;

forwardGraphFieldData[
  fields_List,
  fieldID_
] := First@Cases[
  fields,
  _[fieldID, fieldData_Association] :> fieldData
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
  QGRAFVertexRecord[vertexNumber_, parsedData_Association]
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
  GraphVertexIR[
    vertexNumber,
    Join[
      vertexData,
      <|"CanonicalColor" -> forwardGraphVertexCanonicalColor[vertexData]|>
    ]
  ]
];

forwardGraphBuildEdge[
  fields_List,
  QGRAFPropagatorRecord[
    propagatorNumber_,
    parsedData_Association
  ]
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
  GraphEdgeIR[
    propagatorNumber,
    Join[
      edgeData,
      <|"CanonicalColor" -> forwardGraphEdgeCanonicalColor[edgeData]|>
    ]
  ]
];

forwardGraphPerturbativeOrder[vertices_List] := KeySort@Merge[
  (#[[2]]["PerturbativeOrder"] &) /@ vertices,
  Total
];

BuildForwardGraphIRFromQGRAF[
  forwardGraphID_,
  CompiledMatrixElementProblem[_, problemData_Association],
  QGRAFDiagramRecord[_, diagramData_Association]
] := Module[
  {fields, vertices, edges, topology},
  fields = forwardGraphDatabaseData[
    problemData["RuleDatabase"]
  ]["Fields"];
  vertices = forwardGraphBuildVertex /@ diagramData["Vertices"];
  edges = forwardGraphBuildEdge[fields, #] & /@
    diagramData["Propagators"];
  topology = GraphTopologyData[First /@ vertices,
    (Lookup[#[[2]], {"Source", "Target"}] &) /@ edges];
  If[FailureQ[topology], Return[topology]];
  BuildForwardGraphIR[
    forwardGraphID,
    <|
      "Vertices" -> vertices,
      "Edges" -> edges,
      "LoopOrder" -> topology["LoopOrder"],
      "ConnectedComponentCount" -> topology["ConnectedComponentCount"],
      "PerturbativeOrder" -> forwardGraphPerturbativeOrder[vertices],
      "CombinatorialFactor" -> diagramData["CombinatorialFactor"],
      "QGRAFRawSign" -> diagramData["RawSign"]
    |>
  ]
];
