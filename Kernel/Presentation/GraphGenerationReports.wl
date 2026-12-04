(* The graph-generation report: the forward graphs of a calculation and their
   cut graphs, labelled with the notation of the model, source and request
   declarations and the framework symbols of MathematicalNotation.wl. *)
ClearAll[graphReportClassification,graphReportBorn,graphReportEndpoint,
  graphReportSection,graphGenerationReportHTML,WriteGraphGenerationReport];

graphReportClassification[None,_] := None;
graphReportClassification[classification_Association,cutID_] :=
  SelectFirst[classification["Contributions"],#["CutID"]===cutID&];

graphReportBorn[None,_] := "";
graphReportBorn[classification_Association,declarations_Association] :=
  reportHTMLTable[{"Born reference","Value"},{
    {"Forward graphs with cuts",ToString[classification["Born"]["ForwardGraphCount"]]},
    {"Final state",StringRiffle[reportField[#["Field"],declarations]&/@
      classification["Born"]["ParticleContent"],", "]}}];

(* A propagator endpoint: the vertex leg, linked to its row in the vertex
   table, and the field at that leg. *)
graphReportEndpoint[anchor_String,vertices_List,vertex_Integer,leg_Integer,declarations_Association] :=
  "<a href='#"<>anchor<>"-leg-"<>ToString[vertex]<>"-"<>ToString[leg]<>"'>"<>
    reportMath["(v_{"<>ToString[vertex]<>"},"<>ToString[leg]<>")"]<>"</a> "<>
    reportField[vertices[[vertex]]["Fields"][[leg]],declarations];

graphReportSection[graph_?(RecordQ["ForwardGraph"]),position_Integer,declarations_Association,
    cuts_List,classification_] := Module[
  {data=ObjectPart[graph, 2],anchor,topology,vertices,edges,vertexIndex,edgeIndex,
   vertexRows,edgeRows,cutRows,kind},
  anchor="forward-graph-"<>ToString[position];
  topology=forwardGraphTopology[graph];
  vertices=topology["Vertices"];edges=topology["Edges"];
  vertexIndex=AssociationThread[Lookup[vertices,"VertexNumber"],Range[Length[vertices]]];
  edgeIndex=AssociationThread[Lookup[edges,"EdgeNumber"],Range[Length[edges]]];
  vertexRows=MapIndexed[Function[{v,i},
    kind=If[v["Kind"]==="Source",Switch[v["Branch"],
      "T","Source vertex, time-ordered "<>reportMath["T"],
      "AntiT","Source vertex, anti-time-ordered "<>reportMath["\\bar T"]],"Interaction vertex"];
    {reportMath["v_{"<>ToString[First[i]]<>"}"],kind,
      StringRiffle[MapIndexed[Function[{f,j},
        "<span class='topology-leg' id='"<>anchor<>"-leg-"<>ToString[First[i]]<>"-"<>ToString[First[j]]<>"'>"<>
          "("<>ToString[First[j]]<>") "<>reportField[f,declarations]<>"</span>"],v["Fields"]]," &nbsp; "]}],vertices];
  edgeRows=MapIndexed[Function[{edge,i},
    {reportMath["e_{"<>ToString[First[i]]<>"}"],
      graphReportEndpoint[anchor,vertices,vertexIndex[edge["TailVertex"]],edge["TailLeg"],declarations],
      graphReportEndpoint[anchor,vertices,vertexIndex[edge["HeadVertex"]],edge["HeadLeg"],declarations]}],edges];
  cutRows=MapIndexed[Function[{c,i},Module[{cut=ObjectPart[c, 2],raw,finalState,loops,row},
    raw=Association[(ObjectPart[#, 2]->ObjectPart[#, 1])&/@cut["ForwardEdgeRelabeling"]];
    finalState=SortBy[{edgeIndex[raw[ObjectPart[#, 2, "EdgeID"]]],ObjectPart[#, 2, "Field"]}&/@
      cut["CutParticles"],First];
    loops=cut["CutStructure"]["BranchLoopNumbers"];
    row=graphReportClassification[classification,ObjectPart[c, 1]];
    Join[{ToString[First[i]]},
      If[classification===None,{},{reportEscape[row["WholeContributionClass"]]}],
      {StringRiffle[(reportMath["e_{"<>ToString[First[#]]<>"}"]<>": "<>
          reportField[Last[#],declarations])&/@finalState,", "],
        ToString[loops["T"]]<>", "<>ToString[loops["AntiT"]],
        ToString[cut["WeightFactors"]["CutOrbitMultiplicity"]]}]]],cuts];
  "<section id='"<>anchor<>"'><h2>Forward graph "<>ToString[position]<>"</h2><p>"<>
    reportMath[reportFramework["ForwardGraphLoopNumber"]<>"="<>ToString[data["LoopNumber"]]]<>
    ", combinatorial factor ("<>reportMath[reportFramework["SymmetryFactor"]]<>" times the flavor sums) "<>
    reportMath[reportTeX[data["CombinatorialFactor"]]]<>"</p>"<>
    reportHTMLTable[Join[{"Cut"},If[classification===None,{},{"Class "<>reportMath[reportFramework["ContributionClass"]]}],
      {"Cut propagators and final-state particles",reportMath[reportFramework["BranchLoopNumbers"]],"Equivalent cuts"}],cutRows]<>
    "<details><summary>Vertices and propagators</summary>"<>
    reportHTMLTable[{"Vertex","Type","Legs"},vertexRows]<>
    reportHTMLTable[{"Propagator","Endpoint 1 (vertex, leg) and field","Endpoint 2 (vertex, leg) and field"},edgeRows]<>
    "</details></section>"
];

graphGenerationReportHTML[result_?(RecordQ["GraphStage"]),overviewReport_:None] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters,$reportFrameworkUsed},Module[
  {spec,graphs,cuts,declarations,loopOrder,summary,sections,conventions,fields,navigation},
  navigation=reportNavigation[<|"Calculation overview"->overviewReport|>];
  spec=ObjectPart[result["CalculationSpecification"], 2];loopOrder=spec["LoopOrder"];
  declarations=reportDeclarations[graphGenerationProblem[result],result["Measurement"]];
  reportInitialize[declarations];
  graphs=result["ForwardGraphs"];cuts=result["CutGraphs"];
  reportFramework["Vertex"];reportFramework["Propagator"];reportFramework["TimeOrdering"];
  summary=reportHTMLTable[{"Graph generation","Value"},{
    {"Bare contribution",reportMath[reportBareSymbol[<|"Presentation"->declarations,"LoopOrder"->loopOrder|>]]},
    {"Loop order",reportMath[reportFramework["LoopOrder"]<>"="<>ToString[loopOrder]]},
    {"Forward graphs",ToString[Length[graphs]]},
    {"Cut graphs",ToString[Length[cuts]]},
    {"Equivalent cuts",ToString[Total[ObjectPart[#, 2, "WeightFactors", "CutOrbitMultiplicity"]&/@cuts]]}}];
  sections=StringJoin[MapIndexed[Function[{g,i},graphReportSection[g,First[i],declarations,
    Select[cuts,ObjectPart[#, 1, 1]===ObjectPart[g, 1]&],result["Classification"]]],graphs]];
  conventions=reportConventions[declarations];
  fields=reportFieldLegend[Flatten[Map[Function[g,
    Flatten[ObjectPart[#, 2, "Fields"]&/@ObjectPart[g, 2, "Vertices"],1]],graphs],1],declarations];
  reportDocument["Graph generation — "<>declarations["Source"]["Name"],reportSource[declarations]<>
    "<h2>Graph generation</h2>"<>navigation<>summary<>graphReportBorn[result["Classification"],declarations]<>
    conventions<>"<section id='framework-notation'><h2>Framework notation</h2>"<>reportFrameworkNotation[]<>"</section>"<>
    fields<>sections,"ProgressiveMath"->True]
]],reportTag];

Options[WriteGraphGenerationReport]={"OverviewReport"->None};
WriteGraphGenerationReport[path_String,result_?(RecordQ["GraphStage"]),OptionsPattern[]] := Module[{html},
  html=graphGenerationReportHTML[result,OptionValue["OverviewReport"]];If[FailureQ[html],html,
    stageWriteFile[path,html,"Text"]]
];
WriteGraphGenerationReport[___] := Failure["ExplicitPathAndGraphGenerationResultRequired",<||>];
