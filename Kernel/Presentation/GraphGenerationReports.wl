(* Human-readable, standalone reports. Only physical labels, numbers and
   topology are projected; no InputForm, internal IDs, jobs or IR are printed. *)
ClearAll[graphReportLabel,graphReportEscape,graphReportCell,graphReportTable,
  graphReportEndpoint,graphReportSection,graphGenerationReportHTML,
  WriteGraphGenerationReport];

graphReportLabel[x_String] := x;
graphReportLabel[x_Integer] := ToString[x];
graphReportLabel[x_Rational] := ToString[Numerator[x]]<>"/"<>ToString[Denominator[x]];
graphReportLabel[None] := "—";
graphReportLabel[True] := "Yes";
graphReportLabel[False] := "No";
graphReportLabel[x_List] := StringRiffle[graphReportLabel/@x,", "];
graphReportLabel[_] := Throw[Failure["ReadableReportLabelRequired",<||>],reportTag];
graphReportEscape[x_] := StringReplace[graphReportLabel[x],
  {"&"->"&amp;","<"->"&lt;",">"->"&gt;","\""->"&quot;","'"->"&#39;"}];
graphReportCell[x_] := "<td>"<>graphReportEscape[x]<>"</td>";
graphReportTable[headers_List,rows_List] := "<table><thead><tr>"<>
  StringJoin[("<th>"<>graphReportEscape[#]<>"</th>")&/@headers]<>"</tr></thead><tbody>"<>
  StringJoin[("<tr>"<>StringJoin[graphReportCell/@#]<>"</tr>")&/@rows]<>"</tbody></table>";
graphReportClassification[classification_,signature_] := If[AssociationQ[classification],
  SelectFirst[classification["Contributions"],#["CutGraphSignature"]===signature&,None],None];
graphReportBorn[classification_] := If[AssociationQ[classification],
  graphReportTable[{"Born reference","Value"},{{"Born diagrams with physical cuts",classification["Born"]["DiagramCount"]},
    {"Born final-state particles",classification["Born"]["CutParticleMultiplicity"]}}],""];

graphReportEndpoint[diagram_Integer,vertex_Integer,leg_Integer] :=
  "<a href='#diagram-"<>ToString[diagram]<>"-leg-"<>ToString[vertex]<>"-"<>ToString[leg]<>"'>"<>
    reportMath["(v_{"<>ToString[vertex]<>"},"<>ToString[leg]<>")"]<>"</a>";

graphReportSection[graph_ForwardGraphIR,number_Integer,declarations_Association,cuts_List,classification_] := Module[
  {data=graph[[2]],topology,vertices,edges,indices,vertexRows,edgeRows,kind,cutRows,row,
   vertex,attached},
  topology=bareContributionGraphTopology[graph];
  If[FailureQ[topology],Throw[topology,reportTag]];
  vertices=topology["Vertices"];edges=topology["Edges"];
  indices=AssociationThread[Lookup[vertices,"VertexNumber"],Range[Length[vertices]]];
  edgeRows=MapIndexed[Function[{edge,i},
    {reportMath["e_{"<>ToString[First[i]]<>"}"],
      graphReportEndpoint[number,indices[edge["SourceVertex"]],edge["SourceLeg"]],
      graphReportEndpoint[number,indices[edge["TargetVertex"]],edge["TargetLeg"]]}],edges];
  vertexRows=MapIndexed[Function[{v,i},
    vertex=First[i];attached=v["Fields"];
    kind=If[v["Kind"]==="Source",Switch[v["ContourBranch"],
      "T","Time-ordered insertion","AntiT","Anti-time-ordered insertion",_,"Operator insertion"],"Interaction vertex"];
    {reportMath["v_{"<>ToString[vertex]<>"}"],kind,
      If[attached==={},"—",StringRiffle[MapIndexed[Function[{f,j},
        "<span class='topology-leg' id='diagram-"<>ToString[number]<>"-leg-"<>ToString[vertex]<>"-"<>ToString[First[j]]<>"'>"<>
          "("<>ToString[First[j]]<>") "<>reportField[f,declarations]<>"</span>"],attached]," &nbsp; "]]}],vertices];
  cutRows=MapIndexed[Function[{c,i},row=graphReportClassification[classification,Hash[c[[1]],"SHA256"]];
    {ToString[First[i]],If[AssociationQ[row],row["WholeContributionClass"],"—"],
      ToString[Length[c[[2,"CutParticles"]]]],
      ToString[c[[2,"ContributionMetadata","BranchLoopOrders","T"]]]<>" / "<>
        ToString[c[[2,"ContributionMetadata","BranchLoopOrders","AntiT"]]]}],cuts];
  "<section id='diagram-"<>ToString[number]<>"'><h2>Diagram "<>ToString[number]<>"</h2>"<>
    "<p>"<>reportMath["S"]<>": "<>reportMath[reportTeX[data["CombinatorialFactor"]]]<>"</p>"<>
    reportHTMLTable[{"Cut","Class","Final-state particles","Loops in T / anti-T"},cutRows]<>
    "<details open><summary>Topology</summary>"<>
    reportHTMLTable[{"Vertex","Type","Legs"},vertexRows]<>
    reportHTMLTable[{"Propagator","Endpoint 1 (vertex, leg)","Endpoint 2 (vertex, leg)"},edgeRows]<>"</details></section>"
];

graphGenerationReportHTML[result_GraphGenerationResult,overviewReport_:None] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters},Module[
  {data,spec,graphs,summary,declarations,source,sections,conventions,fields,cuts,rows,navigation},
  navigation=reportNavigation[<|"Calculation overview"->overviewReport|>];
  data=result[[1]];spec=data["Problem"][[2,"CalculationSpecification",2]];
  declarations=reportDeclarations[data["Problem"]];If[FailureQ[declarations],Return[declarations,Module]];
  reportInitialize[declarations,<||>];source=reportSource[declarations];
  graphs=data["ForwardGraphs"];cuts=data["CutGraphs"];
  summary=graphReportTable[{"Diagram generation","Value"},{{"Perturbative loop order",spec["LoopOrder"]},
    {"Contributing forward diagrams",Length[graphs]},{"Cut contributions",Length[cuts]}}];
  sections=StringJoin[Map[Function[g,graphReportSection[g,g[[1,2]],
    declarations,Select[cuts,#[[1,1]]===g[[1]]&],data["Classification"]]],graphs]];
  conventions=reportConventions[declarations,<||>];
  fields=reportFieldLegend[Flatten[Map[Function[g,
    Flatten[#[[2,"Fields"]]&/@g[[2,"Vertices"]],1]],graphs],1],declarations];
  reportDocument["Diagram generation — "<>declarations["Source"]["Name"],source<>
    "<h2>Diagram generation</h2>"<>navigation<>summary<>graphReportBorn[data["Classification"]]<>conventions<>fields<>sections]
]] ,reportTag];

Options[WriteGraphGenerationReport]={"OverviewReport"->None};
WriteGraphGenerationReport[path_String,result_GraphGenerationResult,OptionsPattern[]] := Module[{html},
  html=graphGenerationReportHTML[result,OptionValue["OverviewReport"]];If[FailureQ[html],html,
    stageWriteFile[path,html,"Text"]]
];
WriteGraphGenerationReport[___] := Failure["ExplicitPathAndGraphGenerationResultRequired",<||>];
