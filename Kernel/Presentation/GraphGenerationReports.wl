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
  graphReportTable[{"Born reference","Value"},{{"Generated Born diagrams",classification["Born"]["DiagramCount"]},
    {"Born final-state particles",classification["Born"]["CutParticleMultiplicity"]}}],""];

graphReportEndpoint[diagram_Integer,vertex_Integer,leg_Integer] :=
  "<a href='#diagram-"<>ToString[diagram]<>"-leg-"<>ToString[vertex]<>"-"<>ToString[leg]<>"'>"<>
    reportMath["(v_{"<>ToString[vertex]<>"},"<>ToString[leg]<>")"]<>"</a>";

graphReportSection[graph_ForwardGraphIR,number_Integer,declarations_Association,cuts_List,classification_] := Module[
  {data=graph[[2]],vertices,edges,indices,legs,vertexRows,edgeRows,kind,cutRows,row,
   endpoints,orientation,vertex,leg,field,pair,attached,expected},
  vertices=data["Vertices"];edges=data["Edges"];
  indices=AssociationThread[First/@vertices,Range[Length[vertices]]];
  legs=AssociationThread[Range[Length[vertices]],ConstantArray[{},Length[vertices]]];
  edgeRows=MapIndexed[Function[{e,i},
    orientation=e[[2,"Orientation"]];
    If[!AssociationQ[orientation] || !ContainsAll[Keys[orientation],{"SourceField","TargetField"}],
      Throw[Failure["ExplicitPropagatorEndpointFieldsRequired",<||>],reportTag]];
    pair=Transpose[{{indices[e[[2,"Source"]]],indices[e[[2,"Target"]]]},
      Lookup[orientation,{"SourceField","TargetField"}]}];
    endpoints=Map[Function[end,
      vertex=First[end];field=Last[end];leg=Length[legs[vertex]]+1;
      AssociateTo[legs,vertex->Append[legs[vertex],field]];
      graphReportEndpoint[number,vertex,leg]],pair];
    Prepend[endpoints,reportMath["e_{"<>ToString[First[i]]<>"}"]]],edges];
  vertexRows=MapIndexed[Function[{v,i},
    vertex=First[i];attached=legs[vertex];
    expected=Replace[v[[2,"Fields"]],{f_,("Incoming"|"Outgoing")}:>f,{1}];
    If[Sort[attached]=!=Sort[expected],
      Throw[Failure["GraphReportIncidentFieldsMismatch",<|"VertexNumber"->vertex|>],reportTag]];
    kind=If[v[[2,"Kind"]]==="Source",Switch[v[[2,"ContourBranch"]],
      "T","Time-ordered insertion","AntiT","Anti-time-ordered insertion",_,"Operator insertion"],"Interaction vertex"];
    {reportMath["v_{"<>ToString[vertex]<>"}"],kind,
      If[attached==={},"—",StringRiffle[MapIndexed[Function[{f,j},
        "<span class='topology-leg' id='diagram-"<>ToString[number]<>"-leg-"<>ToString[vertex]<>"-"<>ToString[First[j]]<>"'>"<>
          "("<>ToString[First[j]]<>") "<>reportField[f,declarations]<>"</span>"],attached]," &nbsp; "]]}],vertices];
  cutRows=MapIndexed[Function[{c,i},row=graphReportClassification[classification,Hash[c[[1]],"SHA256"]];
    {ToString[First[i]],If[AssociationQ[row],row["WholeContributionClass"],"—"],
      ToString[Length[c[[2,"CutParticles"]]]],
      StringRiffle[ToString/@Values[c[[2,"ContributionMetadata","BranchLoopOrders"]]]," / "]}],cuts];
  "<section id='diagram-"<>ToString[number]<>"'><h2>Diagram "<>ToString[number]<>"</h2>"<>
    "<p>"<>reportMath["S"]<>": "<>reportMath[reportTeX[data["CombinatorialFactor"]]]<>"</p>"<>
    reportHTMLTable[{"Cut","Class","Final-state particles","Loops in T / anti-T"},cutRows]<>
    "<details open><summary>Topology</summary>"<>
    reportHTMLTable[{"Vertex","Type","Legs"},vertexRows]<>
    reportHTMLTable[{"Propagator","Endpoint 1 (vertex, leg)","Endpoint 2 (vertex, leg)"},edgeRows]<>"</details></section>"
];

graphGenerationReportHTML[result_GraphGenerationResult,overviewReport_:None] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters},Module[
  {valid,data,spec,graphs,summary,declarations,source,sections,conventions,fields,cuts,rows,navigation},
  valid=ValidateGraphGenerationResult[result];If[FailureQ[valid],Return[valid,Module]];
  navigation=reportNavigation[<|"Calculation overview"->overviewReport|>];
  data=result[[1]];spec=data["Problem"][[2,"CalculationSpecification",2]];
  declarations=reportDeclarations[data["Problem"]];If[FailureQ[declarations],Return[declarations,Module]];
  reportInitialize[declarations,<||>];source=reportSource[declarations];
  graphs=data["ForwardGraphs"];cuts=data["CutGraphs"];
  summary=graphReportTable[{"Diagram generation","Value"},{{"Perturbative loop order",spec["LoopOrder"]},
    {"Forward diagrams",Length[graphs]},{"Cut contributions",Length[cuts]}}];
  sections=StringJoin[Map[Function[g,graphReportSection[g,g[[2,"Provenance","QGRAFDiagramNumber"]],
    declarations,Select[cuts,#[[2,"ForwardGraph",1]]===g[[1]]&],data["Classification"]]],graphs]];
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
