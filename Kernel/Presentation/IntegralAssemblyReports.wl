(* Read-only stage reports. The complete expressions are typeset in TeX;
   declared physical notation and common geometry are printed once. *)
ClearAll[assemblyReportTask,assemblyReportEdge,assemblyReportRegionChain,assemblyReportRegionOutcome,assemblyReportRegions,
  assemblyReportHTML,WriteBareIntegralAssemblyReport];
assemblyReportTask[task_?(RecordQ["MathematicalIntegral"]),number_Integer] := Block[
  {$reportLocalNames=<||>,$reportLocalCounts=<||>},Module[
  {data=task[[2]],integration,variables,rows,formula,expression,measures,domains,name,n,extras,definitions={},rhs,exponentials},
  integration=data["Integration"];variables=integration["Variables"];
  n=1;Do[
    name="q_{"<>ToString[n]<>"}";
    AssociateTo[$reportLocalNames,reportKey[v["Variable"]]->name];n++,
    {v,variables}];
  (* Move existing differential measures to the displayed integral sign.
     Their density/normalization stays in the expression. Phase-space
     coordinates contribute their declared Lebesgue differentials once. *)
  expression=data["Expression"];
  measures=StringJoin[reportDifferential[#["Variable"],#["Dimension"]]&/@variables];
  domains=StringJoin[("\\int_"<>reportDomain[#["Domain"],#["Variable"]])&/@variables];
  formula=StringReplace[reportFramework["Integral"],"k"->"{"<>ToString[number]<>"}"]<>"="<>domains<>measures<>
    If[variables==={},"","\\;"]<>If[MatchQ[expression,_Plus],
      "\\left[\\begin{aligned}&"<>StringRiffle[reportTeX/@List@@expression,
        "\\\\&{}+"]<>"\\end{aligned}\\right]",reportTeX[expression]];
  exponentials=DeleteDuplicates@Cases[expression,Power[E,_],Infinity];
  Do[rhs=reportTeX[exponentials[[j]]];
    If[StringLength[rhs]>180 && StringContainsQ[formula,rhs],
      name="w_{"<>ToString[number]<>","<>ToString[j]<>"}";
      formula=StringReplace[formula,rhs->name];AppendTo[definitions,name<>"="<>rhs]],
    {j,Length[exponentials]}];
  rows=Map[{reportMath[reportTeX[#["Variable"]]],
    reportMath[reportTeX[#["Dimension"]]],reportMath[reportDomain[#["Domain"],#["Variable"]]]}&,variables];
  extras=Join[
    ({"Constraint",#["Distribution"]}&/@Lookup[data,"Constraints",{}]),
    If[MemberQ[{None,{}},Lookup[data,"Assumptions",None]],{},{{"Assumptions",data["Assumptions"]}}]
  ];
  "<article id='integral-"<>ToString[number]<>"'><h3>Integral "<>ToString[number]<>"</h3>"<>
    reportDisplay[formula]<>StringJoin[reportDisplay/@definitions]<>
    If[rows==={},"",reportHTMLTable[{"Variable","Dimension","Domain"},rows]]<>
    If[extras==={},"","<details><summary>Factors in the integrand</summary>"<>
      reportHTMLTable[{"Factor","Expression"}, {First[#],reportMath[reportTeX[Last[#]]]}&/@extras]<>"</details>"]<>
    "</article>"
]];

(* Region decisions of one cut, counted over its realizations and their
   distributed terms: the integrand itself, then each zero-bin overlap as the
   lines taken to their zero-bin mode and the lines kept. *)
assemblyReportEdge[label_,edgeIndex_Association] := With[{number=First[Flatten[{label}]]},
  "e_{"<>ToString[Lookup[edgeIndex,number,number]]<>"}"];
assemblyReportRegionLines[lines_List,declarations_Association,edgeIndex_Association] :=
  "["<>StringRiffle[(reportMath[assemblyReportEdge[#[[1]],edgeIndex]]<>" "<>reportField[#[[2]],declarations])&/@lines,", "]<>"]";
assemblyReportRegionTerm[None,_,_] := "Integrand";
assemblyReportRegionTerm[pair_Association,declarations_Association,edgeIndex_Association] :=
  "Zero-bin: "<>assemblyReportRegionLines[pair["Limit"],declarations,edgeIndex]<>" in their zero-bin mode, "<>
    assemblyReportRegionLines[pair["Kept"],declarations,edgeIndex]<>" unchanged";
assemblyReportRegionOutcome[record_Association,edgeIndex_Association] := Switch[record["Outcome"],
  "Retained","Kept",
  "Scaleless",Which[
    KeyExistsQ[record,"Subintegral"],
      "Scaleless subintegral over "<>StringRiffle[reportMath[assemblyReportEdge[#,edgeIndex]]&/@record["Subintegral"],", "]<>
        " (Lee-Pomeransky polynomial quasi-homogeneous)",
    record["ZeroBin"]=!=None,Switch[record["Scaling"],
      "Integrand","Scaleless: a face of the integrand term's scaleless parametric form",
      "Face","Scaleless parametric face, homogeneous along its own direction",
      _,"Scaleless parametric face, homogeneous along a direction of its normal space"],
    True,"Scaleless"<>If[KeyExistsQ[record,"Degree"],", degree "<>reportMath[reportTeX[record["Degree"]]],""]<>
      If[AssociationQ[Lookup[record,"Scaling"]]," under the weights of "<>reportMath["(n\\!\\cdot\\!k,\\;\\bar n\\!\\cdot\\!k,\\;k_\\perp)"]<>" "<>
        StringRiffle[KeyValueMap[reportMath[assemblyReportEdge[#1,edgeIndex]<>":"<>reportTeX[#2]]&,record["Scaling"]],", "],""]],
  "EmptySupport","Empty support",
  _,record["Outcome"]];
assemblyReportRegions[regions_List,declarations_Association,edgeIndex_Association] := If[regions==={},"",
  "<details><summary>Scaleless test and zero-bin subtraction</summary>"<>
  reportHTMLTable[{"Term","Decision","Count"},
    {assemblyReportRegionTerm[#["ZeroBin"],declarations,edgeIndex],assemblyReportRegionOutcome[#,edgeIndex],
      ToString[#["Count"]]}&/@SortBy[regions,{#["ZeroBin"]=!=None&,Lookup[#,"ZeroBin"]&,#["Outcome"]&}]]<>"</details>"];

assemblyReportHTML[result_?(RecordQ["AssemblyStage"]),inputReport_:None,overviewReport_:None] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters,$reportFrameworkUsed},Module[
  {data,integrals,declarations,source,conventions,sections,forwardGraphs,topology,vertices,edges,classification,
   cutRows,navigation,fields,vertexIndex,endpoint,regions,summary},
  navigation=reportNavigation[<|"Calculation overview"->overviewReport,"Graph generation"->inputReport|>];
  data=result;integrals=data["Integrals"];declarations=data["Presentation"];
  reportInitialize[declarations];source=reportSource[declarations];
  forwardGraphs=AssociationThread[Lookup[data["ForwardGraphs"],"ForwardGraphNumber",{}],Lookup[data["ForwardGraphs"],"Topology",{}]];
  sections=StringJoin[Map[Function[c,
    topology=forwardGraphs[c["ForwardGraphNumber"]];vertices=topology["Vertices"];edges=topology["Edges"];
    vertexIndex=AssociationThread[Lookup[vertices,"VertexNumber"],Range[Length[vertices]]];
    endpoint[vertex_,leg_]:=reportMath["(v_{"<>ToString[vertexIndex[vertex]]<>"},"<>ToString[leg]<>")"]<>" "<>
      reportField[vertices[[vertexIndex[vertex]]]["Fields"][[leg]],declarations];
    classification=graphReportClassification[data["Classification"],c["CutID"]];
    "<section><h2>"<>If[inputReport===None,"Forward graph "<>ToString[c["ForwardGraphNumber"]],
      "<a href='"<>reportEscape[inputReport<>"#forward-graph-"<>ToString[c["ForwardGraphNumber"]]]<>
        "'>Forward graph "<>ToString[c["ForwardGraphNumber"]]<>"</a>"]<>" · Cut "<>ToString[c["CutNumber"]]<>
      If[data["Classification"]===None,""," · "<>classification["WholeContributionClass"]]<>"</h2>"<>
    reportHTMLTable[{"Cut","Value"},{{"Final-state particles",StringRiffle[reportField[#["Field"],declarations]&/@c["FinalState"],", "]},
      {reportMath[reportFramework["BranchLoopNumbers"]],ToString[c["BranchLoopNumbers"]["T"]]<>", "<>
        ToString[c["BranchLoopNumbers"]["AntiT"]]},
      {"Combinatorial factor ("<>reportMath[reportFramework["SymmetryFactor"]]<>" times the flavor sums)",
        reportMath[reportTeX[c["WeightFactors"]["CombinatorialFactor"]]]},
      {"Equivalent cuts",ToString[c["WeightFactors"]["CutOrbitMultiplicity"]]}}]<>
    assemblyReportRegions[c["RegionDecisions"],declarations,
      AssociationThread[Lookup[edges,"EdgeNumber"],Range[Length[edges]]]]<>
    StringJoin[assemblyReportTask[integrals[[#]],#]&/@c["IntegralNumbers"]]<>
    "<details><summary>Propagators and cut</summary>"<>
    reportHTMLTable[{"Propagator","Endpoint 1 (vertex, leg) and field","Endpoint 2 (vertex, leg) and field","Cut"},
      MapIndexed[Function[{e,i},{reportMath[reportFramework["Propagator"];"e_{"<>ToString[First[i]]<>"}"],
        endpoint[e["TailVertex"],e["TailLeg"]],endpoint[e["HeadVertex"],e["HeadLeg"]],
        If[MemberQ[c["CutEdges"],e["EdgeNumber"]],"Yes","No"]}],edges]]<>
    "</details></section>"
  ],data["CutContributions"]]];
  conventions=reportConventions[declarations];
  fields=reportFieldLegend[Join[
    Flatten[Lookup[#["Topology"]["Edges"],"Field",{}]&/@data["ForwardGraphs"]],
    Flatten[Lookup[#["FinalState"],"Field",{}]&/@data["CutContributions"]]],declarations];
  cutRows=Map[{#["ForwardGraphNumber"],Count[Lookup[data["CutContributions"],"ForwardGraphNumber",{}],#["ForwardGraphNumber"]]}&,data["ForwardGraphs"]];
  regions=Join@@Lookup[data["CutContributions"],"RegionDecisions",{}];
  summary=reportHTMLTable[{"Integral assembly","Value"},{
    {"Bare contribution",reportMath[reportBareSymbol[<|"Presentation"->declarations,"LoopOrder"->data["Request"]["LoopOrder"]|>]<>
      "=\\sum_k "<>reportFramework["Integral"]]},
    {"Loop order",reportMath[reportFramework["LoopOrder"]<>"="<>ToString[data["Request"]["LoopOrder"]]]}}]<>
    reportTextTable[{"Count","Value"},{
      {"Forward graphs",Length[data["ForwardGraphs"]]},{"Nonzero cuts",Length[data["CutContributions"]]},
      {"Integrals",Length[integrals]},
      {"Integrand terms proven scaleless",Total[Lookup[Select[regions,#["ZeroBin"]===None && #["Outcome"]==="Scaleless"&],"Count",{}]]},
      {"Zero-bin overlap terms, all zero",Total[Lookup[Select[regions,#["ZeroBin"]=!=None&],"Count",{}]]}}];
  reportDocument["Integral assembly — "<>declarations["Source"]["Name"],source<>
    "<h2>Integral assembly</h2>"<>
    navigation<>summary<>graphReportBorn[data["Classification"],declarations]<>conventions<>
    "<section id='framework-notation'><h2>Framework notation</h2>"<>reportFrameworkNotation[]<>"</section>"<>fields<>
    "<details><summary>Nonzero cuts per forward graph</summary>"<>reportTextTable[{"Forward graph","Nonzero cuts"},cutRows]<>"</details>"<>sections,
    "ProgressiveMath"->True]
]],reportTag];
Options[WriteBareIntegralAssemblyReport]={"InputReport"->None,"OverviewReport"->None};
WriteBareIntegralAssemblyReport[path_String,result_?(RecordQ["AssemblyStage"]),OptionsPattern[]] := Module[{html},
  html=assemblyReportHTML[result,OptionValue["InputReport"],OptionValue["OverviewReport"]];
  If[FailureQ[html],html,stageWriteFile[path,html,"Text"]]
];
WriteBareIntegralAssemblyReport[___] := Failure["ExplicitPathAndBareIntegralAssemblyResultRequired",<||>];
