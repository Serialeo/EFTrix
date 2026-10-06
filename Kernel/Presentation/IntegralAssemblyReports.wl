(* Read-only stage reports. The complete expressions are typeset in TeX;
   declared physical notation and common geometry are printed once. *)
ClearAll[assemblyReportTask,assemblyReportEdge,assemblyReportRegionChain,assemblyReportRegionOutcome,assemblyReportRegions,
  assemblyReportHTML,WriteBareIntegralAssemblyReport];
assemblyReportTask[task_MathematicalIntegral,number_Integer] := Block[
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
  formula="I_{"<>ToString[number]<>"}="<>domains<>measures<>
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
   distributed terms: the integrand itself, then each zero-bin chain as the
   lines of its successive regions. *)
assemblyReportEdge[label_,edgeIndex_Association] := With[{number=First[Flatten[{label}]]},
  "e_{"<>ToString[Lookup[edgeIndex,number,number]]<>"}"];
assemblyReportRegionChain[{},_,_] := "Integrand";
assemblyReportRegionChain[chain_List,declarations_Association,edgeIndex_Association] := "Zero-bin "<>
  StringRiffle[Map[Function[label,"["<>StringRiffle[(reportMath[assemblyReportEdge[#[[1]],edgeIndex]]<>" "<>
    reportField[#[[2]],declarations])&/@label,", "]<>"]"],chain]," &rarr; "];
assemblyReportRegionOutcome[record_Association,edgeIndex_Association] := Switch[record["Outcome"],
  "Retained",If[record["Chain"]==={},"Kept","Kept as an integral"],
  "Scaleless",If[KeyExistsQ[record,"Subintegral"],
    "Scaleless subintegral over "<>StringRiffle[reportMath[assemblyReportEdge[#,edgeIndex]]&/@record["Subintegral"],", "]<>
      " (Lee-Pomeransky polynomial quasi-homogeneous)",
    "Scaleless"<>If[KeyExistsQ[record,"Degree"],", degree "<>reportMath[reportTeX[record["Degree"]]],""]<>Switch[Lookup[record,"Scaling"],
    "Subintegral",", through a scaleless loop subintegral (Lee-Pomeransky)",
    "Other"," under a homogeneous scaling of its leading term",
    _Association," under the weights of "<>reportMath["(n\\!\\cdot\\!k,\\;\\bar n\\!\\cdot\\!k,\\;k_\\perp)"]<>" "<>StringRiffle[KeyValueMap[
      reportMath[assemblyReportEdge[#1,edgeIndex]<>":"<>reportTeX[#2]]&,record["Scaling"]],", "],
    _,""]],
  "EmptySupport","Empty support",
  _,record["Outcome"]];
assemblyReportRegions[regions_List,declarations_Association,edgeIndex_Association] := If[regions==={},"",
  "<details><summary>Scaleless test and zero-bin subtraction</summary>"<>
  reportHTMLTable[{"Term","Decision","Count"},
    {assemblyReportRegionChain[#["Chain"],declarations,edgeIndex],assemblyReportRegionOutcome[#,edgeIndex],
      ToString[#["Count"]]}&/@SortBy[regions,{Length[#["Chain"]]&,#["Chain"]&,#["Outcome"]&}]]<>"</details>"];

assemblyReportHTML[result_BareIntegralAssemblyResult,inputReport_:None,overviewReport_:None] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters},Module[
  {data,tasks,declarations,source,conventions,sections,diagrams,topology,edges,cutEdges,classification,
   cutRows,context,navigation,fields,vertexNumbers,regions},
  navigation=reportNavigation[<|"Calculation overview"->overviewReport,"Generated diagrams"->inputReport|>];
  data=result[[1]];tasks=data["IntegralTasks"];declarations=data["Presentation"];context=data["IntegrationContext"];
  reportInitialize[declarations,context];source=reportSource[declarations];
  diagrams=AssociationThread[Lookup[data["Diagrams"],"DiagramNumber",{}],Lookup[data["Diagrams"],"Topology",{}]];
  sections=StringJoin[Map[Function[c,
    topology=diagrams[c["DiagramNumber"]];edges=topology["Edges"];
    vertexNumbers=AssociationThread[Lookup[topology["Vertices"],"VertexNumber"],Range[Length[topology["Vertices"]]]];
    cutEdges=Lookup[c["Topology"]["CutEdges"],"EdgeNumber",{}];
    classification=graphReportClassification[data["Classification"],c["CutGraphSignature"]];
    "<section><h2>"<>If[inputReport===None,"Diagram "<>ToString[c["DiagramNumber"]],
      "<a href='"<>graphReportEscape[inputReport<>"#diagram-"<>ToString[c["DiagramNumber"]]]<>
        "'>Diagram "<>ToString[c["DiagramNumber"]]<>"</a>"]<>" · Cut "<>ToString[c["CutNumber"]]<>
      If[data["Classification"]===None,""," · "<>classification["WholeContributionClass"]]<>"</h2>"<>
    reportHTMLTable[{"Contribution","Value"},{{"Final-state particles",If[c["Particles"]==={},"Vacuum",
      StringRiffle[reportField[#["Field"],declarations]&/@c["Particles"],", "]]},
      {"Loops in T / anti-T",ToString[c["BranchLoopOrders"]["T"]]<>" / "<>
        ToString[c["BranchLoopOrders"]["AntiT"]]},
      {reportMath["S"]<>":",reportMath[reportTeX[c["WeightFactors"]["DiagramCombinatorialFactor"]]]},
      {"Cut multiplicity",ToString[c["WeightFactors"]["CutOrbitMultiplicity"]]}}]<>
    assemblyReportRegions[c["Regions"],declarations,
      AssociationThread[Lookup[edges,"EdgeNumber"],Range[Length[edges]]]]<>
    StringJoin[assemblyReportTask[tasks[[#]],#]&/@c["TaskNumbers"]]<>
    "<details><summary>Propagators and cut</summary>"<>
    reportHTMLTable[{"Propagator","Vertices","Field","Cut"},MapIndexed[Function[{e,i},
      {reportMath["e_{"<>ToString[First[i]]<>"}"],
        reportMath["((v_{"<>ToString[vertexNumbers[e["SourceVertex"]]]<>"},"<>
          ToString[e["SourceLeg"]]<>"),(v_{"<>
          ToString[vertexNumbers[e["TargetVertex"]]]<>"},"<>
          ToString[e["TargetLeg"]]<>"))"],
        reportField[e["Field"],declarations],If[MemberQ[cutEdges,e["EdgeNumber"]],"Yes","No"]}],edges]]<>
    "</details></section>"
  ],data["Contributions"]]];
  conventions=reportConventions[declarations,context];
  fields=reportFieldLegend[Join[
    Flatten[Lookup[#["Topology"]["Edges"],"Field",{}]&/@data["Diagrams"]],
    Flatten[Lookup[#["Particles"],"Field",{}]&/@data["Contributions"]]],declarations];
  cutRows=Map[{#["DiagramNumber"],Count[Lookup[data["Contributions"],"DiagramNumber",{}],#["DiagramNumber"]]}&,data["Diagrams"]];
  regions=Join@@Lookup[data["Contributions"],"Regions",{}];
  reportDocument["Integral assembly — "<>declarations["Source"]["Name"],source<>
    "<h2>Integral assembly</h2>"<>
    navigation<>
    graphReportTable[{"Calculation","Value"},{{"Perturbative loop order",data["Request"]["LoopOrder"]},
      {"Contributing forward diagrams",Length[data["Diagrams"]]},{"Nonzero cut contributions",Length[data["Contributions"]]},
      {"Nonzero integrals",Length[tasks]},
      {"Integrand terms proven scaleless",Total[Lookup[Select[regions,#["Chain"]==={} && #["Outcome"]==="Scaleless"&],"Count",{}]]},
      {"Zero-bin terms",Total[Lookup[Select[regions,#["Chain"]=!={}&],"Count",{}]]},
      {"Zero-bin terms kept as integrals",Total[Lookup[Select[regions,#["Chain"]=!={} && #["Outcome"]==="Retained"&],"Count",{}]]}}]<>graphReportBorn[data["Classification"]]<>conventions<>fields<>
    "<details><summary>Diagram coverage</summary>"<>graphReportTable[{"Diagram","Cuts"},cutRows]<>"</details>"<>sections,
    "ProgressiveMath"->True]
]],reportTag];
Options[WriteBareIntegralAssemblyReport]={"InputReport"->None,"OverviewReport"->None};
WriteBareIntegralAssemblyReport[path_String,result_BareIntegralAssemblyResult,OptionsPattern[]] := Module[{html},
  html=assemblyReportHTML[result,OptionValue["InputReport"],OptionValue["OverviewReport"]];
  If[FailureQ[html],html,stageWriteFile[path,html,"Text"]]
];
WriteBareIntegralAssemblyReport[___] := Failure["ExplicitPathAndBareIntegralAssemblyResultRequired",<||>];
