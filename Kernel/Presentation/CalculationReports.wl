(* A single-request entry page. Links are supplied explicitly; linked files are
   neither discovered nor read, and no results from other requests are merged. *)
ClearAll[calculationReportData,calculationReportLinks,calculationReportHTML,WriteCalculationReport];
calculationReportData[result_GraphGenerationResult] := Module[{problem,spec,presentation},
  problem=result[[1,"Problem"]];spec=problem[[2,"CalculationSpecification",2]];
  presentation=reportDeclarations[problem];
  <|"LoopOrder"->spec["LoopOrder"],"Presentation"->presentation,"MatrixElement"->None|>
];
calculationReportData[result:(_BareIntegralAssemblyResult|_BareIntegralFamilyInventoryResult)] :=
  <|"LoopOrder"->result[[1,"Request","LoopOrder"]],"Presentation"->result[[1,"Presentation"]],
    "MatrixElement"->None|>;
calculationReportData[result_BareIntegralReductionResult] :=
  <|"LoopOrder"->result[[1,"Request","LoopOrder"]],"Presentation"->result[[1,"Presentation"]],
    "MatrixElement"->None,"Reduction"->result|>;
calculationReportData[result_BareMatrixElementResult] :=
  Join[result[[1,"ReportContext"]],<|"MatrixElement"->result[[1,"MatrixElement"]]|>];
calculationReportData[_] := Failure["CalculationStageResultRequired",<||>];

calculationReportLinks[links_List] := If[
  AllTrue[links,AssociationQ[#] && Sort[Keys[#]]==={"Title","URL"} &&
    StringQ[#["Title"]] && StringTrim[#["Title"]]=!="" && reportLinkQ[#["URL"]]&],
  If[links==={},"","<section id='calculation-details'><h2>Calculation details</h2><ol class='report-links'>"<>
    StringJoin[("<li><a href='"<>graphReportEscape[#["URL"]]<>"'>"<>
      graphReportEscape[#["Title"]]<>"</a></li>")&/@links]<>"</ol></section>"],
  Failure["ExplicitReportTitlesAndLinksRequired",<||>]];
calculationReportHTML[result_,links_List] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters},Module[
  {data,presentation,source,model,navigation,formula="",description,kinds,catalog},
  data=calculationReportData[result];If[FailureQ[data],Return[data,Module]];
  navigation=calculationReportLinks[links];If[FailureQ[navigation],Return[navigation,Module]];
  presentation=data["Presentation"];source=presentation["Source"];model=presentation["Model"];
  If[data["MatrixElement"]=!=None,
    reportInitialize[presentation,<|"AnalyticContext"->data["MatrixElement"][[2,"AnalyticContext"]]|>];
    formula="<section id='result'><h2>Result</h2>"<>reportBareExpression[data["MatrixElement"],data]<>"</section>"];
  If[KeyExistsQ[data,"Reduction"],
    kinds=#[[2,"Kind"]]&/@data["Reduction"][[1,"Outcomes"]];
    formula="<section id='result'><h2>Current stage</h2><p>"<>
      ToString[Length[kinds]]<>" nonzero source outcomes: "<>
      ToString[Count[kinds,"Value"]]<>" analytic results; "<>
      ToString[Count[kinds,"MasterCombination"]]<>" IBP master combinations; "<>
      ToString[Count[kinds,"Remainder"]]<>" remaining integrals.</p>"<>
      reductionReportPendingCollections[data["Reduction"][[1]]];
    If[KeyExistsQ[data["Reduction"][[1]],"MasterCatalog"],
      catalog=BareIntegralMasterCatalog[data["Reduction"]];
      formula=formula<>"<p>"<>ToString[Length[catalog["Families"]]]<>" master families; "<>
        ToString[Total[Length/@Lookup[catalog["Families"],"Masters"]]]<>" family-scoped masters.</p>"];
    formula=formula<>"</section>"];
  description=Lookup[source,"Description",""];
  reportDocument[source["Name"],
    "<p class='eyebrow'>"<>graphReportEscape[model["Name"]]<>"</p><h1>"<>
      graphReportEscape[source["Name"]]<>"</h1><p>"<>
      If[data["MatrixElement"]===None,"Perturbative loop order: "<>ToString[data["LoopOrder"]],
        reportBareOrder[data["LoopOrder"]]]<>"</p>"<>
      If[description==="","","<p>"<>graphReportEscape[description]<>"</p>"]<>formula<>navigation]
]],reportTag];

Options[WriteCalculationReport]={"StageReports"->{}};
WriteCalculationReport[path_String,result_,OptionsPattern[]] := Module[{html,links=OptionValue["StageReports"]},
  If[!ListQ[links],Return[Failure["ExplicitReportTitlesAndLinksRequired",<||>]]];
  html=calculationReportHTML[result,links];If[FailureQ[html],html,stageWriteFile[path,html,"Text"]]
];
WriteCalculationReport[___] := Failure["ExplicitPathAndCalculationStageRequired",<||>];
