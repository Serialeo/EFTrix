(* A single-request entry page. Links are supplied explicitly; linked files are
   neither discovered nor read, and no results from other requests are merged. *)
ClearAll[calculationReportData,calculationReportLinks,calculationReportHTML,WriteCalculationReport];
calculationReportData[result_GraphGenerationResult] := Module[{check,problem,spec,presentation},
  check=ValidateGraphGenerationResult[result];If[FailureQ[check],Return[check]];
  problem=result[[1,"Problem"]];spec=problem[[2,"CalculationSpecification",2]];
  presentation=reportDeclarations[problem];If[FailureQ[presentation],Return[presentation]];
  <|"LoopOrder"->spec["LoopOrder"],"Presentation"->presentation,"MatrixElement"->None|>
];
calculationReportData[result_BareIntegralAssemblyResult] := Module[{check},
  check=bareAssemblyResultCheck[result,False];If[FailureQ[check],Return[check]];
  <|"LoopOrder"->result[[1,"Request","LoopOrder"]],"Presentation"->result[[1,"Presentation"]],
    "MatrixElement"->None|>
];
calculationReportData[result_BareIntegralReductionResult] := Module[{check},
  check=ValidateBareIntegralReductionResult[result];If[FailureQ[check],Return[check]];
  <|"LoopOrder"->result[[1,"Request","LoopOrder"]],"Presentation"->result[[1,"Presentation"]],
    "MatrixElement"->None|>
];
calculationReportData[result_BareMatrixElementResult] := Module[{check},
  check=ValidateBareMatrixElementResult[result];If[FailureQ[check],Return[check]];
  Join[result[[1,"ReportContext"]],<|"MatrixElement"->result[[1,"MatrixElement"]]|>]
];
calculationReportData[_] := Failure["CalculationStageResultRequired",<||>];

calculationReportLinks[links_List] := If[
  AllTrue[links,AssociationQ[#] && Sort[Keys[#]]==={"Title","URL"} &&
    AllTrue[Values[#],StringQ[#] && StringTrim[#]=!=""&]&],
  If[links==={},"","<section id='calculation-details'><h2>Calculation details</h2><ol class='report-links'>"<>
    StringJoin[("<li><a href='"<>graphReportEscape[#["URL"]]<>"'>"<>
      graphReportEscape[#["Title"]]<>"</a></li>")&/@links]<>"</ol></section>"],
  Failure["ExplicitReportTitlesAndLinksRequired",<||>]];
calculationReportLinks[_] := Failure["ExplicitReportTitlesAndLinksRequired",<||>];

calculationReportHTML[result_,links_List] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters},Module[
  {data,presentation,source,model,navigation,formula="",description},
  data=calculationReportData[result];If[FailureQ[data],Return[data,Module]];
  navigation=calculationReportLinks[links];If[FailureQ[navigation],Return[navigation,Module]];
  presentation=data["Presentation"];source=presentation["Source"];model=presentation["Model"];
  If[!AllTrue[{source,model},StringQ[Lookup[#,"Name",None]] && StringTrim[#["Name"]]=!=""&],
    Return[Failure["DeclaredPhysicalReportTitleRequired",<||>],Module]];
  If[data["MatrixElement"]=!=None,
    reportInitialize[presentation,<|"AnalyticContext"->data["MatrixElement"][[2,"AnalyticContext"]]|>];
    formula="<section id='result'><h2>Result</h2>"<>reportBareExpression[data["MatrixElement"],data]<>"</section>"];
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
