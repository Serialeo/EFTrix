(* The report reads the final expression and its separately declared context.
   Integral links explain the assembly without retaining the evaluation tree. *)
ClearAll[reportBareOrder,reportBareSymbol,reportBareExpression,bareMatrixElementReportHTML,
  WriteBareMatrixElementReport];
reportBareOrder[0] := "Tree-level bare contribution";
reportBareOrder[1] := "One-loop bare contribution";
reportBareOrder[n_Integer] := ToString[n]<>"-loop bare contribution";
reportBareSymbol[context_Association] := Module[{tex=Lookup[context["Presentation"]["Source"],"TeX",None]},
  If[!StringQ[tex] || StringTrim[tex]==="",
    Throw[Failure["DeclaredMatrixElementNotationRequired",<||>],reportTag]];
  "{"<>tex<>"}^{("<>ToString[context["LoopOrder"]]<>")}"
];
reportBareExpression[bare_BareMatrixElementIR,context_Association] :=
  reportDisplay[reportBareSymbol[context]<>"="<>reportTeX[bare[[2,"Expression"]]]];

bareMatrixElementReportHTML[result_BareMatrixElementResult,inputReport_:None,overviewReport_:None] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters},Module[
  {check,data,context,bare,presentation,groups,terms,navigation},
  check=ValidateBareMatrixElementResult[result];If[FailureQ[check],Return[check,Module]];
  navigation=reportNavigation[<|"Calculation overview"->overviewReport,"Integral results"->inputReport|>];
  data=result[[1]];context=data["ReportContext"];bare=data["MatrixElement"];
  presentation=context["Presentation"];groups=context["IntegralGroups"];
  reportInitialize[presentation,<|"AnalyticContext"->bare[[2,"AnalyticContext"]]|>];
  terms=Map[Function[group,With[{links=Map[Function[n,
    If[inputReport===None,reportMath["I_{"<>ToString[n]<>"}"],
      "<a href='"<>graphReportEscape[inputReport<>"#integral-"<>ToString[n]]<>"'>"<>
        reportMath["I_{"<>ToString[n]<>"}"]<>"</a>"]],group]},
    If[Length[group]>1,"("<>StringRiffle[links," + "]<>")",First[links]]]],groups];
  reportDocument["Bare matrix element — "<>presentation["Source"]["Name"],
    "<p class='eyebrow'>"<>graphReportEscape[presentation["Source"]["Name"]]<>"</p>"<>
    "<h1>Bare matrix element</h1><p>"<>reportBareOrder[context["LoopOrder"]]<>"</p>"<>navigation<>
    "<section id='result'><h2>Result</h2>"<>reportBareExpression[bare,context]<>"</section>"<>
    "<section id='assembly'><h2>Assembly</h2><p class='integral-sum'>"<>
      reportMath[reportBareSymbol[context]<>"="]<>" "<>StringRiffle[terms," + "]<>"</p></section>"]
]],reportTag];

Options[WriteBareMatrixElementReport]={"InputReport"->None,"OverviewReport"->None};
WriteBareMatrixElementReport[path_String,result_BareMatrixElementResult,OptionsPattern[]] := Module[{html},
  html=bareMatrixElementReportHTML[result,OptionValue["InputReport"],OptionValue["OverviewReport"]];
  If[FailureQ[html],html,stageWriteFile[path,html,"Text"]]
];
WriteBareMatrixElementReport[___] := Failure["ExplicitPathAndBareMatrixElementResultRequired",<||>];
