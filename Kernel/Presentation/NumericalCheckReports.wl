(* Stage 07 displays recorded values only. It never integrates, expands or
   reevaluates the comparison when a report is written. *)
ClearAll[numericalReportReal,numericalReportNumber,numericalReportCoefficient,numericalReportHTML,WriteBareNumericalCheckReport];
numericalReportReal[value_] := Module[{mantissa,exponent,decimal},
  decimal[x_] := StringTrim[ToString[NumberForm[N[x],10,ExponentFunction->(Null&)],OutputForm]];
  If[TrueQ[value==0],Return["0"]];
  If[10^-4<=Abs[value]<10^6,Return[decimal[value]]];
  {mantissa,exponent}=MantissaExponent[N[value]];
  decimal[10 mantissa]<>"\\times 10^{"<>ToString[exponent-1]<>"}"
];
numericalReportNumber[value_] := If[MissingQ[value],"&mdash;",reportMath[
  If[Head[value]===Complex,numericalReportReal[Re[value]]<>If[Im[value]<0," - "," + "]<>
    numericalReportReal[Abs[Im[value]]]<>"i",numericalReportReal[value]]]];
numericalReportCoefficient[path_List] := StringRiffle[Map[Function[step,Switch[First[step],
  "Laurent",reportMath["["<>reportTeX[step[[2]]-step[[3]]]<>"]^{"<>ToString[step[[4]]]<>"}"],
  "PrincipalPart",reportMath["["<>reportTeX[step[[2]]-step[[3]]]<>"]^{-"<>ToString[step[[4]]]<>"}"],
  "Remainder","remainder in "<>reportMath[reportTeX[step[[2]]]]]],path],"; "];

numericalReportHTML[data_Association,links_Association,dataFile_String] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters,$reportParts={}},Module[
  {summary=bareNumericalSummary[data],config=data["NumericalCheck"],body,groups,items=data["Items"],point,tolerance},
  reportInitialize[data["Presentation"]];
  point=StringRiffle[(reportMath[reportTeX[First[#]]<>"="<>reportTeX[Last[#]]])&/@config["Point"],", "];
  tolerance=config["Tolerance"];
  body="<h1>Independent numerical verification</h1><p>"<>
    StringRiffle[KeyValueMap[If[#2===None,Nothing,"<a href='"<>graphReportEscape[#2]<>"'>"<>#1<>"</a>"]&,links]," &middot; "]<>
    " &middot; <a href='"<>graphReportEscape[dataFile]<>"' download>Stage data</a></p>"<>
    "<p>The original source integrals of stage 02 are evaluated independently with pySecDec. "<>
    "The sum of all groups is compared with the ordered expansion of stage 06. No analytic value enters the numerical evaluator.</p>"<>
    "<p>Point: "<>point<>".</p><p>"<>ToString[summary["Sources"]]<>" sources; "<>
    ToString[summary["CompletedGroups"]]<>" / "<>ToString[summary["Groups"]]<>" groups completed; "<>
    ToString[summary["Passed"]]<>" / "<>ToString[summary["Compared"]]<>" coefficient comparisons passed.</p>"<>
    "<p>The scale of a numerical coefficient is the sum of the absolute values of the sector integrals it adds. "<>
    "Agreement: absolute difference &le; max("<>numericalReportNumber[tolerance["ErrorMultiplier"]]<>
    " &times; estimated error, "<>numericalReportNumber[tolerance["RelativeTolerance"]]<>" &times; max(|reference|, scale), "<>
    numericalReportNumber[tolerance["AbsoluteTolerance"]]<>" ).</p>"<>
    "<p>Integration target per coefficient: "<>numericalReportNumber[config["Backend"]["RelativeError"]]<>
    " &times; scale. "<>
    ToString[summary["RequestedAccuracyMet"]]<>" / "<>ToString[summary["Compared"]]<>
    " final coefficient error estimates meet this target. An estimated error is not a certified bound; "<>
    "an accuracy shortfall does not by itself mean disagreement. Values, including roundoff-sized residuals, are shown without chopping.</p>";
  groups=Module[{key=bareNumericalKey["Comparison",1],pending,failures,check,rows},
    pending=Select[Join[bareNumericalKeys[data,"Numerical"],bareNumericalKeys[data,"Reference"],{key}],!KeyExistsQ[items,#]&];
    failures=KeyTake[data["Failures"],pending];
    If[!KeyExistsQ[items,key],Return["<section><h2>Comparison</h2><p>Pending: "<>StringRiffle[pending,", "]<>".</p>"<>
      StringJoin[KeyValueMap["<p>"<>graphReportEscape[#1]<>": "<>
        graphReportEscape[If[FailureQ[#2["Result"]],#2["Result"][[1]],"The operation did not produce a completed value."]]<>"</p>"&,failures]]<>"</section>",Module]];
    check=items[key]["Result"];
    rows=Map[Function[row,"<tr><td>"<>numericalReportCoefficient[row["Coefficient"]]<>"</td><td>"<>
      numericalReportNumber[row["Reference"]]<>"</td><td>"<>numericalReportNumber[row["Value"]]<>"</td><td>"<>
      numericalReportNumber[row["Error"]]<>"</td><td>"<>numericalReportNumber[row["AbsoluteDifference"]]<>"</td><td>"<>
      numericalReportNumber[row["RelativeDifference"]]<>"</td><td>"<>If[row["Passed"],"Pass","Fail"]<>"</td><td>"<>
      If[row["RequestedAccuracyMet"],"Met","Not met"]<>"</td></tr>"],check["Coefficients"]];
    "<section><h2>Comparison</h2><p>Numerical groups: "<>ToString[Length[data["Groups"]]]<>
      "; analytic outcomes: "<>ToString[Length[data["References"]]]<>".</p>"<>
      "<p>Maximum nonzero-coefficient relative difference: "<>numericalReportNumber[check["MaxRelativeDifference"]]<>
      ".</p><div style='overflow-x:auto'><table><thead><tr><th>Coefficient</th><th>Analytic</th><th>Numerical</th>"<>
      "<th>Estimated error</th><th>Absolute difference</th><th>Relative difference</th><th>Agreement</th><th>Accuracy target</th>"<>
      "</tr></thead><tbody>"<>StringJoin[rows]<>"</tbody></table></div></section>"];
  reportDocument["Independent numerical verification",body<>groups]
]],reportTag];

Options[WriteBareNumericalCheckReport]={"AssemblyReport"->None,"InputReport"->None,"OverviewReport"->None};
WriteBareNumericalCheckReport[path_String,data_?(RecordQ["NumericalCheckStage"]),OptionsPattern[]] := Module[{links,html},
  links=<|"Assembly"->OptionValue["AssemblyReport"],"Analytic expansion"->OptionValue["InputReport"],"Overview"->OptionValue["OverviewReport"]|>;
  If[!AllTrue[Values[links],#===None || reportLinkQ[#]&],Return[Failure["ExplicitReportLinksRequired",<|"Links"->links|>]]];
  html=numericalReportHTML[data,links,FileBaseName[path]<>".wxf"];
  If[FailureQ[html],html,stageWriteFile[path,html,"Text"]]
];
WriteBareNumericalCheckReport[___] := Failure["ExplicitPathAndNumericalCheckStageRequired",<||>];
