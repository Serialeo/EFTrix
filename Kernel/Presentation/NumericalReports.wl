(* Reports of stage 07, the numerical integration, and stage 08, its
   comparison with the ordered expansion of stage 06. They display recorded
   values only: nothing is integrated, expanded or compared when a report is
   written. *)
ClearAll[numericalReportReal,numericalReportNumber,numericalReportCoefficient,numericalReportPathNote,
  numericalReportHTML,WriteBareNumericalReport,comparisonReportHTML];

numericalReportReal[value_] := Module[{mantissa,exponent,decimal},
  decimal[x_] := StringDelete[StringTrim[ToString[NumberForm[N[x],10,ExponentFunction->(Null&)],OutputForm]],
    "."~~EndOfString];
  If[TrueQ[value==0],Return["0"]];
  If[10^-4<=Abs[value]<10^6,Return[decimal[value]]];
  {mantissa,exponent}=MantissaExponent[N[value]];
  If[decimal[10 mantissa]==="1","10^{"<>ToString[exponent-1]<>"}",decimal[10 mantissa]<>"\\times 10^{"<>ToString[exponent-1]<>"}"]
];
numericalReportNumber[value_] := If[MissingQ[value],"&mdash;",reportMath[
  If[Head[value]===Complex,numericalReportReal[Re[value]]<>If[Im[value]<0," - "," + "]<>
    numericalReportReal[Abs[Im[value]]]<>"i",numericalReportReal[value]]]];
numericalReportCoefficient[path_List] := StringRiffle[Map[Function[step,Switch[First[step],
  "Laurent",reportMath["["<>reportTeX[step[[2]]-step[[3]]]<>"]^{"<>ToString[step[[4]]]<>"}"],
  "PrincipalPart",reportMath["["<>reportTeX[step[[2]]-step[[3]]]<>"]^{-"<>ToString[step[[4]]]<>"}"],
  "Remainder","remainder in "<>reportMath[reportTeX[step[[2]]]]]],path],"; "];
numericalReportPathNote[] := "A coefficient is named by its path through the ordered limits: "<>reportMath["[x-a]^{n}"]<>
  " is the coefficient of "<>reportMath["(x-a)^{n}"]<>" in a Laurent step, "<>reportMath["[p-L]^{-m}"]<>
  " the residue of the pole of order "<>reportMath["m"]<>" in "<>reportMath["p"]<>" at "<>reportMath["L"]<>
  ", and the remainder in "<>reportMath["p"]<>" what remains after its principal parts. "<>
  "The scale of a numerical coefficient is the sum of the absolute values of the sector integrals it adds.";

(* Stage 07 under the problem header of the stage reports: the counts, the
   integration target, the notation of the point and the ordered limits, and
   one row per coefficient of the sum of all groups. *)
numericalReportHTML[data_Association,inputReport_,overviewReport_,dataFile_] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters,$reportParts={},$reportFrameworkUsed},Module[
  {summary=bareNumericalSummary[data],config=data["NumericalIntegration"],declarations=data["Presentation"],
   title="Numerical integration",navigation,point,target,lead,counts,criteria,coefficients,table},
  navigation=reportNavigation[Join[<|"Calculation overview"->overviewReport|>,
    If[inputReport===None,<||>,<|bareStageTitle[FileNameTake[inputReport]]->inputReport|>]]];
  reportInitialize[declarations];
  point=StringRiffle[(reportMath[reportTeX[First[#]]<>"="<>reportTeX[Last[#]]])&/@config["Point"],", "];
  target=config["Backend"]["RelativeError"];
  lead="<p>The integrals "<>reportMath[reportFramework["Integral"]]<>" of stage 02 are integrated numerically with "<>
    "pySecDec at the point "<>point<>", in groups formed from their parametrization alone; no result of stages 03&ndash;06 "<>
    "enters. The coefficients of the sum of all groups in the declared ordered limits are the numerical ordered expansion "<>
    "of the bare contribution.</p>";
  counts=reportHTMLTable[{title,"Count"},{
    {"Integrals",ToString[summary["Integrals"]]},
    {"Numerical groups completed",ToString[summary["CompletedGroups"]]<>" / "<>ToString[summary["Groups"]]},
    {"Coefficients",ToString[summary["Coefficients"]]},
    {"Error estimates within the target",ToString[summary["RequestedAccuracyMet"]]}}]<>
    If[dataFile===None,"","<p><a href='"<>reportEscape[dataFile]<>
      "' download>Stage data</a>: the numerical groups and their recorded items.</p>"];
  criteria="<p>"<>numericalReportPathNote[]<>" The integration target of a coefficient is an estimated error of at most "<>
    numericalReportNumber[target]<>" &times; scale. An estimated error is not a certified bound. "<>
    "Values, including roundoff-sized residuals, are shown without chopping.</p>";
  coefficients=bareNumericalCoefficients[data];
  table=If[coefficients===None,
    Module[{pending=Select[bareNumericalKeys[data],!KeyExistsQ[data["Items"],#]&]},
      "<section id='coefficients'><h2>Coefficients</h2><p>Pending groups: "<>StringRiffle[pending,", "]<>".</p>"<>
        StringJoin[KeyValueMap["<p>"<>reportEscape[#1]<>": "<>
          reportEscape[If[FailureQ[#2["Result"]],#2["Result"][[1]],"The integration did not produce a completed value."]]<>"</p>"&,
          KeyTake[data["Failures"],pending]]]<>"</section>"],
    "<section id='coefficients'><h2>Coefficients</h2><div style='overflow-x:auto'><table><thead><tr><th>Coefficient</th>"<>
      "<th>Numerical</th><th>Estimated error</th><th>Scale</th><th>Error within target</th></tr></thead><tbody>"<>
      StringJoin[KeyValueMap[Function[{path,c},"<tr><td>"<>numericalReportCoefficient[path]<>"</td><td>"<>
        numericalReportNumber[c["Value"]]<>"</td><td>"<>numericalReportNumber[c["Error"]]<>"</td><td>"<>
        numericalReportNumber[c["Scale"]]<>"</td><td>"<>If[TrueQ[c["Error"]<=target c["Scale"]],"Yes","No"]<>"</td></tr>"],
        coefficients]]<>"</tbody></table></div></section>"];
  reportDocument[title<>" — "<>declarations["Source"]["Name"],
    reportSource[declarations]<>"<h2>"<>title<>"</h2>"<>navigation<>lead<>counts<>criteria<>table<>
    reportConventions[declarations]<>
    "<section id='framework-notation'><h2>Framework notation</h2>"<>reportFrameworkNotation[]<>"</section>"]
]],reportTag];

Options[WriteBareNumericalReport]={"InputReport"->None,"OverviewReport"->None};
WriteBareNumericalReport[path_String,data_?(RecordQ["NumericalStage"]),OptionsPattern[]] := Module[{links,html},
  links={OptionValue["InputReport"],OptionValue["OverviewReport"]};
  If[!AllTrue[links,#===None || reportLinkQ[#]&],Return[Failure["ExplicitReportLinksRequired",<|"Links"->links|>]]];
  html=numericalReportHTML[data,First[links],Last[links],reportCompanionDataFile[path]];
  If[FailureQ[html],html,stageWriteFile[path,html,"Text"]]
];
WriteBareNumericalReport[___] := Failure["ExplicitPathAndNumericalStageRequired",<||>];

(* Stage 08: the agreement criterion and one row per coefficient of either
   side, the analytic value of stage 06 against the numerical value of
   stage 07. *)
comparisonReportHTML[data_Association,inputReports_List,overviewReport_,dataFile_String] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters,$reportParts={},$reportFrameworkUsed},Module[
  {summary=bareComparisonSummary[data],comparison=data["Comparison"],declarations=data["Presentation"],
   tolerance=data["Tolerance"],title="Numerical and analytic comparison",navigation,point,lead,counts,criteria,rows},
  navigation=reportNavigation[Join[<|"Calculation overview"->overviewReport|>,
    Association[(bareStageTitle[FileNameTake[#]]->#)&/@inputReports]]];
  reportInitialize[declarations];
  point=StringRiffle[(reportMath[reportTeX[First[#]]<>"="<>reportTeX[Last[#]]])&/@data["Point"],", "];
  lead="<p>The ordered expansion of stage 06 and the numerical integration of the integrals "<>
    reportMath[reportFramework["Integral"]]<>" of stage 02 in stage 07 are compared coefficient by coefficient at the point "<>
    point<>". The analytic coefficients are evaluated there to 40 digits, their multiple polylogarithms by GiNaC.</p>";
  counts=reportHTMLTable[{title,"Count"},{
    {"Coefficients compared",ToString[summary["Compared"]]},
    {"Coefficients in agreement",ToString[summary["Passed"]]}}]<>
    "<p>Largest relative difference of a nonzero analytic coefficient: "<>numericalReportNumber[summary["MaxRelativeDifference"]]<>
    ". <a href='"<>reportEscape[dataFile]<>"' download>Comparison data</a>.</p>";
  criteria="<p>"<>numericalReportPathNote[]<>" A coefficient agrees when |numerical &minus; analytic| &le; max("<>
    numericalReportNumber[tolerance["ErrorMultiplier"]]<>" &times; estimated error, "<>
    numericalReportNumber[tolerance["RelativeTolerance"]]<>" &times; max(|analytic|, scale), "<>
    numericalReportNumber[tolerance["AbsoluteTolerance"]]<>"). An estimated error is not a certified bound. "<>
    "Values, including roundoff-sized residuals, are shown without chopping.</p>";
  rows=Map[Function[row,"<tr><td>"<>numericalReportCoefficient[row["Coefficient"]]<>"</td><td>"<>
    numericalReportNumber[row["Analytic"]]<>"</td><td>"<>numericalReportNumber[row["Numerical"]]<>"</td><td>"<>
    numericalReportNumber[row["Error"]]<>"</td><td>"<>numericalReportNumber[row["AbsoluteDifference"]]<>"</td><td>"<>
    numericalReportNumber[row["RelativeDifference"]]<>"</td><td>"<>If[row["Passed"],"Yes","No"]<>"</td></tr>"],
    comparison["Coefficients"]];
  reportDocument[title<>" — "<>declarations["Source"]["Name"],
    reportSource[declarations]<>"<h2>"<>title<>"</h2>"<>navigation<>lead<>counts<>criteria<>
    "<section id='comparison'><h2>Coefficients</h2><div style='overflow-x:auto'><table><thead><tr><th>Coefficient</th>"<>
    "<th>Analytic</th><th>Numerical</th><th>Estimated error</th><th>Absolute difference</th><th>Relative difference</th>"<>
    "<th>Agreement</th></tr></thead><tbody>"<>StringJoin[rows]<>"</tbody></table></div></section>"<>
    reportConventions[declarations]<>
    "<section id='framework-notation'><h2>Framework notation</h2>"<>reportFrameworkNotation[]<>"</section>"]
]],reportTag];
