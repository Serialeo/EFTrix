(* Explicit stage 08, the closing report of a calculation: the ordered
   expansion of stage 06 and the numerical integration of stage 07, both at
   the point of stage 07, compared coefficient by coefficient. It is computed
   once, without items; nothing is integrated or expanded. *)
ClearAll[bareComparisonSummary,CompareBareResults];

bareComparisonSummary[data_Association] := With[{comparison=data["Comparison"]},
  Join[comparison["Counts"],<|"Agreement"->comparison["Passed"],
    "MaxRelativeDifference"->comparison["MaxRelativeDifference"]|>]];

Options[CompareBareResults]={"StageDirectory"->None,"RelativeTolerance"->10^-5,"AbsoluteTolerance"->10^-10,"ErrorMultiplier"->5};
CompareBareResults[analytic_?(RecordQ["ExpansionStage"]),numerical_?(RecordQ["NumericalStage"]),settings_Association,
    OptionsPattern[]] := Module[{directory=OptionValue["StageDirectory"],point=numerical["NumericalIntegration"]["Point"],
    tolerance,coefficients,backend,values,data,written,links},
  If[directory=!=None && !(StringQ[directory] && DirectoryQ[directory]),
    Return[Failure["ExistingStageDirectoryRequired",<|"Directory"->directory|>]]];
  If[analytic["OrderedExpansion"]===None || FailureQ[analytic["OrderedExpansion"]],
    Return[Failure["CompleteOrderedExpansionRequired",<|"OrderedExpansion"->analytic["OrderedExpansion"]|>]]];
  coefficients=bareNumericalCoefficients[numerical];
  If[coefficients===None,Return[Failure["CompleteNumericalIntegrationRequired",<|"Summary"->bareNumericalSummary[numerical]|>]]];
  tolerance=<|"RelativeTolerance"->OptionValue["RelativeTolerance"],"AbsoluteTolerance"->OptionValue["AbsoluteTolerance"],
    "ErrorMultiplier"->OptionValue["ErrorMultiplier"]|>;
  If[!AllTrue[Values[tolerance],NumberQ[#] && TrueQ[#>=0]&],
    Return[Failure["NonnegativeNumericalTolerancesRequired",<|"Tolerance"->tolerance|>]]];
  backend=psdBackend[settings];If[FailureQ[backend],Return[backend]];
  values=numericalAnalyticCoefficients[analytic["OrderedExpansion"],analytic["Definitions"],point,backend];
  If[FailureQ[values],Return[values]];
  data=<|"Request"->numerical["Request"],"Presentation"->analytic["Presentation"],"Point"->point,
    "Tolerance"->tolerance,"Comparison"->numericalExpansionComparison[values,coefficients,tolerance]|>;
  If[directory===None,Return[data]];
  written=stageWriteResult[FileNameJoin[{directory,"08-comparison.wxf"}],data];If[FailureQ[written],Return[written]];
  written=comparisonReportHTML[data,Select[{"06-outer.html","07-numerical.html"},FileExistsQ[FileNameJoin[{directory,#}]]&],
    "index.html","08-comparison.wxf"];
  If[!FailureQ[written],written=stageWriteFile[FileNameJoin[{directory,"08-comparison.html"}],written,"Text"]];
  If[FailureQ[written],Return[Failure["StageReportsIncomplete",<|"Result"->data,"Cause"->written|>]]];
  links=SortBy[Select[FileNameTake/@FileNames["*.html",directory],bareStageRank[FileBaseName[#]]=!=None&],
    bareStageRank[FileBaseName[#]]&];
  written=WriteCalculationReport[FileNameJoin[{directory,"index.html"}],data,
    "StageReports"->(<|"Title"->bareStageTitle[#],"URL"->#|>&/@links)];
  If[FailureQ[written],Failure["StageReportsIncomplete",<|"Result"->data,"Cause"->written|>],data]
];
CompareBareResults[___] := Failure["ComparisonInputsRequired",<||>];
