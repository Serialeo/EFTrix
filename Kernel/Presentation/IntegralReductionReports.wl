(* Human report of the current mathematical stage. No method is selected or
   executed here; source bindings are used only for the readable integral map. Graph and cut
   interpretation belongs to the explicitly linked upstream report. *)
ClearAll[reductionReportHTML,reductionReportRemainder,reductionReportIndices,
  reductionReportIntegralLabel,WriteBareIntegralReductionReport];

reductionReportIndices[outcome_,index_Association] :=
  Sort[Lookup[index,reportKey[#["ID"]]]&/@outcome[[2,"Sources"]]];
reductionReportIntegralLabel[numbers_List] :=
  StringRiffle[("I_{"<>ToString[#]<>"}")&/@numbers," + "];

(* These are coordinate representations, with measure normalizations already
   in their densities. Local coordinate names do not declare physical input. *)
reductionReportRemainder[input_Association] := Block[{$reportLocalNames=<||>,$reportLocalCounts=<||>},Module[
  {variables=input["Integration"]["Variables"],expression=input["Expression"],name,i=0},
  Do[i++;name=Switch[v["Role"],"Integration","\\ell_{","Transverse","k_{\\perp ",_,"x_{"]<>ToString[i]<>"}";
    AssociateTo[$reportLocalNames,reportKey[v["Variable"]]->name],{v,variables}];
  expression=expression/.IRTensor[_,{},args_List,p_Association]/;
    Lookup[p,"AlgebraRole",None]==="MomentumMeasure" && Length[args]===1 &&
      MemberQ[Lookup[variables,"Variable",{}],First[args]]:>IRScalar[1];
  StringJoin[("\\int_{"<>reportDomain[#["Domain"],#["Variable"]]<>"}"<>
    reportDifferential[#["Variable"],#["Dimension"]])&/@variables]<>
    "\\;\\left["<>reportTeX[expression]<>"\\right]"
]];

reductionReportRemainder[input_IBPSourceEvaluationRemainderIR] := Module[
  {validated, masterResults, rows},
  validated = ValidateIBPSourceEvaluationRemainderIR[input];
  If[FailureQ[validated], Throw[validated, reportTag]];
  masterResults = validated[[2, "MasterResults"]];
  rows = Flatten@MapIndexed[
    Function[{result, familyIndex},
      If[MatchQ[result, _IBPMasterEvaluationRemainderIR],
        Map[
          Function[master,
            "I^{(" <> ToString[First[familyIndex]] <> ")}_{" <>
              StringRiffle[ToString /@ master[[2]], ","] <> "}"
          ],
          result[[2, "RemainingMasters"]]
        ],
        {}
      ]
    ],
    masterResults
  ];
  "\\left\\{" <> StringRiffle[rows, ",\\;"] <> "\\right\\}"
];

reductionReportRemainder[_] := Throw[Failure["UnsupportedRemainingIntegralNotation",<||>],reportTag];

reductionReportHTML[result_BareIntegralReductionResult,inputReport_:None,overviewReport_:None] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters},Module[
  {data,declarations,context,index,outcomes,rows,sections,analytic,numbers,resultLabel,links,navigation},
  navigation=reportNavigation[<|"Calculation overview"->overviewReport,"Input integrals"->inputReport|>];
  data=result[[1]];declarations=data["Presentation"];outcomes=data["Outcomes"];
  analytic=bareMergeAnalyticContexts[#[[2,"AnalyticContext"]]&/@outcomes];
  If[FailureQ[analytic],Return[analytic,Module]];
  context=Join[data["IntegrationContext"],<|"AnalyticContext"->analytic|>];
  reportInitialize[declarations,context];
  index=AssociationThread[reportKey[#["ID"]]&/@data["SourceBindings"],Range[Length[data["SourceBindings"]]]];
  rows=MapIndexed[Function[{item,position},
    numbers=reductionReportIndices[item,index];
    links=Map[Function[n,
      "<span id='integral-"<>ToString[n]<>"'>"<>
        If[inputReport===None,reportMath["I_{"<>ToString[n]<>"}"],
          "<a href='"<>graphReportEscape[inputReport<>"#integral-"<>ToString[n]]<>"'>"<>
            reportMath["I_{"<>ToString[n]<>"}"]<>"</a>"]<>"</span>"],numbers];
    resultLabel=If[item[[2,"Kind"]]==="Value" && MemberQ[{0,IRScalar[0]},item[[2,"Expression"]]],
      reportMath["0"],"<a href='#reduction-"<>ToString[First[position]]<>"'>"<>
        If[item[[2,"Kind"]]==="Value","Analytic result","Remaining integral"]<>"</a>"];
    {StringRiffle[links," + "],resultLabel}],outcomes];
  sections=StringJoin@MapIndexed[Function[{item,position},
    If[item[[2,"Kind"]]==="Value" && MemberQ[{0,IRScalar[0]},item[[2,"Expression"]]],"",
    numbers=reductionReportIndices[item,index];
    "<section id='reduction-"<>ToString[First[position]]<>"'><h2>"<>
      If[Length[numbers]===1,"Integral ","Integrals "]<>StringRiffle[ToString/@numbers,", "]<>"</h2>"<>
      reportDisplay[reductionReportIntegralLabel[numbers]<>"="<>
        If[item[[2,"Kind"]]==="Value",reportTeX[item[[2,"Expression"]]],
          reductionReportRemainder[item[[2,"Integral"]]]]]<>"</section>"]],outcomes];
  reportDocument["Integral reduction — "<>declarations["Source"]["Name"],
    "<p class='eyebrow'>"<>graphReportEscape[declarations["Source"]["Name"]]<>"</p>"<>
    "<h1>Integral reduction</h1>"<>navigation<>
    reportHTMLTable[{"Integral","Result"},rows]<>sections]
]],reportTag];

Options[WriteBareIntegralReductionReport]={"InputReport"->None,"OverviewReport"->None};
WriteBareIntegralReductionReport[path_String,result_BareIntegralReductionResult,OptionsPattern[]] := Module[{html},
  html=reductionReportHTML[result,OptionValue["InputReport"],OptionValue["OverviewReport"]];
  Which[FailureQ[html],html,StringQ[html],stageWriteFile[path,html,"Text"],
    True,Failure["HumanMathematicalReportRequired",<||>]]
];
WriteBareIntegralReductionReport[___] := Failure["ExplicitPathAndBareIntegralReductionResultRequired",<||>];
