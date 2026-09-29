(* Human report of the family stage. It reads the classification already
   stored in the stage; nothing is projected, classified or reduced here.
   Family-local momenta and invariants receive local report names. *)
ClearAll[familyReportNumbers,familyReportLink,familyReportLocalNames,familyReportClass,
  familyReportCollection,familyReportHTML,WriteBareIntegralFamilyInventoryReport];

familyReportNumbers[data_Association,indices_List] := Module[{index},
  index=AssociationThread[reportKey[#["ID"]]&/@data["SourceBindings"],Range[Length[data["SourceBindings"]]]];
  Sort@DeleteDuplicates[Lookup[index,reportKey[#["ID"]]]&/@Flatten[Lookup[data["Bindings"],indices],1]]
];
familyReportLink[n_Integer,inputReport_] := If[inputReport===None,reportMath["I_{"<>ToString[n]<>"}"],
  "<a href='"<>graphReportEscape[inputReport<>"#integral-"<>ToString[n]]<>"'>"<>
    reportMath["I_{"<>ToString[n]<>"}"]<>"</a>"];

(* Loop momenta, external momenta and any undeclared family symbol are local
   coordinates of this family, not physical declarations. *)
familyReportLocalNames[problem_IBPReductionProblemIR] := Module[{data=problem[[2]],symbols},
  $reportLocalNames=<||>;$reportLocalCounts=<||>;
  Scan[reportLocalName[#,"\\ell"]&,data["LoopMomenta"]];
  Scan[reportLocalName[#,"p"]&,data["ExternalMomenta"]];
  symbols=DeleteDuplicates@Cases[Lookup[data,{"Propagators","Parameters"}],_Symbol?(Context[#]=!="System`"&),Infinity];
  Scan[If[!KeyExistsQ[$reportNames,reportKey[#]],reportLocalName[#,"s"]]&,symbols]
];

familyReportClass[class_Association,collection_Association,data_Association,inputReport_,number_Integer] := Block[
  {$reportLocalNames=<||>,$reportLocalCounts=<||>},Module[
  {problem=class["MergedProblem"],family,propagators,cut,numbers,rows},
  familyReportLocalNames[problem];family=problem[[2]];
  propagators=family["Propagators"];cut=family["Cut"];
  numbers=familyReportNumbers[data,collection["SourceIndices"][[Lookup[class["Members"],"InputIndex"]]]];
  rows=MapIndexed[Function[{d,i},{reportMath["D_{"<>ToString[First[i]]<>"}"],reportMath[reportTeX[d]],
    If[ListQ[cut] && Length[cut]>=First[i] && MemberQ[{1,True},cut[[First[i]]]],"Yes","No"]}],propagators];
  "<section id='family-"<>ToString[number]<>"'><h2>Family "<>ToString[number]<>"</h2>"<>
    reportHTMLTable[{"Family","Value"},{
      {"Loop momenta",reportMath[reportTeX[family["LoopMomenta"]]]},
      {"External momenta",If[family["ExternalMomenta"]==={},"None",reportMath[reportTeX[family["ExternalMomenta"]]]]},
      {"Dimension",reportMath[reportTeX[family["Dimension"]]]},
      {"Member problems",ToString[class["MemberCount"]]},
      {"Merged target integrals",ToString[class["MergedTargetCount"]]},
      {"Input integrals",StringRiffle[familyReportLink[#,inputReport]&/@numbers,", "]}}]<>
    reportHTMLTable[{"Denominator","Expression","Cut"},rows]<>"</section>"
]];

familyReportCollection[collection_Association,data_Association,inputReport_,offset_Integer] := Module[
  {classes=Lookup[collection["Context"],"Classes",None],numbers},
  If[ListQ[classes] && AllTrue[classes,MatchQ[Lookup[#,"MergedProblem",None],_IBPReductionProblemIR]&],
    StringJoin@MapIndexed[familyReportClass[#1,collection,data,inputReport,offset+First[#2]]&,classes],
    numbers=familyReportNumbers[data,collection["SourceIndices"]];
    "<section><h2>Shared operation</h2>"<>reportHTMLTable[{"Shared operation","Value"},{
      {"Prepared items",ToString[Length[collection["Inputs"]]]},
      {"Input integrals",StringRiffle[familyReportLink[#,inputReport]&/@numbers,", "]}}]<>"</section>"]
];

familyReportHTML[result_BareIntegralFamilyInventoryResult,inputReport_:None,overviewReport_:None] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters},Module[
  {data=result[[1]],declarations,outcomes,analytic,familyCounts,offsets,sections,rows,numbers,label,outcomeSections,navigation,item},
  navigation=reportNavigation[<|"Calculation overview"->overviewReport,"Input integrals"->inputReport|>];
  declarations=data["Presentation"];outcomes=Values[data["Outcomes"]];
  analytic=If[outcomes==={},<||>,bareMergeAnalyticContexts[#[[2,"AnalyticContext"]]&/@outcomes]];
  If[FailureQ[analytic],Return[analytic,Module]];
  reportInitialize[declarations,Join[data["IntegrationContext"],If[analytic===<||>,<||>,<|"AnalyticContext"->analytic|>]]];
  familyCounts=Length[Lookup[#["Context"],"Classes",{0}]]&/@data["Collections"];
  offsets=Prepend[Accumulate[familyCounts],0];
  sections=StringJoin@MapIndexed[familyReportCollection[#1,data,inputReport,offsets[[First[#2]]]]&,data["Collections"]];
  rows={};outcomeSections="";
  Do[
    numbers=familyReportNumbers[data,{index}];
    item=data["Outcomes"][index];
    label=Which[item[[2,"Kind"]]==="Value" && MemberQ[{0,IRScalar[0]},item[[2,"Expression"]]],reportMath["0"],
      item[[2,"Kind"]]==="Value","<a href='#outcome-"<>ToString[index]<>"'>Analytic result</a>",
      True,"<a href='#outcome-"<>ToString[index]<>"'>Remaining integral</a>"];
    AppendTo[rows,{StringRiffle[familyReportLink[#,inputReport]&/@numbers," + "],label}];
    If[!(item[[2,"Kind"]]==="Value" && MemberQ[{0,IRScalar[0]},item[[2,"Expression"]]]),
      outcomeSections=outcomeSections<>"<section id='outcome-"<>ToString[index]<>"'><h2>"<>
        If[Length[numbers]===1,"Integral ","Integrals "]<>StringRiffle[ToString/@numbers,", "]<>"</h2>"<>
        reportDisplay[reductionReportIntegralLabel[numbers]<>"="<>
          If[item[[2,"Kind"]]==="Value",reportTeX[item[[2,"Expression"]]],
            reductionReportRemainder[item[[2,"Integral"]]]]]<>"</section>"],
    {index,Keys[data["Outcomes"]]}];
  reportDocument["Integral families — "<>declarations["Source"]["Name"],
    "<p class='eyebrow'>"<>graphReportEscape[declarations["Source"]["Name"]]<>"</p>"<>
    "<h1>Integral families</h1>"<>navigation<>
    reportHTMLTable[{"Family stage","Value"},{
      {"Input integrals",ToString[Length[data["SourceBindings"]]]},
      {"Integrals in common families",ToString[Length[familyReportNumbers[data,Flatten[Lookup[data["Collections"],"SourceIndices",{}]]]]]},
      {"Common families",ToString[Total[familyCounts]]},
      {"Integrals completed without a common family",ToString[Length[familyReportNumbers[data,Keys[data["Outcomes"]]]]]}}]<>
    sections<>
    If[rows==={},"","<section><h2>Integrals without a common family</h2>"<>
      reportHTMLTable[{"Integral","Result"},rows]<>"</section>"<>outcomeSections]]
]],reportTag];

Options[WriteBareIntegralFamilyInventoryReport]={"InputReport"->None,"OverviewReport"->None};
WriteBareIntegralFamilyInventoryReport[path_String,result_BareIntegralFamilyInventoryResult,OptionsPattern[]] := Module[{html},
  html=familyReportHTML[result,OptionValue["InputReport"],OptionValue["OverviewReport"]];
  Which[FailureQ[html],html,StringQ[html],stageWriteFile[path,html,"Text"],
    True,Failure["HumanMathematicalReportRequired",<||>]]
];
WriteBareIntegralFamilyInventoryReport[___] := Failure["ExplicitPathAndBareIntegralFamilyInventoryResultRequired",<||>];
