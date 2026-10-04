(* Human report of the family stage. It reads the classification already
   stored in the stage; nothing is projected, classified or reduced here.
   Family-local momenta and invariants receive local report names. *)
ClearAll[familyReportNumbers,familyReportLink,familyReportLocalNames,familyReportClass,
  familyReportCollection,familyReportSourceIndex,familyReportHTML,WriteBareIntegralFamilyInventoryReport];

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
  <|"Sources"->numbers,"Anchor"->("family-"<>ToString[number]),
    "Label"->("03 group "<>ToString[number]),"Status"->"Prepared for 04",
    "HTML"->("<section id='family-"<>ToString[number]<>"'><h2>03 group "<>ToString[number]<>"</h2>"<>
    reportHTMLTable[{"Definition","Value"},{
      {"Loop momenta",reportMath[reportTeX[family["LoopMomenta"]]]},
      {"External momenta",If[family["ExternalMomenta"]==={},"None",reportMath[reportTeX[family["ExternalMomenta"]]]]},
      {"Dimension",reportMath[reportTeX[family["Dimension"]]]},
      {"Member problems",ToString[class["MemberCount"]]},
      {"Merged target integrals",ToString[class["MergedTargetCount"]]},
      {"Input integrals",StringRiffle[familyReportLink[#,inputReport]&/@numbers,", "]}}]<>
    reportHTMLTable[{"Denominator","Expression","Cut"},rows]<>"</section>")|>
]];

familyReportCollection[collection_Association,data_Association,inputReport_,offset_Integer,number_Integer] := Module[
  {classes=Lookup[collection["Context"],"Classes",None],numbers},
  If[ListQ[classes] && AllTrue[classes,MatchQ[Lookup[#,"MergedProblem",None],_IBPReductionProblemIR]&],
    MapIndexed[familyReportClass[#1,collection,data,inputReport,offset+First[#2]]&,classes],
    numbers=familyReportNumbers[data,collection["SourceIndices"]];
    {<|"Sources"->numbers,"Anchor"->("collection-"<>ToString[number]),
      "Label"->("03 operation "<>ToString[number]),"Status"->"Prepared for 04",
      "HTML"->("<section id='collection-"<>ToString[number]<>"'><h2>03 operation "<>ToString[number]<>"</h2>"<>
      reportHTMLTable[{"Prepared operation","Value"},{
      {"Prepared items",ToString[Length[collection["Inputs"]]]},
      {"Input integrals",StringRiffle[familyReportLink[#,inputReport]&/@numbers,", "]}}]<>"</section>")|>}]
];

(* One source anchor may refer to several prepared groups. Keep the anchor in
   this index, rather than duplicating it in each group that serves the source. *)
familyReportSourceIndex[data_Association,entries_List,inputReport_] := Module[{targets},
  "<section id='source-map'><h2>Source integral index</h2>"<>
    reportHTMLTable[{"Integral from 02","03 entries","Status after 03"},Table[
      targets=Select[entries,MemberQ[#["Sources"],n]&];
      {"<span id='integral-"<>ToString[n]<>"'>"<>familyReportLink[n,inputReport]<>"</span>",
       StringRiffle[("<a href='#"<>#["Anchor"]<>"'>"<>graphReportEscape[#["Label"]]<>"</a>")&/@targets,", "],
       If[targets==={},"Zero after 03",StringRiffle[DeleteDuplicates[Lookup[targets,"Status"]],", "]]},
      {n,Length[data["SourceBindings"]]}]]<>"</section>"
];

familyReportHTML[result_BareIntegralFamilyInventoryResult,inputReport_:None,overviewReport_:None] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters},Module[
  {data=result[[1]],declarations,outcomes,familyCounts,offsets,entries,prepared,numbers,label,
   navigation,item,summary,completed,unresolved,zeros},
  navigation=reportNavigation[<|"Calculation overview"->overviewReport,"Input integrals"->inputReport|>];
  declarations=data["Presentation"];outcomes=Values[data["Outcomes"]];
  reportInitialize[declarations,<|"IntegrationContext"->data["IntegrationContext"],
    "AnalyticContexts"->(#[[2,"AnalyticContext"]]&/@outcomes)|>];
  familyCounts=Length[Lookup[#["Context"],"Classes",{}]]&/@data["Collections"];
  offsets=Prepend[Accumulate[familyCounts],0];
  entries=Flatten[MapIndexed[
    familyReportCollection[#1,data,inputReport,offsets[[First[#2]]],First[#2]]&,data["Collections"]],1];
  prepared=DeleteDuplicates[Flatten[Lookup[entries,"Sources",{}]]];
  summary={{"Input integrals",ToString[Length[data["SourceBindings"]]]}};
  If[prepared=!={},summary=Join[summary,{{"Prepared for 04",ToString[Length[prepared]]},
    {"Prepared entries",ToString[Length[entries]]}}]];
  completed={};unresolved={};
  Do[
    numbers=familyReportNumbers[data,{index}];
    item=data["Outcomes"][index];
    label=If[item[[2,"Kind"]]==="Value",completed=Join[completed,numbers];"Analytic value obtained in 03",
      unresolved=Join[unresolved,numbers];"Unresolved after 03"];
    AppendTo[entries,<|"Sources"->numbers,"Anchor"->("outcome-"<>ToString[index]),
      "Label"->(If[Length[numbers]===1,"Integral ","Integrals "]<>StringRiffle[ToString/@numbers,", "]),
      "Status"->label,"HTML"->("<section id='outcome-"<>ToString[index]<>"'><h2>"<>
      If[Length[numbers]===1,"Integral ","Integrals "]<>StringRiffle[ToString/@numbers,", "]<>"</h2>"<>
      "<p>"<>label<>"</p>"<>
      reportDisplay[reductionReportIntegralLabel[numbers]<>"="<>
        If[item[[2,"Kind"]]==="Value",reportTeX[item[[2,"Expression"]]],
          reductionReportRemainder[reductionReportPayload[item]]]]<>"</section>")|>],
    {index,Keys[data["Outcomes"]]}];
  If[completed=!={},AppendTo[summary,{"Analytic values obtained in 03",ToString[Length[DeleteDuplicates[completed]]]}]];
  If[unresolved=!={},AppendTo[summary,{"Unresolved after 03",ToString[Length[DeleteDuplicates[unresolved]]]}]];
  zeros=Complement[Range[Length[data["SourceBindings"]]],prepared,completed,unresolved];
  If[zeros=!={},AppendTo[summary,{"Zero after 03",ToString[Length[zeros]]}]];
  reportDocument["03 — "<>declarations["Source"]["Name"],
    "<p class='eyebrow'>"<>graphReportEscape[declarations["Source"]["Name"]]<>"</p>"<>
    "<h1>03</h1>"<>navigation<>
    "<p>Results of input preparation. Source integral IDs retain the numbering from 02.</p>"<>
    If[prepared==={},"","<p>The prepared groups are inputs to 04. Group numbers are local to 03; "<>
      "use source integral IDs to follow their results into 04.</p>"]<>
    reportHTMLTable[{"03 status","Count"},summary]<>
    familyReportSourceIndex[data,entries,inputReport]<>StringJoin[Lookup[entries,"HTML",{}]],
    "ProgressiveMath"->True]
]],reportTag];

Options[WriteBareIntegralFamilyInventoryReport]={"InputReport"->None,"OverviewReport"->None};
WriteBareIntegralFamilyInventoryReport[path_String,result_BareIntegralFamilyInventoryResult,OptionsPattern[]] := Module[{html},
  html=familyReportHTML[result,OptionValue["InputReport"],OptionValue["OverviewReport"]];
  If[FailureQ[html],html,stageWriteFile[path,html,"Text"]]
];
WriteBareIntegralFamilyInventoryReport[___] := Failure["ExplicitPathAndBareIntegralFamilyInventoryResultRequired",<||>];
