(* The integral-families report. It reads the classification stored in the
   family stage; nothing is projected, classified or reduced here.
   Family-local momenta and invariants receive local report names. *)
ClearAll[familyReportNumbers,familyReportLink,familyReportLocalNames,familyReportClass,
  familyReportCollection,familyReportIntegralIndex,familyReportHTML,WriteBareIntegralFamilyInventoryReport];

familyReportNumbers[data_Association,indices_List] := Module[{index},
  index=AssociationThread[reportKey[#["ID"]]&/@data["IntegralBindings"],Range[Length[data["IntegralBindings"]]]];
  Sort@DeleteDuplicates[Lookup[index,reportKey[#["ID"]]]&/@Flatten[Lookup[data["InputIntegralBindings"],indices],1]]
];
familyReportLink[n_Integer,inputReport_] := With[{symbol=StringReplace[reportFramework["Integral"],"k"->"{"<>ToString[n]<>"}"]},
  If[inputReport===None,reportMath[symbol],
    "<a href='"<>reportEscape[inputReport<>"#integral-"<>ToString[n]]<>"'>"<>reportMath[symbol]<>"</a>"]];

(* Loop momenta, external momenta and any undeclared family symbol are local
   coordinates of this family, not physical declarations. *)
familyReportLocalNames[problem_?(RecordQ["IBPProblem"])] := Module[{data=problem[[2]],symbols},
  $reportLocalNames=<||>;$reportLocalCounts=<||>;
  Scan[reportLocalName[#,"k"]&,data["LoopMomenta"]];
  Scan[reportLocalName[#,"p"]&,data["ExternalMomenta"]];
  symbols=DeleteDuplicates@Cases[Lookup[data,{"Propagators","Parameters"}],_Symbol?(Context[#]=!="System`"&),Infinity];
  Scan[If[!KeyExistsQ[$reportNames,reportKey[#]],reportLocalName[#,"s"]]&,symbols]
];

familyReportClass[class_Association,collection_Association,data_Association,inputReport_,number_Integer] := Block[
  {$reportLocalNames=<||>,$reportLocalCounts=<||>},Module[
  {problem=class["MergedProblem"],family,propagators,cut,numbers,rows},
  familyReportLocalNames[problem];family=problem[[2]];
  propagators=family["Propagators"];cut=family["Cut"];
  numbers=familyReportNumbers[data,collection["IntegralIndices"][[Lookup[class["Members"],"InputIndex"]]]];
  reportFramework["Denominator"];
  rows=MapIndexed[Function[{d,i},{reportMath["D_{"<>ToString[First[i]]<>"}"],reportMath[reportTeX[d]],
    If[cut[[First[i]]]===1,"Yes","No"]}],propagators];
  <|"IntegralNumbers"->numbers,"Anchor"->("family-"<>ToString[number]),
    "Label"->("Family class "<>ToString[number]),"Status"->"Reduced in 04",
    "HTML"->("<section id='family-"<>ToString[number]<>"'><h2>Family class "<>ToString[number]<>"</h2>"<>
    reportHTMLTable[{"Definition","Value"},{
      {"Loop momenta",reportMath[reportTeX[family["LoopMomenta"]]]},
      {"External momenta",If[family["ExternalMomenta"]==={},"None",reportMath[reportTeX[family["ExternalMomenta"]]]]},
      {"Dimension",reportMath[reportTeX[family["Dimension"]]]},
      {"Member families",ToString[class["MemberCount"]]},
      {"Target integrals",ToString[class["MergedTargetCount"]]},
      {"Integrals",StringRiffle[familyReportLink[#,inputReport]&/@numbers,", "]}}]<>
    reportHTMLTable[{"Denominator","Expression","Cut"},rows]<>"</section>")|>
]];

familyReportCollection[collection_Association,data_Association,inputReport_,offset_Integer,number_Integer] := Module[
  {classes=Lookup[collection["Context"],"Classes",None],numbers},
  If[ListQ[classes] && AllTrue[classes,MatchQ[Lookup[#,"MergedProblem",None],_?(RecordQ["IBPProblem"])]&],
    MapIndexed[familyReportClass[#1,collection,data,inputReport,offset+First[#2]]&,classes],
    numbers=familyReportNumbers[data,collection["IntegralIndices"]];
    {<|"IntegralNumbers"->numbers,"Anchor"->("collection-"<>ToString[number]),
      "Label"->("Shared operation "<>ToString[number]),"Status"->"Evaluated in 04",
      "HTML"->("<section id='collection-"<>ToString[number]<>"'><h2>Shared operation "<>ToString[number]<>"</h2>"<>
      reportHTMLTable[{"Shared operation","Value"},{
      {"Method",reportEscape[collection["Method"]]},
      {"Items",ToString[Length[collection["Inputs"]]]},
      {"Integrals",StringRiffle[familyReportLink[#,inputReport]&/@numbers,", "]}}]<>"</section>")|>}]
];

(* An integral may be served by several entries; its anchor is kept once,
   in this index. *)
familyReportIntegralIndex[data_Association,entries_List,inputReport_] := Module[{targets},
  "<section id='integral-index'><h2>Integral index</h2>"<>
    reportHTMLTable[{"Integral","Entries","Status"},Table[
      targets=Select[entries,MemberQ[#["IntegralNumbers"],n]&];
      {"<span id='integral-"<>ToString[n]<>"'>"<>familyReportLink[n,inputReport]<>"</span>",
       StringRiffle[("<a href='#"<>#["Anchor"]<>"'>"<>reportEscape[#["Label"]]<>"</a>")&/@targets,", "],
       If[targets==={},"Zero",StringRiffle[DeleteDuplicates[Lookup[targets,"Status"]],", "]]},
      {n,Length[data["IntegralBindings"]]}]]<>"</section>"
];

familyReportHTML[result_?(RecordQ["FamilyStage"]),inputReport_:None,overviewReport_:None] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters,$reportParts={},$reportFrameworkUsed},Module[
  {data=result,declarations,familyCounts,offsets,entries,prepared,numbers,label,
   navigation,item,summary,completed,unresolved,zeros,index,conventions},
  navigation=reportNavigation[<|"Calculation overview"->overviewReport,"Integral assembly"->inputReport|>];
  declarations=data["Presentation"];
  reportInitialize[declarations];
  familyCounts=Length[Lookup[#["Context"],"Classes",{}]]&/@data["Collections"];
  offsets=Prepend[Accumulate[familyCounts],0];
  entries=Flatten[MapIndexed[
    familyReportCollection[#1,data,inputReport,offsets[[First[#2]]],First[#2]]&,data["Collections"]],1];
  prepared=DeleteDuplicates[Flatten[Lookup[entries,"IntegralNumbers",{}]]];
  summary={{"Integrals",ToString[Length[data["IntegralBindings"]]]}};
  If[prepared=!={},summary=Join[summary,{{"Integrals reduced or evaluated in 04",ToString[Length[prepared]]},
    {"Family classes and shared operations",ToString[Length[entries]]}}]];
  completed={};unresolved={};
  Do[
    numbers=familyReportNumbers[data,index];
    item=data["Outcomes"][index];
    label=If[item[[2,"Kind"]]==="Value",completed=Join[completed,numbers];"Analytic value",
      unresolved=Join[unresolved,numbers];"Remainder"];
    AppendTo[entries,<|"IntegralNumbers"->numbers,"Anchor"->("outcome-"<>ToString[index]),
      "Label"->(If[Length[numbers]===1,"Integral ","Integrals "]<>StringRiffle[ToString/@numbers,", "]),
      "Status"->label,"HTML"->("<section id='outcome-"<>ToString[index]<>"'><h2>"<>
      If[Length[numbers]===1,"Integral ","Integrals "]<>StringRiffle[ToString/@numbers,", "]<>"</h2>"<>
      "<p>"<>label<>"</p>"<>
      reportDisplay[reductionReportIntegralLabel[numbers]<>"="<>
        If[item[[2,"Kind"]]==="Value",reportBoundedTeX[item[[2,"Expression"]]],
          reductionReportRemainder[reductionReportPayload[item]]]]<>reportPartsHTML[]<>"</section>")|>],
    {index,Keys[data["Outcomes"]]}];
  If[completed=!={},AppendTo[summary,{"Analytic values",ToString[Length[DeleteDuplicates[completed]]]}]];
  If[unresolved=!={},AppendTo[summary,{"Remainders",ToString[Length[DeleteDuplicates[unresolved]]]}]];
  zeros=Complement[Range[Length[data["IntegralBindings"]]],prepared,completed,unresolved];
  If[zeros=!={},AppendTo[summary,{"Zero",ToString[Length[zeros]]}]];
  index=familyReportIntegralIndex[data,entries,inputReport];
  conventions=reportConventions[declarations];
  reportDocument["Integral families — "<>declarations["Source"]["Name"],reportSource[declarations]<>
    "<h2>Integral families</h2>"<>navigation<>
    reportHTMLTable[{"Integral families","Count"},summary]<>conventions<>
    "<section id='framework-notation'><h2>Framework notation</h2>"<>reportFrameworkNotation[]<>"</section>"<>
    index<>StringJoin[Lookup[entries,"HTML",{}]],
    "ProgressiveMath"->True]
]],reportTag];

Options[WriteBareIntegralFamilyInventoryReport]={"InputReport"->None,"OverviewReport"->None};
WriteBareIntegralFamilyInventoryReport[path_String,result_?(RecordQ["FamilyStage"]),OptionsPattern[]] := Module[{html},
  html=familyReportHTML[result,OptionValue["InputReport"],OptionValue["OverviewReport"]];
  If[FailureQ[html],html,stageWriteFile[path,html,"Text"]]
];
WriteBareIntegralFamilyInventoryReport[___] := Failure["ExplicitPathAndBareIntegralFamilyInventoryResultRequired",<||>];
