(* Human report of the current mathematical stage. No method is selected or
   executed here; source bindings are used only for the readable integral map. Graph and cut
   interpretation belongs to the explicitly linked upstream report. *)
ClearAll[reductionReportHTML,reductionReportRemainder,reductionReportIndices,
  reductionReportIntegralLabel,reductionReportCutCoordinate,WriteBareIntegralReductionReport];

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

reductionReportCutCoordinate[lcPlus[i_],_] := "q_{"<>ToString[i]<>"}";
reductionReportCutCoordinate[lcGram[i_,j_],_] := If[i===j,
  "|\\boldsymbol k_{"<>ToString[i]<>"}|^2",
  "\\boldsymbol k_{"<>ToString[i]<>"}\\!\\cdot\\!\\boldsymbol k_{"<>ToString[j]<>"}"];
reductionReportCutCoordinate[lcFourier[i_,j_],data_] :=
  "\\boldsymbol x_{"<>ToString[i]<>"}\\!\\cdot\\!\\boldsymbol k_{"<>ToString[j]<>"}";
reductionReportCutCoordinate[lcLoopSquare[i_],_] := "\\ell_{"<>ToString[i]<>"}^2";
reductionReportCutCoordinate[lcLoopPlus[i_],frame_] := reportTeX[frame["ProjectionDirection"]]<>"\\!\\cdot\\!\\ell_{"<>ToString[i]<>"}";
reductionReportCutCoordinate[lcLoopMinus[i_],frame_] := reportTeX[frame["ConjugateDirection"]]<>"\\!\\cdot\\!\\ell_{"<>ToString[i]<>"}";
reductionReportCutCoordinate[lcLoopPair[i_,j_],_] := "\\ell_{"<>ToString[i]<>"}\\!\\cdot\\!\\ell_{"<>ToString[j]<>"}";
reductionReportCutCoordinate[lcLoopCut[i_,j_],_] := "\\ell_{"<>ToString[i]<>"}\\!\\cdot\\!k_{"<>ToString[j]<>"}";
reductionReportCutCoordinate[lcLoopPosition[i_,j_],_] := "\\ell_{"<>ToString[i]<>"}\\!\\cdot\\!x_{"<>ToString[j]<>"}";
reportTeX[lcDen[b_,s_,w_]] := reportBoundary[b,1,IRPolePrescription[s],w];
reportTeX[x:(_lcPlus|_lcGram|_lcFourier|_lcLoopSquare|_lcLoopPlus|_lcLoopMinus|_lcLoopPair|_lcLoopCut|_lcLoopPosition)] :=
  reportLocalName[x,"x"];

reductionReportRemainder[CutLaplaceContextIR[context_Association]] := Block[
  {$reportLocalNames=<||>,$reportLocalCounts=<||>},Module[
  {data=context["Data"],frame=context["Frame"],dim=reportTeX[context["Dimension"]],measure,definitions={},n,nb,norm},
  Do[AssociateTo[$reportLocalNames,reportKey[c]->reductionReportCutCoordinate[c,frame]],{c,data["Coordinates"]}];
  measure=StringJoin[Table["\\int_0^\\infty\\!\\mathrm d q_{"<>ToString[i]<>"}"<>
    "\\int_{\\mathbb R^{"<>dim<>"-2}}\\!\\mathrm d^{"<>dim<>"-2}\\boldsymbol k_{"<>ToString[i]<>"}",{i,data["CutCount"]}]]<>
    StringJoin[Table["\\int\\!\\mathrm d^{"<>dim<>"}\\ell_{"<>ToString[i]<>"}",{i,data["LoopCount"]}]];
  If[data["LoopCount"]>0,
    n=reportTeX[frame["ProjectionDirection"]];nb=reportTeX[frame["ConjugateDirection"]];norm=reportTeX[frame["Normalization"]];
    definitions=Table["k_{"<>ToString[i]<>"}=\\frac{q_{"<>ToString[i]<>"}}{"<>norm<>"}"<>nb<>
      "+\\frac{|\\boldsymbol k_{"<>ToString[i]<>"}|^2}{2q_{"<>ToString[i]<>"}}"<>n<>"+k_{"<>ToString[i]<>"\\perp}",
      {i,data["CutCount"]}]];
  definitions=Join[definitions,MapIndexed["\\boldsymbol x_{"<>ToString[First[#2]]<>"}="<>reportTeX[#1]&,
    data["Positions"]]];
  "\\begin{gathered}"<>measure<>"\\;\\left["<>reportTeX[data["Kernel"]data["Character"]]<>"\\right]"<>
    If[definitions==={},"","\\\\[6pt]"<>StringRiffle[definitions,",\\qquad "]]<>
    "\\end{gathered}"
]];

reductionReportRemainder[TwoCutAngularIntegralIR[data_Association]] := Block[
  {$reportLocalNames=<||>,$reportLocalCounts=<||>},Module[
  {c=data["Coordinates"],context=data["Context"],character=data["Character"],volume=data["PhaseSpaceVolume"],
   dim,coefficient,angular,exponent},
  AssociateTo[$reportLocalNames,reportKey[c["InvariantRatio"]]->"y"];
  (* The angular representation uses total plus P, W=2K+K-/(n.nbar),
     and Euclidean total transverse k. Its Lorentz Jacobian is dP dW/(2P). *)
  dim=reportTeX[context["Dimension"]];
  coefficient=reportTeX[volume["Coefficient"]/(2(2Pi)^context["Dimension"])];
  angular=reportTeX[data["Angular"]["Expression"]];
  exponent="-\\left("<>reportTeX[First[character["Rates"]]]<>"\\right)P"<>
    "-\\frac{"<>reportTeX[Last[character["Rates"]]]<>"\\,W}{P}"<>
    "+i\\left("<>reportTeX[character["FourierCoefficient"]]<>"\\right)\\boldsymbol x\\!\\cdot\\!\\boldsymbol k";
  "\\begin{gathered}"<>coefficient<>
    "\\int_0^\\infty\\!\\frac{\\mathrm dP}{P}\\int_0^\\infty\\!\\mathrm dW"<>
    "\\int_{|\\boldsymbol k|^2<W}\\!\\mathrm d^{"<>dim<>"-2}\\boldsymbol k\\;"<>
    "W^{"<>reportTeX[data["InvariantPower"]]<>"}\\left(W-|\\boldsymbol k|^2\\right)^{"<>
      reportTeX[volume["InvariantPower"]]<>"}\\mathcal A(y)\\,e^{"<>exponent<>"}"<>
    "\\\\[6pt]\\mathcal A(y)="<>angular<>
    "\\\\[6pt]y=1-\\frac{|\\boldsymbol k|^2}{W},\\qquad |\\boldsymbol x|^2="<>reportTeX[context["SquaredDistance"]]<>
    "\\end{gathered}"
]];

reductionReportRemainder[ScalarEndpointCollectionIR[_,data_Association]] :=
  StringRiffle[Block[{$reportLocalNames=<||>,$reportLocalCounts=<||>},
    AssociateTo[$reportLocalNames,reportKey[#[[2,"Parameter"]]]->"x"];
    reportTeX[#[[2,"Integral"]]]]&/@data["Integrals"]," + "];
reductionReportRemainder[_] := Throw[Failure["UnsupportedRemainingIntegralNotation",<||>],reportTag];

reductionReportHTML[result_BareIntegralReductionResult,inputReport_:None,overviewReport_:None] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters},Module[
  {check,data,declarations,context,index,outcomes,rows,sections,analytic,numbers,resultLabel,links,navigation},
  check=ValidateBareIntegralReductionResult[result];If[FailureQ[check],Return[check,Module]];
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
