(* The reports of stages 05 and 06: the declared Bare symbol is the sum of
   the listed outcomes, shown in the notation of the reduction reports. *)
ClearAll[reportBareOrder,reportBareSymbol,outerIntegralReportLead,WriteBareOuterIntegralReport];
reportBareOrder[0] := "Tree-level bare contribution";
reportBareOrder[1] := "One-loop bare contribution";
reportBareOrder[n_Integer] := ToString[n]<>"-loop bare contribution";
reportBareSymbol[context_Association] := Module[{tex=Lookup[context["Presentation"]["Source"],"TeX",None]},
  If[!StringQ[tex] || StringTrim[tex]==="",
    Throw[Failure["DeclaredMatrixElementNotationRequired",<||>],reportTag]];
  "{"<>tex<>"}^{("<>ToString[context["LoopOrder"]]<>")}"
];

outerIntegralReportLead[data_Association,dataFile_] := Catch[
  "<p>"<>reportBareOrder[data["Request"]["LoopOrder"]]<>": "<>
    reportMath[reportBareSymbol[<|"Presentation"->data["Presentation"],
      "LoopOrder"->data["Request"]["LoopOrder"]|>]<>"=\\sum_k I_k"]<>
    ", the sum of the outcomes below. Each outer integral group is one integral over shared "<>
    "binders and domains of evaluated masters, combined by linearity; "<>
    "the outer integrations are not performed. All normalization factors of the integrals are already in the terms; "<>
    "the overall Normalization is 1.</p>"<>
    If[dataFile===None,"","<p>Import the companion WXF to obtain the outer integral groups (Outcomes), "<>
    "whose sum is the complete expression, the mathematical Parameters, Assumptions, Definitions, Geometry, "<>
    "Regulators and BranchConventions, "<>
    "and each outcome's analytic domain and conditions. Definitions express the scalar invariants in the "<>
    "declared geometry; Functions declares once each master function, shown here as M_n, that the outcomes "<>
    "refer to, and FunctionIdentities states for each of them its differential equations and its scalings "<>
    "f[lambda^w a] == lambda^d f[a] (lambda > 0); FunctionDefinitions defines any non-System "<>
    "mathematical functions used. "<>
    "No physical model is needed to interpret or continue this mathematical problem. "<>
    "Its inactive limits specify the original i0 signs with epsilon approaching zero "<>
    "from above; take those limits after the enclosing integrations.</p>"<>
    "<p><a href='"<>reportEscape[dataFile]<>"' download>Download the complete analytic integral representation</a>.</p>"],reportTag];

Options[WriteBareOuterIntegralReport]={"InputReport"->None,"OverviewReport"->None};
WriteBareOuterIntegralReport[path_String,result_?(RecordQ["OuterStage"]),OptionsPattern[]] := Module[
  {lead,report},
  lead=outerIntegralReportLead[result,reportCompanionDataFile[path]];If[FailureQ[lead],Return[lead]];
  report=reductionReportHTML[result,"Master integrals and outer integral groups",OptionValue["InputReport"],
    OptionValue["OverviewReport"],None,lead];
  If[FailureQ[report],report,stageWriteFile[path,report["HTML"],"Text"]]
];
WriteBareOuterIntegralReport[___] := Failure["ExplicitPathAndBareOuterIntegralResultRequired",<||>];

(* Stage 06: the integrated outer integral groups and the tree of the
   declared ordered limits. A Laurent node lists its coefficients by power, a
   principal-parts node its pole terms and the remainder. *)
ClearAll[orderedExpansionReportStep,orderedExpansionReportNode,orderedExpansionReportLead,
  WriteBareOrderedExpansionReport];
orderedExpansionReportStep[step_Association] := Switch[step["Operation"],
  "Laurent","Laurent series in "<>reportMath[reportTeX[Lookup[step,"Coordinate",step["Parameter"]]]]<>
    " about "<>reportMath[reportTeX[step["Point"]]]<>" up to order "<>ToString[step["Order"]]<>
    If[KeyExistsQ[step,"Relation"],", with "<>reportMath[reportTeX[step["Parameter"]]<>"="<>reportTeX[step["Relation"]]],""],
  "PrincipalParts","Principal parts in "<>reportMath[reportTeX[step["Parameter"]]]<>
    " at the poles that coincide with "<>reportMath[reportTeX[step["Parameter"]]<>"="<>reportTeX[step["Point"]]],
  "Limit",reportMath[reportTeX[step["Parameter"]]<>"\\to "<>reportTeX[step["Point"]]]<>
    " in the remainder of its principal parts"];

orderedExpansionReportNode[node_] := Which[
  AssociationQ[node] && node["Operation"]==="Laurent",
    "<ul>"<>StringJoin[KeyValueMap[Function[{k,child},"<li>Coefficient of "<>
      reportMath["\\left["<>reportTeX[node["Variable"]-node["Point"]]<>"\\right]^{"<>ToString[k]<>"}"]<>":"<>
      orderedExpansionReportNode[child]<>"</li>"],node["Coefficients"]]]<>"</ul>",
  AssociationQ[node] && node["Operation"]==="PrincipalParts" && node["Poles"]==={},
    "<p>No pole in "<>reportMath[reportTeX[node["Parameter"]]]<>" coincides with "<>
      reportMath[reportTeX[node["Parameter"]]<>"="<>reportTeX[node["Point"]]]<>".</p>"<>
      orderedExpansionReportNode[node["Remainder"]],
  AssociationQ[node] && node["Operation"]==="PrincipalParts",
    "<ul>"<>StringJoin[Map[Function[pole,"<li>Coefficient of "<>
      reportMath["\\left["<>reportTeX[node["Parameter"]-pole["Location"]]<>"\\right]^{-"<>ToString[pole["Order"]]<>"}"]<>":"<>
      orderedExpansionReportNode[pole["Residue"]]<>"</li>"],node["Poles"]]]<>
      "<li>Remainder:"<>orderedExpansionReportNode[node["Remainder"]]<>"</li></ul>",
  True,reportDisplay[reportBoundedTeX[node]]<>reportPartsHTML[]];

orderedExpansionReportLead[data_Association,dataFile_] := Catch[Module[{expansion},
  expansion=Which[
    data["OrderedExpansion"]===None,
      "<p>Some outer integrals are not completed; the ordered expansion needs the complete value.</p>",
    FailureQ[data["OrderedExpansion"]],
      "<p>The ordered expansion failed: "<>reportEscape[data["OrderedExpansion"][[1]]]<>".</p>",
    True,orderedExpansionReportNode[data["OrderedExpansion"]]];
  "<p>"<>reportBareOrder[data["Request"]["LoopOrder"]]<>": "<>
    reportMath[reportBareSymbol[<|"Presentation"->data["Presentation"],
      "LoopOrder"->data["Request"]["LoopOrder"]|>]<>"=\\sum_k I_k"]<>
    ", the sum of the outcomes below. Each outer integral group of stage 05 is a sum of scalar integrals, "<>
    "one for each term class of its outermost integrals, each integrated as one item; the value of a group is the "<>
    "meromorphic continuation from the convergence domain stated in its analytic context. The declared ordered limits "<>
    "then act on the exact sum.</p>"<>
    If[dataFile===None,"","<p>Import the companion WXF for the exact outcomes, whose sum is the value, the "<>
    "OrderedExpansion tree, the Parameters, Assumptions, Definitions and BranchConventions; no physical model is needed "<>
    "to interpret them. Functions in the WXF defines once each master function and each shared function the outcomes "<>
    "refer to.</p>"<>
    "<p><a href='"<>reportEscape[dataFile]<>"' download>Download the exact value and its ordered expansion</a>.</p>"]<>
    "<section id='ordered-expansion'><h2>Ordered expansion</h2><ol>"<>
    StringJoin[("<li>"<>orderedExpansionReportStep[#]<>"</li>")&/@data["Request"]["OrderedLimits"]]<>"</ol>"<>
    expansion<>"</section>"],reportTag];

Options[WriteBareOrderedExpansionReport]={"InputReport"->None,"OverviewReport"->None};
WriteBareOrderedExpansionReport[path_String,result_?(RecordQ["ExpansionStage"]),OptionsPattern[]] := Module[
  {report},
  report=reductionReportHTML[result,"Outer integrals and ordered expansion",OptionValue["InputReport"],
    OptionValue["OverviewReport"],None,orderedExpansionReportLead[result,reportCompanionDataFile[path]]&];
  If[FailureQ[report],report,stageWriteFile[path,report["HTML"],"Text"]]
];
WriteBareOrderedExpansionReport[___] := Failure["ExplicitPathAndBareOrderedExpansionResultRequired",<||>];
