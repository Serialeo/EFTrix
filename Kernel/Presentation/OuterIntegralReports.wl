(* The final stage report: the declared Bare symbol is the sum of the listed
   outcomes, shown in the notation of the reduction reports. *)
ClearAll[reportBareOrder,reportBareSymbol,outerIntegralReportLead,WriteBareOuterIntegralReport];
reportBareOrder[0] := "Tree-level bare contribution";
reportBareOrder[1] := "One-loop bare contribution";
reportBareOrder[n_Integer] := ToString[n]<>"-loop bare contribution";
reportBareSymbol[context_Association] := Module[{tex=Lookup[context["Presentation"]["Source"],"TeX",None]},
  If[!StringQ[tex] || StringTrim[tex]==="",
    Throw[Failure["DeclaredMatrixElementNotationRequired",<||>],reportTag]];
  "{"<>tex<>"}^{("<>ToString[context["LoopOrder"]]<>")}"
];

outerIntegralReportLead[data_Association,dataFile_String] := Catch[
  "<p>"<>reportBareOrder[data["Request"]["LoopOrder"]]<>": "<>
    reportMath[reportBareSymbol[<|"Presentation"->data["Presentation"],
      "LoopOrder"->data["Request"]["LoopOrder"]|>]<>"=\\sum_k I_k"]<>
    ", the sum of the outcomes below. Each outer integral group is one integral over shared "<>
    "binders and domains of evaluated masters, combined by linearity; "<>
    "the outer integrations are not performed. All source normalization factors are already in the terms; "<>
    "the overall Normalization is 1. Import the companion WXF to obtain the complete Expression, "<>
    "the mathematical Parameters, Assumptions, Definitions, Geometry, Regulators and BranchConventions, "<>
    "and each outcome's analytic domain and conditions. Definitions express the scalar invariants in the "<>
    "declared geometry; FunctionDefinitions defines any non-System mathematical functions used. "<>
    "No physical model is needed to interpret or continue this mathematical problem. "<>
    "Its inactive limits specify the original i0 signs with epsilon approaching zero "<>
    "from above; take those limits after the enclosing integrations.</p>"<>
    "<p><a href='"<>graphReportEscape[dataFile]<>"' download>Download the complete analytic integral representation</a>.</p>",reportTag];

Options[WriteBareOuterIntegralReport]={"InputReport"->None,"OverviewReport"->None};
WriteBareOuterIntegralReport[path_String,result_BareOuterIntegralResult,OptionsPattern[]] := Module[
  {lead,report},
  If[FileExistsQ[ExpandFileName[path]],
    Return[Failure["StageOutputAlreadyExists",<|"Path"->ExpandFileName[path]|>]]];
  lead=outerIntegralReportLead[result[[1]],FileBaseName[path]<>".wxf"];If[FailureQ[lead],Return[lead]];
  report=reductionReportHTML[result,"Outer integral groups",OptionValue["InputReport"],
    OptionValue["OverviewReport"],FileBaseName[path]<>"-coefficients.wxf",lead];
  If[FailureQ[report],report,stageWriteFile[path,report["HTML"],"Text"]]
];
WriteBareOuterIntegralReport[___] := Failure["ExplicitPathAndBareOuterIntegralResultRequired",<||>];
