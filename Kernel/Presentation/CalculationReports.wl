(* Calculation status presentation: stage summaries, failure summaries and the request index. *)

(* Machine-readable stage summaries *)
(* Compact machine-readable state of a reduction, 05-masters or 06-outer stage: for every source
   outcome its integrals I_k, result class, the method that produced it,
   whether no method accepts it, the integrations it retains, its size and
   the form of a remaining integral; pending shared operations; zero
   integrals; and the item failures of the invocation so far. It describes
   the stage result; it selects nothing. *)
ClearAll[stageSummaryText,stageSummaryNumbers,stageSummaryOutcome,stageSummaryData,writeStageSummary,
  stageSummaryForm,$stageSummaryArithmeticHeads];

(* Heads that only build sums, products, powers, conditions and names say
   nothing about the kind of integrand and are omitted from the form. *)
$stageSummaryArithmeticHeads={List,Association,Rule,RuleDelayed,Times,Plus,Power,Rational,Complex,
  Dot,Indexed,BoundaryValuePower,ScalarIntegral,And,Or,Not,Equal,Unequal,Greater,GreaterEqual,
  Less,LessEqual,Inequality,Element,DirectedInfinity};

(* Expressions are written with the short names of their generated symbols:
   the generated contexts present are put on the context path while writing. *)
stageSummaryText[expression_] := Block[{$ContextPath=Join[DeleteDuplicates@Cases[expression,
    s_Symbol/;StringStartsQ[Context[s],"EFTrix`Generated`"]:>Context[s],{0,Infinity},Heads->True],
    {"EFTrix`Mathematics`Vectors`","EFTrix`Mathematics`Metrics`"},$ContextPath]},
  ToString[expression,InputForm]];

(* A remaining integral by its declared binders, their domains and the
   functions, distributions and momentum objects in its integrand. *)
stageSummaryForm[payload_Association] /; integralPlainQ[payload] := Module[{expression=payload["Expression"],integrals},
  integrals=DeleteDuplicates@Cases[expression,_ScalarIntegral,{0,Infinity}];
  <|"DeclaredIntegrals"->Length[integrals],
    "Binders"->Sort@DeleteDuplicates[Length[FirstArgument[#]]&/@integrals],
    "Domains"->Take[Sort@DeleteDuplicates[stageSummaryText[ObjectPart[#, 2]]&/@integrals],UpTo[5]],
    "MomentumIntegrations"->Length[payload["Integration"]["Variables"]],
    "Functions"->Sort@DeleteDuplicates@Cases[expression,
      (head_Symbol)[___]/;!MemberQ[$stageSummaryArithmeticHeads,head]:>SymbolName[head],{0,Infinity}]|>];
stageSummaryForm[_] := <||>;

stageSummaryNumbers[index_Association,sources_List] :=
  Sort@DeleteDuplicates@Lookup[index,integralSourceIDs[sources]];

stageSummaryOutcome[outcome_?(RecordQ["IntegralReductionOutcome"]),index_Association] := Module[
  {class=reductionReportOutcomeClass[outcome],masters=reductionReportUnevaluatedMasters[outcome],payload,sizePayload},
  payload=If[ObjectPart[outcome, 2, "Kind"]==="Value",ObjectPart[outcome, 2, "Expression"],reductionReportPayload[outcome]];
  sizePayload=If[integralPlainQ[payload],payload["Expression"],payload];
  Join[<|"Integrals"->stageSummaryNumbers[index,ObjectPart[outcome, 2, "Sources"]],"Class"->class,
      "Method"->If[StringQ[ObjectPart[outcome, 1]],ObjectPart[outcome, 1],"None"],
      "Blocked"->(ObjectPart[outcome, 2, "Kind"]==="Remainder" && ObjectPart[outcome, 1]===None),
      "Retained"->reductionReportDimensions[outcome],
      "Size"->LeafCount[sizePayload]|>,
    If[masters===None,<||>,<|"UnevaluatedMasters"->FirstArgument[masters],"Masters"->Last[masters]|>],
    If[ObjectPart[outcome, 2, "Kind"]==="Remainder" && integralPlainQ[reductionReportPayload[outcome]],
      <|"Form"->stageSummaryForm[reductionReportPayload[outcome]]|>,<||>]]];

(* An integral whose item failed in this invocation is not one no method
   accepts: it keeps its input with no producing method. *)
stageSummaryData[result:(_?(RecordQ["ReductionStage"])|_?(RecordQ["OuterStage"])|_?(RecordQ["ExpansionStage"])),stage_String,
    failures_List] := Module[
  {data=result,index,outcomes,collections,numbers,failed,pending},
  index=AssociationThread[integralSourceIDs[data["SourceBindings"]],Range[Length[data["SourceBindings"]]]];
  failed=Flatten[Lookup[failures,"Integrals",{}]];
  outcomes=stageSummaryOutcome[#,index]&/@data["Outcomes"];
  outcomes=If[#["Blocked"] && IntersectingQ[#["Integrals"],failed],Append[#,"Blocked"->False],#]&/@outcomes;
  collections=Lookup[data,"Collections",{}];
  numbers=Join[Flatten[Lookup[outcomes,"Integrals",{}]],
    Flatten[stageSummaryNumbers[index,#["MemberSources"]]&/@collections]];
  pending[record_] := Sort@DeleteDuplicates@Lookup[index,bareCollectionSourceIDs[record]];
  <|"Stage"->stage,"SourceIntegrals"->Length[data["SourceBindings"]],
    "Counts"->Counts[Lookup[outcomes,"Class",{}]],
    "Blocked"->Flatten[Lookup[Select[outcomes,#["Blocked"]&],"Integrals",{}]],
    "Outcomes"->SortBy[outcomes,FirstArgument[#["Integrals"]]&],
    "Pending"->Map[<|"Method"->#["Method"],"Stage"->#["Stage"],
      "CompletedItems"->Length[Lookup[#,"Results",<||>]],"Items"->Length[#["Inputs"]],
      "Integrals"->pending[#]|>&,collections],
    "Zero"->Complement[Range[Length[data["SourceBindings"]]],numbers],
    "Failures"->failures|>
];

writeStageSummary[path_String,result:(_?(RecordQ["ReductionStage"])|_?(RecordQ["OuterStage"])|_?(RecordQ["ExpansionStage"])),stage_String,
    failures_List] :=
  stageWriteFile[path,stageSummaryData[result,stage,failures],"RawJSON"];

(* Failure summaries from recorded data *)
(* Readable summary of a failed Bare calculation. It reads the failure chain
   and the cut records carried by failed assembly items; it never recomputes, repairs
   or classifies the failure beyond the data already carried by it. *)
ClearAll[calculationFailureChain,calculationFailureCut,
  BareCalculationFailureSummary];

calculationFailureChain[failure_Failure] := NestWhileList[
  ObjectPart[#, 2, "Cause"]&,failure,
  AssociationQ[ObjectPart[#, 2]] && MatchQ[Lookup[ObjectPart[#, 2],"Cause",None],_Failure]&];

calculationFailureCut[item_Association] := Module[{cut=item["Cut"]},
  <|"CutIndex"->item["CutIndex"],
    "QGRAFDiagramNumber"->ObjectPart[cut, 1, 1, 2],
    "CutParticles"->(KeyTake[ObjectPart[#, 2],{"Field","Sector"}]&/@ObjectPart[cut, 2, "CutParticles"])|>
];

BareCalculationFailureSummary[failure_Failure] := Module[
  {chain,items,innermost},
  chain=calculationFailureChain[failure];
  items=DeleteDuplicatesBy[Flatten[Cases[failure,
    Failure["BareAssemblyItemsFailed"|"BareAssemblySchedulingIncomplete",data_Association]:>
      data["Failures"],{0,Infinity}],1],#["CutIndex"]&];
  innermost=Last[chain];
  Join[<|"Chain"->ObjectPart[chain, All, 1],
      "Cuts"->(calculationFailureCut/@items),
      "Innermost"->ObjectPart[innermost, 1]|>,
    <|"InnermostData"->ObjectPart[innermost, 2]|>]
];
BareCalculationFailureSummary[___] := Failure["BareCalculationFailureRequired",<||>];

(* Request report index *)
(* A single-request entry page. Links are supplied explicitly; linked files are
   neither discovered nor read, and no results from other requests are merged. *)
ClearAll[calculationReportData,calculationReportLinks,calculationReportHTML,WriteCalculationReport];
calculationReportData[result_?(RecordQ["GraphStage"])] := Module[{problem,spec,presentation},
  problem=graphGenerationCompiledInput[result];spec=ObjectPart[problem, 2, "CalculationSpecification", 2];
  presentation=reportDeclarations[problem,result["Measurement"]];
  <|"LoopOrder"->spec["LoopOrder"],"Presentation"->presentation|>
];
calculationReportData[result:(_?(RecordQ["AssemblyStage"])|_?(RecordQ["FamilyStage"]))] :=
  <|"LoopOrder"->ObjectPart[result, "Request", "LoopOrder"],"Presentation"->ObjectPart[result, "Presentation"]|>;
calculationReportData[result_?(RecordQ["ReductionStage"])] :=
  <|"LoopOrder"->ObjectPart[result, "Request", "LoopOrder"],"Presentation"->ObjectPart[result, "Presentation"],
    "Reduction"->result|>;
calculationReportData[result_?(RecordQ["OuterStage"])] :=
  <|"LoopOrder"->ObjectPart[result, "Request", "LoopOrder"],"Presentation"->ObjectPart[result, "Presentation"],
    "Outer"->result|>;
calculationReportData[result_?(RecordQ["ExpansionStage"])] :=
  <|"LoopOrder"->ObjectPart[result, "Request", "LoopOrder"],"Presentation"->ObjectPart[result, "Presentation"],
    "Expansion"->result|>;
calculationReportData[result_?(RecordQ["NumericalCheckStage"])] :=
  <|"LoopOrder"->result["Request"]["LoopOrder"],"Presentation"->result["Presentation"],
    "NumericalCheck"->bareNumericalSummary[result]|>;
calculationReportData[_] := Failure["CalculationStageResultRequired",<||>];

calculationReportLinks[links_List] := If[
  AllTrue[links,AssociationQ[#] && Sort[Keys[#]]==={"Title","URL"} &&
    StringQ[#["Title"]] && StringTrim[#["Title"]]=!="" && reportLinkQ[#["URL"]]&],
  If[links==={},"","<section id='calculation-details'><h2>Calculation details</h2><ol class='report-links'>"<>
    StringJoin[("<li><a href='"<>graphReportEscape[#["URL"]]<>"'>"<>
      graphReportEscape[#["Title"]]<>"</a></li>")&/@links]<>"</ol></section>"],
  Failure["ExplicitReportTitlesAndLinksRequired",<||>]];
calculationReportHTML[result_,links_List] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters},Module[
  {data,presentation,source,model,navigation,formula="",description,kinds,catalog},
  data=calculationReportData[result];If[FailureQ[data],Return[data,Module]];
  navigation=calculationReportLinks[links];If[FailureQ[navigation],Return[navigation,Module]];
  presentation=data["Presentation"];source=presentation["Source"];model=presentation["Model"];
  If[KeyExistsQ[data,"NumericalCheck"],With[{summary=data["NumericalCheck"]},
    formula="<section id='result'><h2>Numerical verification</h2><p>"<>
      ToString[summary["Sources"]]<>" sources; "<>ToString[summary["CompletedGroups"]]<>" of "<>
      ToString[summary["Groups"]]<>" groups completed. "<>ToString[summary["Passed"]]<>" of "<>
      ToString[summary["Compared"]]<>" coefficient comparisons passed; "<>ToString[summary["RequestedAccuracyMet"]]<>
      " meet the integration error target. Agreement and numerical accuracy are reported separately.</p></section>"]];
  If[KeyExistsQ[data,"Outer"],
    kinds=ObjectPart[#, 2, "Kind"]&/@data["Outer"]["Outcomes"];
    formula="<section id='result'><h2>Result</h2><p>"<>reportMath[reportBareSymbol[data]]<>
      " is the sum of "<>ToString[Count[kinds,"Remainder"]]<>" outer integral groups of evaluated masters and "<>
      ToString[Count[kinds,"Value"]]<>" analytic values; the outer integrations are not performed.</p></section>"];
  If[KeyExistsQ[data,"Expansion"],
    kinds=ObjectPart[#, 2, "Kind"]&/@data["Expansion"]["Outcomes"];
    formula="<section id='result'><h2>Result</h2><p>"<>reportMath[reportBareSymbol[data]]<>" is the sum of "<>
      ToString[Count[kinds,"Value"]]<>" analytic values"<>If[MemberQ[kinds,"Remainder"],
        " and "<>ToString[Count[kinds,"Remainder"]]<>" outer integrals not completed","; every outer integral is performed"]<>". "<>
      Which[data["Expansion"]["OrderedExpansion"]===None,"The ordered expansion needs the complete value.",
        FailureQ[data["Expansion"]["OrderedExpansion"]],"The ordered expansion failed: "<>
          graphReportEscape[ObjectPart[data["Expansion"]["OrderedExpansion"], 1]]<>".",
        True,"Its ordered expansion in the declared limits is in the stage report."]<>"</p></section>"];
  If[KeyExistsQ[data,"Reduction"],
    kinds=ObjectPart[#, 2, "Kind"]&/@data["Reduction"]["Outcomes"];
    formula="<section id='result'><h2>Current stage</h2><p>"<>
      ToString[Length[kinds]]<>" nonzero source outcomes: "<>
      ToString[Count[kinds,"Value"]]<>" analytic results; "<>
      ToString[Count[kinds,"MasterCombination"]]<>" IBP master combinations; "<>
      ToString[Count[kinds,"Remainder"]]<>" remaining integrals.</p>"<>
      reductionReportPendingCollections[data["Reduction"]];
    If[KeyExistsQ[data["Reduction"],"MasterCatalog"],
      catalog=data["Reduction"]["MasterCatalog"];
      formula=formula<>"<p>"<>ToString[Length[catalog["Families"]]]<>" master families; "<>
        ToString[Total[Length/@Lookup[catalog["Families"],"Masters"]]]<>" family-scoped masters.</p>"];
    formula=formula<>"</section>"];
  description=Lookup[source,"Description",""];
  reportDocument[source["Name"],
    "<p class='eyebrow'>"<>graphReportEscape[model["Name"]]<>"</p><h1>"<>
      graphReportEscape[source["Name"]]<>"</h1><p>"<>
      If[KeyExistsQ[data,"Outer"] || KeyExistsQ[data,"Expansion"],reportBareOrder[data["LoopOrder"]],
        "Perturbative loop order: "<>ToString[data["LoopOrder"]]]<>"</p>"<>
      If[description==="","","<p>"<>graphReportEscape[description]<>"</p>"]<>formula<>navigation]
]],reportTag];

Options[WriteCalculationReport]={"StageReports"->{}};
WriteCalculationReport[path_String,result_,OptionsPattern[]] := Module[{html,links=OptionValue["StageReports"]},
  If[!ListQ[links],Return[Failure["ExplicitReportTitlesAndLinksRequired",<||>]]];
  html=calculationReportHTML[result,links];If[FailureQ[html],html,stageWriteFile[path,html,"Text"]]
];
WriteCalculationReport[___] := Failure["ExplicitPathAndCalculationStageRequired",<||>];
