(* Human report of the current mathematical stage. No method is selected or
   executed here; source bindings are used only for the readable integral map. Graph and cut
   interpretation belongs to the explicitly linked upstream report. *)
ClearAll[reductionReportHTML,reductionReportRemainder,reductionReportIndices,
  reductionReportIntegralLabel,reductionReportIBPData,
  reductionReportMasterName,reductionReportMasterAnchor,
  reductionReportMasterParameters,reductionReportFamilyData,
  reductionReportCatalog,reductionReportDefinitionNames,reductionReportDefinitions,
  reductionReportKinematics,reductionReportFamily,reductionReportMasterLinks,
  reductionReportPolynomial,reductionReportPayload,
  reductionReportCombinationTerms,reductionReportCombination,
  reductionReportDimensions,reductionReportUnevaluatedMasters,
  reductionReportOuterQ,reductionReportPendingCollections,reductionReportOutcomeClass,
  WriteBareIntegralReductionReport];

reductionReportPayload[outcome_?(RecordQ["IntegralReductionOutcome"])] :=
  outcome[[2,If[outcome[[2,"Kind"]]==="MasterCombination","Combination","Integral"]]];

(* The integrations still to be performed: the largest scalar binder and the
   number of momentum integrals. A master combination counts its parameter
   integral and the outer momenta that follow the master evaluation. *)
reductionReportDimensions[outcome_?(RecordQ["IntegralReductionOutcome"])] := Module[
  {payload,scalar,momenta},
  If[outcome[[2,"Kind"]]==="Value",Return[""]];
  payload=reductionReportPayload[outcome];
  Which[
    integralPlainQ[payload],
      scalar=Cases[payload["Expression"],ScalarIntegral[v_List,_,_,_]:>Length[v],{0,Infinity}];
      momenta=Length[payload["Integration"]["Variables"]],
    MatchQ[payload,_?(RecordQ["MasterIntegralCombination"])] && KeyExistsQ[payload[[2]],"Projection"],
      scalar=Length[#["Variables"]]&/@DeleteCases[
        Lookup[payload[[2,"Projection",2,"Components"]],"ParameterIntegral"],None];
      momenta=Length[payload[[2,"SourceIntegrationData"]]["Integration"]["Variables"]],
    True,Return[""]];
  StringRiffle[Join[If[scalar==={},{},{ToString[Max[scalar]]<>"-dim scalar"}],
    If[momenta===0,{},{ToString[momenta]<>If[momenta===1," momentum"," momenta"]}]]," + "]
];

(* A remaining IBP representation whose master evaluation is incomplete:
   {unevaluated masters, all masters} of its reductions. *)
reductionReportUnevaluatedMasters[outcome_?(RecordQ["IntegralReductionOutcome"])] := Module[{payload},
  If[outcome[[2,"Kind"]]=!="Remainder",Return[None]];
  payload=reductionReportPayload[outcome];
  If[!MatchQ[payload,_?(RecordQ["MasterIntegralCombination"])],None,
    {Total[Length[#[[2,"RemainingMasters"]]]&/@Cases[payload[[2,"MasterResults"]],_?(RecordQ["MasterEvaluationRemainder"])]],
      Total[Length[#[[2,"Masters"]]]&/@payload[[2,"Reductions"]]]}]];

(* A source integral whose masters are evaluated carries their analytic
   domain; only its outer integrations remain. *)
reductionReportOuterQ[outcome_?(RecordQ["IntegralReductionOutcome"])] :=
  outcome[[2,"Kind"]]==="Remainder" && integralPlainQ[reductionReportPayload[outcome]] &&
    KeyExistsQ[reductionReportPayload[outcome],"AnalyticDomain"];

reductionReportOutcomeClass[outcome_?(RecordQ["IntegralReductionOutcome"])] := Which[
  outcome[[2,"Kind"]]==="Value","Values",
  outcome[[2,"Kind"]]==="MasterCombination","Combinations",
  reductionReportUnevaluatedMasters[outcome]=!=None,"Masters",
  reductionReportOuterQ[outcome],"Outer",
  True,"Remainders"];

(* Shared collections carried with only some items complete; their member
   sources are pending in them rather than listed as outcomes. *)
reductionReportPendingCollections[data_Association] := Module[
  {collections=Lookup[data,"Collections",{}],index,stages,numbers,rows},
  If[collections==={},Return[""]];
  index=AssociationThread[reportKey/@Lookup[data["SourceBindings"],"ID"],Range[Length[data["SourceBindings"]]]];
  stages=<|"Reduction"->"04","Masters"->"05"|>;
  rows=Map[Function[c,
    numbers=Sort@DeleteDuplicates[Lookup[index,reportKey/@bareCollectionSourceIDs[c]]];
    {stages[c["Stage"]],ToString[Length[Lookup[c,"Results",<||>]]]<>" / "<>ToString[Length[c["Inputs"]]],
     StringRiffle[reportMath["I_{"<>ToString[#]<>"}"]&/@numbers,", "]}],collections];
  "<section id='pending-operations'><h2>Pending operations</h2>"<>
    reportHTMLTable[{"Waiting for stage","Completed items","Source integrals"},rows]<>"</section>"
];

reductionReportIndices[outcome_,index_Association] :=
  Sort[Lookup[index,reportKey[#["ID"]]]&/@outcome[[2,"Sources"]]];
reductionReportIntegralLabel[numbers_List] :=
  StringRiffle[("I_{"<>ToString[#]<>"}")&/@numbers," + "];

(* These are coordinate representations, with measure normalizations already
   in their densities. Local coordinate names do not declare physical input. *)
reductionReportRemainder[input_Association] /; integralPlainQ[input] := Block[{$reportLocalNames=<||>,$reportLocalCounts=<||>},Module[
  {variables=input["Integration"]["Variables"],expression=input["Expression"],name,i=0},
  Do[i++;name="\\ell_{"<>ToString[i]<>"}";
    AssociateTo[$reportLocalNames,reportKey[v["Variable"]]->name],{v,variables}];
  Scan[If[!KeyExistsQ[$reportNames,reportKey[#]],reportLocalName[#,"s"]]&,
    DeleteDuplicates@Cases[expression,_Symbol?(Context[#]=!="System`"&),Infinity]];
  StringJoin[("\\int_{"<>reportDomain[#["Domain"],#["Variable"]]<>"}"<>
    reportDifferential[#["Variable"],#["Dimension"]])&/@variables]<>
    "\\;\\left["<>reportBoundedTeX[expression]<>"\\right]"
]];

(* Source projections already contain the contracted IBP combinations.
   The report names their coefficients and source functionals without
   expanding them; their complete expressions and argument bindings remain
   in the companion data. *)
reductionReportIBPData[input_?(RecordQ["MasterIntegralCombination"])] := Module[
  {projection=input[[2,"Projection",2]],components,masters,problems},
  components=projection["Components"];
  masters=DeleteDuplicates@Cases[Lookup[components,"IntegralCombination"],Inactive[Integrate][_?(RecordQ["FamilyIntegral"])],{0,Infinity}];
  problems=Association[(#[[2,"Family"]]->#[[2]])&/@projection["Problems"]];
  <|"Components"->components,"Masters"->masters,"Problems"->problems,
    "OuterRules"->projection["ExternalKinematics"]|>
];
reductionReportMasterName[name:{_Integer,_Integer}] :=
  "M_{"<>StringRiffle[ToString/@name,","]<>"}";
reductionReportMasterAnchor[name:{_Integer,_Integer}] :=
  "master-"<>StringRiffle[ToString/@name,"-"];
reportTeX[Indexed["ReportMaster",{family_Integer,master_Integer,source_Integer,component_Integer}]] :=
  reductionReportMasterName[{family,master}]<>"^{["<>StringRiffle[ToString/@{source,component},","]<>"]}";
reductionReportMasterParameters[p_Association] := With[
  {definition=KeyTake[p,{"Propagators","ScalarProducts","SymbolicIBP","Dimension","CutEnergyMomenta"}]},
  Select[p["Parameters"],!FreeQ[definition,#]&]];
(* Keep the producer's definition and list its scalar arguments for display. *)
reductionReportFamilyData[p_Association] :=
  <|"Problem"->p,"Parameters"->reductionReportMasterParameters[p]|>;
reductionReportCatalog[data_Association] := Module[
  {outcomes=data["Outcomes"],sources=<||>,families={},masters={},kinematics={},
   sourceFamilies,info,problemData,powers,sourceData,sourceProblem,sourceIndex,
   familyNumber,masterNumber,masterMap,integralMap,mappedTargets,familyMaps,masterCatalog=Lookup[data,"MasterCatalog",None]},
  Do[If[!MemberQ[{"MasterCombination","Remainder"},outcomes[[i,2,"Kind"]]] ||
      !MatchQ[reductionReportPayload[outcomes[[i]]],_?(RecordQ["MasterIntegralCombination"])] ||
      !KeyExistsQ[reductionReportPayload[outcomes[[i]]][[2]],"Projection"],Continue[]];
    AssociateTo[sources,i->reductionReportIBPData[reductionReportPayload[outcomes[[i]]]]],
    {i,Length[outcomes]}];
  If[sources===<||>,Return[<|"Sources"-><||>,"Families"->{},"Masters"->{},"Kinematics"->{}|>]];
  If[AssociationQ[masterCatalog],
    Do[familyNumber=Length[families]+1;problemData=family["Problem"][[2]];
      info=Append[reductionReportFamilyData[problemData],"Family"->familyNumber];
      AppendTo[kinematics,Append[info,"Kinematics"->familyNumber]];
      AppendTo[families,Append[info,"Kinematics"->familyNumber]];
      masterMap=<||>;masterNumber=0;
      Do[masterNumber++;powers=ibpIntegralEffectivePowers[master,problemData];
        AppendTo[masters,<|"Family"->familyNumber,"Powers"->powers,
          "Name"->{familyNumber,masterNumber}|>];
        AssociateTo[masterMap,master->Length[masters]],{master,family["Masters"]}];
      Do[sourceIndex=masterCatalog["SourceOutcomeIndices"][[member["InputIndex"]]];
        sourceData=sources[sourceIndex];
        sourceProblem=Values[sourceData["Problems"]][[member["ProjectionProblemIndex"]]];
        sourceFamilies=Lookup[sourceData,"Families",<||>];
        info=Lookup[sourceFamilies,sourceProblem["Family"],reductionReportFamilyData[sourceProblem]];
        info=Join[info,<|"Family"->familyNumber,"MappingToRepresentative"->member["MappingToRepresentative"],
          "InputIndex"->member["InputIndex"],"InverseInvariantRules"->
            masterCatalog["InverseInvariantRules"][[member["InputIndex"]]]|>];
        AssociateTo[sourceFamilies,sourceProblem["Family"]->info];
        mappedTargets=member["MappingToRepresentative","MappedTargets"];
        integralMap=AssociationThread[sourceProblem["Targets"],Lookup[masterMap,mappedTargets]];
        sourceData=Join[sourceData,<|"Families"->sourceFamilies,
          "IntegralMap"->Join[Lookup[sourceData,"IntegralMap",<||>],integralMap]|>];
        AssociateTo[sources,sourceIndex->sourceData],{member,family["Members"]}],
      {family,masterCatalog["Families"]}],
    (* An incomplete current stage has no shared catalog: retain one family per source problem. *)
    Do[sourceData=sources[i];sourceFamilies=<||>;familyMaps=<||>;
      Do[problemData=problem;
        If[!AnyTrue[sourceData["Masters"],#[[1,"Family"]]===problemData["Family"]&],Continue[]];
        familyNumber=Length[families]+1;info=Append[reductionReportFamilyData[problemData],"Family"->familyNumber];
        AppendTo[kinematics,Append[info,"Kinematics"->familyNumber]];
        AppendTo[families,Append[info,"Kinematics"->familyNumber]];
        masterNumber=0;masterMap=<||>;Do[masterNumber++;powers=ibpIntegralEffectivePowers[master,problemData];
          AppendTo[masters,<|"Family"->familyNumber,"Powers"->powers,
            "Name"->{familyNumber,masterNumber}|>],
          {master,Select[sourceData["Masters"],#[[1,"Family"]]===problemData["Family"]&]}];
        masterMap=AssociationThread[Select[sourceData["Masters"],#[[1,"Family"]]===problemData["Family"]&],
          Range[Length[masters]-Length[Select[sourceData["Masters"],#[[1,"Family"]]===problemData["Family"]&]]+1,Length[masters]]];
        AssociateTo[familyMaps,problemData["Family"]->masterMap];
        AssociateTo[sourceFamilies,problemData["Family"]->info],{problem,Values[sourceData["Problems"]]}];
      integralMap=<||>;Do[AssociateTo[integralMap,master->familyMaps[master[[1,"Family"]]][master]],
        {master,sourceData["Masters"]}];
      AssociateTo[sources,i->Join[sourceData,<|"Families"->sourceFamilies,"IntegralMap"->integralMap|>]],
      {i,Keys[sources]}]];
  sources=Map[Function[source,integralMap=source["IntegralMap"];
    Append[source,"Names"->Lookup[masters[[Lookup[integralMap,source["Masters"]]]],"Name"]]],sources];
  <|"Sources"->sources,"Families"->families,"Masters"->masters,"Kinematics"->kinematics|>
];
(* The producer has already collected monomials and their coefficients. *)
reductionReportCombinationTerms[combination_] := Module[{terms,pairs,factors},
  terms=If[Head[combination]===Plus,List@@combination,{combination}];
  pairs=Map[Function[term,
    factors=If[Head[term]===Times,List@@term,{term}];
    {Times@@Select[factors,ibpIntegralMonomialFactorQ],
      Times@@Select[factors,!ibpIntegralMonomialFactorQ[#]&]}],terms];
  pairs
];
reportTeX[Indexed["ReportCoefficient",name:{_Integer,_Integer,_Integer}]] :=
  "C_{"<>StringRiffle[ToString/@name,","]<>"}";
reductionReportCombination[input_?(RecordQ["MasterIntegralCombination"]),data_Association,numbers_List] := Module[
  {parameters,components},
  parameters=DeleteDuplicates@Flatten[Lookup[Values[data["Problems"]],"Parameters"],1];
  components=MapIndexed[Function[{component,position},Module[
    {scope={First[numbers],First[position]},terms,records,rules},
    terms=reductionReportCombinationTerms[component["IntegralCombination"]];
    records=MapIndexed[Function[{term,termPosition},
      <|"Name"->Append[scope,First[termPosition]],"Expression"->Last[term],
        "Parameters"->Select[parameters,!FreeQ[Last[term],#]&],
        "MasterMonomial"->First[term]|>],terms];
    rules=Thread[data["Masters"]->(Indexed["ReportMaster",Join[#,scope]]&/@data["Names"])];
    <|"TeX"->("\\mathcal L_{"<>StringRiffle[ToString/@scope,","]<>"}\\!\\left["<>
        reportTeX[Total[(Indexed["ReportCoefficient",#["Name"]] #["MasterMonomial"])&/@records]/.rules]<>
        "\\right]"),
      "Coefficients"->records|>
  ]],data["Components"]];
  <|"TeX"->If[components==={},"0",StringRiffle[Lookup[components,"TeX"],"+"]],
    "Coefficients"-><|"SourceIntegrals"->numbers,
    "Coefficients"->Flatten[Lookup[components,"Coefficients"],1],
    "ExternalKinematics"->data["OuterRules"],
    "Families"->data["Families"],
    "SourceIntegrationData"->input[[2,"SourceIntegrationData"]],
    "Components"->(KeyTake[#,{"ExternalFactor","ParameterIntegral"}]&/@data["Components"])|>|>
];

(* In a backend polynomial a product of two momentum symbols is a scalar
   product. Render it as such rather than as multiplication of vectors.
   Only the momenta are distributed; each coefficient keeps its form. *)
reductionReportPolynomial[p_,momenta_List] := Module[{terms,rules},
  terms=Expand[p,Alternatives@@momenta];
  terms=DeleteCases[If[Head[terms]===Plus,List@@terms,{terms}],0];
  rules=Normal@GroupBy[terms,Exponent[#,momenta]&,Total[#/(Times@@(momenta^Exponent[#,momenta]))&/@#]&];
  rules=Reverse@SortBy[DeleteCases[rules,_->0],First];
  terms=Map[Function[rule,With[{vectors=Flatten@MapThread[ConstantArray,{momenta,First[rule]}]},
    reportTeX[Last[rule]]<>If[vectors==={},"", "\\,"<>
      If[Length[vectors]===2,"\\left("<>reportTeX[vectors[[1]]]<>"\\cdot "<>
        reportTeX[vectors[[2]]]<>"\\right)",StringRiffle[reportTeX/@vectors,"\\,"]]]]],
    rules];
  StringReplace[StringRiffle[terms," + "],"+ -"->"- "]
];
reductionReportDefinitionNames[info_Association,body_Function] := Block[
  {$reportLocalNames=<||>,$reportLocalCounts=<||>},Module[{p=info["Problem"]},
  MapIndexed[If[!KeyExistsQ[$reportNames,reportKey[#1]],
    AssociateTo[$reportLocalNames,reportKey[#1]->("u_{"<>ToString[First[#2]]<>"}")]]&,info["Parameters"]];
  MapIndexed[AssociateTo[$reportLocalNames,reportKey[#1]->("k_{"<>ToString[First[#2]]<>"}")]&,p["LoopMomenta"]];
  MapIndexed[AssociateTo[$reportLocalNames,reportKey[#1]->("p_{"<>ToString[First[#2]]<>"}")]&,p["ExternalMomenta"]];
  body[]
]];
reductionReportKinematics[info_Association,n_Integer] := reductionReportDefinitionNames[info,Function[Null,Module[
  {p=info["Problem"],momenta,relations},
  momenta=Join[p["LoopMomenta"],p["ExternalMomenta"]];
  relations=Join[
    (reductionReportPolynomial[First[#],momenta]<>"="<>reportTeX[Last[#]])&/@p["ScalarProducts"],
    (reductionReportPolynomial[First[#],momenta]<>"="<>
      reductionReportPolynomial[Last[#],momenta])&/@Lookup[p,"MomentumConservation",{}],
    (reportTeX[First[#]]<>"="<>reportTeX[Last[#]])&/@Lookup[p,"NumericRules",{}]];
  "<article id='kinematics-"<>ToString[n]<>"'><h3>External kinematics "<>reportMath["\\mathcal G_{"<>ToString[n]<>"}"]<>"</h3>"<>
    If[relations==={},"",reportDisplay[StringRiffle[relations,",\\quad "]]]<>
    "</article>"
]]];
reductionReportFamily[info_Association,n_Integer] := reductionReportDefinitionNames[info,Function[Null,Module[
  {p=info["Problem"],momenta,energy,rows,scalars,vectors},
  momenta=Join[p["LoopMomenta"],p["ExternalMomenta"]];
  energy=Lookup[p,"CutEnergyMomenta",ConstantArray[0,Length[p["Propagators"]]]];
  scalars=StringRiffle[reportTeX/@info["Parameters"],","];vectors=StringRiffle[reportTeX/@p["ExternalMomenta"],","];
  rows=Table[{ToString[j],reportMath[reductionReportPolynomial[p["Propagators"][[j]],momenta]],
    ToString[p["Cut"][[j]]],ToString[p["Prescription"][[j]]],
    If[energy[[j]]===0,"",reportMath[reportTeX[energy[[j]]]]]}, {j,Length[p["Propagators"]]}];
  "<article id='family-"<>ToString[n]<>"'><h3>Integral family "<>reportMath["\\mathcal F_{"<>ToString[n]<>"}"]<>"</h3>"<>
    reportDisplay["L_{"<>ToString[n]<>"}="<>ToString[Length[p["LoopMomenta"]]]<>",\\quad D_{"<>ToString[n]<>"}="<>reportTeX[p["Dimension"]]]<>
    "<p>Scalar arguments: "<>If[scalars==="","none",reportMath["("<>scalars<>")"]]<>
    "; vector arguments: "<>If[vectors==="","none",reportMath["("<>vectors<>")"]]<>". "<>
    "<a href='#kinematics-"<>ToString[info["Kinematics"]]<>"'>"<>
      reportMath["\\mathcal G_{"<>ToString[info["Kinematics"]]<>"}"]<>"</a>.</p>"<>
    reportHTMLTable[{"Line j","Polynomial","Cut","i0 sign","Energy vector"},rows]<>"</article>"
]]];
reductionReportDefinitions[catalog_Association] := Module[{rows},
  If[catalog["Masters"]==={},Return[""]];
  rows=Map[Function[master,reductionReportDefinitionNames[catalog["Families"][[master["Family"]]],Function[Null,
    {"<span id='"<>reductionReportMasterAnchor[master["Name"]]<>"'>"<>reportMath[reductionReportMasterName[master["Name"]]]<>"</span>",
     "<a href='#family-"<>ToString[master["Family"]]<>"'>"<>reportMath["\\mathcal F_{"<>ToString[master["Family"]]<>"}"]<>"</a>",
     reportMath["("<>StringRiffle[reportTeX/@master["Powers"],","]<>")"]}]]],catalog["Masters"]];
  "<section id='definitions'><h2>Shared definitions</h2>"<>
    "<p>In "<>reportMath["M_{f,r}"]<>", f is the integral-family number and r the master number within that family. "<>
    "These labels are local to this report and do not reuse the preparation-group numbers in 03. "<>
    "Follow source integral IDs to relate the stages. Families and masters follow the upstream catalog; without a catalog they are defined per source problem. Scalar and vector arguments follow the order listed for each family. Regulators remain symbolic at this stage.</p>"<>
    reportDisplay["\\mathcal D(P,a;c,\\sigma)=\\begin{cases}(P+i0\\sigma)^{-a}&c=0\\\\"<>
      "\\dfrac{(-1)^{a-1}}{(a-1)!}\\delta^{(a-1)}(P)&c=1\\end{cases}"]<>
    reportDisplay["\\mathcal F_f(\\boldsymbol a;\\boldsymbol u;\\boldsymbol p)="<>
      "\\int\\prod_{\\ell=1}^{L_f}\\mathrm d^{D_f}k_\\ell\\;"<>
      "\\prod_{j=1}^{N_f}\\mathcal D(P_{f,j},a_j;c_{f,j},\\sigma_{f,j})"<>
      "\\prod_{j:\\,q_{f,j}\\ne0}\\theta\\!\\left((q_{f,j})^0\\right)"]<>
    reportDisplay["M_{f,r}(\\boldsymbol u;\\boldsymbol p)="<>
      "\\mathcal F_f(\\boldsymbol a_{f,r};\\boldsymbol u;\\boldsymbol p)"]<>
    "<p>Each family's table has "<>reportMath["N_f"]<>" rows specifying its polynomials, cut flags, prescriptions and energy vectors. Powers below are the full effective powers, including symbolic shifts. All other measure factors remain in the source coefficients.</p>"<>
    "<h3>Master catalog</h3>"<>reportHTMLTable[{"Master","Family","Effective powers a"},rows]<>
    StringJoin@MapIndexed[reductionReportKinematics[#1,First[#2]]&,catalog["Kinematics"]]<>
    StringJoin@MapIndexed[reductionReportFamily[#1,First[#2]]&,catalog["Families"]]<>"</section>"
];
reductionReportMasterLinks[data_Association] := "<p>Masters: "<>StringRiffle[
  ("<a href='#"<>reductionReportMasterAnchor[#]<>"'>"<>reportMath[reductionReportMasterName[#]]<>"</a>")&/@DeleteDuplicates[data["Names"]],", "]<>".</p>";

reductionReportRemainder[_] := Throw[Failure["UnsupportedRemainingIntegralNotation",<||>],reportTag];
reductionReportRemainder[(KeyValuePattern[{"Combination"->data_Association}]?(RecordQ["MasterIntegralCombination"]))] /; KeyExistsQ[data,"Expression"] :=
  reportBoundedTeX[data["Expression"]];

reductionReportHTML[result:(_?(RecordQ["ReductionStage"])|_?(RecordQ["OuterStage"])|_?(RecordQ["ExpansionStage"])),title_String,
    inputReport_,overviewReport_,coefficientFile_String,lead_String:""] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters,$reportParts={}},Module[
  {data,declarations,index,outcomes,rows,sections,numbers,resultLabel,links,navigation,
   pending,catalog,definitions,combination,coefficients=<||>,classes,counts,labels,activeClasses,
   summary,showDimensions,pendingNumbers,zeroNumbers},
  navigation=reportNavigation[<|"Calculation overview"->overviewReport,"Input integrals"->inputReport|>];
  data=result;declarations=data["Presentation"];outcomes=data["Outcomes"];
  classes=reductionReportOutcomeClass/@outcomes;counts=Counts[classes];
  labels=<|"Values"->"Available analytic values","Combinations"->"IBP master combinations",
    "Remainders"->"Unresolved source integrals","Masters"->"Unevaluated masters",
    "Outer"->"Outer integrals with evaluated masters"|>;
  activeClasses=Select[Keys[labels],KeyExistsQ[counts,#]&];
  summary=If[activeClasses==={},"",reportHTMLTable[{"Result present","Count"},
    {labels[#],ToString[counts[#]]}&/@activeClasses]];
  reportInitialize[declarations];
  catalog=reductionReportCatalog[data];definitions=reductionReportDefinitions[catalog];
  index=AssociationThread[reportKey[#["ID"]]&/@data["SourceBindings"],Range[Length[data["SourceBindings"]]]];
  pendingNumbers=Lookup[index,reportKey/@integralSourceIDs[
    Lookup[Lookup[data,"Collections",{}],"MemberSources",{}]]];
  zeroNumbers=Complement[Range[Length[data["SourceBindings"]]],
    Flatten[reductionReportIndices[#,index]&/@outcomes],pendingNumbers];
  rows=MapIndexed[Function[{item,position},
    numbers=reductionReportIndices[item,index];
    links=Map[Function[n,
      "<span id='integral-"<>ToString[n]<>"'>"<>
        If[inputReport===None,reportMath["I_{"<>ToString[n]<>"}"],
          "<a href='"<>graphReportEscape[inputReport<>"#integral-"<>ToString[n]]<>"'>"<>
            reportMath["I_{"<>ToString[n]<>"}"]<>"</a>"]<>"</span>"],numbers];
    pending=reductionReportUnevaluatedMasters[item];
    resultLabel="<a href='#reduction-"<>ToString[First[position]]<>"'>"<>
      Which[item[[2,"Kind"]]==="Value","Available analytic value",
        item[[2,"Kind"]]==="MasterCombination","IBP master combination",
        pending=!=None,"Unevaluated masters ("<>ToString[First[pending]]<>" of "<>ToString[Last[pending]]<>")",
        reductionReportOuterQ[item],"Outer integral (masters evaluated)",
        True,"Remaining integral"]<>"</a>";
    {StringRiffle[links," + "],resultLabel,reductionReportDimensions[item]}],outcomes];
  showDimensions=AnyTrue[rows,Last[#]=!=""&];
  sections=MapIndexed[Function[{item,position},
    numbers=reductionReportIndices[item,index];
    <|"Class"->classes[[First[position]]],"HTML"->(
    "<article id='reduction-"<>ToString[First[position]]<>"'><h3>"<>
      If[Length[numbers]===1,"Integral ","Integrals "]<>StringRiffle[ToString/@numbers,", "]<>"</h3>"<>
      reportDisplay[reductionReportIntegralLabel[numbers]<>"="<>
        If[item[[2,"Kind"]]==="Value",reportBoundedTeX[item[[2,"Expression"]]],
          If[KeyExistsQ[catalog["Sources"],First[position]],
            combination=reductionReportCombination[reductionReportPayload[item],catalog["Sources"][First[position]],numbers];
            AssociateTo[coefficients,First[numbers]->combination["Coefficients"]];
            combination["TeX"],
            reductionReportRemainder[reductionReportPayload[item]]]]]<>reportPartsHTML[]<>
        If[KeyExistsQ[catalog["Sources"],First[position]],
          reductionReportMasterLinks[catalog["Sources"][First[position]]],""]<>"</article>")|>],outcomes];
  sections=StringJoin[Map[Function[kind,
    "<section class='outcome-group'><h2>"<>labels[kind]<>"</h2>"<>
      If[kind==="Values","<p>These are the analytic values available in this result; "<>
        "they may include values completed before the displayed reductions.</p>",""]<>
      StringJoin[Lookup[Select[sections,#["Class"]===kind&],"HTML"]]<>"</section>"],activeClasses]];
  <|"HTML"->reportDocument[title<>" — "<>declarations["Source"]["Name"],
    "<p class='eyebrow'>"<>graphReportEscape[declarations["Source"]["Name"]]<>"</p>"<>
    "<h1>"<>graphReportEscape[title]<>"</h1>"<>navigation<>lead<>
    "<p>"<>ToString[Length[outcomes]]<>" nonzero source outcomes.</p>"<>summary<>
    If[zeroNumbers==={},"","<p>Zero source integrals: "<>
      StringRiffle[("<span id='integral-"<>ToString[#]<>"'>"<>reportMath["I_{"<>ToString[#]<>"}"]<>"</span>")&/@zeroNumbers,", "]<>".</p>"]<>
    reductionReportPendingCollections[data]<>
    If[definitions==="","","<p><a href='#definitions'>Shared family and master definitions</a></p>"]<>
    If[coefficients===<||>,"",
      "<p>"<>reportMath["C_{i,c,t}"]<>" is the exact scalar coefficient of master term t in component c of integral i "<>
      "(the first integral listed for a grouped outcome). "<>
      "The superscript "<>reportMath["[i,c]"]<>" on a master identifies its arguments in that source component; "<>
      "it does not define a new master. Exact parameter and vector bindings accompany the coefficients. "<>
      reportMath["\\mathcal L_{i,c}"]<>" denotes the unevaluated functional carrying that component's external factor, "<>
      "parameter integrals and outer integrals with their original measures and domains. "<>
      "These integrations are not evaluated by the displayed reduction. Their complete definitions are retained alongside the coefficients. "<>
      "<a href='"<>graphReportEscape[coefficientFile]<>
        "' download>Download exact coefficient definitions</a>. "<>
      "Coefficient expressions are kept in the result data rather than expanded in this basis report.</p>"]<>
    If[rows==={},"",reportHTMLTable[
      If[showDimensions,{"Integral","Result","Integrations retained"},{"Integral","Result"}],
      If[showDimensions,rows,Most/@rows]]]<>definitions<>sections,"ProgressiveMath"->True],
    "Coefficients"-><|"Presentation"->declarations,"Sources"->coefficients,
      "Masters"->catalog["Masters"],"Families"->catalog["Families"]|>|>
]],reportTag];

Options[WriteBareIntegralReductionReport]={"Title"->"Integral reduction","InputReport"->None,"OverviewReport"->None};
WriteBareIntegralReductionReport[path_String,result_?(RecordQ["ReductionStage"]),OptionsPattern[]] := Module[
  {report,coefficientFile=FileBaseName[path]<>"-coefficients.wxf",written},
  If[FileExistsQ[ExpandFileName[path]],
    Return[Failure["StageOutputAlreadyExists",<|"Path"->ExpandFileName[path]|>]]];
  report=reductionReportHTML[result,OptionValue["Title"],OptionValue["InputReport"],OptionValue["OverviewReport"],coefficientFile];
  If[FailureQ[report],Return[report]];
  If[report["Coefficients"]["Sources"]=!=<||>,
    written=stageWriteFile[FileNameJoin[{DirectoryName[path],coefficientFile}],report["Coefficients"],"WXF"];
    If[FailureQ[written],Return[written]]];
  stageWriteFile[path,report["HTML"],"Text"]
];
WriteBareIntegralReductionReport[___] := Failure["ExplicitPathAndBareIntegralReductionResultRequired",<||>];
