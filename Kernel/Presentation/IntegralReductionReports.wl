(* The report of a reduction stage, also used for the outer integral groups
   of 05 and the outer integration of 06: the outcome of every integral I_k,
   with the families, masters and coefficients of its IBP master combination.
   No method is selected or executed here; the integral bindings only number
   the integrals. Graph and cut interpretation belongs to the linked upstream
   reports. *)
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
      momenta=Length[payload[[2,"OuterIntegralData"]]["Integration"]["Variables"]],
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

(* An integral whose masters are evaluated carries their analytic domain;
   only its outer integrations remain. *)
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
   integrals are pending in them rather than listed as outcomes. *)
reductionReportPendingCollections[data_Association] := Module[
  {collections=Lookup[data,"Collections",{}],index,stages,numbers,rows},
  If[collections==={},Return[""]];
  index=AssociationThread[reportKey/@Lookup[data["IntegralBindings"],"ID"],Range[Length[data["IntegralBindings"]]]];
  stages=<|"Reduction"->"04","Masters"->"05"|>;
  rows=Map[Function[c,
    numbers=Sort@DeleteDuplicates[Lookup[index,reportKey/@bareCollectionIntegralIDs[c]]];
    {stages[c["Stage"]],ToString[Length[Lookup[c,"Results",<||>]]]<>" / "<>ToString[Length[c["Inputs"]]],
     StringRiffle[reportMath[reductionReportIntegralLabel[{#}]]&/@numbers,", "]}],collections];
  "<section id='pending-operations'><h2>Pending operations</h2>"<>
    reportHTMLTable[{"Waiting for stage","Completed items","Integrals"},rows]<>"</section>"
];

reductionReportIndices[outcome_,index_Association] :=
  Sort[Lookup[index,reportKey[#["ID"]]]&/@outcome[[2,"IntegralBindings"]]];
reductionReportIntegralLabel[numbers_List] := With[{symbol=reportFramework["Integral"]},
  StringRiffle[StringReplace[symbol,"k"->"{"<>ToString[#]<>"}"]&/@numbers," + "]];

(* These are coordinate representations, with measure normalizations already
   in their densities. Local coordinate names do not declare physical input. *)
reductionReportRemainder[input_Association] /; integralPlainQ[input] := Block[{$reportLocalNames=<||>,$reportLocalCounts=<||>},Module[
  {variables=input["Integration"]["Variables"],expression=input["Expression"],name,i=0},
  Do[i++;name="k_{"<>ToString[i]<>"}";
    AssociateTo[$reportLocalNames,reportKey[v["Variable"]]->name],{v,variables}];
  Scan[If[!KeyExistsQ[$reportNames,reportKey[#]],reportLocalName[#,"s"]]&,
    DeleteDuplicates@Cases[expression,_Symbol?(Context[#]=!="System`"&),Infinity]];
  StringJoin[("\\int_{"<>reportDomain[#["Domain"],#["Variable"]]<>"}"<>
    reportDifferential[#["Variable"],#["Dimension"]])&/@variables]<>
    "\\;\\left["<>reportBoundedTeX[expression]<>"\\right]"
]];

(* The family projection of an integral already contains its contracted IBP
   combinations. The report names their coefficients and functionals without
   expanding them; their complete expressions and argument bindings are in
   the coefficient file. *)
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
reportTeX[Indexed["ReportMaster",{family_Integer,master_Integer,integral_Integer,component_Integer}]] :=
  reductionReportMasterName[{family,master}]<>"^{["<>StringRiffle[ToString/@{integral,component},","]<>"]}";
reductionReportMasterParameters[p_Association] := With[
  {definition=KeyTake[p,{"Propagators","ScalarProducts","SymbolicIBP","Dimension","CutEnergyMomenta"}]},
  Select[p["Parameters"],!FreeQ[definition,#]&]];
(* Keep the producer's definition and list its scalar arguments for display. *)
reductionReportFamilyData[p_Association] :=
  <|"Problem"->p,"Parameters"->reductionReportMasterParameters[p]|>;
reductionReportCatalog[data_Association] := Module[
  {outcomes=data["Outcomes"],integrals=<||>,families={},masters={},kinematics={},
   integralFamilies,info,problemData,powers,integralData,memberProblem,outcomeIndex,
   familyNumber,masterNumber,masterMap,integralMap,mappedTargets,familyMaps,masterCatalog=Lookup[data,"MasterCatalog",None]},
  Do[If[!MemberQ[{"MasterCombination","Remainder"},outcomes[[i,2,"Kind"]]] ||
      !MatchQ[reductionReportPayload[outcomes[[i]]],_?(RecordQ["MasterIntegralCombination"])] ||
      !KeyExistsQ[reductionReportPayload[outcomes[[i]]][[2]],"Projection"],Continue[]];
    AssociateTo[integrals,i->reductionReportIBPData[reductionReportPayload[outcomes[[i]]]]],
    {i,Length[outcomes]}];
  If[integrals===<||>,Return[<|"Integrals"-><||>,"Families"->{},"Masters"->{},"Kinematics"->{}|>]];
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
      Do[outcomeIndex=masterCatalog["IntegralOutcomeIndices"][[member["InputIndex"]]];
        integralData=integrals[outcomeIndex];
        memberProblem=Values[integralData["Problems"]][[member["ProjectionProblemIndex"]]];
        integralFamilies=Lookup[integralData,"Families",<||>];
        info=Lookup[integralFamilies,memberProblem["Family"],reductionReportFamilyData[memberProblem]];
        info=Join[info,<|"Family"->familyNumber,"MappingToRepresentative"->member["MappingToRepresentative"],
          "InputIndex"->member["InputIndex"],"InverseInvariantRules"->
            masterCatalog["InverseInvariantRules"][[member["InputIndex"]]]|>];
        AssociateTo[integralFamilies,memberProblem["Family"]->info];
        mappedTargets=member["MappingToRepresentative","MappedTargets"];
        integralMap=AssociationThread[memberProblem["Targets"],Lookup[masterMap,mappedTargets]];
        integralData=Join[integralData,<|"Families"->integralFamilies,
          "IntegralMap"->Join[Lookup[integralData,"IntegralMap",<||>],integralMap]|>];
        AssociateTo[integrals,outcomeIndex->integralData],{member,family["Members"]}],
      {family,masterCatalog["Families"]}],
    (* Without a master catalog each problem of an integral's projection is its own family. *)
    Do[integralData=integrals[i];integralFamilies=<||>;familyMaps=<||>;
      Do[problemData=problem;
        If[!AnyTrue[integralData["Masters"],#[[1,"Family"]]===problemData["Family"]&],Continue[]];
        familyNumber=Length[families]+1;info=Append[reductionReportFamilyData[problemData],"Family"->familyNumber];
        AppendTo[kinematics,Append[info,"Kinematics"->familyNumber]];
        AppendTo[families,Append[info,"Kinematics"->familyNumber]];
        masterNumber=0;masterMap=<||>;Do[masterNumber++;powers=ibpIntegralEffectivePowers[master,problemData];
          AppendTo[masters,<|"Family"->familyNumber,"Powers"->powers,
            "Name"->{familyNumber,masterNumber}|>],
          {master,Select[integralData["Masters"],#[[1,"Family"]]===problemData["Family"]&]}];
        masterMap=AssociationThread[Select[integralData["Masters"],#[[1,"Family"]]===problemData["Family"]&],
          Range[Length[masters]-Length[Select[integralData["Masters"],#[[1,"Family"]]===problemData["Family"]&]]+1,Length[masters]]];
        AssociateTo[familyMaps,problemData["Family"]->masterMap];
        AssociateTo[integralFamilies,problemData["Family"]->info],{problem,Values[integralData["Problems"]]}];
      integralMap=<||>;Do[AssociateTo[integralMap,master->familyMaps[master[[1,"Family"]]][master]],
        {master,integralData["Masters"]}];
      AssociateTo[integrals,i->Join[integralData,<|"Families"->integralFamilies,"IntegralMap"->integralMap|>]],
      {i,Keys[integrals]}]];
  integrals=Map[Function[entry,integralMap=entry["IntegralMap"];
    Append[entry,"Names"->Lookup[masters[[Lookup[integralMap,entry["Masters"]]]],"Name"]]],integrals];
  <|"Integrals"->integrals,"Families"->families,"Masters"->masters,"Kinematics"->kinematics|>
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
    "Coefficients"-><|"Integrals"->numbers,
    "Coefficients"->Flatten[Lookup[components,"Coefficients"],1],
    "ExternalKinematics"->data["OuterRules"],
    "Families"->data["Families"],
    "OuterIntegralData"->input[[2,"OuterIntegralData"]],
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
  (* a unit coefficient of a momentum monomial is not written *)
  terms=Map[Function[rule,With[{vectors=Flatten@MapThread[ConstantArray,{momenta,First[rule]}]},
    If[vectors==={},reportTeX[Last[rule]],
      Switch[Last[rule],1,"",-1,"-",_,reportTeX[Last[rule]]<>"\\,"]<>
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
  {p=info["Problem"],momenta,energy,rows,scalars},
  momenta=Join[p["LoopMomenta"],p["ExternalMomenta"]];
  energy=Lookup[p,"CutEnergyMomenta",ConstantArray[0,Length[p["Propagators"]]]];
  scalars=StringRiffle[reportTeX/@info["Parameters"],","];
  reportFramework["Denominator"];
  rows=Table[{reportMath["D_{"<>ToString[j]<>"}"],reportMath[reductionReportPolynomial[p["Propagators"][[j]],momenta]],
    If[p["Cut"][[j]]===1,"Yes","No"],ToString[p["Prescription"][[j]]],
    If[energy[[j]]===0,"",reportMath[reportTeX[energy[[j]]]]]},{j,Length[p["Propagators"]]}];
  "<article id='family-"<>ToString[n]<>"'><h3>Integral family "<>reportMath["\\mathcal F_{"<>ToString[n]<>"}"]<>"</h3>"<>
    reportHTMLTable[{"Definition","Value"},{
      {"Loop momenta",reportMath[reportTeX[p["LoopMomenta"]]]},
      {"External momenta",If[p["ExternalMomenta"]==={},"None",reportMath[reportTeX[p["ExternalMomenta"]]]]},
      {"Dimension",reportMath[reportTeX[p["Dimension"]]]},
      {"Scalar arguments",If[scalars==="","None",reportMath["("<>scalars<>")"]]},
      {"External kinematics","<a href='#kinematics-"<>ToString[info["Kinematics"]]<>"'>"<>
        reportMath["\\mathcal G_{"<>ToString[info["Kinematics"]]<>"}"]<>"</a>"}}]<>
    reportHTMLTable[{"Denominator","Expression","Cut","i0 sign","Energy vector"},rows]<>"</article>"
]]];
reductionReportDefinitions[catalog_Association] := Module[{rows},
  If[catalog["Masters"]==={},Return[""]];
  rows=Map[Function[master,reductionReportDefinitionNames[catalog["Families"][[master["Family"]]],Function[Null,
    {"<span id='"<>reductionReportMasterAnchor[master["Name"]]<>"'>"<>reportMath[reductionReportMasterName[master["Name"]]]<>"</span>",
     "<a href='#family-"<>ToString[master["Family"]]<>"'>"<>reportMath["\\mathcal F_{"<>ToString[master["Family"]]<>"}"]<>"</a>",
     reportMath["("<>StringRiffle[reportTeX/@master["Powers"],","]<>")"]}]]],catalog["Masters"]];
  "<section id='definitions'><h2>Families and masters</h2>"<>
    "<p>"<>reportMath["M_{f,r}"]<>" is master r of the integral family "<>reportMath["\\mathcal F_f"]<>
    "; family and master numbers are local to this report. Families and masters follow the master catalog of the stage "<>
    "when it has one; otherwise every problem of an integral's family projection is a family. Regulators remain symbolic.</p>"<>
    reportDisplay["\\Delta(x,a;c,\\sigma)=\\begin{cases}(x+i0\\sigma)^{-a}&c=0\\\\"<>
      "\\dfrac{(-1)^{a-1}}{(a-1)!}\\delta^{(a-1)}(x)&c=1\\end{cases}"]<>
    reportDisplay["\\mathcal F_f(\\boldsymbol a;\\boldsymbol u;\\boldsymbol p)="<>
      "\\int\\prod_i\\mathrm d^{d_f}k_i\;\\prod_j\\Delta(D_j,a_j;c_j,\\sigma_j)"<>
      "\\prod_{j:\\,q_j\\ne0}\\theta\\!\\left(q_j^0\\right)"]<>
    reportDisplay["M_{f,r}(\\boldsymbol u;\\boldsymbol p)="<>
      "\\mathcal F_f(\\boldsymbol a_{f,r};\\boldsymbol u;\\boldsymbol p)"]<>
    "<p>The table of "<>reportMath["\\mathcal F_f"]<>" gives its loop momenta "<>reportMath["k_i"]<>
    ", dimension "<>reportMath["d_f"]<>", scalar arguments "<>reportMath["\\boldsymbol u"]<>
    ", external momenta "<>reportMath["\\boldsymbol p"]<>" and denominators "<>reportMath["D_j"]<>
    " with their cut flags "<>reportMath["c_j"]<>" (1 for a cut denominator), i0 signs "<>reportMath["\\sigma_j"]<>
    " and energy vectors "<>reportMath["q_j"]<>". The powers "<>reportMath["\\boldsymbol a_{f,r}"]<>
    " are the full effective powers, including symbolic shifts; every other measure factor is in the coefficients.</p>"<>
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
    inputReport_,overviewReport_,coefficientFile:(_String|None),lead_:""] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters,$reportParts={},$reportFrameworkUsed},Module[
  {data,declarations,index,outcomes,rows,sections,numbers,resultLabel,links,navigation,
   pending,catalog,definitions,combination,coefficients=<||>,classes,labels,activeClasses,
   summary,showDimensions,pendingNumbers,zeroNumbers,classNumbers,zeroLine,pendingSection,note,table,conventions,leadHTML},
  (* the input report is named by its stage title *)
  navigation=reportNavigation[Join[<|"Calculation overview"->overviewReport|>,
    If[inputReport===None,<||>,<|Replace[bareStageTitle[FileNameTake[inputReport]],_Missing->"Input stage"]->inputReport|>]]];
  data=result;declarations=data["Presentation"];outcomes=data["Outcomes"];
  classes=reductionReportOutcomeClass/@outcomes;
  labels=<|"Values"->"Analytic values","Combinations"->"IBP master combinations",
    "Masters"->"Unevaluated masters","Outer"->"Outer integrals with evaluated masters","Remainders"->"Remainders"|>;
  activeClasses=Select[Keys[labels],MemberQ[classes,#]&];
  reportInitialize[declarations];
  (* a lead given as a function is written in this report's notation, so the
     symbols it uses enter the notation table *)
  leadHTML=If[StringQ[lead],lead,lead[]];If[FailureQ[leadHTML],Return[leadHTML,Module]];
  catalog=reductionReportCatalog[data];definitions=reductionReportDefinitions[catalog];
  index=AssociationThread[reportKey[#["ID"]]&/@data["IntegralBindings"],Range[Length[data["IntegralBindings"]]]];
  pendingNumbers=DeleteDuplicates@Lookup[index,reportKey/@integralBindingIDs[
    Lookup[Lookup[data,"Collections",{}],"MemberIntegralBindings",{}]]];
  zeroNumbers=Complement[Range[Length[data["IntegralBindings"]]],
    Flatten[reductionReportIndices[#,index]&/@outcomes],pendingNumbers];
  classNumbers=AssociationMap[DeleteDuplicates[Flatten[reductionReportIndices[#,index]&/@Pick[outcomes,classes,#]]]&,
    activeClasses];
  summary=reportHTMLTable[{title,"Count"},Join[{{"Integrals",ToString[Length[data["IntegralBindings"]]]}},
    {labels[#],ToString[Length[classNumbers[#]]]}&/@activeClasses,
    With[{groups=Count[outcomes,o_/;Length[o[[2,"IntegralBindings"]]]>1]},
      If[groups===0,{},{{"Linear groups of integrals",ToString[groups]}}]],
    If[pendingNumbers==={},{},{{"Waiting in shared operations",ToString[Length[pendingNumbers]]}}],
    If[zeroNumbers==={},{},{{"Zero",ToString[Length[zeroNumbers]]}}]]];
  rows=MapIndexed[Function[{item,position},
    numbers=reductionReportIndices[item,index];
    links=Map[Function[n,
      "<span id='integral-"<>ToString[n]<>"'>"<>
        If[inputReport===None,reportMath[reductionReportIntegralLabel[{n}]],
          "<a href='"<>reportEscape[inputReport<>"#integral-"<>ToString[n]]<>"'>"<>
            reportMath[reductionReportIntegralLabel[{n}]]<>"</a>"]<>"</span>"],numbers];
    pending=reductionReportUnevaluatedMasters[item];
    resultLabel="<a href='#reduction-"<>ToString[First[position]]<>"'>"<>
      Which[item[[2,"Kind"]]==="Value","Analytic value",
        item[[2,"Kind"]]==="MasterCombination","IBP master combination",
        pending=!=None,"Unevaluated masters ("<>ToString[First[pending]]<>" of "<>ToString[Last[pending]]<>")",
        reductionReportOuterQ[item],"Outer integral (masters evaluated)",
        True,"Remainder"]<>"</a>";
    {StringRiffle[links," + "],resultLabel,reductionReportDimensions[item]}],outcomes];
  showDimensions=AnyTrue[rows,Last[#]=!=""&];
  table=If[rows==={},"",reportHTMLTable[
    If[showDimensions,{"Integral","Result","Integrations retained"},{"Integral","Result"}],
    If[showDimensions,rows,Most/@rows]]];
  sections=MapIndexed[Function[{item,position},
    numbers=reductionReportIndices[item,index];
    <|"Class"->classes[[First[position]]],"HTML"->(
    "<article id='reduction-"<>ToString[First[position]]<>"'><h3>"<>
      If[Length[numbers]===1,"Integral ","Integrals "]<>StringRiffle[ToString/@numbers,", "]<>"</h3>"<>
      reportDisplay[reductionReportIntegralLabel[numbers]<>"="<>
        If[item[[2,"Kind"]]==="Value",reportBoundedTeX[item[[2,"Expression"]]],
          If[KeyExistsQ[catalog["Integrals"],First[position]],
            combination=reductionReportCombination[reductionReportPayload[item],catalog["Integrals"][First[position]],numbers];
            AssociateTo[coefficients,First[numbers]->combination["Coefficients"]];
            combination["TeX"],
            reductionReportRemainder[reductionReportPayload[item]]]]]<>reportPartsHTML[]<>
        If[KeyExistsQ[catalog["Integrals"],First[position]],
          reductionReportMasterLinks[catalog["Integrals"][First[position]]],""]<>"</article>")|>],outcomes];
  sections=StringJoin[Map[Function[kind,
    "<section class='outcome-group'><h2>"<>labels[kind]<>"</h2>"<>
      StringJoin[Lookup[Select[sections,#["Class"]===kind&],"HTML"]]<>"</section>"],activeClasses]];
  zeroLine=If[zeroNumbers==={},"","<p>Zero: "<>
    StringRiffle[("<span id='integral-"<>ToString[#]<>"'>"<>reportMath[reductionReportIntegralLabel[{#}]]<>"</span>")&/@zeroNumbers,", "]<>".</p>"];
  pendingSection=reductionReportPendingCollections[data];
  note=If[coefficients===<||>,"",
    "<p>"<>reportMath["C_{k,c,t}"]<>" is the exact coefficient of master term t in component c of "<>
    reportMath[reportFramework["Integral"]]<>" (the first integral of a grouped outcome); the superscript "<>
    reportMath["[k,c]"]<>" on a master gives the arguments it takes in that component. "<>
    reportMath["\\mathcal L_{k,c}"]<>" is the functional of that component: its external factor, parameter integrals "<>
    "and outer integrals with their measures and domains, still to be performed."<>
    If[coefficientFile===None,"", " <a href='"<>reportEscape[coefficientFile]<>
      "' download>Exact coefficients, argument bindings and functionals</a>."]<>"</p>"];
  conventions=reportConventions[declarations];
  <|"HTML"->reportDocument[title<>" — "<>declarations["Source"]["Name"],
    reportSource[declarations]<>"<h2>"<>reportEscape[title]<>"</h2>"<>navigation<>leadHTML<>summary<>zeroLine<>
    pendingSection<>conventions<>
    "<section id='framework-notation'><h2>Framework notation</h2>"<>reportFrameworkNotation[]<>"</section>"<>
    note<>table<>definitions<>sections,"ProgressiveMath"->True],
    "Coefficients"-><|"Presentation"->declarations,"Integrals"->coefficients,
      "Masters"->catalog["Masters"],"Families"->catalog["Families"]|>|>
]],reportTag];

Options[WriteBareIntegralReductionReport]={"Title"->"Integral reduction","InputReport"->None,"OverviewReport"->None};
WriteBareIntegralReductionReport[path_String,result_?(RecordQ["ReductionStage"]),OptionsPattern[]] := Module[
  {report,coefficientFile=FileBaseName[path]<>"-coefficients.wxf",written},
  report=reductionReportHTML[result,OptionValue["Title"],OptionValue["InputReport"],OptionValue["OverviewReport"],coefficientFile];
  If[FailureQ[report],Return[report]];
  If[report["Coefficients"]["Integrals"]=!=<||>,
    written=stageWriteFile[FileNameJoin[{DirectoryName[path],coefficientFile}],report["Coefficients"],"WXF"];
    If[FailureQ[written],Return[written]]];
  stageWriteFile[path,report["HTML"],"Text"]
];
WriteBareIntegralReductionReport[___] := Failure["ExplicitPathAndBareIntegralReductionResultRequired",<||>];
