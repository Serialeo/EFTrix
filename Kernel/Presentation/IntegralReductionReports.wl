(* Human report of the current mathematical stage. No method is selected or
   executed here; source bindings are used only for the readable integral map. Graph and cut
   interpretation belongs to the explicitly linked upstream report. *)
ClearAll[reductionReportHTML,reductionReportRemainder,reductionReportIndices,
  reductionReportIntegralLabel,reductionReportIBPData,reductionReportMaster,
  reductionReportMasterName,reductionReportMasterAnchor,reductionReportOrderCatalog,
  reductionReportMasterParameters,reductionReportFamilyData,reductionReportCoordinate,
  reductionReportCatalog,reductionReportDefinitionNames,reductionReportDefinitions,
  reductionReportKinematics,reductionReportFamily,reductionReportMasterLinks,
  reductionReportPolynomial,WriteBareIntegralReductionReport];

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

(* Source projections already contain the contracted IBP combinations. Keep
   their coefficients, binders and outer measures intact. Master arguments
   make parameter dependence explicit even inside a nested integral. *)
reductionReportIBPData[input_IBPSourceEvaluationRemainderIR] := Module[
  {projection=input[[2,"Projection",2]],components,masters,problems},
  components=projection["Components"];
  masters=DeleteDuplicates@Cases[Lookup[components,"IntegralCombination"],_IBPIntegralIR,{0,Infinity}];
  problems=Association[(#[[2,"Family"]]->#[[2]])&/@projection["Problems"]];
  <|"Components"->components,"Masters"->masters,"Problems"->problems,
    "OuterRules"->projection["ExternalKinematics"]|>
];
reductionReportMasterName[name:{_Integer,_Integer}] :=
  "M_{"<>StringRiffle[ToString/@name,","]<>"}";
reductionReportMasterAnchor[name:{_Integer,_Integer}] :=
  "master-"<>StringRiffle[ToString/@name,"-"];
reportTeX[reductionReportMaster[name:{_Integer,_Integer},args_List,vectors_List]] :=
  reductionReportMasterName[name]<>If[args==={} && vectors==={},"",
    "\\!\\left("<>StringRiffle[DeleteCases[
      StringRiffle[reportTeX/@#,","]&/@{args,vectors},""],";\\,"]<>"\\right)"];
reductionReportMasterParameters[p_Association] := With[
  {definition=KeyTake[p,{"Propagators","ScalarProducts","SymbolicIBP","Dimension","CutEnergyMomenta"}]},
  Select[p["Parameters"],!FreeQ[definition,#]&]];
(* A shared definition is a function of explicitly listed scalar and vector
   arguments. Rename its formal coordinates only; every source call supplies
   its original arguments and retains its own integration binders. *)
reductionReportFamilyData[p_Association] := Module[{parameters,rules,definition},
  parameters=reductionReportMasterParameters[p];
  rules=Join[
    MapIndexed[#1->reductionReportCoordinate["Loop",First[#2]]&,p["LoopMomenta"]],
    MapIndexed[#1->reductionReportCoordinate["External",First[#2]]&,p["ExternalMomenta"]],
    MapIndexed[If[KeyExistsQ[$reportNames,reportKey[#1]],Nothing,
      #1->reductionReportCoordinate["Parameter",First[#2]]]&,parameters]];
  definition=Join[KeyTake[p,{"Dimension","LoopMomenta","ExternalMomenta","Propagators",
    "Cut","Prescription","ScalarProducts","MomentumConservation","NumericRules"}],<|"Parameters"->parameters,
    "CutEnergyMomenta"->Lookup[p,"CutEnergyMomenta",ConstantArray[0,Length[p["Propagators"]]]]|>]/.rules;
  <|"Problem"->p,"Parameters"->parameters,"Rules"->rules,"Definition"->definition|>
];
reductionReportCatalog[outcomes_List] := Module[
  {sources=<||>,families={},masters={},kinematics={},familyIndex=<||>,masterIndex=<||>,
   kinematicIndex=<||>,data,sourceFamilies,info,key,kkey,family,kinematic,p,powers,labels,label},
  Do[If[outcomes[[i,2,"Kind"]]=!="Remainder" ||
      !MatchQ[outcomes[[i,2,"Integral"]],_IBPSourceEvaluationRemainderIR],Continue[]];
    data=reductionReportIBPData[outcomes[[i,2,"Integral"]]];
    sourceFamilies=<||>;labels={};
    Do[p=data["Problems"][master[[1]]];
      If[!KeyExistsQ[sourceFamilies,master[[1]]],
        info=reductionReportFamilyData[p];key=reportKey[info["Definition"]];
        If[!KeyExistsQ[familyIndex,key],
          kkey=reportKey[KeyTake[info["Definition"],{"ExternalMomenta","ScalarProducts",
            "MomentumConservation","NumericRules"}]];
          If[!KeyExistsQ[kinematicIndex,kkey],
            AppendTo[kinematics,info];AssociateTo[kinematicIndex,kkey->Length[kinematics]]];
          kinematic=kinematicIndex[kkey];
          AppendTo[families,Append[info,"Kinematics"->kinematic]];
          AssociateTo[familyIndex,key->Length[families]]];
        AssociateTo[sourceFamilies,master[[1]]->Append[info,"Family"->familyIndex[key]]]];
      info=sourceFamilies[master[[1]]];family=info["Family"];
      powers=ibpIntegralEffectivePowers[master,p];
      key=reportKey[{family,powers/.info["Rules"]}];
      If[!KeyExistsQ[masterIndex,key],
        AppendTo[masters,<|"Family"->family,"Powers"->powers,"SourceFamily"->info|>];
        AssociateTo[masterIndex,key->Length[masters]]];
      label=masterIndex[key];AppendTo[labels,label],{master,data["Masters"]}];
    AssociateTo[sources,i->Join[data,<|"Labels"->labels,"Families"->sourceFamilies|>]],
    {i,Length[outcomes]}];
  reductionReportOrderCatalog[<|"Sources"->sources,"Families"->families,
    "Masters"->masters,"Kinematics"->kinematics|>]
];
(* Number definitions by their mathematical content, independently of source
   traversal. A master's displayed name identifies its family and local row. *)
reductionReportOrderCatalog[catalog_Association] := Module[
  {families=catalog["Families"],masters=catalog["Masters"],kinematics=catalog["Kinematics"],
   sources=catalog["Sources"],permutation,kinematicMap,familyMap,masterMap,counts,labels},
  permutation=SortBy[Range[Length[kinematics]],Function[i,
    {Length[kinematics[[i,"Definition","ExternalMomenta"]]],
      ToString[KeyTake[kinematics[[i,"Definition"]],{"ExternalMomenta","ScalarProducts",
        "MomentumConservation","NumericRules"}],InputForm]}]];
  kinematicMap=AssociationThread[permutation,Range[Length[permutation]]];
  kinematics=kinematics[[permutation]];
  permutation=SortBy[Range[Length[families]],Function[i,With[{d=families[[i,"Definition"]]},
    {Length[d["LoopMomenta"]],Length[d["ExternalMomenta"]],Length[d["Propagators"]],
      d["Cut"],ToString[d,InputForm]}]]];
  familyMap=AssociationThread[permutation,Range[Length[permutation]]];
  families=(Append[#,"Kinematics"->kinematicMap[#["Kinematics"]]]&)/@families[[permutation]];
  masters=Map[Join[#,<|"Family"->familyMap[#["Family"]],
    "SourceFamily"->Append[#["SourceFamily"],"Family"->familyMap[#["Family"]]]|>]&,masters];
  permutation=SortBy[Range[Length[masters]],Function[i,
    {masters[[i,"Family"]],ToString[masters[[i,"Powers"]]/.masters[[i,"SourceFamily","Rules"]],InputForm]}]];
  masterMap=AssociationThread[permutation,Range[Length[permutation]]];
  masters=masters[[permutation]];counts=ConstantArray[0,Length[families]];
  masters=Map[Append[#,"Name"->{#["Family"],++counts[[#["Family"]]]}]&,masters];
  sources=Map[Function[source,
    labels=masterMap/@source["Labels"];
    Join[source,<|"Labels"->labels,"Names"->Lookup[masters[[labels]],"Name"],
      "Families"->Map[Append[#,"Family"->familyMap[#["Family"]]]&,source["Families"]]|>]],sources];
  <|"Sources"->sources,"Families"->families,"Masters"->masters,"Kinematics"->kinematics|>
];
reductionReportRemainder[input_IBPSourceEvaluationRemainderIR,data_Association] := Module[
  {symbols,rules,markers,expression,p},
  symbols=Table[Unique["reportMaster$"],Length[data["Masters"]]];
  rules=Thread[data["Masters"]->symbols];
  markers=MapIndexed[Function[{master,position},
    p=data["Problems"][master[[1]]];symbols[[First[position]]]->
      reductionReportMaster[data["Names"][[First[position]]],
        ibpSourceAnalyticExpression[data["Families"][master[[1]]]["Parameters"],data["OuterRules"]],
        ibpSourceAnalyticExpression[p["ExternalMomenta"],data["OuterRules"]]]],data["Masters"]];
  expression=loopScalarSum[(ibpSourceComponentExpression[#,
    #["IntegralCombination"]/.rules,data["OuterRules"]]&)/@data["Components"]]/.markers;
  reductionReportRemainder[Append[input[[2,"RemainingIntegralData"]],"Expression"->expression]]
];

(* In a backend polynomial a product of two momentum symbols is a scalar
   product. Render it as such rather than as multiplication of vectors. *)
reductionReportPolynomial[p_,momenta_List] := Module[{terms},
  terms=Map[Function[rule,With[{vectors=Flatten@MapThread[ConstantArray,{momenta,First[rule]}]},
    reportTeX[Last[rule]]<>If[vectors==={},"", "\\,"<>
      If[Length[vectors]===2,"\\left("<>reportTeX[vectors[[1]]]<>"\\cdot "<>
        reportTeX[vectors[[2]]]<>"\\right)",StringRiffle[reportTeX/@vectors,"\\,"]]]]],
    CoefficientRules[Expand[p],momenta]];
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
  rows=MapIndexed[Function[{master,position},reductionReportDefinitionNames[master["SourceFamily"],Function[Null,
    {"<span id='"<>reductionReportMasterAnchor[master["Name"]]<>"'>"<>reportMath[reductionReportMasterName[master["Name"]]]<>"</span>",
     "<a href='#family-"<>ToString[master["Family"]]<>"'>"<>reportMath["\\mathcal F_{"<>ToString[master["Family"]]<>"}"]<>"</a>",
     reportMath["("<>StringRiffle[reportTeX/@master["Powers"],","]<>")"]}]]],catalog["Masters"]];
  "<section id='definitions'><h2>Shared definitions</h2>"<>
    "<p>In "<>reportMath["M_{f,r}"]<>", f is the integral-family number and r the master number within that family. Families are ordered by loop count, external-momentum count, line count and definition; masters by their effective powers. Scalar and vector arguments follow the order listed for each family. Regulators remain symbolic at this stage.</p>"<>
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

reductionReportHTML[result_BareIntegralReductionResult,inputReport_:None,overviewReport_:None] := Catch[Block[
  {$reportNames,$reportLocalNames,$reportLocalCounts,$reportUsed,$reportParameters},Module[
  {data,declarations,index,outcomes,rows,sections,numbers,resultLabel,links,navigation,zeros,ibp,remaining,catalog,definitions},
  navigation=reportNavigation[<|"Calculation overview"->overviewReport,"Input integrals"->inputReport|>];
  data=result[[1]];declarations=data["Presentation"];outcomes=data["Outcomes"];
  zeros=Count[outcomes,item_/;item[[2,"Kind"]]==="Value" && MemberQ[{0,IRScalar[0]},item[[2,"Expression"]]]];
  ibp=Count[outcomes,item_/;item[[2,"Kind"]]==="Remainder" && MatchQ[item[[2,"Integral"]],_IBPSourceEvaluationRemainderIR]];
  remaining=Count[outcomes,item_/;item[[2,"Kind"]]==="Remainder"]-ibp;
  reportInitialize[declarations,<|"IntegrationContext"->data["IntegrationContext"],
    "AnalyticContexts"->(#[[2,"AnalyticContext"]]&/@outcomes)|>];
  catalog=reductionReportCatalog[outcomes];definitions=reductionReportDefinitions[catalog];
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
        Which[item[[2,"Kind"]]==="Value","Analytic result",
          MatchQ[item[[2,"Integral"]],_IBPSourceEvaluationRemainderIR],"IBP master combination",
          True,"Remaining integral"]<>"</a>"];
    {StringRiffle[links," + "],resultLabel}],outcomes];
  sections=StringJoin@MapIndexed[Function[{item,position},
    If[item[[2,"Kind"]]==="Value" && MemberQ[{0,IRScalar[0]},item[[2,"Expression"]]],"",
    numbers=reductionReportIndices[item,index];
    "<section id='reduction-"<>ToString[First[position]]<>"'><h2>"<>
      If[Length[numbers]===1,"Integral ","Integrals "]<>StringRiffle[ToString/@numbers,", "]<>"</h2>"<>
      reportDisplay[reductionReportIntegralLabel[numbers]<>"="<>
        If[item[[2,"Kind"]]==="Value",reportTeX[item[[2,"Expression"]]],
          If[KeyExistsQ[catalog["Sources"],First[position]],
            reductionReportRemainder[item[[2,"Integral"]],catalog["Sources"][First[position]]],
            reductionReportRemainder[item[[2,"Integral"]]]]]] <>
        If[KeyExistsQ[catalog["Sources"],First[position]],
          reductionReportMasterLinks[catalog["Sources"][First[position]]],""]<>"</section>"]],outcomes];
  reportDocument["Integral reduction — "<>declarations["Source"]["Name"],
    "<p class='eyebrow'>"<>graphReportEscape[declarations["Source"]["Name"]]<>"</p>"<>
    "<h1>Integral reduction</h1>"<>navigation<>
    "<p>"<>ToString[Length[outcomes]]<>" source outcomes: "<>ToString[zeros]<>" zero, "<>
      ToString[ibp]<>" IBP master combinations, "<>ToString[remaining]<>" other remaining integrals.</p>"<>
    If[definitions==="","","<p><a href='#definitions'>Shared family and master definitions</a></p>"]<>
    reportHTMLTable[{"Integral","Result"},rows]<>definitions<>sections]
]],reportTag];

Options[WriteBareIntegralReductionReport]={"InputReport"->None,"OverviewReport"->None};
WriteBareIntegralReductionReport[path_String,result_BareIntegralReductionResult,OptionsPattern[]] := Module[{html},
  html=reductionReportHTML[result,OptionValue["InputReport"],OptionValue["OverviewReport"]];
  If[FailureQ[html],html,stageWriteFile[path,html,"Text"]]
];
WriteBareIntegralReductionReport[___] := Failure["ExplicitPathAndBareIntegralReductionResultRequired",<||>];
