(* English physical labels and TeX from declarations, shared by stage reports.
   The renderer has no model/process-name dispatch and never evaluates an
   integral. Unsupported semantic objects fail rather than leaking program
   names into a report. *)
ClearAll[reportKey,reportPresentation,reportDeclarations,
  reportInitialize,reportRegister,reportName,reportLocalName,reportTeX,
  reportFactors,reportProduct,reportSum,reportBoundary,reportFunction,reportHypergeometric,reportAppell,reportAffineScalar,
  reportMath,reportDisplay,reportHTMLTable,reportDocument,reportNavigation,reportSource,
  reportPart,reportAbbreviate,reportBoundedTeX,reportPartFunctions,reportPartsHTML,
  reportConventions,reportFieldPresentation,reportField,reportFieldLegend,
  reportDomain,reportDifferential,reportVectorFactor,reportScalarProduct,reportLinkQ];
(* Explicit report links may be relative paths or use an allowed URI scheme. *)
reportLinkQ[url_String] := Module[{trimmed=StringTrim[url],scheme},
  If[trimmed==="" || StringContainsQ[trimmed,RegularExpression["[\\x00-\\x1F\\x7F]"]],Return[False]];
  scheme=StringCases[trimmed,RegularExpression["(?i)^([a-z][a-z0-9+.-]*):"]->"$1"];
  scheme==={} || MemberQ[{"http","https","file"},ToLowerCase[First[scheme]]]
];
reportLinkQ[_] := False;
reportKey[x_] := With[{value=x},HoldComplete[value]];
reportPresentation[space_IRAlgebraSpace] := Lookup[algebraSpaceData[space],"Presentation",<||>];
reportPresentation[x_Association] := Lookup[x,"Presentation",<||>];
reportPresentation[x_] := Lookup[Last[x],"Presentation",<||>];
reportDeclarations[problem_CompiledMatrixElementProblem] := Module[
  {model=problem[[2,"Model",2]],source=problem[[2,"SourceContract",2]],
   spec=problem[[2,"CalculationSpecification",2]],spaces,parameters,fields,result},
  spaces=Lookup[model,"AlgebraSpaces",{}];
  parameters=DeleteDuplicates@Cases[
    {Lookup[model,"Parameters",<||>],Lookup[spec,"Parameters",{}],
     Lookup[spec,"Regulators",{}],Lookup[spec,"OrderedLimits",{}],source},
    _IRScalarParameter|_IRExternalVector,Infinity];
  fields=Map[<|"Field"->#[[1]],"Presentation"->reportPresentation[#]|>&,model["Fields"]];
  result=<|"Model"->Lookup[model,"Presentation",<||>],
    "Source"->Lookup[source,"Presentation",<||>],
    "Positions"-><|"T"->source["TInsertion"][[2,"Position"]],
      "AntiT"->source["AntiTInsertion"][[2,"Position"]]|>,
    "Parameters"->parameters,
    "Symbols"->DeleteDuplicates@Flatten[Lookup[reportPresentation[#],"Symbols",{}]&/@spaces,1],
    "Fields"->fields,
    "Spaces"->Select[spaces,algebraSpaceKind[#]==="Bilinear"&]|>;
  result
];

reportRegister[expression_,p_Association] := Module[{key=reportKey[expression],previous},
  previous=Lookup[$reportNames,key,None];
  If[AssociationQ[previous] && previous["TeX"]=!=p["TeX"],
    Throw[Failure["ConflictingDeclaredNotation",<||>],reportTag]];
  AssociateTo[$reportNames,key->p]
];
reportInitialize[d_Association] := Module[{objects=d["Parameters"],p},
  $reportNames=<||>;$reportLocalNames=<||>;$reportLocalCounts=<||>;$reportUsed={};
  Scan[reportRegister[#["Expression"],KeyDrop[#,"Expression"]]&,d["Symbols"]];
  $reportParameters=objects;
  Do[p=reportPresentation[obj];
    If[p=!=<||>,reportRegister[Which[AssociationQ[obj],obj["Expression"],Head[obj]===IRScalarParameter,obj[[2,"Expression",1]],True,obj],p]],
    {obj,objects}];
];
reportName[x_] := Module[{key=reportKey[x],p},
  p=Lookup[$reportNames,key,None];
  If[!AssociationQ[p],Throw[Failure["DeclaredPhysicalNotationRequired",
    <|"Object"->HoldForm[x]|>],reportTag]];
  If[!MemberQ[$reportUsed,key],AppendTo[$reportUsed,key]];
  p["TeX"]
];
reportLocalName[x_,base_String] := Module[{key=reportKey[x],n},
  If[KeyExistsQ[$reportLocalNames,key],Return[$reportLocalNames[key]]];
  n=Lookup[$reportLocalCounts,base,0]+1;AssociateTo[$reportLocalCounts,base->n];
  AssociateTo[$reportLocalNames,key->(base<>"_{"<>ToString[n]<>"}")];
  $reportLocalNames[key]
];
reportMath[s_String] := "\\("<>graphReportEscape[s]<>"\\)";

(* A report shows an expression in full up to a size budget. A larger
   expression keeps its integrals, domains, measures and visible factors;
   every remaining part above the budget is named E_k and summarized after
   the formula by its additive terms, functions and size. The stage data
   keep the complete expression; nothing is evaluated or simplified here. *)
$reportExpressionBudget=600;
$reportParts={};
reportPart /: reportTeX[reportPart[k_Integer]] := "\\mathcal E_{"<>ToString[k]<>"}";
reportAbbreviate[expression_] := Module[{walk},
  walk[e_] := Which[
    LeafCount[e]<=$reportExpressionBudget,e,
    Head[e]===ScalarIntegral,ScalarIntegral[e[[1]],Replace[e[[2]],d_List:>walk/@d,{1}],walk[e[[3]]],e[[4]]],
    Head[e]===ConditionalExpression,ConditionalExpression[walk[e[[1]]],walk[e[[2]]]],
    Head[e]===Times,walk/@e,
    True,AppendTo[$reportParts,e];reportPart[Length[$reportParts]]];
  walk[expression]];
reportBoundedTeX[expression_] := reportTeX[reportAbbreviate[expression]];
reportPartFunctions[part_] := StringRiffle[KeyValueMap[#1<>If[#2>1," \[Times] "<>ToString[#2],""]&,
  Counts[Cases[part,f_[___]/;Head[f]===Symbol && !MemberQ[{Plus,Times,Power,List,Rule,And,Or,Not,
      Equal,Unequal,Less,LessEqual,Greater,GreaterEqual,Inequality,Element,Dot,Indexed,Complex,Rational},f] &&
    (Context[f]=!="System`" || MemberQ[Attributes[f],NumericFunction]):>SymbolName[f],{0,Infinity},Heads->False]]],", "];
(* The parts named since the last call, as a table; the list is then reset. *)
reportPartsHTML[] := With[{parts=$reportParts},$reportParts={};
  If[parts==={},"","<details><summary>"<>ToString[Length[parts]]<>
    " abbreviated part(s); the complete expression is in the stage data</summary>"<>
    reportHTMLTable[{"Part","Additive terms","Functions","Leaf count"},
      MapIndexed[{reportMath["\\mathcal E_{"<>ToString[First[#2]]<>"}"],
        ToString[If[Head[#1]===Plus,Length[#1],1]],graphReportEscape[reportPartFunctions[#1]],
        ToString[LeafCount[#1]]}&,parts]]<>"</details>"]];
reportDisplay[s_String] := "<div class='formula'>\\["<>graphReportEscape[s]<>"\\]</div>";
reportHTMLTable[headers_List,rows_List] := "<table><thead><tr>"<>
  StringJoin[("<th>"<>graphReportEscape[#]<>"</th>")&/@headers]<>"</tr></thead><tbody>"<>
  StringJoin[("<tr>"<>StringJoin[("<td>"<>#<>"</td>")&/@#]<>"</tr>")&/@rows]<>"</tbody></table>";
reportTeX[x_Integer] := ToString[x];
reportTeX[x_Rational] := If[x<0,"-",""]<>"\\frac{"<>ToString[Abs[Numerator[x]]]<>"}{"<>ToString[Denominator[x]]<>"}";
reportTeX[I] := "i";
reportTeX[Pi] := "\\pi";
reportTeX[E] := "e";
reportTeX[EulerGamma] := "\\gamma_E";
reportTeX[Infinity] := "\\infty";
reportTeX[-Infinity] := "-\\infty";
reportTeX[Reals] := "\\mathbb R";
reportTeX[Complexes] := "\\mathbb C";
reportTeX[Integers] := "\\mathbb Z";
reportTeX[True] := "\\mathrm{true}";
reportTeX[False] := "\\mathrm{false}";
reportTeX[x_Complex] := If[Re[x]===0,"",reportTeX[Re[x]]]<>
  If[Im[x]<0,"-",If[Re[x]===0,"","+"]]<>
  If[Abs[Im[x]]===1,"",reportTeX[Abs[Im[x]]]]<>"i";
reportTeX[x_Symbol] := If[KeyExistsQ[$reportLocalNames,reportKey[x]],$reportLocalNames[reportKey[x]],reportName[x]];
reportTeX[x_List] := "\\left\\{"<>StringRiffle[reportTeX/@x,",\\;"]<>"\\right\\}";
reportTeX[IRScalar[x_]] := reportTeX[x];
reportFactors[IRProduct[x_List]] := Flatten[reportFactors/@x,1];
reportFactors[x_Times] := Flatten[reportFactors/@(List@@x),1];
reportFactors[IRScalar[x_]] := reportFactors[x];
reportFactors[IRPower[b_,IRScalar[e_]]] := {IRPower[b,e]};
reportFactors[IRSum[x_List]] := Module[{terms=DeleteCases[x,0|IRScalar[0]|
    IRPower[IRScalar[0],IRScalar[_Integer?Positive]]]},
  If[Length[terms]===1,reportFactors[First[terms]],{IRSum[terms]}]];
reportFactors[x_] := {x};
reportProduct[x_List] := Module[{factors=Flatten[reportFactors/@x,1],n={},d={},sign=1,b,e,coefficient},
  coefficient=Times@@Select[factors,MatchQ[#,_Integer|_Rational]&];
  factors=Select[factors,!MatchQ[#,_Integer|_Rational]&];
  If[coefficient===0,Return["0"]];
  sign=Sign[coefficient];coefficient=Abs[coefficient];
  If[Numerator[coefficient]=!=1,AppendTo[n,ToString[Numerator[coefficient]]]];
  If[Denominator[coefficient]=!=1,AppendTo[d,ToString[Denominator[coefficient]]]];
  Do[
    Which[
      MatchQ[f,_Integer|_Rational|_Real] && TrueQ[f<0],sign=-sign;If[f=!=-1,AppendTo[n,reportTeX[-f]]],
      f===1,Null,
      Head[f]===Rational,
        If[Numerator[f]=!=1,AppendTo[n,reportTeX[Numerator[f]]]];
        AppendTo[d,reportTeX[Denominator[f]]],
      MatchQ[f,(IRPower|Power)[_,_Integer?Negative]],
        {b,e}=List@@f;AppendTo[d,If[e===-1,
          If[MatchQ[b,_IRSum|_Plus],"\\left("<>reportTeX[b]<>"\\right)",reportTeX[b]],reportPower[b,-e]]],
      MatchQ[f,IRScalarPropagatorDenominator[_,_Integer,_IRPolePrescription]],
        AppendTo[d,reportBoundary[f[[1]],f[[2]],f[[3]],1]],
      MatchQ[f,IRPropagatorDenominator[_IRMomentum,_,_Integer,_IRPolePrescription]],
        AppendTo[d,reportBoundary[IRSum[{IRScalarProduct[f[[1,2]],f[[1]],f[[1]]],
          IRProduct[{-1,IRPower[f[[2]],2]}]}],f[[3]],f[[4]],1]],
      True,AppendTo[n,If[MatchQ[f,_IRSum|_Plus],
        "\\left("<>reportTeX[f]<>"\\right)",reportTeX[f]]]
    ],{f,factors}];
  If[MemberQ[factors,0] || MemberQ[n,"0"],Return["0"]];
  n=SortBy[n,{StringLength,Identity}];d=SortBy[d,{StringLength,Identity}];
  If[n==={},n={"1"}];
  If[sign===-1,"-",""]<>If[d==={},StringRiffle[n,"\\,"],
    "\\frac{"<>StringRiffle[n,"\\,"]<>"}{"<>StringRiffle[d,"\\,"]<>"}"]
];
reportSum[x_List] := Module[{terms=DeleteCases[x,0|IRScalar[0]],strings},
  terms=Join[Select[terms,!MatchQ[#,_Integer|_Rational|IRScalar[_Integer|_Rational]]&],
    Select[terms,MatchQ[#,_Integer|_Rational|IRScalar[_Integer|_Rational]]&]];
  If[terms==={},Return["0"]];strings=DeleteCases[reportTeX/@terms,"0"];
  If[strings==={},Return["0"]];
  strings=SortBy[strings,{StringLength,Identity}];
  First[strings]<>StringJoin[If[StringStartsQ[#,"-"]," - "<>StringDrop[#,1]," + "<>#]&/@Rest[strings]]
];
reportTeX[IRSum[x_List]] := reportSum[x];
reportTeX[x_Plus] := reportSum[List@@x];
reportTeX[IRProduct[x_List]] := reportProduct[x];
reportTeX[x_Times] := reportProduct[List@@x];
reportTeX[IRNCProduct[_,x_List]] := StringRiffle[
  If[MatchQ[#,_IRSum|_Plus],"\\left("<>reportTeX[#]<>"\\right)",reportTeX[#]]&/@x,"\\,"];
(* Collect rational coefficients of affine scalar arguments for typesetting.
   This is exact arithmetic, with no integral, limit or branch transformation. *)
reportAffineScalar[x_] := Module[{symbols,coefficients},
  If[!MatchQ[x,_Plus|_Times],Return[x]];
  symbols=DeleteDuplicates@Cases[x,s_Symbol/;!MemberQ[Attributes[s],Constant],{0,Infinity}];
  If[symbols==={} || !PolynomialQ[x,symbols],Return[x]];
  coefficients=CoefficientRules[x,symbols];
  If[AllTrue[coefficients,Total[First[#]]<=1 && MatchQ[Last[#],_Integer|_Rational]&],Together[x],x]
];
reportPower[b_,e_] := Module[{base=reportTeX[b]},
  If[MatchQ[b,_IRSum|_Plus|_IRProduct|_Times|_IRScalarProduct|_Dot] &&
      !(StringStartsQ[base,"\\left("] && StringEndsQ[base,"\\right)"]),
    base="\\left("<>base<>"\\right)"];
  "{"<>base<>"}^{"<>reportTeX[reportAffineScalar[e]]<>"}"
];
reportTeX[Power[b_,e_]] := reportPower[b,e];
reportTeX[IRPower[b_,e_]] := reportPower[b,e];
reportTeX[IRPower[b_,IRScalar[e_]]] := reportTeX[IRPower[b,e]];
reportTeX[IRPower[IRScalar[b_],e_]] := reportTeX[IRPower[b,e]];
reportTeX[IRPower[b:(_Integer|_Rational),e_Integer]] := reportTeX[b^e];
reportFunction[name_String,args_List] := name<>"\\!\\left("<>StringRiffle[reportTeX[reportAffineScalar[#]]&/@args,","]<>"\\right)";
reportTeX[IRExp[x_]] := "e^{"<>reportTeX[x]<>"}";
reportTeX[IRLog[x_]] := reportFunction["\\log",{x}];
reportTeX[IRGamma[x_]] := reportFunction["\\Gamma",{x}];
reportTeX[IRAbs[x_]] := "\\left|"<>reportTeX[x]<>"\\right|";
reportTeX[IRBesselJ[n_,x_]] := reportFunction["J_{"<>reportTeX[n]<>"}",{x}];
reportTeX[IRBesselK[n_,x_]] := reportFunction["K_{"<>reportTeX[n]<>"}",{x}];
reportHypergeometric[a_List,b_List,z_,regularized : (True|False) : False] :=
  "{}_{"<>ToString[Length[a]]<>"}"<>If[regularized,"\\widetilde{F}","F"]<>"_{"<>ToString[Length[b]]<>"}\\!\\left(\\begin{matrix}"<>
    StringRiffle[reportTeX[reportAffineScalar[#]]&/@a,","]<>"\\\\"<>StringRiffle[reportTeX[reportAffineScalar[#]]&/@b,","]<>
    "\\end{matrix};\\,"<>reportTeX[z]<>"\\right)";
reportTeX[HypergeometricPFQ[a_List,b_List,z_]] := reportHypergeometric[a,b,z];
reportTeX[Hypergeometric2F1[a_,b_,c_,z_]] := reportHypergeometric[{a,b},{c},z];
reportTeX[AppellF1[a_,b1_,b2_,c_,x_,y_]] := reportAppell[a,b1,b2,c,x,y];
reportTeX[HoldPattern[KampeDeFeriet[{{a_},{b1_},{b2_}},{{c_},{},{}},x_,y_]]] := reportAppell[a,b1,b2,c,x,y];
reportAppell[a_,b1_,b2_,c_,x_,y_] :=
  "F_1\\!\\left("<>reportTeX[reportAffineScalar[a]]<>";"<>
    StringRiffle[reportTeX[reportAffineScalar[#]]&/@{b1,b2},","]<>";"<>
    reportTeX[reportAffineScalar[c]]<>";\\,"<>reportTeX[x]<>",\\,"<>reportTeX[y]<>"\\right)";
reportTeX[Hypergeometric1F1[a_,b_,z_]] := reportHypergeometric[{a},{b},z];
reportTeX[Hypergeometric0F1[b_,z_]] := reportHypergeometric[{},{b},z];
(* Regularization is part of the function, not a removable Gamma prefactor. *)
reportTeX[HypergeometricPFQRegularized[a_List,b_List,z_]] := reportHypergeometric[a,b,z,True];
reportTeX[Hypergeometric2F1Regularized[a_,b_,c_,z_]] := reportHypergeometric[{a,b},{c},z,True];
reportTeX[Hypergeometric1F1Regularized[a_,b_,z_]] := reportHypergeometric[{a},{b},z,True];
reportTeX[Hypergeometric0F1Regularized[b_,z_]] := reportHypergeometric[{},{b},z,True];
reportTeX[MeijerG[{a1_List,a2_List},{b1_List,b2_List},z_]] :=
  "G^{"<>ToString[Length[b1]]<>","<>ToString[Length[a1]]<>"}_{"<>
    ToString[Length[a1]+Length[a2]]<>","<>ToString[Length[b1]+Length[b2]]<>"}"<>
    "\\!\\left(\\begin{matrix}"<>
    StringRiffle[reportTeX[reportAffineScalar[#]]&/@Join[a1,a2],","]<>"\\\\"<>
    StringRiffle[reportTeX[reportAffineScalar[#]]&/@Join[b1,b2],","]<>
    "\\end{matrix};\\,"<>reportTeX[z]<>"\\right)";

reportTeX[GammaNormalizedMeijerG[upper_List,lower_List,argument_,normalizations_List,_]] :=
  "\\frac{"<>reportTeX[MeijerG[upper,lower,argument]]<>"}{"<>
    If[normalizations==={},"1",StringJoin[reportFunction["\\Gamma",{#}]&/@normalizations]]<>"}";

reportTeX[KampeDeFeriet[
    {upperBoth_List,upperX_List,upperY_List},
    {lowerBoth_List,lowerX_List,lowerY_List},x_,y_]] := Module[{group},
  group[values_List] := If[values==={},"-",
    StringRiffle[reportTeX[reportAffineScalar[#]]&/@values,","]];
  "F_{"<>ToString[Length[lowerBoth]]<>":"<>ToString[Length[lowerX]]<>";"<>
    ToString[Length[lowerY]]<>"}^{"<>ToString[Length[upperBoth]]<>":"<>
    ToString[Length[upperX]]<>";"<>ToString[Length[upperY]]<>"}"<>
    "\\!\\left(\\begin{matrix}"<>group[upperBoth]<>" : "<>group[upperX]<>" ; "<>
    group[upperY]<>"\\\\"<>group[lowerBoth]<>" : "<>group[lowerX]<>" ; "<>
    group[lowerY]<>"\\end{matrix};\\,"<>reportTeX[x]<>",\\,"<>reportTeX[y]<>"\\right)"
];

reportTeX[IRDelta[x_]] := reportFunction["\\delta",{x}];
reportTeX[IRTheta[x_]] := reportFunction["\\theta",{x}];
reportTeX[IRPositiveEnergyTheta[x_]] := reportFunction["\\theta_+",{x}];
reportTeX[IROnShellDelta[p_,m_]] := With[
  {space=FirstCase[p,IRMomentum[_,space_IRAlgebraSpace]:>space,None,{0,Infinity}]},
  If[space===None,Throw[Failure["UnsupportedReportMathematics",<|"ExpressionHead"->IROnShellDelta|>],reportTag]];
  reportFunction["\\delta",{IRSum[{IRScalarProduct[space,p,p],IRProduct[{-1,IRPower[m,2]}]}]}]];
reportTeX[IRPositionDifference[a_,b_]] := reportSum[{a,IRProduct[{-1,b}]}];
reportTeX[x:IRMomentum[p_,_IRAlgebraSpace]] := If[KeyExistsQ[$reportLocalNames,reportKey[x]],
  $reportLocalNames[reportKey[x]],If[KeyExistsQ[$reportNames,reportKey[p]],reportName[p],reportLocalName[p,"p"]]];
reportTeX[x_IRLightConeDirection] := reportName[x];
reportTeX[x_IRExternalVector] := reportName[x];
reportTeX[x_IRPhaseSpacePlus] := reportLocalName[x,"q"];
reportTeX[x_IRIndex] := reportLocalName[x,"a"];
reportVectorFactor[x_] := If[MatchQ[x,_IRSum|_Plus|_IRProduct|_Times],
  "\\left("<>reportTeX[x]<>"\\right)",reportTeX[x]];
(* The unadorned metric g uses the ordinary scalar-product notation. Other
   declared metric labels stay explicit so distinct bilinear forms are not
   conflated. This changes notation only, including for a squared norm. *)
reportScalarProduct[a_,b_,metric_String] := If[metric==="g",
  If[a===b,"{"<>reportVectorFactor[a]<>"}^{2}",
    "\\left("<>reportVectorFactor[a]<>"\\!\\cdot\\!"<>reportVectorFactor[b]<>"\\right)"],
  "\\left\\langle "<>reportTeX[a]<>" , "<>reportTeX[b]<>"\\right\\rangle_{"<>metric<>"}"];
reportTeX[IRScalarProduct[space_,a_,b_]] :=
  reportScalarProduct[a,b,reportPresentation[space]["TeX"]];
reportTeX[IRPolePrescription[s:(-1|0|1)]] := Switch[s,-1,"-i0",1,"+i0",0,"0"];
reportBoundary[b_,n_,IRPolePrescription[s:(-1|0|1)],w_] :=
  "\\left("<>reportTeX[b]<>If[s===0,"",If[s===1,"+","-"]<>"i"<>
    If[MemberQ[{1,IRScalar[1]},w],"","\\left("<>reportTeX[w]<>"\\right)"]<>"0"]<>
    "\\right)"<>If[n===1,"","^{"<>ToString[n]<>"}"];
reportTeX[IRScalarPropagatorDenominator[b_,n_Integer,p_IRPolePrescription]] :=
  "\\frac{1}{"<>reportBoundary[b,n,p,1]<>"}";
reportTeX[IRPropagatorDenominator[p_,m_,n_Integer,s_IRPolePrescription]] := With[
  {space=FirstCase[p,IRMomentum[_,space_IRAlgebraSpace]:>space,None,{0,Infinity}]},
  If[space===None,Throw[Failure["UnsupportedReportDenominator",<||>],reportTag]];
  "\\frac{1}{"<>reportBoundary[IRSum[{IRScalarProduct[space,p,p],IRProduct[{-1,IRPower[m,2]}]}],n,s,1]<>"}"];
(* Cut-state constraints and transverse projections are shown through their
   own mathematical definitions, not a separate report formula. *)
reportTeX[x_IRCutStateConstraintDelta] := reportTeX[cutStateConstraintDeltaExpression[x]];
reportTeX[IRTensor["TransverseMomentumProjection",{},{v_},_Association]] :=
  "{"<>reportVectorFactor[v]<>"}_{\\perp}";
reportTeX[IRTensor["TransverseVectorDelta",{},{v_},_Association]] :=
  "\\delta_{\\perp}\\!\\left("<>reportTeX[v]<>"\\right)";
reportTeX[IRTensor[_,{},args_List,d_Association]] := Switch[Lookup[d,"AlgebraRole",None],
  "LinearDenominator",
    If[Length[args]=!=3,Throw[Failure["UnsupportedReportDenominator",<||>],reportTag]];
    reportBoundary[IRScalarProduct[Lookup[d,"TensorSpace",Lookup[d,"Space",None]],args[[1]],args[[2]]],
      1,args[[3]],Lookup[d,"BoundaryWidthWeight",1]],
  "ScalarDenominator",
    If[Length[args]=!=2,Throw[Failure["UnsupportedReportDenominator",<||>],reportTag]];
    reportBoundary[args[[1]],1,args[[2]],Lookup[d,"BoundaryWidthWeight",1]],
  "MomentumMeasure",reportDifferential[First[args],d["Dimension"]],
  _,Throw[Failure["UnsupportedReportTensor",<||>],reportTag]];
reportDifferential[v_,dim_] := "\\mathrm d"<>If[MemberQ[{1,IRScalar[1]},dim],"","^{"<>reportTeX[dim]<>"}"]<>"\\!"<>reportTeX[v];
reportTeX[IRTrace[space_,x_]] := reportFunction["\\operatorname{tr}_{"<>
  Lookup[reportPresentation[space],"TeX",""]<>"}",{x}];
(* Element[a|b,domain] states that each of a and b lies in the domain. *)
reportTeX[x_Alternatives] := StringRiffle[reportTeX/@(List@@x),",\\,"];
reportTeX[x:(Equal|Unequal|Less|LessEqual|Greater|GreaterEqual|And|Or|Element)[__]] :=
  StringRiffle[reportTeX/@(List@@x),Switch[Head[x],Equal,"=",Unequal,"\\ne ",Less,"<",LessEqual,"\\le ",
    Greater,">",GreaterEqual,"\\ge ",And,"\\;\\land\\;",Or,"\\;\\lor\\;",Element,"\\in "]];
reportTeX[Not[value_]] := "\\neg\\left("<>reportTeX[value]<>"\\right)";
reportTeX[value_Inequality] := reportTeX[And @@
  (Apply[#[[2]], #[[{1,3}]]] & /@ Partition[List@@value,3,2])];
reportTeX[ConditionalExpression[value_, condition_]] :=
  reportTeX[value]<>"\\quad\\left(\\text{valid for }"<>reportTeX[condition]<>"\\right)";
reportTeX[value_Piecewise] := "\\begin{cases}"<>
  StringRiffle[(reportTeX[#[[1]]]<>" & "<>reportTeX[#[[2]]])& /@ value[[1]],"\\\\"]<>
  "\\\\"<>reportTeX[If[Length[value]===2,value[[2]],0]]<>" & \\text{otherwise}\\end{cases}";
reportTeX[Exp[x_]] := "e^{"<>reportTeX[x]<>"}";
reportTeX[x:(Log|Abs|Sin|Cos|Tan|ArcSin|Gamma|Beta|BesselJ|BesselK|DiracDelta|HeavisideTheta|Conjugate|Re|Im)[__]] :=
  reportFunction[Switch[Head[x],Log,"\\log",Abs,"\\operatorname{abs}",Sin,"\\sin",Cos,"\\cos",Tan,"\\tan",
    ArcSin,"\\arcsin",Gamma,"\\Gamma",Beta,"\\mathrm B",BesselJ,"J",BesselK,"K",DiracDelta,"\\delta",
    HeavisideTheta,"\\theta",Conjugate,"\\operatorname{conj}",Re,"\\operatorname{Re}",Im,"\\operatorname{Im}"],List@@x];
reportTeX[PolyGamma[0,x_]] := reportFunction["\\psi",{x}];
reportTeX[PolyGamma[n_,x_]] := reportFunction["\\psi^{("<>reportTeX[n]<>")}",{x}];
reportTeX[ScalarIntegral[variables_List,domains_List,integrand_,p_Association]] :=
 Block[{$reportLocalNames=$reportLocalNames,$reportLocalCounts=$reportLocalCounts},Module[{measure},
  KeyDropFrom[$reportLocalNames,reportKey /@ variables];
  Scan[reportLocalName[#,"s"]&,variables];
  measure=StringJoin[reportDifferential[#,1]& /@ variables];
  StringJoin[MapThread[If[MatchQ[#2,{_,_}],
    "\\int_{"<>reportTeX[#2[[1]]]<>"}^{"<>reportTeX[#2[[2]]]<>"}",
    "\\int_{"<>reportDomain[#2,#1]<>"}"]&,{variables,domains}]]<>
    "\\left["<>reportTeX[integrand]<>"\\right]"<>measure
]];
reportTeX[Dot[a_,g_Symbol,b_]] := reportScalarProduct[a,b,reportTeX[g]];
reportTeX[x_Dot] := StringRiffle[reportVectorFactor/@(List@@x),"\\,"];
reportTeX[Indexed[v_,{i_Integer}]] := "{"<>reportVectorFactor[v]<>"}_{"<>ToString[i]<>"}";
reportTeX[BoundaryValuePower[b_,p_,s_,w_]] := "\\left("<>reportTeX[b]<>
  If[s===0,"",If[s===1,"+","-"]<>If[w===1,"",reportTeX[w]]<>"i0"]<>"\\right)^{"<>reportTeX[p]<>"}";
reportTeX[VectorDelta[v_,d_]] := "\\delta^{("<>reportTeX[d]<>")}"<>"\\!\\left("<>reportTeX[v]<>"\\right)";
reportTeX[Inactive[IdentityMatrix][d_]] := "\\mathbf{1}_{"<>reportTeX[d]<>"}";
reportTeX[Inactive[TensorProduct][a_,b_]] := reportVectorFactor[a]<>"\\otimes "<>reportVectorFactor[b];
reportTeX[x_] := Throw[Failure["UnsupportedReportMathematics",<|"ExpressionHead"->Head[x]|>],reportTag];
reportDomain["Positive",v_] := reportTeX[v]<>">0";
reportDomain["Full",v_] := "\\text{Full space}";
reportDomain["OpenUnitInterval",v_] := "0<"<>reportTeX[v]<>"<1";
reportDomain[d_,_] := reportTeX[d];
reportFieldPresentation[field_,d_Association] := Module[{p=SelectFirst[d["Fields"],#["Field"]===field&,None]},
  If[!AssociationQ[p] || !ContainsAll[Keys[p["Presentation"]],{"TeX","Name"}],
    Throw[Failure["DeclaredFieldNotationRequired",<|"Field"->field|>],reportTag]];
  p["Presentation"]
];
reportField[field_,d_Association] := reportMath[reportFieldPresentation[field,d]["TeX"]];
reportField[{field_,("Incoming"|"Outgoing")},d_Association] := reportField[field,d];
reportFieldLegend[fields_List,d_Association] := Module[{rows},
  rows=Map[Function[field,With[{p=reportFieldPresentation[field,d]},
    {reportMath[p["TeX"]],graphReportEscape[p["Name"]]}]],
    DeleteDuplicates[Replace[fields,{field_,("Incoming"|"Outgoing")}:>field,{1}]]];
  If[rows==={},"","<section id='fields'><h2>Fields</h2>"<>
    reportHTMLTable[{"Symbol","Field"},rows]<>"</section>"]
];

reportSource[d_Association] := Module[{s=d["Source"],model=d["Model"]},
  "<p class='eyebrow'>"<>graphReportEscape[model["Name"]]<>"</p><h1>"<>
    graphReportEscape[s["Name"]]<>"</h1><p>"<>graphReportEscape[Lookup[s,"Description",""]]<>"</p>"<>
    StringJoin[reportDisplay/@Lookup[s,"Definitions",{}]]<>
    reportDisplay["x_T="<>reportTeX[d["Positions"]["T"]]<>",\\qquad x_{\\bar T}="<>reportTeX[d["Positions"]["AntiT"]]]
];
reportConventions[d_Association] := Module[{geometry={},rows,p,assumptions,objects},
  Do[
    If[AssociationQ[space],
      Scan[AppendTo[geometry,reportTeX[First[#]]<>"="<>reportTeX[Last[#]]]&,space["GramRules"]];
      If[space["OrthogonalTo"]=!={},AppendTo[geometry,"v_\\perp\\!\\cdot\\!"<>StringRiffle[reportTeX/@space["OrthogonalTo"],"=v_\\perp\\!\\cdot\\!"]<>"=0"]];
      If[space["EuclideanNormFactor"]===-1,AppendTo[geometry,"|v_\\perp|_{\\mathrm E}^{2}=-v_\\perp^{2}"]],
    Scan[AppendTo[geometry,reportTeX[IRScalarProduct[space,#[[1]],#[[2]]]]<>"="<>reportTeX[#[[3]]]]&,
      Lookup[algebraSpaceData[space],"BasisScalarProducts",{}]];
    If[KeyExistsQ[algebraSpaceData[space],"OrthogonalTo"],
      AppendTo[geometry,"v_\\perp\\!\\cdot\\!"<>StringRiffle[reportTeX/@algebraSpaceData[space]["OrthogonalTo"],"=v_\\perp\\!\\cdot\\!"]<>"=0"];
      If[Lookup[algebraSpaceData[space],"EuclideanNormFactor",None]===IRScalar[-1],
        AppendTo[geometry,"|v_\\perp|_{\\mathrm E}^{2}=-v_\\perp^{2}"]]]],
    {space,d["Spaces"]}];
  objects=Association[Map[Function[obj,If[AssociationQ[obj],reportKey[obj["Expression"]]->obj,
    reportKey[If[Head[obj]===IRScalarParameter,obj[[2,"Expression",1]],obj]]->Last[obj]]],$reportParameters]];
  (* Geometry and source formula rendering mark shared symbols as used before
     the single notation table is constructed. *)
  rows=Map[Function[k,p=$reportNames[k];
    {reportMath[p["TeX"]],graphReportEscape[p["Name"]]<>
      If[KeyExistsQ[p,"Description"],"<br>"<>graphReportEscape[p["Description"]],""]<>
      StringJoin[reportDisplay/@Lookup[p,"Definitions",{}]],
     If[KeyExistsQ[objects,k],assumptions=Lookup[objects[k],"Assumptions",{}];
       reportMath[reportTeX[objects[k]["Domain"]]]<>
         If[assumptions==={},"",", "<>reportMath[StringRiffle[reportTeX/@assumptions,",\\;"]]],"—"],
     If[KeyExistsQ[objects,k],reportMath[reportTeX[objects[k]["MassDimension"]]],"—"]}
    ],DeleteDuplicates[$reportUsed]];
  "<section id='conventions'><h2>Notation and conventions</h2>"<>
    reportDisplay[StringRiffle[DeleteDuplicates[geometry],",\\qquad "]]<>
    reportHTMLTable[{"Symbol","Meaning","Domain / conditions","Mass dimension"},rows]<>"</section>"
];

reportNavigation[links_Association] := Module[{present=Select[links,#=!=None&]},
  If[!AllTrue[Values[present],reportLinkQ],
    Throw[Failure["ExplicitReportLinkRequired",<||>],reportTag]];
  If[present===<||>,"","<nav aria-label='Related reports'>"<>
    StringRiffle[KeyValueMap["<a href='"<>graphReportEscape[#2]<>"'>"<>
      graphReportEscape[#1]<>"</a>"&,present]," "]<>"</nav>"]
];

Options[reportDocument]={"ProgressiveMath"->False};
reportDocument[title_String,body_String,OptionsPattern[]] := With[
  {progressive=TrueQ[OptionValue["ProgressiveMath"]]},
  "<!doctype html><html lang='en'><head><meta charset='utf-8'>" <>
  "<meta name='viewport' content='width=device-width,initial-scale=1'><title>"<>graphReportEscape[title]<>"</title>"<>
  "<style>body{font:16px/1.6 system-ui,sans-serif;color:#1c2932;background:#fff;margin:0}"<>
  "main{max-width:1080px;margin:auto;padding:42px 28px}h1{font-size:30px;margin:4px 0 12px}"<>
  "h2{font-size:22px}h3{font-size:18px}.eyebrow{color:#496171;letter-spacing:.06em}"<>
  "nav{display:flex;flex-wrap:wrap;gap:8px 24px;margin:18px 0}.report-links li{margin:8px 0}.integral-sum{line-height:2.6}"<>
  "section{border-top:1px solid #ccd6dc;padding-top:18px;margin-top:30px}article{margin-top:24px}"<>
  "table{border-collapse:collapse;width:100%;margin:16px 0}th,td{padding:9px 12px;border-bottom:1px solid #dce3e7;text-align:left}"<>
  "th{font-weight:600;background:#f4f6f7}.formula{overflow-x:auto;padding:8px 0;margin:10px 0}"<>
  ".topology-leg{display:inline-block;white-space:nowrap;padding:2px 4px;scroll-margin-top:24px}.topology-leg:target{background:#fff0bc}"<>
  "mjx-container{max-width:100%}details{margin:16px 0}summary{cursor:pointer}"<>
  "@media(max-width:600px){main{padding:24px 14px}td,th{padding:8px 6px}h1{font-size:25px}}"<>
  "@media print{main{max-width:none;padding:0}details{display:block}.formula{overflow:visible}}"<>
  If[progressive,
    ".eft-math{display:inline-block;min-width:1em;vertical-align:baseline}.eft-display{display:flow-root;min-height:2.8em}"<>
    ".eft-math[data-state=pending]::after{content:'…';color:#6b7d89}.eft-math[data-state=source]{white-space:pre-wrap;overflow-wrap:anywhere;font:14px/1.6 monospace}",""]<>
  "</style>"<>If[progressive,
    "<script>"<>Import[FileNameJoin[{$EFTrixKernelDirectory,"Presentation","ProgressiveMath.js"}],"Text"]<>"</script>"<>
      "<script defer src='https://cdn.jsdelivr.net/npm/mathjax@3.2.2/es5/tex-svg.js' onerror='EFTrixReport.failed()'></script>",
    "<script>window.MathJax={tex:{inlineMath:[['\\\\(','\\\\)']],displayMath:[['\\\\[','\\\\]']]},svg:{fontCache:'global'}};</script>"<>
      "<script defer src='https://cdn.jsdelivr.net/npm/mathjax@3.2.2/es5/tex-svg.js'></script>"]<>
  "</head><body><main>"<>body<>"</main>"<>
    If[progressive,"<script>EFTrixReport.start();</script>",""]<>"</body></html>"
];
